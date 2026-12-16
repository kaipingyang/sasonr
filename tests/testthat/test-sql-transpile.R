# PROC SQL as one DuckDB query (sql_to_duck()): shapes and linear cost.

sqt_data <- "data a; do i = 1 to 20; x = i; y = mod(i, 3); output; end; run;\n"

# The queries (engine, query, line) that `code` sends to sql_to_duck().
sqt_queries <- function(code) {
  calls <- list()
  real <- sql_to_duck
  local_mocked_bindings(sql_to_duck = function(eng, q, line, check = TRUE) {
    calls[[length(calls) + 1L]] <<- list(eng, q, line, check)
    real(eng, q, line, check = check)
  })
  r <- sas_run(code)
  expect_length(r$errors, 0)
  calls
}

# The time of the transpile step alone: sql_to_duck() on the parsed
# statements, with the DuckDB fetch replaced by a stub.
sqt_secs <- function(calls) {
  local_mocked_bindings(sqt_fetch = function(eng, rel, line, check = TRUE) NULL)
  gc()
  t0 <- proc.time()[["elapsed"]]
  for (cl in calls) {
    sql_to_duck(cl[[1]], cl[[2]], cl[[3]], check = cl[[4]])
  }
  proc.time()[["elapsed"]] - t0
}

# The time of `make(big)` over that of `make(small)`, after a warm-up run:
# a cost linear in the size gives about big / small (4), a quadratic one 16.
sqt_ratio <- function(make, small, big) {
  cs <- sqt_queries(make(small))
  cb <- sqt_queries(make(big))
  sqt_secs(cs)
  a <- min(sqt_secs(cs), sqt_secs(cs))
  b <- sqt_secs(cb)
  b / max(a, 0.05)
}

test_that("a remerge, a left join and a union keep their rows", {
  r <- sas_run(paste0(
    "data a; input id x $ y; datalines;\n1 a 3\n2 b .\n3 a 5\n1 c 2\n;\nrun;\n",
    "proc sql;\n",
    "create table m as select x, y, sum(y) as s from a group by x;\n",
    "create table j as select a1.id, a2.x from a a1 left join a a2 on a1.id = a2.id order by 1;\n",
    "create table u as select x from a union select x from a;\n",
    "quit;\n"
  ))
  expect_length(r$errors, 0)
  expect_equal(r$work$m$s, c(8, 8, NA, 2))
  expect_equal(r$work$j$id, c(1, 1, 1, 1, 2, 3))
  expect_equal(trimws(r$work$u$x), c("a", "b", "c"))
})

sqt_chain_data <- paste0(
  "data ta; input k ida; datalines;\n5 1\n2 2\n9 3\n7 4\n1 5\n8 6\n3 7\n6 8\n;\nrun;\n",
  "data tb; input k idb; datalines;\n7 1\n3 2\n6 3\n1 4\n9 5\n4 6\n;\nrun;\n",
  "data tc; input k idc; datalines;\n9 1\n1 2\n6 3\n12 4\n;\nrun;\n"
)

test_that("a chain of left joins is merged left deep", {
  r <- sas_run(paste0(
    sqt_chain_data,
    "proc sql;\n",
    "create table l3 as select ta.k, ta.ida, tb.idb, tc.idc from ta left join tb on ta.k = tb.k ",
    "left join tc on ta.k = tc.k;\n",
    "create table m3 as select tc.k, tc.idc, tb.idb, ta.ida from tc join tb on tc.k = tb.k ",
    "left join ta on tb.k = ta.k;\n",
    "quit;\n"
  ))
  expect_length(r$errors, 0)
  expect_equal(r$work$l3$k, c(1, 2, 3, 5, 6, 7, 8, 9))
  expect_equal(r$work$l3$ida, c(5, 2, 7, 1, 8, 4, 6, 3))
  expect_equal(r$work$l3$idb, c(4, NA, 2, NA, 3, 1, NA, 5))
  expect_equal(r$work$l3$idc, c(2, NA, NA, NA, 3, NA, NA, 1))
  expect_equal(r$work$m3$idc, c(2, 3, 1))
  expect_equal(r$work$m3$ida, c(5, 8, 3))
})

test_that("an inner join of three unsorted tables without ORDER BY fails loud", {
  expect_error(
    sas_run(
      paste0(
        sqt_chain_data,
        "proc sql; create table i3 as select ta.k from ta join tb on ta.k = tb.k ",
        "join tc on tb.k = tc.k; quit;\n"
      ),
      on_error = "abort"
    ),
    class = "sasonr_unsupported"
  )
})

test_that("a truncated comparison in join criteria compares values without trailing blanks", {
  r <- sas_run(paste0(
    "data s2; length s $ 4; s = 'AB'; output; s = 'ABCD'; output; run;\n",
    "data s3; length k $ 6; k = 'ABCD'; output; k = 'ABX'; output; run;\n",
    "proc sql; create table j as select s2.s, s3.k from s2, s3 where s2.s eqt s3.k ",
    "order by s2.s, s3.k; quit;\n"
  ))
  expect_length(r$errors, 0)
  expect_equal(trimws(r$work$j$s), c("AB", "AB", "ABCD"))
  expect_equal(trimws(r$work$j$k), c("ABCD", "ABX", "ABCD"))
})

test_that("an ORDER BY key with a subquery sorts the rows", {
  r <- sas_run(paste0(
    "data part; length pid $3; input pid $ qty; datalines;\nP01 10\nP02 20\nP03 30\n;\nrun;\n",
    "proc sql; create table o as select pid, qty from part ",
    "order by case when qty > (select avg(qty) from part) then 1 else 2 end, qty; quit;\n"
  ))
  expect_length(r$errors, 0)
  expect_equal(trimws(r$work$o$pid), c("P03", "P01", "P02"))
})

test_that("ANY and ALL with an order comparison read the lowest or highest value", {
  r <- sas_run(paste0(
    "data a; input id x; datalines;\n1 1\n2 5\n3 .\n4 .A\n5 9\n;\nrun;\n",
    "data b; input y; datalines;\n4\n.\n6\n;\nrun;\n",
    "data e; y = 1; stop; run;\n",
    "proc sql;\n",
    "create table lt as select id from a where x < all (select y from b);\n",
    "create table gt as select id from a where x > any (select y from b);\n",
    "create table le as select id from a where x <= any (select y from b where y > 0);\n",
    "create table ea as select id from a where x > all (select y from e);\n",
    "create table en as select id from a where x > any (select y from e);\n",
    "quit;\n"
  ))
  expect_length(r$errors, 0)
  # (a missing value is lower than any number: . < .A < 1; nothing is
  # lower than .)
  expect_equal(nrow(r$work$lt), 0L)
  expect_equal(r$work$gt$id, c(1, 2, 4, 5))
  expect_equal(r$work$le$id, c(1, 2, 3, 4))
  expect_equal(r$work$ea$id, c(1, 2, 3, 4, 5))
  expect_equal(nrow(r$work$en), 0L)
})

test_that("IN, ANY and ALL and WHERE conditions of one table build no product of the tables", {
  skip_on_cran()
  # (EXPLAIN names operators in upper snake case or in title case by version)
  no_product <- "nested[_ ]loop|blockwise[_ ]nl|piecewise[_ ]merge"
  plans <- character()
  get <- sqt_get
  local_mocked_bindings(sqt_get = function(eng, sql, line = NULL) {
    # (tables are registered on the first query; register them before EXPLAIN)
    if (length(eng$session$sql$reg_wait)) {
      sql_duck_reg_wait(eng)
    }
    plans <<- c(
      plans,
      paste(DBI::dbGetQuery(sql_duck(eng), paste("EXPLAIN", sql))[[2]], collapse = "\n")
    )
    get(eng, sql, line)
  })
  n <- 1e4
  work <- list(
    a = tibble::tibble(id = as.numeric(seq_len(n))),
    b = tibble::tibble(y = as.numeric(seq_len(n) * 2))
  )
  r <- sas_run(
    paste(
      "proc sql;",
      "create table t as select id from a where id in (select y from b)",
      "and id < all (select y from b where y > 3) and id >= any (select y from b);",
      "quit;"
    ),
    work = work
  )
  expect_equal(r$work$t$id, 2)
  # (ANY and ALL compare with the one-row MIN/MAX of the subquery: DuckDB may
  # join that one row blockwise, which is linear; a two-table loop is not)
  expect_false(any(grepl(
    "nested[_ ]loop|piecewise[_ ]merge",
    plans,
    ignore.case = TRUE
  )))
  plans <- character()
  r <- sas_run(
    "proc sql; create table t as select id, y from a, b where id < 3 and y > 19996 order by id, y; quit;",
    work = work
  )
  expect_equal(r$work$t$id, c(1, 1, 2, 2))
  # (the product has the rows of the filtered tables only)
  expect_true(any(grepl("cross[_ ]product", plans, ignore.case = TRUE)))
  expect_false(any(grepl(no_product, plans, ignore.case = TRUE)))
})

test_that("a WHERE condition of one table filters it below the join, rows in the same order", {
  sqls <- character()
  get <- sqt_get
  exec <- sqt_exec
  local_mocked_bindings(
    sqt_get = function(eng, sql, line = NULL) {
      sqls <<- c(sqls, sql)
      get(eng, sql, line)
    },
    sqt_exec = function(eng, sql, line = NULL) {
      sqls <<- c(sqls, sql)
      exec(eng, sql, line)
    }
  )
  work <- list(
    a = tibble::tibble(id = c(5, 3, 8, 1, 9, 2), x = c(50, 30, 80, 10, 90, 20)),
    b = tibble::tibble(id = c(9, 1, 3, 5), y = c(0.9, 0.1, 0.3, 0.5))
  )
  # (the larger table is read row by row; the filter of the other, hashed
  # table stays after the join)
  r <- sas_run(
    "proc sql; create table t as select a.id, x, y from a inner join b on a.id = b.id where x > 20 order by y; quit;",
    work = work
  )
  expect_equal(r$work$t$id, c(3, 5, 9))
  expect_true(any(grepl("_pw WHERE", sqls, fixed = TRUE)))
  # (LEFT JOIN: a condition of the left table filters it; one of the right
  # table does not)
  sqls <- character()
  r <- sas_run(
    paste(
      "proc sql; create table t as select a.id, x, y from a left join b on a.id = b.id",
      "where x < 85 and y is missing order by a.id; quit;"
    ),
    work = work
  )
  expect_equal(r$work$t$id, c(2, 8))
  expect_true(any(grepl("_pw WHERE", sqls, fixed = TRUE)))
  # (a join that ORDER BY reads again is computed once)
  expect_true(any(startsWith(sqls, "CREATE TEMP TABLE")))
})

test_that("a WHERE condition of the hashed table filters it, rows in the same order", {
  sqls <- character()
  get <- sqt_get
  local_mocked_bindings(sqt_get = function(eng, sql, line = NULL) {
    sqls <<- c(sqls, sql)
    get(eng, sql, line)
  })
  work <- list(
    a = tibble::tibble(id = c(5, 3, 8, 1, 9, 2, 11:40), x = id * 10),
    b = tibble::tibble(id = c(3, 9, 3, 3), z = c(1, 2, 3, 4))
  )
  # (b is hashed; its first match of id 3 (z = 1) is filtered out: the other
  # matches keep the order they have after the first match)
  q <- function(w) {
    sas_run(
      paste0(
        "proc sql; create table t as select a.id, z from a inner join b on a.id = b.id ",
        w,
        "; quit;"
      ),
      work = work
    )$work$t
  }
  pushed <- q("where z > 1")
  expect_true(any(grepl("_hf0", sqls, fixed = TRUE)))
  sqls <- character()
  kept <- q("where z > 1 or x < 0")
  expect_false(any(grepl("_hf0", sqls, fixed = TRUE)))
  expect_identical(pushed, kept)
  expect_equal(pushed$z, c(4, 3, 2))
})

test_that("a materialised join holds only the columns the query reads", {
  sqls <- character()
  ex <- sqt_exec
  local_mocked_bindings(sqt_exec = function(eng, sql, line = NULL) {
    sqls <<- c(sqls, sql)
    ex(eng, sql, line)
  })
  work <- list(
    a = tibble::tibble(id = c(5, 3, 8, 1, 9, 2, 3), k = c(1, 2, 1, 2, 1, 2, 1), ua = 1:7 + 0.5),
    b = tibble::tibble(id = c(3, 9, 3, 5, 1), z = c(1, 2, 3, 4, 5), ub = letters[1:5]),
    c = tibble::tibble(k = c(2, 1), w = c("p", "q"), uc = c(7, 8))
  )
  q <- function(items, tail = "order by w, z") {
    sas_run(
      paste0(
        "proc sql; create table t as select ",
        items,
        " from a inner join b on a.id = b.id inner join c on a.k = c.k ",
        tail,
        "; quit;"
      ),
      work = work
    )$work$t
  }
  # (the join of a and b, read by the next join, and the whole join, read
  # again by ORDER BY, are materialised without ua, ub, uc)
  narrow <- q("a.id, z, w")
  tmp <- grep("^CREATE TEMP TABLE", sqls, value = TRUE)
  expect_length(tmp, 2L)
  sqls <- character()
  wide <- q("a.id, z, w, ua, ub, uc")
  expect_identical(narrow, wide[c("id", "z", "w")])
  expect_false(identical(tmp, grep("^CREATE TEMP TABLE", sqls, value = TRUE)))
  expect_equal(narrow$z, c(1, 3, 5, 1, 2, 3, 4))
  # GROUP BY over a materialised join
  g <- q("w, sum(z) as s", "group by w order by w")
  expect_equal(g$s, c(9, 10))
  # a subquery may read any column: nothing left out
  sqls <- character()
  s <- q("a.id, z, w", "where z in (select z from b where ub ne 'zz') order by w, z")
  expect_identical(s, narrow)
})

test_that("statements, items, nesting, conjuncts, IN lists and columns cost linear time", {
  skip_if_not_perf()
  stm <- function(n) {
    paste0(
      sqt_data,
      "proc sql;\n",
      paste(
        sprintf(
          "create table t%d as select x, y from a where x > %d;",
          seq_len(n),
          seq_len(n) %% 10
        ),
        collapse = "\n"
      ),
      "\nquit;\n"
    )
  }
  items <- function(n) {
    paste0(
      sqt_data,
      "proc sql; create table b as select ",
      paste(sprintf("x + %d as v%d", seq_len(n), seq_len(n)), collapse = ", "),
      " from a; quit;\n"
    )
  }
  depth <- function(n) {
    e <- "x"
    for (i in seq_len(n)) {
      e <- sprintf("(%s + 1)", e)
    }
    paste0(sqt_data, "proc sql; create table b as select ", e, " as v from a; quit;\n")
  }
  conj <- function(n) {
    paste0(
      sqt_data,
      "proc sql; create table b as select x from a where ",
      paste(sprintf("x <> %d", 100 + seq_len(n)), collapse = " and "),
      "; quit;\n"
    )
  }
  inl <- function(n) {
    paste0(
      sqt_data,
      "proc sql; create table b as select x from a where x in (",
      paste(100 + seq_len(n), collapse = ", "),
      "); quit;\n"
    )
  }
  cols <- function(n) {
    paste0(
      "data w; ",
      paste(sprintf("v%d = %d;", seq_len(n), seq_len(n)), collapse = " "),
      " run;\nproc sql; create table b as select * from w where v1 = 1; quit;\n"
    )
  }
  # (quadratic work would give 16; a loaded machine stays well below 10)
  expect_lt(sqt_ratio(stm, 25, 100), 10)
  expect_lt(sqt_ratio(items, 25, 100), 10)
  expect_lt(sqt_ratio(depth, 10, 40), 10)
  expect_lt(sqt_ratio(conj, 25, 100), 10)
  expect_lt(sqt_ratio(inl, 500, 2000), 10)
  expect_lt(sqt_ratio(cols, 100, 400), 10)
})

# The SQL that `code` sends to DuckDB, with the result of sas_run().
sqt_sent <- function(code, ...) {
  sqls <- character()
  get <- sqt_get
  exec <- sqt_exec
  local_mocked_bindings(
    sqt_get = function(eng, sql, line = NULL) {
      sqls <<- c(sqls, sql)
      get(eng, sql, line)
    },
    sqt_exec = function(eng, sql, line = NULL) {
      sqls <<- c(sqls, sql)
      exec(eng, sql, line)
    }
  )
  r <- sas_run(code, ...)
  list(r = r, sqls = sqls)
}

test_that("an uncorrelated scalar subquery is evaluated once, a correlated one per row", {
  data <- paste0(
    "data a; input id x c $; datalines;\n1 5 p\n2 . q\n3 .a r\n4 7 s\n;\nrun;\n"
  )
  s <- sqt_sent(paste0(
    data,
    "proc sql;\n",
    "create table u as select id, (select max(x) from a where id < 3) as m,",
    " (select c from a where id = 4) as cc, (select x from a where id = 3) as sm,",
    " (select x from a where id > 9) as e,",
    " (select min(x) from a b where b.id > o.id) as k from a o;\n",
    "quit;\n"
  ))
  expect_length(s$r$errors, 0)
  u <- s$r$work$u
  expect_equal(u$m, rep(5, 4))
  expect_equal(trimws(u$cc), rep("s", 4))
  expect_equal(sas_miss_code(u$sm), rep(2L, 4))
  expect_true(all(is.na(u$e)))
  expect_equal(u$k, c(7, 7, 7, NA))
  # (four uncorrelated subqueries: four variables, none inline)
  expect_equal(sum(startsWith(s$sqls, "SET VARIABLE")), 4L)
  main <- s$sqls[!startsWith(s$sqls, "SET VARIABLE") & !startsWith(s$sqls, "CREATE TEMP")]
  expect_false(any(grepl("max(", main, fixed = TRUE)))
})

test_that("an uncorrelated scalar subquery of more than one row stops the statement", {
  expect_error(
    sas_run(paste0(
      sqt_data,
      "proc sql; create table b as select x from a where x > 100 and y = (select y from a); quit;\n"
    )),
    "more than one row"
  )
})

test_that("uncorrelated scalar subqueries cost linear time", {
  skip_if_not_perf()
  work <- list(a = tibble::tibble(id = as.numeric(1:100), x = as.numeric((1:100 * 37) %% 101)))
  make <- function(n) {
    paste0(
      "proc sql; create table s as select id, ",
      paste(
        sprintf("(select max(x) from a where id < %d) as m%d", seq_len(n), seq_len(n)),
        collapse = ", "
      ),
      " from a; quit;\n"
    )
  }
  secs <- function(n) system.time(sas_run(make(n), work = work))[["elapsed"]]
  secs(5)
  a <- min(secs(10), secs(10))
  b <- secs(40)
  # (written inline, the planner's join ordering made this about 20)
  expect_lt(b / max(a, 0.05), 10)
})

test_that("an inlined -0 constant keeps its sign in DuckDB", {
  con <- DBI::dbConnect(duckdb::duckdb())
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  sql <- sqt_inline("SELECT $1 AS r", list(-0))
  expect_identical(1 / DBI::dbGetQuery(con, sql)$r, -Inf)
})
