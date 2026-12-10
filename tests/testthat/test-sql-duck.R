# PROC SQL statements routed to DuckDB (R/sql_duck.R) give the expected
# results byte for byte: data, attributes, row order, log, macro variables
# (fixtures/sql_expected/, helper-sql-expected.R).

duck_run <- function(code, work, session = NULL) {
  withr::local_options(sasonr.step_notes = TRUE)
  r <- suppressWarnings(sas_run(code, work = work, session = session))
  r$translation <- NULL
  r
}

# the expected result of a program
duck_expected <- function(code, work) {
  sql_expected("sql-duck", list(code, work, getOption("sasonr.strict")))
}

# the result and the expected one, compared as serialized bytes (-0, NaN
# payloads, encodings)
expect_same_paths <- function(code, work) {
  r0 <- tryCatch(duck_expected(code, work), error = conditionMessage)
  r1 <- tryCatch(duck_run(code, work), error = conditionMessage)
  expect_identical(serialize(unclass(r1), NULL), serialize(unclass(r0), NULL))
}

duck_route_of <- function(code, work = list()) {
  s <- sas_session(work)
  withr::defer(sas_session_close(s))
  st <- sas_parse(code)$steps[[2]]$stmt
  eng <- new_engine(s, "auto", execute = TRUE)
  sql_duck_route(eng, st)
}

duck_table <- function(n, seed = 1) {
  set.seed(seed)
  nums <- c(
    0,
    sql_neg0,
    1,
    -1,
    2.5,
    1e3,
    NA,
    sas_missing(".A"),
    sas_missing(".Z"),
    sas_missing("._"),
    NaN,
    3
  )
  chrs <- c("", " ", "a", "a ", "ab", "ab  ", " a", "b", "A", "zz", "a b", "~")
  tibble::tibble(
    x = sample(nums, n, TRUE),
    y = sample(c(sql_neg0, 0, 1, 2), n, TRUE),
    c = sample(chrs, n, TRUE),
    d = sample(c("u", "v ", "w"), n, TRUE)
  )
}

test_that("the covered shape is routed to DuckDB, the others to the R path", {
  a <- list(a = duck_table(10))
  routed <- function(sql) !is.null(duck_route_of(paste0("proc sql; ", sql, "; quit;"), a))
  expect_true(routed("create table b as select * from a where x > 1"))
  expect_true(routed("create table b as select x, c from a where c ne 'a' and 1 <= x"))
  expect_true(routed("create table b as select * from a where a.x = .A"))
  # covered: SELECT listing, computed conditions/items, ||, truncated comparisons
  expect_true(routed("select * from a where x > 1"))
  expect_false(routed("create table b as select * from a"))
  # computed conditions and SELECT items (sql_duck_expr.R)
  expect_true(routed("create table b as select x as z from a where x > 1"))
  expect_true(routed("create table b as select * from a where x > 1 or y = 0"))
  expect_true(routed("create table b as select * from a where x + 1 > 1"))
  expect_true(routed("create table b as select * from a where x > y"))
  expect_true(routed("create table b as select * from a where x > '01jan2020'd"))
  expect_true(routed("create table b as select * from a where c =: 'a'"))
  expect_true(routed("create table b as select * from a where c = 'a' || 'b'"))
  expect_true(routed("create table b as select * from a where x > 1 order by x"))
  expect_true(routed("create table b as select distinct x from a where x > 1"))
  expect_false(routed("create table b as select a.* from a where x > 1"))
  expect_true(routed("create table b as select * from a(where=(x > 1)) where x > 1"))
  expect_true(routed(paste0("create table b as select * from a where c = '", "\u00e9", "'")))
  expect_false(routed("create table b as select * from a where c > 1"))
  expect_false(routed("create table b as select * from nosuch where x > 1"))
  expect_false(routed("create table b as select * from a where nosuch > 1"))
})

test_that("a character NA is the blank value in DuckDB", {
  info <- sql_duck_col_info(c("a", NA, " ", "b "))
  expect_true(info$ok)
  expect_identical(info$vec, c("a", "", "", "b"))
  expect_true(info$has_blank)
  a <- list(a = tibble::tibble(k = 1:5 + 0, c = c("b", NA, "", "a", NA)))
  run <- function(where) {
    code <- sprintf("proc sql; create table b as select k from a where %s; quit;", where)
    expect_identical(duck_route_of(code, a)$kind, "where")
    duck_run(code, a)$work$b$k
  }
  expect_identical(run("c = ''"), c(2, 3, 5))
  expect_identical(run("c is missing"), c(2, 3, 5))
  expect_identical(run("c < 'a'"), c(2, 3, 5))
  expect_identical(run("c >= 'a'"), c(1, 4))
  code <- "proc sql; create table b as select k from a order by c, k; quit;"
  expect_identical(duck_run(code, a)$work$b$k, c(2, 3, 5, 4, 1))
})

test_that("UTF-8 values are compared and ordered by their bytes in DuckDB", {
  e <- "\u00e9"
  info <- sql_duck_col_info(c("a", e, "z"))
  expect_true(info$ok)
  expect_true(info$wide)
  expect_false(sql_duck_col_info(c("a", "z"))$wide)
  a <- list(a = tibble::tibble(k = 1:4 + 0, c = c("z", e, "a", paste0(e, "t"))))
  run <- function(sql, routed = TRUE) {
    code <- paste0("proc sql; ", sql, "; quit;")
    expect_identical(!is.null(duck_route_of(code, a)), routed, label = sql)
    duck_run(code, a)$work$b
  }
  # (the first byte of U+00E9 in UTF-8, 0xC3, is above every ASCII byte)
  expect_identical(run("create table b as select k from a where c > 'z'")$k, c(2, 4))
  expect_identical(run(paste0("create table b as select k from a where c = '", e, "'"))$k, 2)
  expect_identical(
    run("create table b as select k from a where k > 0 order by c")$k,
    c(3, 1, 2, 4)
  )
  # (CONTAINS and CASE on UTF-8 text are outside the exact domain, as in R:
  # fail loud under strict, run in R otherwise)
  for (w in c(
    paste0("c contains '", e, "'"),
    "(case when k > 2 then c else 'q' end) > 'f'"
  )) {
    code <- sprintf("proc sql; create table b as select k from a where %s; quit;", w)
    withr::with_options(list(sasonr.strict = TRUE), {
      expect_error(duck_run(code, a), class = "sasonr_unsupported", label = w)
    })
    withr::with_options(list(sasonr.strict = FALSE), {
      expect_length(duck_route_of(code, a)$rcols, 1L)
      expect_identical(
        duck_run(code, a)$work$b$k,
        if (grepl("contains", w)) c(2, 4) else c(1, 2, 4),
        label = w
      )
    })
  }
  # (an item that counts characters is evaluated in R)
  b <- run("create table b as select k, upcase(c) as u from a where k > 1")
  expect_identical(b$u, c("\u00c9", "A", "\u00c9T"))
  # (a part of a condition that counts characters is evaluated in R)
  sel <- function(w) {
    p <- duck_route_of(sprintf("proc sql; create table b as select k from a where %s; quit;", w), a)
    expect_length(p$rcols, 1L)
    run(sprintf("create table b as select k from a where %s", w))$k
  }
  expect_identical(sel("length(c) = 2"), 2)
  expect_identical(sel("upcase(c) = 'A'"), 3)
  # (C is padded to its length, 3, before the concatenation)
  expect_identical(sel("c || 'x' = 'ax'"), numeric())
  # (in R, LIKE and truncated comparisons of UTF-8 text fail loud)
  for (w in c("c like 'a%'", "c eqt 'a'")) {
    code <- sprintf("proc sql; create table b as select k from a where %s; quit;", w)
    expect_error(duck_run(code, a), class = "sasonr_unsupported", label = w)
  }
})

test_that("UTF-8 shapes that count characters run in R as before", {
  e <- "\u00e9"
  a <- list(
    a = tibble::tibble(
      k = 1:4 + 0,
      c = c("z", paste0(e, e), "abc", paste0(e, "t")),
      d = c("a1", "b", "x5", "a")
    )
  )
  run <- function(sql) {
    for (strict in c(TRUE, FALSE)) {
      withr::local_options(sasonr.strict = strict)
      b <- duck_run(paste0("proc sql; create table b as ", sql, "; quit;"), a)$work$b
    }
    b
  }
  # (LENGTH counts bytes: 1, 4, 3, 3; k breaks the tie)
  expect_identical(run("select k from a where k > 0 order by length(c), k")$k, c(1, 3, 4, 2))
  expect_identical(run("select k from a(obs = 3) where length(c) > 1")$k, c(2, 3))
  expect_identical(run("select k from a(firstobs = 2) where length(c) > 1")$k, c(2, 3, 4))
  expect_identical(
    run("select k, max(c) as m from a group by k having length(max(c)) > 1")$k,
    c(2, 3, 4)
  )
  # (a value with a byte below the blank: the condition is evaluated in R)
  expect_identical(run("select k from a where tranwrd(d, '5', '09'x) ne 'a'")$k, c(1, 2, 3))
})

test_that("parts of a WHERE condition without a DuckDB form are evaluated in R", {
  a <- list(
    a = tibble::tibble(k = 1:5 + 0, x = c(1, 22, NA, 4, 15), c = c("a1", "b2", "x", "", "zz"))
  )
  run <- function(w, n = 1L) {
    code <- sprintf("proc sql; create table b as select k from a where %s; quit;", w)
    p <- duck_route_of(code, a)
    expect_identical(p$kind, "where", label = w)
    expect_length(p$rcols, n)
    duck_run(code, a)$work$b$k
  }
  expect_identical(run("put(x, 3.) = '  1'"), 1)
  # (a missing value is lower than any number)
  expect_identical(run("put(x, 2.) = '22' or x < 2"), c(1, 2, 3))
  expect_identical(run("put(x, 2.) = '22' or put(k, 1.) = '5'", 2L), c(2, 5))
  # (the frame of the values is released after the statement)
  s <- sas_session(a)
  withr::defer(sas_session_close(s))
  suppressWarnings(sas_run(
    "proc sql; create table b as select k from a where put(x, 3.) = '  1'; quit;",
    session = s
  ))
  expect_false(any(startsWith(DBI::dbListTables(s$sql$con), "sasonr_rx_")))
  # (subqueries keep the R path)
  expect_null(duck_route_of(
    "proc sql; create table b as select k from a where k in (select k from a where x > 5); quit;",
    a
  ))
})

test_that("the removed option sasonr.sql_duck does not change the route", {
  a <- list(a = tibble::tibble(x = c(1, 2, 3)))
  code <- "proc sql; create table b as select * from a where x > 1; quit;"
  withr::local_options(sasonr.sql_duck = FALSE)
  expect_identical(duck_route_of(code, a)$kind, "where")
})

test_that("columns the encoding does not cover keep the R path", {
  expect_null(duck_route_of(
    "proc sql; create table b as select * from a where c > 'a'; quit;",
    list(a = tibble::tibble(c = c("a", "a\001", "b")))
  ))
  latin <- "\xe9"
  Encoding(latin) <- "latin1"
  expect_false(sql_duck_col_info(c("a", latin))$ok)
  expect_false(sql_duck_chr_ok("\xe9"))
  expect_null(duck_route_of(
    "proc sql; create table b as select * from a where x > 1; quit;",
    list(a = tibble::tibble(x = c(1, 5e-324)))
  ))
  expect_same_paths(
    "proc sql; create table b as select * from a where x > 1; quit;",
    list(a = tibble::tibble(x = c(1, 5e-324)))
  )
  expect_false(sql_duck_col_info(1:3)$ok)
  expect_false(sql_duck_col_info(as.Date("2020-01-01"))$ok)
})

test_that("comparisons with numbers, missing values, -0 and padded strings match the R path", {
  a <- list(a = duck_table(400))
  num_k <- c("0", "-0", "1", "-1", "2.5", ".", ".A", ".Z", "._", "+3")
  chr_k <- c("''", "' '", "'a'", "'a '", "'ab'", "'b'", "'A'", "'a b'", "'zz'", "'~'")
  ops <- c("<", "<=", ">", ">=", "=", "^=")
  # one PROC SQL per operator, one statement per constant
  for (op in ops) {
    stmts <- c(
      sprintf("create table n%d as select * from a where x %s %s;", seq_along(num_k), op, num_k),
      # (a special missing value is not read on the left of an operator)
      sprintf(
        "create table l%d as select y from a where %s %s y;",
        seq_len(5),
        num_k[1:5],
        op
      ),
      sprintf("create table c%d as select c, x from a where c %s %s;", seq_along(chr_k), op, chr_k)
    )
    expect_same_paths(paste(c("proc sql;", stmts, "quit;"), collapse = "\n"), a)
  }
  expect_same_paths(
    "proc sql; create table b as select * from a where x >= -1 and c ^= 'a' and d < 'w' and y = -0; quit;",
    a
  )
})

test_that("special missing payloads, -0 and character bytes survive the selected rows", {
  a <- duck_table(200, seed = 3)
  r <- duck_run("proc sql; create table b as select * from a where x <= 1; quit;", list(a = a))
  b <- r$work$b
  keep <- which(sas_cmp(a$x, 1) <= 0)
  expect_identical(writeBin(b$x, raw()), writeBin(a$x[keep], raw()))
  expect_same_paths("proc sql; create table b as select * from a where x <= 1; quit;", list(a = a))
})

test_that("an empty table and a table with no selected row match the R path", {
  e <- duck_table(0)
  expect_same_paths("proc sql; create table b as select * from a where x > 1; quit;", list(a = e))
  expect_same_paths(
    "proc sql; create table b as select * from a where x > 1e300; quit;",
    list(a = duck_table(50))
  )
})

test_that("several statements of one PROC SQL register a table version once", {
  s <- sas_session(list(a = duck_table(100)))
  withr::defer(sas_session_close(s))
  code <- c(
    "proc sql;",
    "create table b1 as select * from a where x > 0;",
    "create table b2 as select * from a where c = 'a';",
    "create table b3 as select * from a where x > 1 and c = 'b';",
    "create table c1 as select * from b1 where y = 0;",
    "quit;"
  )
  duck_run(paste(code, collapse = "\n"), list(), session = s)
  # a (x, then c: registered again with the added column), b1; b2, b3 and c1
  # hold the columns taken over from a and b1, not registered yet
  expect_identical(s$sql$reg_n, 3L)
  expect_setequal(ls(s$sql$reg), c("a", "b1", "b2", "b3", "c1"))
  expect_null(s$sql$reg$b2$phys)
  duck_run(paste(code, collapse = "\n"), list(), session = s)
  # b1 was replaced, but c1 selects its rows from a (the lineage of b1,
  # sql_duck_lineage()): nothing is registered again
  expect_identical(s$sql$reg_n, 3L)
  expect_null(s$sql$reg$b1$phys)
})

test_that("a dropped or replaced table is unregistered and read again", {
  s <- sas_session(list(a = duck_table(100)))
  withr::defer(sas_session_close(s))
  duck_run("proc sql; create table b as select * from a where x > 0; quit;", list(), session = s)
  expect_true("a" %in% ls(s$sql$reg))
  phys <- s$sql$reg$a$phys
  duck_run("proc sql; drop table a; quit;", list(), session = s)
  expect_false("a" %in% ls(s$sql$reg))
  expect_false(phys %in% DBI::dbListTables(s$sql$con))
  # replaced by a DATA step: the next statement reads the new version
  duck_run("data a; x = 5; c = 'q'; output; x = -1; output; run;", list(), session = s)
  r <- duck_run(
    "proc sql; create table b as select * from a where x > 0; quit;",
    list(),
    session = s
  )
  expect_identical(r$work$b$x, 5)
  r0 <- duck_expected(
    "data a; x = 5; c = 'q'; output; x = -1; output; run; proc sql; create table b as select * from a where x > 0; quit;",
    list()
  )
  expect_identical(r$work$b, r0$work$b)
})

test_that("a statement whose values need R keeps its order of operations", {
  a <- list(a = duck_table(60))
  # a type mismatch is reported by the R path as before
  expect_same_paths("proc sql; create table b as select * from a where c > 1; quit;", a)
  expect_same_paths("proc sql; create table b as select * from a where nosuch > 1; quit;", a)
  expect_same_paths("proc sql; create table b as select nosuch from a where x > 1; quit;", a)
  expect_same_paths("proc sql outobs=3; create table b as select * from a where x > 0; quit;", a)
  expect_same_paths("proc sql inobs=3; create table b as select * from a where x > 0; quit;", a)
})

test_that("registration and selection are linear in the rows and the statements", {
  # one registration per version, whatever the number of statements
  s <- sas_session(list(a = duck_table(1000)))
  withr::defer(sas_session_close(s))
  stmts <- sprintf("create table b%d as select * from a where x > %d;", 1:40, 1:40)
  duck_run(paste(c("proc sql;", stmts, "quit;"), collapse = "\n"), list(), session = s)
  expect_identical(s$sql$reg_n, 1L)
  # rows: 4x the rows takes far less than 16x the time
  time_of <- function(n) {
    a <- list(a = duck_table(n))
    system.time(duck_run(
      "proc sql; create table b as select * from a where x > 0 and c ^= 'a'; quit;",
      a
    ))[[
      "elapsed"
    ]]
  }
  time_of(1e4)
  t1 <- max(time_of(5e4), 0.05)
  t4 <- time_of(2e5)
  expect_lt(t4 / t1, 16)
})

test_that("sessions share the DuckDB database, not their registrations", {
  s1 <- sas_session(list(a = duck_table(20)))
  s2 <- sas_session(list(a = duck_table(30, seed = 2)))
  withr::defer(sas_session_close(s2))
  code <- "proc sql; create table b as select * from a where x > 0; quit;"
  r1 <- duck_run(code, list(), session = s1)
  r2 <- duck_run(code, list(), session = s2)
  expect_false(identical(s1$sql$con, s2$sql$con))
  expect_identical(s1$sql$con@driver, s2$sql$con@driver)
  # (a table queried once is read as a relation, not registered; the view
  # that query makes is dropped: sql_duck_get_once())
  phys1 <- s1$sql$reg$a$phys
  expect_false(phys1 %in% DBI::dbListTables(s1$sql$con))
  expect_false("_" %in% DBI::dbListTables(s1$sql$con))
  # (queried again: registered)
  expect_identical(duck_run(code, list(), session = s1)$work$b, r1$work$b)
  phys1 <- s1$sql$reg$a$phys
  expect_true(phys1 %in% DBI::dbListTables(s1$sql$con))
  # closing one session leaves the other working
  sas_session_close(s1)
  r2b <- duck_run(code, list(), session = s2)
  expect_true(s2$sql$reg$a$phys %in% DBI::dbListTables(s2$sql$con))
  expect_identical(r2b$work$b, r2$work$b)
  expect_identical(
    r2$work$b,
    duck_expected(code, list(a = duck_table(30, seed = 2)))$work$b
  )
})

test_that("closing a session keeps the shared database open", {
  code <- "proc sql; create table b as select * from a where x > 0; quit;"
  duck_run(code, list(a = duck_table(10)))
  drv <- sql_duck_db$drv
  expect_true(DBI::dbIsValid(sql_duck_db$keep))
  duck_run(code, list(a = duck_table(10)))
  expect_identical(sql_duck_db$drv, drv)
  expect_true(DBI::dbIsValid(sql_duck_db$keep))
})

test_that("a table a DATA step replaces is unregistered before the next step", {
  s <- sas_session(list(a = duck_table(30)))
  withr::defer(sas_session_close(s))
  duck_run(
    "proc sql; create table b as select * from a where x > 0; quit; data a; x = 1; run; data c; set a; run;",
    list(),
    session = s
  )
  expect_false("a" %in% ls(s$sql$reg))
})

test_that("closing a session whose connection is closed already writes no warning", {
  s <- sas_session(list(a = duck_table(30)))
  duck_run("proc sql; create table b as select * from a where x > 0; quit;", list(), session = s)
  DBI::dbDisconnect(s$sql$con)
  expect_no_warning(sas_session_close(s))
})

test_that("the release of replaced registrations is linear in the steps", {
  # n DATA steps, each followed by a PROC SQL that registers the new member:
  # the members looked at by all sweeps grow linearly, not as n^2
  checks <- function(n) {
    s <- sas_session(list(a = duck_table(20)))
    withr::defer(sas_session_close(s))
    prog <- sprintf(
      "data t%d; set a; run; proc sql; create table o%d as select * from t%d where x > 0; quit;",
      seq_len(n),
      seq_len(n),
      seq_len(n)
    )
    duck_run(paste(prog, collapse = "\n"), list(), session = s)
    s$sql$sweep_checks
  }
  c1 <- checks(25)
  c4 <- checks(100)
  expect_lt(c4 / c1, 8)
  # (at most 8 members per step; a pair is four steps here)
  expect_lte(c4, 8L * 4L * 100L)
})

test_that("a replaced registration is released by the sweeps", {
  s <- sas_session(list(a = duck_table(20)))
  withr::defer(sas_session_close(s))
  duck_run("proc sql; create table b as select * from a where x > 0; quit;", list(), session = s)
  expect_true("a" %in% ls(s$sql$reg))
  steps <- paste(rep("data z; x = 1; run;", 3), collapse = " ")
  duck_run(paste("data a; x = 2; run;", steps), list(), session = s)
  expect_false("a" %in% ls(s$sql$reg))
})

# Equality joins of two WORK tables ------------------------------------------

join_tables <- function(n1, n2, seed = 1, uniq = FALSE) {
  set.seed(seed)
  knum <- c(0, sql_neg0, 1, 2, 3, NA, sas_missing(".A"), sas_missing("._"), 2.5)
  kchr <- c("a", "a ", "b", "", " ", "ab", "c  ", "zz")
  mk <- function(n) {
    k <- if (uniq && n <= length(knum)) sample(knum, n) else sample(knum, n, TRUE)
    tibble::tibble(k = k, c = sample(kchr, n, TRUE), v = as.double(seq_len(n)))
  }
  b <- mk(n2)
  names(b)[3] <- "w"
  list(a = mk(n1), b = b)
}

test_that("equality joins of two WORK tables are routed to DuckDB", {
  t <- join_tables(5, 5)
  routed <- function(sql) !is.null(duck_route_of(paste0("proc sql; ", sql, "; quit;"), t))
  expect_true(routed("create table j as select * from a, b where a.k = b.k"))
  expect_true(routed(
    "create table j as select x.*, y.w from a x, b y where y.c = x.c and x.k = y.k"
  ))
  expect_true(routed("create table j as select * from a x inner join b y on x.k = y.k"))
  expect_true(routed("create table j as select v, w from a join b on a.c = b.c"))
  expect_true(routed("create table j as select * from a x left join b y on x.k = y.k"))
  # not covered: other joins, conditions and shapes
  expect_false(routed("create table j as select * from a x right join b y on x.k = y.k"))
  expect_false(routed("create table j as select * from a x full join b y on x.k = y.k"))
  expect_false(routed("create table j as select * from a, b where a.k = b.k and a.v > 1"))
  # (a JOIN with a WHERE: a chain of one join, sql_duck_chain.R)
  expect_true(routed("create table j as select * from a x join b y on x.k = y.k where x.v > 1"))
  expect_false(routed("create table j as select * from a x join b y on x.k + 1 = y.k"))
  expect_false(routed("create table j as select * from a x join b y on x.k = y.c"))
  expect_false(routed("create table j as select * from a x join b y on x.k < y.k"))
  expect_false(routed("create table j as select * from a, b where k = k"))
  expect_false(routed("create table j as select * from a, b"))
  expect_false(routed("create table j as select * from a, b where a.k = b.k order by v"))
  expect_true(routed("select * from a, b where a.k = b.k"))
  expect_false(routed(
    "create table j as select * from a x join b y on x.k = y.k join a z on z.k = y.k"
  ))
})

test_that("equality joins match the R path: duplicate, missing and -0 keys, padded strings", {
  forms <- c(
    "from a x, b y where x.k = y.k",
    "from a x inner join b y on x.c = y.c",
    "from a x join b y on x.k = y.k and y.c = x.c",
    "from a x left join b y on x.k = y.k",
    "from a x left join b y on x.c = y.c and x.k = y.k"
  )
  for (seed in 1:3) {
    for (uniq in c(TRUE, FALSE)) {
      t <- join_tables(9, 7, seed, uniq)
      code <- paste(
        c(
          "proc sql;",
          sprintf("create table j%d as select * %s;", seq_along(forms), forms),
          "quit;"
        ),
        collapse = "\n"
      )
      for (strict in c(TRUE, FALSE)) {
        withr::local_options(sasonr.strict = strict)
        expect_same_paths(code, t)
      }
    }
  }
})

test_that("joins with an empty side, a type mismatch or a self-join match the R path", {
  t <- join_tables(6, 0)
  expect_same_paths(
    "proc sql; create table j as select * from a x left join b y on x.k = y.k; quit;",
    t
  )
  t <- join_tables(6, 4)
  t$b$k <- as.character(t$b$k)
  expect_same_paths("proc sql; create table j as select * from a x, b y where x.k = y.k; quit;", t)
  t <- join_tables(6, 4, uniq = TRUE)
  expect_same_paths(
    "proc sql; create table j as select x.v, y.k from a x, a y where x.k = y.k; quit;",
    t
  )
})

test_that("a join reads a table an earlier statement created", {
  t <- join_tables(40, 9, seed = 4, uniq = TRUE)
  code <- c(
    "proc sql;",
    "create table a2 as select * from a where v > 10;",
    "create table j as select * from a2 x left join b y on x.k = y.k;",
    "quit;"
  )
  expect_same_paths(paste(code, collapse = "\n"), t)
})

test_that("joins in the SAS order of their rows match the R path", {
  # the larger table is read row by row (here the right one), an outer join
  # by its keys, each with and without the data part of the rule holding
  a <- tibble::tibble(k = c(3, 1, NA, 2, sas_missing(".A")), c = c("b", "a ", "", "c", "d"))
  b <- tibble::tibble(
    k = c(2, 9, 1, sas_missing(".A"), 3, 7, sql_neg0, NA),
    w = as.double(1:8),
    x = c("p", "q", "r", "s", "t", "u", "v", "w")
  )
  forms <- c(
    "select * from a x, b y where x.k = y.k",
    "select * from a x join b y on x.k = y.k",
    "select * from a x left join b y on x.k = y.k",
    "select * from b y left join a x on y.k = x.k",
    "select * from a x left join b y on x.c = y.x"
  )
  for (dup in c(FALSE, TRUE)) {
    t <- list(a = a, b = if (dup) vctrs::vec_rbind(b, b[1:2, ]) else b)
    code <- paste(
      c("proc sql;", sprintf("create table j%d as %s;", seq_along(forms), forms), "quit;"),
      collapse = "\n"
    )
    for (strict in c(TRUE, FALSE)) {
      withr::local_options(sasonr.strict = strict)
      expect_same_paths(code, t)
    }
  }
})

# Chains of joins and the WHERE after them (R/sql_duck_chain.R) ----------------

chain_tables <- function(seed) {
  set.seed(seed)
  mk <- function(n) {
    tibble::tibble(
      k = sample(c(0, sql_neg0, 1, 2, NA, sas_missing(".A")), n, TRUE),
      c = sample(c("a", "a ", "b", "", "zz"), n, TRUE),
      v = sample(c(1, 5, 20, NA, sas_missing(".B")), n, TRUE),
      s = sample(c("N", "Y", ""), n, TRUE)
    )
  }
  list(a = mk(12), b = mk(7), c = mk(5))
}

test_that("chains of joins and their WHERE are routed to DuckDB", {
  t <- chain_tables(1)
  routed <- function(sql) !is.null(duck_route_of(paste0("proc sql; ", sql, "; quit;"), t))
  three <- "create table j as select * from a x left join b y on x.k = y.k left join c z on x.c = z.c"
  expect_true(routed(three))
  expect_true(routed(paste(three, "where y.s ne 'N' and (x.v > 10 or x.c in ('a', 'b'))")))
  expect_true(routed(
    "create table j as select * from a x join b y on x.k = y.k where not (y.v = .)"
  ))
  # IN lists with a missing value or strings of different lengths: computed
  # conditions (sql_duck_expr.R)
  expect_true(routed(paste(three, "where x.v in (1, .)")))
  expect_true(routed(paste(three, "where x.c in ('a', 'abc')")))
  # not covered: keys of the second join from the second table, a type
  # mismatch, functions
  expect_false(routed(
    "create table j as select * from a x left join b y on x.k = y.k left join c z on y.c = z.c"
  ))
  expect_false(routed(paste(three, "where x.k > 'a'")))
  expect_true(routed(paste(three, "where upcase(x.c) = 'A'")))
  expect_false(routed(paste(three, "where put(x.k, 8.) = '1'")))
  expect_false(routed(
    "create table j as select * from a x right join b y on x.k = y.k where y.v > 1"
  ))
})

test_that("chains of joins and their WHERE match the R path, unmatched rows included", {
  wheres <- c(
    "",
    "where y.s ne 'N' and (x.v > 10 or x.c in ('a', 'b'))",
    "where not (z.v = .) or y.k >= 2",
    "where z.c in ('a ', 'zz') and x.v < .B"
  )
  types <- c("left join", "join")
  for (seed in 1:2) {
    t <- chain_tables(seed)
    stmts <- character()
    for (t1 in types) {
      for (t2 in types) {
        for (w in wheres) {
          stmts <- c(
            stmts,
            sprintf(
              "create table j%d as select * from a x %s b y on x.k = y.k %s c z on z.c = x.c %s;",
              length(stmts) + 1L,
              t1,
              t2,
              w
            )
          )
        }
      }
    }
    code <- paste(c("proc sql;", stmts, "quit;"), collapse = "\n")
    for (strict in c(TRUE, FALSE)) {
      withr::local_options(sasonr.strict = strict)
      expect_same_paths(code, t)
    }
  }
})

test_that("a statement in DuckDB makes one query, a new table version one registration", {
  # (the fixed cost of a statement is that of its DuckDB calls: a check in a
  # query of its own or a registration per statement would double it)
  n <- new.env()
  n$query <- 0L
  n$reg <- 0L
  get_query <- DBI::dbGetQuery
  duck_get <- sql_duck_get
  register <- sql_duck_register
  local_mocked_bindings(
    dbGetQuery = function(conn, statement, ...) {
      n$query <- n$query + 1L
      get_query(conn, statement, ...)
    },
    .package = "DBI"
  )
  local_mocked_bindings(
    sql_duck_get = function(eng, sql, params = list(), entry = NULL) {
      n$query <- n$query + 1L
      duck_get(eng, sql, params)
    },
    sql_duck_register = function(s, con, name, df) {
      n$reg <- n$reg + 1L
      register(s, con, name, df)
    }
  )
  a <- duck_table(40, seed = 5)
  b <- vctrs::vec_slice(duck_table(40, seed = 6), 1:20)
  stmts <- c(
    "create table w1 as select * from a where y > 0",
    "create table w2 as select * from w1 where x >= 0",
    # (joins whose row order is not known: rows counted, NOPRINT)
    "select * from a x, b y where x.y = y.y",
    "select * from a x left join b y on x.y = y.y",
    "select * from b y left join a x on y.y = x.y",
    "select * from a x left join b y on x.y = y.y where x.y > 0",
    "select * from a x join b y on x.y = y.y join w1 z on x.y = z.x"
  )
  code <- paste(c("proc sql noprint;", paste0(stmts, ";"), "quit;"), collapse = "\n")
  s <- sas_session(list(a = a, b = b))
  withr::defer(sas_session_close(s))
  # (step NOTEs on: a statement writes its NOTE, so it may wait for its run)
  withr::local_options(sasonr.strict = FALSE, sasonr.step_notes = TRUE)
  suppressWarnings(sas_run(code, session = s))
  # one query per statement (no check in a query of its own), one registration
  # per table version read: a (y and x: w2 selects its rows from a, the
  # lineage of w1, in the same run, so a is registered once, by the query of
  # the run), b and w1 (joined)
  # (w1 and w2: one run, one query, sql_duck_defer.R)
  expect_identical(n$query, length(stmts) - 1L)
  expect_identical(n$reg, 3L)
})

test_that("a prepared statement runs again with new values and goes with its registration", {
  a <- list(a = duck_table(30, seed = 7))
  code <- paste(
    "proc sql;",
    "create table w1 as select * from a where y > 0;",
    "create table w2 as select * from a where y > 1;",
    "create table w3 as select * from a where y > -1;",
    "quit;",
    sep = "\n"
  )
  expect_same_paths(code, a)
  s <- sas_session(a)
  withr::defer(sas_session_close(s))
  suppressWarnings(sas_run(code, session = s))
  phys <- s$sql$reg$a$phys
  expect_true(any(grepl(phys, ls(s$sql$stmts), fixed = TRUE)))
  suppressWarnings(sas_run("data a; set a; run;", session = s))
  suppressWarnings(sas_run(
    "proc sql; create table w4 as select * from a where y > 0; quit;",
    session = s
  ))
  expect_false(any(grepl(paste0("\\b", phys, "\\b"), ls(s$sql$stmts))))
})

test_that("the row order of every DuckDB query is its ORDER BY, not the scan order", {
  # (DuckDB keeps the order of a scan of a registered data frame only as an
  # implementation detail: each join query whose rows R takes in order sorts
  # them by row numbers; a filter of one table keeps the order of its rows
  # (preserve_insertion_order) and R sorts the row numbers when they are
  # not in order; checked with several threads, which may reorder a scan)
  a <- duck_table(400, seed = 21)
  b <- vctrs::vec_slice(duck_table(400, seed = 22), 1:200)
  k <- tibble::tibble(y = c(0, 1, 2), t = c("p", "q", "r"))
  stmts <- c(
    "create table w1 as select * from a where y > 0",
    # (joins whose row order is not known: rows counted, NOPRINT)
    "select * from a x, b y where x.y = y.y and x.d = y.d",
    "select * from a x left join b y on x.c = y.c",
    "select * from a x join b y on x.c = y.c left join k z on x.y = z.y where y.d = 'u'"
  )
  code <- paste(c("proc sql noprint;", paste0(stmts, ";"), "quit;"), collapse = "\n")
  sqls <- character()
  duck_get <- sql_duck_get
  local_mocked_bindings(
    sql_duck_get = function(eng, sql, params = list(), entry = NULL) {
      sqls <<- c(sqls, sql)
      DBI::dbExecute(sql_duck(eng), "SET threads = 4")
      duck_get(eng, sql, params)
    }
  )
  withr::local_options(sasonr.strict = FALSE)
  # (the number of threads is a setting of the database: one again after)
  withr::defer(DBI::dbExecute(sql_duck_db$keep, "SET threads = 1"))
  expect_same_paths(code, list(a = a, b = b, k = k))
  expect_length(sqls, length(stmts))
  # (the rows of the WHERE filter and the pairs of the inner join are put in
  # order in R, sql_duck_rows_sorted() and sql_duck_pair_order())
  expect_false(any(grepl("ORDER BY", sqls[1:2])))
  expect_true(all(grepl("ORDER BY [^)]*$", sqls[4])))
})

test_that("joins with unique keys keep their known row order with several DuckDB threads", {
  # (an inner join keeps the order of its left table, a left join gives the
  # rows by key; the expected rows are written out, not taken from the R path)
  a <- tibble::tibble(k = as.numeric(2000:1), u = as.character(2000:1))
  b <- tibble::tibble(k = seq(2, 2000, by = 2), v = paste0("b", seq(2, 2000, by = 2)))
  code <- paste(
    "proc sql;",
    "create table j1 as select x.k, u, v from a x join b y on x.k = y.k;",
    "create table j2 as select x.k, u, v from a x left join b y on x.k = y.k;",
    "quit;"
  )
  duck_get <- sql_duck_get
  threads <- character()
  local_mocked_bindings(
    sql_duck_get = function(eng, sql, params = list(), entry = NULL) {
      DBI::dbExecute(sql_duck(eng), "SET threads = 4")
      threads <<- c(
        threads,
        DBI::dbGetQuery(sql_duck(eng), "select current_setting('threads') as t")$t
      )
      duck_get(eng, sql, params)
    }
  )
  withr::local_options(sasonr.strict = FALSE)
  withr::defer(DBI::dbExecute(sql_duck_db$keep, "SET threads = 1"))
  r <- duck_run(code, list(a = a, b = b))
  expect_true(length(threads) > 0 && all(threads == "4"))
  even <- seq(2000, 2, by = -2)
  expect_identical(r$work$j1$k, even)
  expect_identical(r$work$j1$u, as.character(even))
  expect_identical(r$work$j1$v, paste0("b", even))
  expect_identical(r$work$j2$k, as.numeric(1:2000))
  expect_identical(r$work$j2$u, as.character(1:2000))
  expect_identical(r$work$j2$v, ifelse(1:2000 %% 2 == 0, paste0("b", 1:2000), ""))
})

test_that("the first query of a table, read as a relation, gives the rows of a registered one", {
  # constants of every kind the conditions bind: doubles that need 17
  # digits, negative zero, a quote in a character constant
  a <- tibble::tibble(
    x = c(0.1, 1 / 3, sql_neg0, 0, 1e300, 2^-1000, NA, 5),
    c = c("it's", "a", "b ", "it's", "", "c", "a", "z")
  )
  conds <- c(
    "x = 0.1",
    "x > 0.33333333333333331",
    "x <= -0",
    "x ^= 1e300",
    "x < .",
    "c = \"it's\"",
    "c > 'a'",
    "c <= 'b'",
    "x >= 9.332636185032189e-302"
  )
  for (cnd in conds) {
    code <- sprintf("proc sql; create table b as select * from a where %s; quit;", cnd)
    s <- sas_session(list(a = a))
    once <- duck_run(code, list(), session = s)
    # (the second query of the same table in the session: registered)
    again <- duck_run(code, list(), session = s)
    expect_true(s$sql$reg$a$on_duck)
    sas_session_close(s)
    expect_identical(once$work$b, again$work$b, label = cnd)
    expect_identical(once$work$b, duck_expected(code, list(a = a))$work$b, label = cnd)
  }
})

test_that("a session's DuckDB connection runs on one thread", {
  s <- sas_session(list(a = duck_table(50, seed = 20)))
  withr::defer(sas_session_close(s))
  duck_run("proc sql; create table b as select * from a where y > 0; quit;", list(), session = s)
  th <- DBI::dbGetQuery(s$sql$con, "SELECT current_setting('threads') AS t")$t
  expect_equal(as.numeric(th), 1)
})

test_that("a throw-away session leaves its connection, without its frames, to the next", {
  w <- list(a = duck_table(50, seed = 24))
  code <- "proc sql; create table b as select * from a where y > 0; quit;"
  duck_run(code, w)
  con <- sql_duck_db$idle
  expect_false(is.null(con))
  # (every frame the session registered is unregistered)
  v <- DBI::dbGetQuery(con, "SELECT view_name FROM duckdb_views() WHERE NOT internal")
  expect_identical(nrow(v), 0L)
  # the next session takes it, and leaves it again
  n <- 0L
  connect <- DBI::dbConnect
  local_mocked_bindings(
    dbConnect = function(drv, ...) {
      n <<- n + 1L
      connect(drv, ...)
    },
    .package = "DBI"
  )
  r1 <- duck_run(code, w)
  expect_identical(n, 0L)
  expect_identical(sql_duck_db$idle, con)
  # (a session kept open has its own: the kept one, then a new one)
  s1 <- sas_session(w)
  s2 <- sas_session(w)
  withr::defer({
    sas_session_close(s1)
    sas_session_close(s2)
  })
  duck_run(code, list(), session = s1)
  duck_run(code, list(), session = s2)
  expect_identical(s1$sql$con, con)
  expect_identical(n, 1L)
  expect_null(sql_duck_db$idle)
  expect_same_paths(code, w)
})

test_that("a table selected by WHERE takes over the encoded columns of the table read", {
  a <- duck_table(200, seed = 23)
  code <- paste(
    "proc sql;",
    "create table t1 as select * from a where x >= 0;",
    "create table t2 as select * from t1 where x > 0 and c ^= 'a';",
    "create table t3 as select c, x from t2 where x > 1;",
    "create table t3 as select * from t3 where c > ' ';",
    "create table t4 as select * from t3 where x < 5;",
    "quit;",
    sep = "\n"
  )
  expect_same_paths(code, list(a = a))
  n <- 0L
  info <- sql_duck_col_info
  local_mocked_bindings(
    sql_duck_col_info = function(x) {
      n <<- n + 1L
      info(x)
    }
  )
  duck_run(code, list(a = a))
  # x of a and c of t1 (the first two statements); the tables selected
  # from them take those columns over
  expect_identical(n, 2L)
})

test_that("a chain of WHERE statements selects from the first table, no registration per table", {
  a <- duck_table(300, seed = 31)
  code <- paste(
    "proc sql;",
    "create table t1 as select * from a where x >= 0;",
    "create table t2 as select * from t1 where y > 0;",
    "create table t3 as select c, x, y from t2 where c ^= 'a';",
    "create table t4 as select * from t3 where x < 5 and y > 0;",
    "create table t2 as select * from t2 where x > 1;",
    "create table t5 as select * from t2 where c > ' ';",
    "quit;",
    sep = "\n"
  )
  expect_same_paths(code, list(a = a))
  s <- sas_session(list(a = a))
  withr::defer(sas_session_close(s))
  sqls <- character()
  npar <- integer()
  duck_get <- sql_duck_get
  local_mocked_bindings(
    sql_duck_get = function(eng, sql, params = list(), entry = NULL) {
      sqls <<- c(sqls, sql)
      npar <<- c(npar, length(params))
      duck_get(eng, sql, params)
    }
  )
  duck_run(code, list(), session = s)
  # every statement reads a: registered with x, y and c (three versions);
  # the tables selected from it are not registered
  # (one run: one scan of a for the six, sql_duck_defer.R)
  expect_length(sqls, 1L)
  # (six sets of conditions, each within the set of t1: the scan returns
  # the rows of t1, with a column for the new condition of each of the
  # five others)
  expect_identical(lengths(regmatches(sqls, gregexpr(") AS b[0-9]+", sqls))), 5L)
  expect_true(all(grepl("FROM sasonr_w[0-9]+ WHERE", sqls)))
  expect_identical(s$sql$reg_n, 3L)
  expect_false(any(grepl("ORDER BY", sqls)))
  # (each bit tests the new condition of its statement over the rows of the
  # table it reads, one constant each: y > 0, c ^= 'a', x < 5, x > 1,
  # c > ' ', then x >= 0 of the WHERE clause)
  expect_identical(npar, 6L)
})

test_that("a lineage ends when its first table is replaced, or after its longest chain", {
  a <- duck_table(200, seed = 32)
  s <- sas_session(list(a = a))
  withr::defer(sas_session_close(s))
  first <- "proc sql; create table t1 as select * from a where x >= 0; quit;"
  duck_run(first, list(), session = s)
  expect_false(is.null(s$sql$reg$t1$lin))
  # a replaced: t1 is selected from itself (registered)
  code <- paste(
    "data a; set a; y = y + 1; run;",
    "proc sql; create table t2 as select * from t1 where y > 0; quit;"
  )
  r1 <- duck_run(code, list(), session = s)
  r0 <- duck_expected(paste(first, code), list(a = a))
  expect_identical(serialize(r1$work$t2, NULL), serialize(r0$work$t2, NULL))
  expect_null(s$sql$reg$t1$lin)
  expect_false(is.null(s$sql$reg$t1$phys))
  # more conditions than a lineage holds: the next table starts its own
  stmts <- c(
    "create table u0 as select * from a where x > -100",
    sprintf("create table u%d as select * from u%d where x > %d", 1:9, 0:8, -(99:91))
  )
  code <- paste(c("proc sql;", paste0(stmts, ";"), "quit;"), collapse = "\n")
  expect_same_paths(code, list(a = a))
  s2 <- sas_session(list(a = a))
  withr::defer(sas_session_close(s2))
  duck_run(code, list(), session = s2)
  expect_length(s2$sql$reg$u7$lin$conds, sql_duck_lineage_max)
  expect_null(s2$sql$reg$u8$lin)
})

test_that("a chain of WHERE statements is linear in its length", {
  # (each statement queries a bounded number of conditions over the first
  # table: 4x the statements takes far less than 16x the time)
  a <- list(a = duck_table(200, seed = 33))
  time_of <- function(n) {
    stmts <- c(
      "create table t1 as select * from a where x >= 0",
      sprintf("create table t%d as select * from t%d where y > -1", 2:n, 1:(n - 1))
    )
    code <- paste(c("proc sql;", paste0(stmts, ";"), "quit;"), collapse = "\n")
    system.time(duck_run(code, a))[["elapsed"]]
  }
  time_of(20)
  t1 <- max(time_of(50), 0.05)
  t4 <- time_of(200)
  expect_lt(t4 / t1, 16)
})

test_that("a column of a selected table is used through its lineage only when it holds the root's values", {
  root <- new.env(parent = emptyenv())
  root$df <- tibble::tibble(x = c(1, 2, 3, 4), y = c(5, 6, 7, 8))
  e <- new.env(parent = emptyenv())
  # y was changed after the selection: not the root's values
  e$df <- tibble::tibble(x = c(2, 4), y = c(0, 8))
  e$src <- list(root = root, pos = c(2L, 4L), vars = c("x", "y"))
  expect_true(sql_duck_passthrough(e, "x"))
  expect_false(sql_duck_passthrough(e, "y"))
  expect_false(sql_duck_passthrough(e, c("x", "y")))
  # each column compared once
  expect_identical(e$pt, list(x = TRUE, y = FALSE))
  expect_false(sql_duck_passthrough(e, "z"))
  # end to end: a table changed after its selection is read itself
  a <- duck_table(100, seed = 44)
  code <- paste(
    "proc sql;",
    "create table t1 as select * from a where x >= 0;",
    "update t1 set y = y + 1;",
    "create table t2 as select * from t1 where y > 1;",
    "quit;",
    sep = "\n"
  )
  expect_same_paths(code, list(a = a))
})

test_that("the rows of a lineage are found in one pass over sorted row numbers", {
  pos <- c(2L, 5L, 7L, 11L)
  expect_identical(sql_duck_pos_match(c(2L, 7L, 11L), pos), c(1L, 3L, 4L))
  expect_identical(sql_duck_pos_match(integer(), pos), integer())
  expect_identical(sql_duck_pos_match(c(1L, 5L, 6L, 12L), pos), c(NA, 2L, NA, NA))
  # (not in increasing order: match())
  expect_identical(sql_duck_pos_match(c(5L, 2L), c(5L, 2L)), c(1L, 2L))
  expect_identical(sql_duck_pos_match(c(3L, 1L), integer()), c(NA_integer_, NA_integer_))
  expect_error(sql_duck_pos_match(c(0L, 2L), pos), "internal error")
})

test_that("the rows of a few rows of a large table are found without a vector of its size", {
  n <- 0L
  pv <- sql_duck_place_vec
  local_mocked_bindings(
    sql_duck_place_vec = function(pos, last) {
      n <<- n + 1L
      pv(pos, last)
    }
  )
  pos <- c(3L, 900000L, 2000000L)
  expect_identical(sql_duck_pos_match(c(900000L, 2000000L), pos), c(2L, 3L))
  expect_identical(sql_duck_pos_match(c(1L, 3L, 1999999L), pos), c(NA, 1L, NA))
  expect_identical(n, 0L)
  # (a row number below 1: the same error on both ways)
  expect_error(sql_duck_pos_match(c(0L, 3L), pos), "below 1")
  expect_error(sql_duck_pos_match(c(0L, 3L), 2:9), "below 1")
  # (a missing row number: an internal error, not an error of R)
  expect_error(sql_duck_pos_match(c(NA, 3L), pos), "internal error: .* missing row number")
  expect_error(sql_duck_pos_match(c(NA, 3L), 2:9), "internal error: .* missing row number")
  # (rows close together: the place vector)
  expect_identical(sql_duck_pos_match(c(2L, 5L), 2:9), c(1L, 4L))
  expect_identical(n, 1L)
})

test_that("the statistics of a grouped query are matched back by group, in any row order", {
  set.seed(25)
  a <- tibble::tibble(
    g = sample(c("p", "q", "r", "s"), 200, TRUE),
    x = sample(c(1, 2.5, NA, -3, 7), 200, TRUE)
  )
  code <- paste(
    "proc sql;",
    paste(
      "create table s as select g, count(x) as n, min(x) as lo, max(x) as hi,",
      "nmiss(x) as m, sum(x) as t from a group by g;"
    ),
    "quit;",
    sep = "\n"
  )
  withr::local_options(sasonr.strict = FALSE)
  r0 <- duck_run(code, list(a = a))
  # (the groups as DuckDB returns them, on four threads and reversed)
  query <- sql_duck_query
  n <- 0L
  local_mocked_bindings(
    sql_duck_query = function(eng, frames, sql) {
      n <<- n + 1L
      DBI::dbExecute(sql_duck(eng), "SET threads = 4")
      res <- query(eng, frames, sql)
      res[rev(seq_len(nrow(res))), , drop = FALSE]
    }
  )
  withr::defer(DBI::dbExecute(sql_duck_db$keep, "SET threads = 1"))
  r1 <- duck_run(code, list(a = a))
  expect_gt(n, 0L)
  expect_identical(serialize(r1$work, NULL), serialize(r0$work, NULL))
})

test_that("a frame of a query of its own is unregistered when a registration fails", {
  s <- sas_session()
  withr::defer(sas_session_close(s))
  eng <- list(session = s)
  register <- duckdb::duckdb_register
  local_mocked_bindings(
    duckdb_register = function(conn, name, df, ...) {
      if (identical(name, "sasonr_f2")) {
        stop("registration failed")
      }
      register(conn, name, df, ...)
    },
    .package = "duckdb"
  )
  f <- data.frame(x = 1:3)
  expect_error(
    sql_duck_query(eng, list(sasonr_f1 = f, sasonr_f2 = f), "SELECT * FROM sasonr_f1"),
    "registration failed"
  )
  v <- DBI::dbGetQuery(s$sql$con, "SELECT view_name FROM duckdb_views() WHERE NOT internal")
  expect_identical(nrow(v), 0L)
})

test_that("a WHERE plan whose own query runs reads its root's registration", {
  root <- new.env(parent = emptyenv())
  root$phys <- "sasonr_w2"
  expect_invisible(sql_duck_check_phys(list(phys = "sasonr_w2", root = root)))
  expect_error(
    sql_duck_check_phys(list(phys = "sasonr_w1", root = root)),
    "internal error: .* no longer has"
  )
})

test_that("join pairs are put in the order of a row number, then the other", {
  a <- c(4L, 1L, 3L)
  b <- c(9L, 7L, 8L)
  expect_identical(sql_duck_pair_order(a, b, 5L), list(o = c(2L, 3L, 1L), dup = FALSE))
  # (a row number that repeats: by it, then by the other)
  a <- c(3L, 1L, 3L, 2L)
  b <- c(9L, 7L, 2L, NA)
  expect_identical(sql_duck_pair_order(a, b, 3L), list(o = c(2L, 4L, 3L, 1L), dup = TRUE))
  # (in order already: no permutation)
  expect_identical(
    sql_duck_pair_order(c(1L, 3L, 4L), c(2L, 1L, 3L), 4L),
    list(o = NULL, dup = FALSE)
  )
  expect_identical(sql_duck_pair_order(integer(), integer(), 3L), list(o = NULL, dup = FALSE))
  expect_error(sql_duck_pair_order(6L, 1L, 5L), "internal error")
  expect_error(sql_duck_pair_order(c(6L, 1L), c(1L, 1L), 5L), "internal error")
  expect_error(sql_duck_pair_order(c(2L, 0L), c(1L, 1L), 5L), "internal error")
})

test_that("the SQL of a condition is cached by column encoding, operator and constant", {
  sql <- new.env(parent = emptyenv())
  cache <- sql_duck_cond_cache(sql)
  num <- list(ok = TRUE, kind = "num", mc = FALSE, j = 1L)
  fresh <- function(c, info) {
    p <- new.env(parent = emptyenv())
    p$v <- list()
    list(sql = sql_duck_cond_sql(c, info, p), params = unname(p$v))
  }
  cases <- list(
    list(list(op = ">", value = 0), num),
    list(list(op = ">", value = sql_neg0), num),
    # the same column once it has missing values: ranks in m1
    list(list(op = ">", value = 0), modifyList(num, list(mc = TRUE))),
    list(list(op = "<", value = 0), modifyList(num, list(mc = TRUE))),
    list(list(op = "=", value = sas_missing(".A")), modifyList(num, list(mc = TRUE))),
    list(list(op = "=", value = NA_real_), modifyList(num, list(mc = TRUE))),
    # another column number, a character column
    list(list(op = ">", value = 0), modifyList(num, list(j = 2L))),
    list(list(op = "=", value = "a "), list(ok = TRUE, kind = "char", mc = FALSE, j = 1L))
  )
  for (k in seq_along(cases)) {
    for (pass in 1:2) {
      got <- sql_duck_cond_cached(cache, cases[[k]][[1]], cases[[k]][[2]])
      want <- fresh(cases[[k]][[1]], cases[[k]][[2]])
      expect_identical(got[c("sql", "params")], want, label = paste("case", k, "pass", pass))
    }
  }
  # one entry per case, none hit by another
  expect_identical(cache$.n, length(cases))
  # bounded
  cache$.n <- 4096L
  expect_false(identical(sql_duck_cond_cache(sql), cache))
})

test_that("a condition repeated over a lineage is kept once, constants compared exactly", {
  k <- function(sql, ...) sql_duck_cond_key(list(sql = sql, params = list(...)))
  expect_identical(k("c1 > ?", 1), k("c1 > ?", 1))
  expect_false(identical(k("c1 > ?", 0), k("c1 > ?", sql_neg0)))
  expect_false(identical(k("c1 > ?", 0.3), k("c1 > ?", 0.1 + 0.2)))
  expect_false(identical(k("c1 = ?", "a"), k("c1 = ?", "a ")))
})

# the DuckDB queries a program makes
duck_queries <- function(code, work) {
  sqls <- character()
  duck_get <- sql_duck_get
  local_mocked_bindings(
    sql_duck_get = function(eng, sql, params = list(), entry = NULL) {
      sqls <<- c(sqls, sql)
      duck_get(eng, sql, params)
    },
    .env = parent.frame()
  )
  duck_run(code, work)
  sqls
}

# `n` WHERE statements creating p1..pn from table `from`
duck_where_run <- function(n, from = "a", prefix = "p") {
  sprintf(
    "create table %s%d as select * from %s where y > %d;",
    prefix,
    seq_len(n),
    from,
    seq_len(n) - 2L
  )
}

test_that("WHERE statements wait for one query of their run, flushed at each flush point", {
  a <- duck_table(120, seed = 41)
  b <- vctrs::vec_slice(duck_table(120, seed = 42), 1:60)
  w <- list(a = a, b = b)
  withr::local_options(sasonr.strict = FALSE)
  one <- function(...) paste(c("proc sql;", ..., "quit;"), collapse = "\n")
  # a run: one query; a chain over the pending tables too
  code <- one(duck_where_run(5))
  expect_same_paths(code, w)
  expect_length(duck_queries(code, w), 1L)
  chain <- c(
    "create table t1 as select * from a where x >= 0;",
    "create table t2 as select * from t1 where y > 0;",
    "create table t3 as select c, x from t2 where c ^= 'a';"
  )
  expect_same_paths(one(chain), w)
  expect_length(duck_queries(one(chain), w), 1L)
  # flush points, each a run of its own after it
  flushes <- list(
    select = "select count(*) from p1;",
    join = "create table j as select * from a x, b z where x.y = z.y order by 1, 2, 3;",
    insert = "insert into p1 select * from a where y = 0;",
    drop = "drop table p2;",
    sqlobs = "%put &sqlobs;",
    syslast = "%put &syslast;",
    sysfunc = "%put %sysfunc(exist(p2));",
    global = "title 'x';"
  )
  for (f in names(flushes)) {
    code <- one(duck_where_run(2), flushes[[f]], duck_where_run(2, prefix = "q"))
    expect_same_paths(code, w)
    q <- duck_queries(code, w)
    expect_identical(sum(grepl(") AS b[0-9]+, ", q)), 2L, label = f)
  }
  # QUIT and a DATA step reading a pending table
  code <- paste(
    one(duck_where_run(2)),
    "data d; set p2; z = 1; run;",
    one(duck_where_run(2, prefix = "q")),
    sep = "\n"
  )
  expect_same_paths(code, w)
  expect_identical(sum(grepl(") AS b[0-9]+, ", duck_queries(code, w))), 2L)
  # a table replaced inside a run, read again; an ERROR in a run
  code <- one(
    "create table t1 as select * from a where y > 0;",
    "create table t1 as select * from t1 where x > 0;",
    "create table t2 as select * from t1 where c ^= 'a';",
    "create table a as select * from a where y < 2;",
    "create table t3 as select * from a where y > 0;"
  )
  expect_same_paths(code, w)
  code <- one(
    duck_where_run(2),
    "create table e as select * from a where nosuch > 0;",
    duck_where_run(2, prefix = "q")
  )
  expect_same_paths(code, w)
  # more statements than a run holds: runs of sql_duck_defer_max
  code <- one(duck_where_run(sql_duck_defer_max + 3L))
  expect_same_paths(code, w)
  expect_length(duck_queries(code, w), 2L)
})

test_that("the conditions of one scan hold as in the query of one statement, also on missing values", {
  # (x holds ., .A, .Z, ._, NaN, -0; c blanks and padded strings)
  a <- duck_table(200, seed = 45)
  conds <- c(
    "x > 0",
    "x < 1",
    "x = .",
    "x ^= .A",
    "x <= .Z",
    "x >= ._",
    "x = 0",
    "c = 'a'",
    "c ^= ' '",
    "c < 'b'"
  )
  code <- paste(
    c(
      "proc sql;",
      sprintf("create table s%d as select * from a where %s;", seq_along(conds), conds),
      sprintf(
        "create table u%d as select * from s%d where y > 0;",
        seq_along(conds),
        seq_along(conds)
      ),
      "quit;"
    ),
    collapse = "\n"
  )
  expect_same_paths(code, list(a = a))
  res <- list()
  duck_get <- sql_duck_get
  local_mocked_bindings(
    sql_duck_get = function(eng, sql, params = list(), entry = NULL) {
      r <- duck_get(eng, sql, params)
      res[[length(res) + 1L]] <<- r
      r
    }
  )
  duck_run(code, list(a = a))
  expect_length(res, 1L)
  # (a column per condition, NULL as not true in R: which() and &; the
  # ten conditions and y > 0, tested over the rows of each s<i>)
  b <- res[[1]][grepl("^b[0-9]+$", names(res[[1]]))]
  expect_length(b, 11L)
  expect_true(all(vapply(b, is.logical, logical(1))))
})

test_that("a run with more distinct conditions than one scan holds takes more scans", {
  a <- duck_table(100, seed = 46)
  n <- sql_duck_defer_max
  code <- paste(
    c(
      "proc sql;",
      sprintf(
        "create table v%d as select * from a where x > %d and y < %d and x ^= %d.5;",
        seq_len(n),
        -seq_len(n),
        seq_len(n) + 10L,
        seq_len(n)
      ),
      "quit;"
    ),
    collapse = "\n"
  )
  expect_same_paths(code, list(a = a))
  q <- duck_queries(code, list(a = a))
  # 3 distinct conditions per statement, at most sql_duck_scan_max a scan
  expect_length(q, ceiling(3 * n / (sql_duck_scan_max %/% 3 * 3)))
  # (a column per condition: no set is within another)
  nb <- lengths(regmatches(q, gregexpr(") AS b[0-9]+", q)))
  expect_true(all(nb <= sql_duck_scan_max))
  expect_identical(sum(nb), 3L * n)
})

test_that("a run of WHERE statements is linear in its length", {
  a <- list(a = duck_table(200, seed = 43))
  time_of <- function(n) {
    code <- paste(c("proc sql;", duck_where_run(n), "quit;"), collapse = "\n")
    system.time(duck_run(code, a))[["elapsed"]]
  }
  time_of(20)
  t1 <- max(time_of(50), 0.05)
  t4 <- time_of(200)
  expect_lt(t4 / t1, 16)
})

test_that("a first query keeps constants that contain the table's DuckDB name", {
  a <- tibble::tibble(
    name = c("sasonr_w1", "x sasonr_w1", "SASONR_W1", "sasonr_w10", "b"),
    k = c(1, 2, 3, 4, 5)
  )
  for (cond in c(
    "name = 'sasonr_w1'",
    "name = 'x sasonr_w1'",
    "name ne 'sasonr_w1'",
    "name = 'sasonr_w2'"
  )) {
    code <- paste0("proc sql; create table w as select * from a where ", cond, "; quit;")
    expect_same_paths(code, list(a = a))
  }
  r <- duck_run(
    "proc sql; create table w as select * from a where name = 'sasonr_w1'; quit;",
    list(a = a)
  )
  expect_identical(r$work$w$k, 1)
})

test_that("a first query is registered when DuckDB's relation calls are missing", {
  a <- tibble::tibble(name = c("a", "b", "c"), k = c(1, 2, 3))
  api <- as.list(sql_duck_api(), all.names = TRUE)
  api$rel_from_df <- NULL
  local_mocked_bindings(sql_duck_api = function() api)
  code <- "proc sql; create table w as select * from a where k > 1; quit;"
  expect_same_paths(code, list(a = a))
  expect_identical(duck_run(code, list(a = a))$work$w$k, c(2, 3))
})
