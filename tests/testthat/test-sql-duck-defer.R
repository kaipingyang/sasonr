# PROC SQL WHERE statements deferred to one DuckDB query of their run
# (R/sql_duck_defer.R): the results, the log and the macro variables are
# the expected ones (helper-sql-expected.R).

defer_run <- function(code, work, session = NULL) {
  withr::local_options(sasonr.step_notes = TRUE)
  r <- suppressWarnings(sas_run(code, work = work, session = session))
  r$translation <- NULL
  r
}

defer_expected <- function(code, work) {
  sql_expected("sql-duck-defer", list(code, work, getOption("sasonr.strict")), function() {
    defer_run(code, work)
  })
}

expect_defer_same <- function(code, work) {
  r0 <- tryCatch(defer_expected(code, work), error = conditionMessage)
  r1 <- tryCatch(defer_run(code, work), error = conditionMessage)
  expect_identical(serialize(unclass(r1), NULL), serialize(unclass(r0), NULL))
}

defer_table <- function(n, seed) {
  set.seed(seed)
  tibble::tibble(
    x = sample(c(0, sql_neg0, 1, -1, 2.5, NA, sas_missing(".A"), 3), n, TRUE),
    y = sample(c(sql_neg0, 0, 1, 2), n, TRUE),
    c = sample(c("", "a", "a ", "b", "zz"), n, TRUE)
  )
}

defer_stmts <- function(n, prefix = "p") {
  sprintf("create table %s%d as select * from a where y > %d;", prefix, seq_len(n), seq_len(n) - 2L)
}

# the %PUT lines of a log
defer_puts <- function(r) {
  l <- r$log
  l[!grepl("^(NOTE|WARNING|ERROR|[0-9]+ )", l) & nzchar(trimws(l))]
}

test_that("macro statements and functions see the values deferred statements set", {
  w <- list(a = defer_table(60, 47))
  run2 <- paste(defer_stmts(2), collapse = "\n")
  cases <- list(
    # a %LET of SQLOBS or SQLRC after a deferred statement is not overwritten
    let = c(paste0("proc sql;\n", run2, "\n%let sqlobs=5;\n%put &sqlobs;\nquit;"), "5"),
    letrc = c(paste0("proc sql;\n", run2, "\n%let sqlrc=7;\n%put &sqlrc;\nquit;"), "7"),
    symexist = c(paste0("proc sql;\n", run2, "\n%put %symexist(sqlobs);\nquit;"), "1"),
    symglobl = c(paste0("proc sql;\n", run2, "\n%put %symglobl(sqlobs);\nquit;"), "1"),
    syslast = c(paste0("proc sql;\n", run2, "\n%put &syslast;\nquit;"), "WORK.P2")
  )
  for (k in names(cases)) {
    code <- cases[[k]][1]
    expect_defer_same(code, w)
    expect_identical(defer_puts(defer_run(code, w)), cases[[k]][2], label = k)
  }
  # SYSDSN, set with SYSLAST
  code <- paste0("proc sql;\n", run2, "\n%put [&sysdsn];\nquit;")
  expect_defer_same(code, w)
  expect_match(defer_puts(defer_run(code, w)), "^\\[WORK +P2 *\\]$")
  # inside a macro with no global SQLOBS yet: %LET updates the global one
  # the deferred statement created
  code <- paste(
    "%macro m;",
    "proc sql;",
    run2,
    "%let sqlobs=9;",
    "quit;",
    "%mend;",
    "%m",
    "%put &sqlobs;",
    sep = "\n"
  )
  expect_defer_same(code, w)
  expect_identical(defer_puts(defer_run(code, w)), "9")
})

test_that("an ERROR of a deferred statement is handled as when it ran when it was read", {
  withr::local_options(sasonr.on_error = "sas")
  w <- list(a = defer_table(60, 48))
  store <- sql_store
  local_mocked_bindings(
    sql_store = function(eng, name, ...) {
      if (identical(name, "p2")) {
        abort_runtime("a mocked failure of P2.", line = 3L)
      }
      store(eng, name, ...)
    }
  )
  # the ERROR in its place, the NOEXEC NOTEs of the statements after it,
  # the step after QUIT (flushed at QUIT, at a macro trigger and at the end)
  ends <- c(
    "quit;\ndata d; set p1; run;",
    "%put &sqlobs;\nquit;",
    "quit;"
  )
  for (end in ends) {
    code <- paste(c("proc sql;", defer_stmts(4), end), collapse = "\n")
    expect_defer_same(code, w)
    r <- defer_run(code, w)
    expect_true(any(grepl("mocked failure of P2", r$log)))
    expect_identical(sum(grepl("Statement not executed due to NOEXEC", r$log)), 2L)
    expect_false(any(grepl("waiting for its run", r$log, fixed = TRUE)))
  }
})

test_that("a lineage lets its root go when the root is replaced", {
  s <- sas_session(list(a = defer_table(80, 49)))
  withr::defer(sas_session_close(s))
  defer_run("proc sql; create table t1 as select * from a where y > 0; quit;", list(), session = s)
  root <- s$sql$reg$t1$src$root
  expect_false(is.null(root$df))
  defer_run("data a; set a; y = 1; run;", list(), session = s)
  # (replaced: released before the next step, or when t1 is read)
  defer_run("proc sql; create table t2 as select * from t1 where y > 1; quit;", list(), session = s)
  expect_true(isTRUE(root$dead))
  expect_null(root$df)
  expect_null(root$vecs)
  expect_null(s$sql$reg$t1$src)
  expect_null(s$sql$reg$t1$lin)
})

test_that("a statement after a run reads the tables the run replaced", {
  withr::local_options(sasonr.strict = FALSE)
  a <- defer_table(60, 52)
  b <- vctrs::vec_slice(defer_table(60, 53), 1:30)
  code <- paste(
    "proc sql;",
    "create table b as select * from b where y > 0;",
    "create table a as select * from a where y < 2;",
    "create table j as select * from a x, b z where x.y = z.y;",
    "create table k as select * from a x left join b z on x.y = z.y;",
    "quit;",
    sep = "\n"
  )
  expect_defer_same(code, list(a = a, b = b))
})

test_that("a statement is planned once when it is not deferred", {
  w <- list(a = defer_table(40, 50))
  n <- 0L
  route <- sql_duck_route_where
  local_mocked_bindings(
    sql_duck_route_where = function(eng, q, pred = NULL, ...) {
      n <<- n + 1L
      route(eng, q, pred, ...)
    }
  )
  # (a duplicate column: the statement runs now, with the plan it got)
  code <- "proc sql; create table b as select y, y from a where y > 0; quit;"
  expect_defer_same(code, w)
  n <- 0L
  defer_run(code, w)
  expect_identical(n, 1L)
})

test_that("a statement with more conditions than one scan holds is not deferred", {
  w <- list(a = defer_table(40, 51))
  conds <- paste(sprintf("y > %d", -seq_len(sql_duck_scan_max + 6L)), collapse = " and ")
  code <- paste(
    "proc sql;",
    "create table p1 as select * from a where y > 0;",
    paste0("create table big as select * from a where ", conds, ";"),
    "create table p2 as select * from a where y > 1;",
    "quit;",
    sep = "\n"
  )
  expect_defer_same(code, w)
  sqls <- character()
  get <- sql_duck_get
  local_mocked_bindings(
    sql_duck_get = function(eng, sql, params = list(), entry = NULL) {
      sqls <<- c(sqls, sql)
      get(eng, sql, params, entry)
    }
  )
  defer_run(code, w)
  expect_length(sqls, 3L)
  expect_false(any(grepl(") AS b[0-9]+", sqls)))
})

test_that("a session never carries waiting statements from one sas_run() to the next", {
  a <- defer_table(60, 54)
  calls <- c(
    # ends with deferred statements and no QUIT
    "proc sql;\ncreate table p1 as select * from a where y > 0;\ncreate table p2 as select * from p1 where x >= 0;",
    "%put &sqlobs;\nproc sql;\ncreate table p3 as select * from p2 where y > 1;\nquit;\ndata d; set p3; run;"
  )
  results <- function() {
    s <- sas_session(list(a = a))
    withr::defer(sas_session_close(s))
    out <- lapply(calls, function(code) {
      r <- defer_run(code, list(), session = s)
      # (nothing waits after a call)
      expect_length(s$sql$pend, 0L)
      expect_false(any(grepl("waiting for its run", r$log, fixed = TRUE)))
      r
    })
    out
  }
  r1 <- results()
  r0 <- sql_expected("sql-duck-defer", list("session", calls, a), function() r1)
  # (the two sessions have their own ids, in the log events)
  no_id <- function(r) {
    p <- attr(r$log_events, "programs")
    attr(r$log_events, "programs") <- lapply(p, function(x) {
      x$session <- NULL
      x
    })
    unclass(r)
  }
  for (k in seq_along(calls)) {
    expect_identical(serialize(no_id(r1[[k]]), NULL), serialize(no_id(r0[[k]]), NULL))
  }
  expect_identical(defer_puts(r1[[2]]), as.character(nrow(r1[[1]]$work$p2)))
})

test_that("a column passed on unchanged by a chain is compared with its root once", {
  a <- defer_table(80, 55)
  code <- paste(
    "proc sql;",
    "create table t1 as select * from a where y > -1;",
    "create table t2 as select * from t1 where x >= 0;",
    "create table t3 as select * from t2 where x > -5;",
    "create table t4 as select x, y from t3 where y > 0;",
    "quit;",
    sep = "\n"
  )
  expect_defer_same(code, list(a = a))
  s <- sas_session(list(a = a))
  withr::defer(sas_session_close(s))
  n <- 0L
  pt <- sql_duck_passthrough
  local_mocked_bindings(
    sql_duck_passthrough = function(e, vars) {
      n <<- n + length(setdiff(vars, names(e$pt)))
      pt(e, vars)
    }
  )
  defer_run(code, list(), session = s)
  # x of t1 is compared (t2 reads it) and y of t3 (t4 reads it): two
  # comparisons; t2 and t3 take x over, t4 both
  expect_identical(n, 2L)
  expect_identical(s$sql$reg$t2$pt, list(x = TRUE))
  expect_identical(s$sql$reg$t4$pt, list(x = TRUE, y = TRUE))
  # a column a statement changed is compared, and found changed: the next
  # table reads its own rows (the checked path)
  code <- paste(
    "proc sql;",
    "create table u1 as select * from a where y > -1;",
    "create table u2 as select * from u1 where x >= 0;",
    "update u2 set x = x + 1;",
    "create table u3 as select * from u2 where x > 1;",
    "quit;",
    sep = "\n"
  )
  expect_defer_same(code, list(a = a))
})

test_that("runs of the same shape with other constants reuse one prepared scan", {
  w <- list(a = defer_table(60, 56))
  s <- sas_session(w)
  withr::defer(sas_session_close(s))
  run <- function(k) {
    paste(
      c(
        "proc sql;",
        sprintf("create table q%d as select * from a where y > %d;", 1:3, k + 0:2),
        "quit;"
      ),
      collapse = "\n"
    )
  }
  prep <- 0L
  get <- sql_duck_get
  local_mocked_bindings(
    sql_duck_get = function(eng, sql, params = list(), entry = NULL) {
      # (the first query of a table reads it as a relation, without a
      # prepared statement: sql_duck_get_once())
      once <- !is.null(entry) && !isTRUE(entry$on_duck) && !isTRUE(entry$queried)
      if (!once && is.null(eng$session$sql$stmts[[sql]])) {
        prep <<- prep + 1L
      }
      get(eng, sql, params, entry)
    }
  )
  for (k in c(-1L, 0L, 1L)) {
    defer_run(run(k), list(), session = s)
  }
  # (the constants are parameters: one text, prepared once)
  expect_identical(prep, 1L)
})

test_that("a scan with sets of conditions within others and beside them matches the R path", {
  a <- defer_table(150, 59)
  code <- paste(
    "proc sql;",
    "create table s1 as select * from a where y > 0;",
    "create table s2 as select * from a where x >= 0;",
    "create table s3 as select * from s1 where x > 1;",
    "create table s4 as select x, c from s2 where c ^= 'a' and x < 3;",
    "create table s5 as select * from a where c > 'a' and y > 0;",
    "create table s6 as select * from a where x = .A;",
    "create table s7 as select * from s6 where y >= 0;",
    "quit;",
    sep = "\n"
  )
  expect_defer_same(code, list(a = a))
  # (the sets with a bit share no condition: evaluated in the bits)
  code2 <- paste(
    "proc sql;",
    "create table s1 as select * from a where y > 0;",
    "create table s2 as select * from a where x >= 0;",
    "create table s3 as select * from a where c ^= 'b';",
    "quit;",
    sep = "\n"
  )
  expect_defer_same(code2, list(a = a))
  # (one set reached from two tables, and from none: its bit is tested over
  # the rows of the first; the others find their places from their rows)
  code3 <- paste(
    "proc sql;",
    "create table s1 as select * from a where y > 0;",
    "create table s2 as select * from s1 where x >= 0;",
    "create table s3 as select * from a where y > 0 and x >= 0;",
    "create table s4 as select * from s2 where c ^= 'a';",
    "create table s5 as select * from s1 where x >= 0 and c ^= 'a';",
    "create table s6 as select * from s3 where c ^= 'a';",
    "quit;",
    sep = "\n"
  )
  expect_defer_same(code3, list(a = a))
})

test_that("a chain runs in one scan that returns the rows of its first table", {
  a <- defer_table(120, 57)
  code <- paste(
    "proc sql;",
    "create table t1 as select * from a where y > -1;",
    "create table t2 as select * from t1 where x >= 0;",
    "create table t3 as select c, x, y from t2 where y > 0;",
    "quit;",
    sep = "\n"
  )
  expect_defer_same(code, list(a = a))
  sqls <- character()
  nrows <- integer()
  get <- sql_duck_get
  local_mocked_bindings(
    sql_duck_get = function(eng, sql, params = list(), entry = NULL) {
      res <- get(eng, sql, params, entry)
      sqls <<- c(sqls, sql)
      nrows <<- c(nrows, nrow(res))
      res
    }
  )
  defer_run(code, list(a = a))
  expect_length(sqls, 1L)
  # (the sets of t2 and t3 are within the set of t1: the scan returns the
  # rows of t1 only, with a column for the new condition of each of the
  # two others)
  expect_identical(nrows, sum(a$y > -1))
  expect_identical(lengths(regmatches(sqls, gregexpr(") AS b[0-9]+", sqls))), 2L)
  # (each table read is a set of the scan: the places among its rows come
  # from the scan, each bit tested over the rows of the set before)
  n <- 0L
  pm <- sql_duck_pos_match
  local_mocked_bindings(
    sql_duck_pos_match = function(r, pos) {
      n <<- n + 1L
      pm(r, pos)
    }
  )
  defer_run(code, list(a = a))
  expect_identical(n, 0L)
  # a table read whose positions are not those of its lineage in the scan
  # (selected in an earlier run, then the run reads it again): the
  # positions are found from its own (the checked path)
  code2 <- paste(
    "proc sql;",
    "create table t1 as select * from a where y > -1;",
    "%put &sqlobs;",
    "create table t2 as select * from t1 where x >= 0;",
    "quit;",
    sep = "\n"
  )
  expect_defer_same(code2, list(a = a))
})

test_that("a deferred statement runs before an ERROR found later while the program is read", {
  withr::local_options(sasonr.on_error = "sas")
  set.seed(58)
  a <- tibble::tibble(y = rep(c(0, 1), c(15, 35)), x = seq_len(50))
  w <- list(a = a)
  first <- "proc sql;\ncreate table b as select * from a where y > 0;"
  cases <- list(
    # a syntax ERROR in the next PROC SQL statement
    paste(first, "create table c as selec * from a;\nquit;\ndata z; set b; run;"),
    paste(first, "create table c as select * from a where y > ;\nquit;\ndata z; set b; run;"),
    # no QUIT: the next step, with a syntax ERROR
    paste(first, "data z; set b; x = ; run;"),
    # an ERROR in a PROC statement after the deferred one
    paste(first, "quit;\nproc print data=b nosuchopt; run;\ndata z; set b; run;")
  )
  for (k in seq_along(cases)) {
    code <- cases[[k]]
    expect_defer_same(code, w)
    r <- defer_run(code, w)
    expect_identical(nrow(r$work$b), 35L, label = paste("case", k))
    # (its NOTE, not the NOEXEC NOTE of a statement not executed)
    expect_true(
      any(grepl("Table WORK.B created, with 35 rows", r$log, fixed = TRUE)),
      label = paste("case", k)
    )
  }
  # with on_error = "abort": the ERROR is raised, and b was created before it
  withr::local_options(sasonr.on_error = "abort")
  s <- sas_session(w)
  withr::defer(sas_session_close(s))
  expect_error(defer_run(cases[[1]], list(), session = s))
  expect_identical(nrow(get("b", envir = s$work)), 35L)
})

# p2 fails when it is stored (a mocked run-time ERROR at SAS line 3)
defer_mock_p2 <- function(env = parent.frame()) {
  store <- sql_store
  local_mocked_bindings(
    sql_store = function(eng, name, ...) {
      if (identical(name, "p2")) {
        abort_runtime("a mocked failure of P2.", line = 3L)
      }
      store(eng, name, ...)
    },
    .env = env
  )
}

test_that("a statement that is not deferred after a run with an ERROR is not executed", {
  withr::local_options(sasonr.on_error = "sas")
  defer_mock_p2()
  w <- list(a = defer_table(60, 59))
  code <- paste(
    c("proc sql;", defer_stmts(4), "create table c as select * from a where nosuch > 0;", "quit;"),
    collapse = "\n"
  )
  expect_defer_same(code, w)
  r <- defer_run(code, w)
  expect_identical(
    sum(grepl("Statement not executed due to NOEXEC option.", r$log, fixed = TRUE)),
    3L
  )
  expect_false(any(grepl("nosuch", r$log[grepl("^ERROR", r$log)], ignore.case = TRUE)))
})

test_that("with on_error = 'abort' an ERROR of a deferred statement is the one raised", {
  withr::local_options(sasonr.on_error = "abort")
  defer_mock_p2()
  w <- list(a = defer_table(60, 60))
  ends <- c(
    "create table c as selec * from a;\nquit;",
    "data z; set p1; x = ; run;",
    "quit;\noptions ls=abc;"
  )
  for (end in ends) {
    code <- paste(c("proc sql;", defer_stmts(4), end), collapse = "\n")
    e0 <- tryCatch(defer_expected(code, w), error = identity)
    e1 <- tryCatch(defer_run(code, w), error = identity)
    expect_s3_class(e1, "sasonr_runtime_error")
    expect_identical(class(e1), class(e0))
    expect_identical(conditionMessage(e1), conditionMessage(e0))
    expect_identical(e1$sas_line, 3L)
  }
})

test_that("a frame with a column DuckDB would read otherwise is never registered directly", {
  skip_if(is.null(sql_duck_api()$register))
  s <- sas_session()
  withr::defer(sas_session_close(s))
  eng <- new_engine(s, "auto", execute = TRUE)
  con <- sql_duck(eng)
  sq <- s$sql
  ok <- vctrs::new_data_frame(list(r0 = 1:3, c1 = c("a", "b ", "~"), c2 = c(1, NA, 2)))
  expect_no_error(sql_duck_register(sq, con, "sasonr_test_ok", ok))
  sql_duck_unregister(con, "sasonr_test_ok")
  # (UTF-8 text is read as its bytes)
  utf8 <- vctrs::new_data_frame(list(r0 = 1:2, c1 = c("a", "\u00e9")))
  expect_no_error(sql_duck_register(sq, con, "sasonr_test_utf8", utf8))
  back <- DBI::dbGetQuery(
    con,
    "SELECT c1, octet_length(encode(c1)) AS n FROM sasonr_test_utf8 ORDER BY r0"
  )
  expect_identical(back$c1, utf8$c1)
  expect_identical(back$n, c(1, 2))
  sql_duck_unregister(con, "sasonr_test_utf8")
  latin <- "\xe9"
  Encoding(latin) <- "latin1"
  bad <- list(
    latin1 = vctrs::new_data_frame(list(r0 = 1:2, c1 = c("a", latin))),
    na = vctrs::new_data_frame(list(r0 = 1:2, c1 = c("a", NA))),
    factor = vctrs::new_data_frame(list(r0 = 1:2, c1 = factor(c("a", "b")))),
    logical = vctrs::new_data_frame(list(r0 = 1:2, c1 = c(TRUE, FALSE)))
  )
  for (k in names(bad)) {
    expect_error(
      sql_duck_register(sq, con, paste0("sasonr_test_", k), bad[[k]]),
      "internal error",
      label = k
    )
    expect_false(paste0("sasonr_test_", k) %in% DBI::dbListTables(con), label = k)
  }
})

test_that("computed statements of a run share one DuckDB query", {
  w <- list(a = defer_table(60, 61))
  stm <- c(
    "create table c1 as select x, y * 2 + 1 as z from a;",
    "create table c2 as select x, c, case when y > 0 then 'p' else 'n' end as s from a where y * 2 > 1;",
    "create table p1 as select * from a where y > 0;",
    "create table c3 as select *, y - 1 as d from a where y + 1 > 1 and c ^= 'a';",
    "create table c4 as select x, y from a where y * 3 > 2;"
  )
  code <- paste0("proc sql;\n", paste(stm, collapse = "\n"), "\nquit;")
  expect_defer_same(code, w)
  n <- 0L
  m <- 0L
  run_proj <- sql_duck_run_proj
  local_mocked_bindings(
    sql_duck_run_proj = function(eng, plans) {
      n <<- n + 1L
      m <<- m + length(plans)
      run_proj(eng, plans)
    }
  )
  r <- defer_run(code, w)
  expect_identical(c(n, m), c(1L, 4L))
  expect_identical(nrow(r$work$c1), 60L)
})

test_that("a plain statement still waiting reads the registration a computed statement added to", {
  w <- list(a = defer_table(40, 62))
  # (the computed statement may write a message: it runs alone, after the
  # plain one, whose query is written over the new registration)
  code <- paste(
    "proc sql;",
    "create table t1 as select x, c, y from a where x > 1;",
    "create table t2 as select *, ((case 1 when -0 then y end) * (. + .A)) as v from a where c between 'b' and 'a';",
    "quit;",
    sep = "\n"
  )
  expect_defer_same(code, w)
})

test_that("a waiting statement over a table its run left empty runs on the R path", {
  w <- list(a = defer_table(40, 63))
  code <- paste(
    "proc sql;",
    "create table a as select * from a where y > 5;",
    "create table t2 as select x, c, y from a where x > 0;",
    "create table t3 as select x, c from a where 'a ' between ' ' and 'a ';",
    "create table t4 as select x, c, y * 2 as v from a;",
    "quit;",
    sep = "\n"
  )
  expect_defer_same(code, w)
  expect_identical(nrow(defer_run(code, w)$work$t2), 0L)
})

test_that("chained computed CREATE TABLE statements fuse into one DuckDB CTE query", {
  w <- list(a = defer_table(50, 64))
  code_items <- paste(
    "proc sql;",
    "create table w1 as select y, x, case when x > 0 then 'hi' else 'lo' end as s, x * 2 + y as z from a;",
    "create table w2 as select y, x, s, z * 2 + 1 as z from w1;",
    "create table w3 as select y, x, s, z * 2 + 2 as z from w2;",
    "create table w4 as select y, x, upcase(s) as su, z + 10 as z from w3;",
    "quit;",
    sep = "\n"
  )
  code_calc <- paste(
    "proc sql;",
    "create table w1 as select y, x, case when x > 0 then 'hi' else 'lo' end as s, x * 2 + y as z from a where y >= 0;",
    "create table w2 as select y, x, s, z * 2 + 1 as z from w1 where z > 0;",
    "create table w3 as select y, x, s, z * 2 + 2 as z from w2 where z > 2;",
    "create table indep as select y, x, x + y as z from a where y > 0;",
    "quit;",
    sep = "\n"
  )
  code_empty_mid <- paste(
    "proc sql;",
    "create table w1 as select y, x, x + 1 as z from a where y > 99;",
    "create table w2 as select y, x, z * 2 as z2 from w1;",
    "quit;",
    sep = "\n"
  )
  for (code in c(code_items, code_calc, code_empty_mid)) {
    expect_defer_same(code, w)
  }
  q_cnt <- 0L
  g0 <- sql_duck_get
  local_mocked_bindings(
    sql_duck_get = function(eng, sql, params = list(), entry = NULL) {
      q_cnt <<- q_cnt + 1L
      g0(eng, sql, params, entry)
    }
  )
  defer_run(code_items, w)
  expect_identical(q_cnt, 1L)
  q_cnt <- 0L
  defer_run(code_calc, w)
  expect_identical(q_cnt, 1L)
})

test_that("an unrelated SELECT between independent CREATE TABLEs does not split their batch", {
  w <- list(a = defer_table(50, 65), b = defer_table(40, 66))
  code_same <- paste(
    "proc sql;",
    "create table t1 as select * from a where y > 0;",
    "select x, y from a where y > 1;",
    "create table t2 as select * from a where x > 0;",
    "select * from a where y > 99;",
    "create table t3 as select * from a where c = 'a';",
    "quit;",
    sep = "\n"
  )
  code_other <- paste(
    "proc sql;",
    "create table t1 as select * from a where y > 0;",
    "select x, y from b where y > 1;",
    "create table t2 as select * from a where x > 0;",
    "quit;",
    sep = "\n"
  )
  code_into <- paste(
    "proc sql noprint;",
    "create table t1 as select * from a where y > 0;",
    "select y into :m1-:m3 from a where y > 1;",
    "create table t2 as select * from a where x > 0;",
    "quit;",
    "%put &m1 &m2 &m3;",
    sep = "\n"
  )
  code_chain_sel <- paste(
    "proc sql;",
    "create table w1 as select y, x, x * 2 + y as z from a where y >= 0;",
    "select y, z from w1 where z > 1;",
    "create table w2 as select y, x, z + 1 as z2 from w1;",
    "quit;",
    sep = "\n"
  )
  for (code in c(code_same, code_other, code_into, code_chain_sel)) {
    expect_defer_same(code, w)
  }
  q_cnt <- 0L
  g0 <- sql_duck_get
  local_mocked_bindings(
    sql_duck_get = function(eng, sql, params = list(), entry = NULL) {
      q_cnt <<- q_cnt + 1L
      g0(eng, sql, params, entry)
    }
  )
  # all statements reading `a` share ONE DuckDB query
  defer_run(code_same, w)
  expect_identical(q_cnt, 1L)
  q_cnt <- 0L
  defer_run(code_into, w)
  expect_identical(q_cnt, 1L)
  q_cnt <- 0L
  defer_run(code_chain_sel, w)
  expect_identical(q_cnt, 1L)
  # SELECT reading unrelated `b` does not split `t1` and `t2` on `a`: 1 query per root
  q_cnt <- 0L
  defer_run(code_other, w)
  expect_identical(q_cnt, 2L)
})
