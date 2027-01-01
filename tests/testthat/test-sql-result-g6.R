# The PROC SQL result class and the pure execution part (G6 commit 1)

g6_stmts <- function(code) {
  prog <- parse_program(code, resolved = TRUE)
  steps <- prog$steps[vapply(prog$steps, function(s) identical(s$type, "sql"), logical(1))]
  lapply(steps, `[[`, "stmt")
}

g6_exec <- function(code, tables, options = list()) {
  sas_sql_execute(
    g6_stmts(code),
    tables,
    options = options,
    settings = sas_settings()
  )
}

test_that("the result class is an S7 value with the approved fields and validator", {
  res <- new_sas_sql_result()
  expect_true(S7::S7_inherits(res, sas_sql_result))
  expect_named(
    S7::props(res),
    c(
      "tables",
      "descriptors",
      "ods",
      "events",
      "into",
      "counts",
      "status",
      "removed",
      "views",
      "last",
      "state",
      "work_out"
    )
  )
  expect_error(new_sas_sql_result(status = "other"), "status")
  expect_error(
    new_sas_sql_result(tables = list(a = data.frame(x = 1)), descriptors = list()),
    "descriptors"
  )
  expect_error(new_sas_sql_result(counts = "x"), "counts")
  expect_error(new_sas_sql_result(views = list(1)), "views")
  expect_error(new_sas_sql_result(last = list(name = "a")), "last")
  expect_error(new_sas_sql_result(state = list(options = list())), "state")
  expect_error(new_sas_sql_result(work_out = "x"), "work_out")
})

test_that("pure execution creates a table, reports its events and prints a SELECT", {
  res <- g6_exec(
    "proc sql; create table b as select x from a; select * from b; quit;",
    list(a = data.frame(x = c(1, 2)))
  )
  expect_identical(res@status, "ok")
  expect_named(res@tables, "b")
  expect_identical(res@tables$b$x, c(1, 2))
  expect_true(descriptor_known(res@descriptors$b))
  expect_identical(res@descriptors$b@names, "x")
  expect_identical(res@counts, c(2, 2))
  expect_identical(res@last, list(name = "b", view = FALSE))
  expect_identical(res@state, list(options = list(), mono_carry = FALSE))
  expect_length(res@ods, 1L)
  expect_true(sasonr.ods::ods_table_is(res@ods[[1]]))
  expect_identical(sasonr.ods::ods_table_get(res@ods[[1]], "name"), "SQL_Results")
  expect_identical(nrow(sasonr.ods::ods_table_data(res@ods[[1]])), 2L)
  ev <- res@events
  expect_identical(ev$id, c("sql.table_created", "echo"))
  expect_identical(ev$level, c("note", "echo"))
  expect_identical(ev$text[[1]], "NOTE: Table WORK.B created, with 2 rows and 1 columns.")
  expect_identical(ev$text[[2]], "")
})

test_that("INTO values and the automatic SQLOBS/SQLRC are in @into", {
  res <- g6_exec(
    "proc sql noprint; select max(x) into :m trimmed from a; quit;",
    list(a = data.frame(x = c(1, 2)))
  )
  expect_identical(res@status, "ok")
  expect_identical(unname(res@into), c("2", "1", "0"))
  expect_identical(names(res@into), c("m", "sqlobs", "sqlrc"))
  expect_identical(res@counts, 1)
  expect_length(res@tables, 0L)
  expect_identical(nrow(res@events), 0L)
})

test_that("views, removed names and the option state are returned", {
  res <- g6_exec(
    "proc sql noprint; create view v as select x from a; drop view v; quit;",
    list(a = data.frame(x = c(1, 2)))
  )
  expect_identical(res@status, "ok")
  expect_identical(res@removed, "v")
  expect_named(res@views, character())
  expect_identical(res@last, list(name = "v", view = TRUE))
  res <- g6_exec(
    "proc sql noprint; reset number; select * from a; quit;",
    list(a = data.frame(x = c(1, 2)))
  )
  expect_identical(res@state$options$number, TRUE)
})

test_that("a missing table is an error event with status missing_table", {
  res <- g6_exec(
    "proc sql noprint; select * from nosuch; quit;",
    list(a = data.frame(x = c(1, 2)))
  )
  expect_identical(res@status, "missing_table")
  expect_identical(unname(res@into), c("0", "8"))
  expect_identical(names(res@into), c("sqlobs", "sqlrc"))
  expect_identical(res@counts, 0)
  expect_identical(nrow(res@events), 1L)
  expect_identical(res@events$level, "error")
  expect_identical(res@events$id, "sql.error")
  expect_true("sasonr_runtime_error" %in% res@events$args[[1]]$class)
  expect_match(res@events$text, "ERROR: File WORK.NOSUCH.DATA does not exist", fixed = TRUE)
})

test_that("a runtime ERROR is status runtime and carries its condition class", {
  res <- g6_exec(
    "proc sql noprint; create table v (a num, c char(4));
     insert into v set a = 1, c = 'x' set a = 2, c = 5;
     quit;",
    list(a = data.frame(x = 1)),
    options = list(step_notes = FALSE)
  )
  expect_identical(res@status, "runtime")
  ev <- res@events[res@events$level == "error", , drop = FALSE]
  expect_identical(nrow(ev), 1L)
  expect_identical(ev$id, "sql.error")
  expect_identical(ev$args[[1]]$class, "sasonr_syntax_error")
  expect_identical(ev$args[[1]]$timing, "run")
  expect_match(ev$text, "^ERROR: ")
})

test_that("a function NOTE of the pure execution is recorded", {
  res <- g6_exec(
    "proc sql noprint; create table t as select mdy(2, 30, 2024) as d from a; quit;",
    list(a = data.frame(x = 1)),
    options = list(notes = TRUE, step_notes = TRUE)
  )
  expect_true("sql.invalid_arg" %in% res@events$id)
  expect_true(any(grepl("Invalid argument to function MDY", res@events$text, fixed = TRUE)))
})

test_that("an approximate-feature warning is an event, in statement order", {
  withr::local_options(sasonr.strict = FALSE)
  res <- suppressWarnings(g6_exec(
    "proc sql noprint;
       create table s as select g, sum(x) as s from a group by g;
     quit;",
    list(a = data.frame(g = c(1, 2), x = c(0.1, 0.2))),
    options = list(notes = TRUE, step_notes = TRUE)
  ))
  expect_true("sql.approx" %in% res@events$id)
  ev <- res@events[res@events$id == "sql.approx", , drop = FALSE]
  expect_identical(ev$level, "warning")
  expect_true(any(grepl("without a defined order", ev$text, fixed = TRUE)))
})

test_that("a rolled-back segment restores work_out and the approximate features", {
  s <- sas_session(work = list(a = data.frame(g = c(2, 1), x = c(0.1, 0.2))))
  withr::defer(sas_session_close(s))
  withr::local_options(sasonr.strict = FALSE)
  local_mocked_bindings(lib_flush = function(...) abort_unsupported("probe"))
  expect_error(
    suppressWarnings(sas_run(
      "proc sql noprint; create table b as select g, sum(x) as s from a group by g; quit;",
      session = s
    )),
    "probe"
  )
  expect_false(exists("b", envir = s$work_out, inherits = FALSE))
  expect_length(s$rt$approx, 0L)
})

test_that("NOEXEC does not run a view in its checks", {
  s <- sas_session(work = list(a = data.frame(x = 1)))
  withr::defer(sas_session_close(s))
  sas_run("proc sql; create view v as select x from a; quit;", session = s)
  prog <- parse_program("proc sql; select * from v; quit;", resolved = TRUE)
  st <- prog$steps[[2]]$stmt
  eng <- new.env(parent = emptyenv())
  eng$session <- s
  tables <- sasonr:::sql_session_tables(eng)
  local_mocked_bindings(sql_to_duck = function(...) abort_unsupported("view executed"))
  expect_null(sasonr:::sql_noexec_check(eng, st, tables))
})

test_that("DICTIONARY sees the tables made by the same segment", {
  res <- g6_exec(
    "proc sql noprint;
       create table z as select x from a;
       create table d as select memname from dictionary.tables where libname='WORK';
     quit;",
    list(a = data.frame(x = 1))
  )
  expect_setequal(trimws(res@tables$d$memname), c("A", "Z"))
})

test_that("unused input members are read lazily and views travel as ASTs", {
  a <- tibble::tibble(x = 1)
  b <- tibble::tibble(x = 2)
  members <- sasonr:::sql_dict_members(list(a = a, b = b))
  calls <- new.env(parent = emptyenv())
  calls$count <- 0L
  calls$last <- ""
  lookup <- function(name) {
    calls$count <- calls$count + 1L
    calls$last <- name
    switch(name, a = a, b = b, NULL)
  }
  tbl_in <- sas_sql_tables(
    lookup = lookup,
    members = members,
    views = list(),
    meta = list(),
    work_out = new.env(parent = emptyenv()),
    sashelp = list()
  )
  res <- g6_exec(
    "proc sql noprint; create table c as select x from a; quit;",
    tbl_in
  )
  expect_identical(calls$count, 1L)
  expect_identical(calls$last, "a")
  expect_identical(res@tables$c$x, 1)

  vprog <- parse_program(
    "proc sql noprint; create view v as select x from a; quit;",
    resolved = TRUE
  )
  view <- vprog$steps[[2]]$stmt$query
  calls <- new.env(parent = emptyenv())
  calls$count <- 0L
  calls$last <- ""
  lookup <- function(name) {
    calls$count <- calls$count + 1L
    calls$last <- name
    switch(name, a = a, NULL)
  }
  tbl_in2 <- sas_sql_tables(
    lookup = lookup,
    members = members[1, , drop = FALSE],
    views = list(v = view),
    meta = list(),
    work_out = new.env(parent = emptyenv()),
    sashelp = list()
  )
  res <- g6_exec(
    "proc sql noprint; create table c as select x from v; quit;",
    tbl_in2
  )
  expect_identical(calls$count, 1L)
  expect_identical(calls$last, "a")
  expect_identical(res@tables$c$x, 1)
})

test_that("INTO names are lower case and automatic names fail loud", {
  res <- g6_exec(
    "proc sql noprint; select x into :S1 - :S2 from a; quit;",
    list(a = data.frame(x = c(1, 2)))
  )
  expect_true(all(c("s1", "s2", "sqlobs", "sqlrc") %in% names(res@into)))
  expect_identical(unname(res@into[c("s1", "s2")]), c("1", "2"))
  expect_error(
    g6_exec(
      "proc sql noprint; select x into :sysdate from a; quit;",
      list(a = data.frame(x = 1))
    ),
    "automatic macro variable",
    class = "sasonr_unsupported"
  )
})

test_that("the state options keep only the PROC SQL options", {
  res <- g6_exec(
    "proc sql noprint; select * from a; quit;",
    list(a = data.frame(x = 1)),
    options = list(
      yearcutoff = 1950L,
      nosqlremerge = TRUE,
      linesize = 100L,
      state = list(mono_carry = TRUE)
    )
  )
  expect_identical(res@state$options, list())
  expect_true(res@state$mono_carry)
})

test_that("the validator checks the event types and the INTO names", {
  expect_error(
    new_sas_sql_result(
      events = tibble::tibble(
        stmt = 1,
        line = 1L,
        level = "note",
        id = "sql.no_rows",
        args = list(list()),
        text = "NOTE: x"
      )
    ),
    "integer"
  )
  expect_error(
    new_sas_sql_result(into = stats::setNames(c("1", "2"), c("x", "x"))),
    "unique"
  )
  expect_true(S7::S7_inherits(new_sas_sql_result(status = "unclassified"), sas_sql_result))
})
