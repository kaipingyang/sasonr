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
      "state"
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
  expect_s3_class(res@ods[[1]], "sasonr_ods_table")
  expect_identical(attr(res@ods[[1]], "name", exact = TRUE), "SQL_Results")
  expect_identical(nrow(res@ods[[1]]), 2L)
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
  expect_match(res@events$text, "ERROR: File WORK.NOSUCH.DATA does not exist", fixed = TRUE)
})
