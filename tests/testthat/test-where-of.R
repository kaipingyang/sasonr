# An OF list is not part of the WHERE grammar: the step stops with the
# WHERE-clause syntax ERROR, leaves a 0-row member, and the next step runs in
# syntax-check mode.

test_that("an OF list in a WHERE expression is a syntax error of the step", {
  withr::local_options(sasonr.strict = FALSE, sasonr.step_notes = TRUE, sasonr.on_error = "sas")
  code <- paste(
    "options nosource2 linesize=max nosyntaxcheck;",
    "data w;",
    "  a1='x'; a2=' '; a3='z';",
    "  __ref = cats(lengthc(catx('-',of a1-a3))) || '|' || catx('-',of a1-a3) || '|';",
    "run;",
    "data out;",
    "  set w;",
    "  where cats(lengthc(catx('-',of a1-a3))) || '|' || catx('-',of a1-a3) || '|' = __ref;",
    "  r = __ref;",
    "  keep r;",
    "run;",
    sep = "\n"
  )
  res <- sas_run(code)
  expect_identical(res$status, "error")
  expect_identical(names(res$work$out), "r")
  expect_identical(nrow(res$work$out), 0L)
  expect_true("ERROR: Syntax error while parsing WHERE clause." %in% res$log)
  expect_true(any(startsWith(
    res$log,
    "ERROR 22-322: Syntax error, expecting one of the following:"
  )))
  expect_true("ERROR 76-322: Syntax error, statement will be ignored." %in% res$log)
  expect_true("NOTE: sasonr stopped processing this step because of errors." %in% res$log)
  expect_true(
    "WARNING: The data set WORK.OUT may be incomplete.  When this step was stopped there were 0 observations and 1 variables." %in%
      res$log
  )
  k <- grep("where cats(lengthc(catx", res$log, fixed = TRUE)
  expect_length(k, 1L)
  expect_identical(trimws(res$log[k + 1L]), "__")
  expect_identical(trimws(res$log[k + 2L]), "22")
  expect_identical(trimws(res$log[k + 3L]), "76")
  expect_identical(res$log[k + 4L], "ERROR: Syntax error while parsing WHERE clause.")
})

test_that("a later step runs in syntax-check mode after the WHERE error", {
  withr::local_options(sasonr.strict = FALSE, sasonr.step_notes = TRUE, sasonr.on_error = "sas")
  code <- paste(
    "data w; a1='x'; a2=' '; a3='z'; run;",
    "data out; set w; where catx('-', of a1-a3) = 'x-z'; r = 'y'; keep r; run;",
    "data after; set out; run;",
    sep = "\n"
  )
  res <- sas_run(code)
  expect_identical(res$status, "error")
  expect_identical(nrow(res$work$after), 0L)
  expect_true(any(grepl("set option OBS=0, enabling syntax check mode", res$log)))
})

test_that("an OF list in the DATA step still concatenates", {
  withr::local_options(sasonr.strict = FALSE, sasonr.step_notes = TRUE, sasonr.on_error = "sas")
  res <- sas_run("data w; a1='x'; a2=' '; a3='z'; r = catx('-', of a1-a3); keep r; run;")
  expect_identical(res$status, "ok")
  expect_identical(res$work$w$r, "x-z")
})
