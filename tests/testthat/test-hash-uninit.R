# A method call of a hash object whose DECLARE statement did not run (or ran
# without creating the object) is an execution-time ERROR that stops the step.

test_that("a method call of an uninitialized hash object stops the step", {
  code <- c(
    "data h;",
    "  input k;",
    "  if 0 then do;",
    "    declare hash hh();",
    "    hh.definekey('k');",
    "    hh.definedone();",
    "  end;",
    "  put 'before ' _n_=;",
    "  rc = hh.find();",
    "  put 'after ' _n_=;",
    "datalines;",
    "1",
    "2",
    ";",
    "run;"
  )
  r <- suppressWarnings(sas_run(paste(code, collapse = "\n"), on_error = "sas"))
  l <- sas_log(r, echo = FALSE)
  expect_true("ERROR: Uninitialized object at line 9 column 8." %in% l)
  expect_true(
    "ERROR: DATA STEP Component Object failure.  Aborted during the EXECUTION phase." %in% l
  )
  expect_true("before _N_=1" %in% l)
  expect_false(any(grepl("^after", l)))
  expect_false(any(grepl("_ERROR_=1", l, fixed = TRUE)))
  expect_true(any(grepl(
    "WORK.H may be incomplete.  When this step was stopped there were 0 observations",
    l
  )))
  expect_identical(nrow(r$work$h), 0L)
})

test_that("DECLARE without arguments declares the object without creating it", {
  code <- c(
    "data h;",
    "  declare hash hh;",
    "  k = 1;",
    "  n = hh.num_items;",
    "run;"
  )
  r <- suppressWarnings(sas_run(paste(code, collapse = "\n"), on_error = "sas"))
  l <- sas_log(r, echo = FALSE)
  expect_true("ERROR: Uninitialized object at line 4 column 7." %in% l)
  expect_identical(nrow(r$work$h), 0L)
})
