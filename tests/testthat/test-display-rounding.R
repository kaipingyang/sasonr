# Display rounding near half points (ulp by ulp), CONSTANT('EXACTINT', 1E300),
# MDY NOTEs.
hexd <- function(h) {
  readBin(
    as.raw(strtoi(substring(h, seq(1, 15, 2), seq(2, 16, 2)), 16L)),
    "double",
    size = 8L,
    endian = "big"
  )
}


test_that("CONSTANT('EXACTINT', 1E300): a step exception, the step stops with 0 observations", {
  r <- sas_run("data a; x = constant('EXACTINT', 1e300); run;", on_error = "sas")
  expect_true(any(grepl("ERROR:  An exception has been encountered.", msgs(r), fixed = TRUE)))
  expect_equal(nrow(r$work$a), 0L)
  expect_equal(names(r$work$a), "x")
  expect_error(
    sas_run(
      "data a; do i = 1 to 2; x = constant('EXACTINT', 1e300); output; end; run;",
      on_error = "sas"
    ),
    class = "sasonr_unsupported"
  )
})

test_that("MDY: %SYSFUNC NOTE wrapped at LINESIZE, PROC SQL NOTE without arguments", {
  withr::local_options(list(sasonr.step_notes = TRUE))
  r <- sas_run("%let d = %sysfunc(mdy(2, 30, 2024));")
  # LINESIZE 132: the line breaks after "have been set"
  expect_identical(
    msgs(r)[1:2],
    c(
      "NOTE: Mathematical operations could not be performed during %SYSFUNC function execution. The result of the operations have been set",
      "      to a missing value."
    )
  )
  r <- sas_run(
    "data one; x = 1; run; proc sql; create table t as select mdy(2, 30, 2024) as d from one; quit;"
  )
  expect_true(
    "NOTE: Invalid argument to function MDY. Missing values may be generated." %in% msgs(r)
  )
})
