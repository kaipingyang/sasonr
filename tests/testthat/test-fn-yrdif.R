test_that("FLOOR, INT and CEIL of YRDIF AGE run in the DATA step; the bare value fails loud", {
  r <- sas_run(paste(
    "data out; input b r; a1 = floor(yrdif(b, r, 'age')); a2 = INT(YRDIF(b, r, \"AGE\"));",
    "a3 = ceil(yrdif(b, r)); a4 = floor(yrdif(b, r, 'ACT/ACT')); datalines;",
    "14669 13169",
    "14669 17569",
    "-3293 -3603",
    ". 100",
    "14669 15034",
    ";",
    "run;",
    sep = "\n"
  ))
  o <- r$work$out
  expect_identical(o$a1, c(-5, 7, -1, NA, 1))
  expect_identical(o$a2, c(-4, 7, 0, NA, 1))
  expect_identical(o$a3, c(-4, 8, 0, NA, 1))
  expect_identical(1 / o$a2[3], -Inf)
  # the NOTE shows the SAS arguments only
  lg <- as.character(sas_log(r, echo = FALSE))
  expect_true(any(grepl("Invalid argument to function YRDIF(.,100,'age')", lg, fixed = TRUE)))
  expect_identical(o$a4, c(-5, 7, -1, NA, 0))
  expect_error(
    sas_run(
      "data _null_; x = yrdif(14669, 17569, 'AGE') + 0; y = floor(x); run;",
      on_error = "abort"
    ),
    class = "sasonr_unsupported"
  )
  expect_error(
    sas_run("data _null_; x = floor(yrdif(14669, 17569, 'AGE') + 0.5); run;", on_error = "abort"),
    class = "sasonr_unsupported"
  )
})
