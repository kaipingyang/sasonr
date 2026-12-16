test_that("YRDIF ACT/ACT sums days in 365-day and 366-day years", {
  x <- function(s) as.numeric(s)
  d <- function(s) as.numeric(as.Date(s) - as.Date("1960-01-01"))
  expect_identical(
    sas_fn_yrdif(d("2020-01-01"), d("2024-07-01"), "ACT/ACT"),
    x("0x1.1fd33c272b5dcp+2")
  )
  expect_identical(
    sas_fn_yrdif(d("2024-07-01"), d("2020-01-01"), "ACT/ACT"),
    x("-0x1.1fd33c272b5dcp+2")
  )
  expect_identical(sas_fn_yrdif(21000.25, 22000.75, "ACT/ACT"), x("0x1.5e9a7e354fd07p+1"))
  expect_identical(sas_fn_yrdif(-1, d("2024-07-01"), "ACT/ACT"), x("0x1.020001f659761p+6"))
  expect_identical(sas_fn_yrdif(-2.5, d("2024-07-01"), "ACTUAL"), x("0x1.02059e5e26f66p+6"))
  expect_identical(sas_fn_yrdif(0.5, d("2024-07-01"), "act/act"), x("0x1.01fd33c272b5ep+6"))
  expect_identical(sas_fn_yrdif(d("2020-01-01"), d("2023-01-01"), "ACT/ACT"), 3)
  expect_identical(sas_fn_yrdif(d("2024-03-01"), d("2024-03-01"), "ACT/ACT"), 0)
})

test_that("YRDIF AGE outside whole years still fails loud", {
  expect_error(sas_fn_yrdif(-3293, 19725, "AGE"), class = "sasonr_unsupported")
  expect_identical(sas_fn_yrdif(7471, 23542, "AGE"), 44)
})

test_that("YRDIF AGE rounded to whole years is exact", {
  s <- c(14669, 14669, 14669, -3293, -3293, -3293, 14669, 10651)
  e <- c(13169, 17569, 43969, -3693, -3603, -3423, 15034, 10957)
  w <- sas_fn_yrdif(s, e, "AGE", .whole = TRUE)
  expect_identical(w, c(-4.5, 7.5, 80.5, -1.5, -0.5, -0.5, 1, 0.5))
  expect_identical(sas_fn_floor(w), c(-5, 7, 80, -2, -1, -1, 1, 0))
  expect_identical(sas_fn_int(w), c(-4, 7, 80, -1, 0, 0, 1, 0))
  expect_identical(sas_fn_ceil(w), c(-4, 8, 81, -1, 0, 0, 1, 1))
  # signed zeros: INT and CEIL of a negative fraction give -0, INT of a
  # positive one +0
  expect_identical(1 / sas_fn_int(w[c(5, 8)]), c(-Inf, Inf))
  expect_identical(1 / sas_fn_ceil(w[5]), -Inf)
  expect_identical(sas_fn_yrdif(s, e, " age ", .whole = TRUE), w)
  expect_identical(sas_fn_yrdif(s, e, .whole = TRUE), w)
  expect_warning(
    expect_identical(sas_fn_yrdif(c(14669, NA), c(NA, 1), .whole = TRUE), c(NA_real_, NA_real_)),
    "Invalid argument"
  )
  # a long call: once per distinct row (fn_dedupe.R), the option kept
  n <- 2100L
  got <- sasonr:::sas_rt_fcall(
    "yrdif",
    sas_fn_yrdif,
    rep(s, length.out = n),
    rep(e, length.out = n),
    "AGE",
    .whole = TRUE
  )
  expect_identical(got, rep(w, length.out = n))
})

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
