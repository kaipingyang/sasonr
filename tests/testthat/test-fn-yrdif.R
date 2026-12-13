test_that("YRDIF ACT/ACT sums days in 365-day and 366-day years", {
  x <- function(s) as.numeric(s)
  d <- function(s) as.numeric(as.Date(s) - as.Date("1960-01-01"))
  expect_identical(
    sas_f_yrdif(d("2020-01-01"), d("2024-07-01"), "ACT/ACT"),
    x("0x1.1fd33c272b5dcp+2")
  )
  expect_identical(
    sas_f_yrdif(d("2024-07-01"), d("2020-01-01"), "ACT/ACT"),
    x("-0x1.1fd33c272b5dcp+2")
  )
  expect_identical(sas_f_yrdif(21000.25, 22000.75, "ACT/ACT"), x("0x1.5e9a7e354fd07p+1"))
  expect_identical(sas_f_yrdif(-1, d("2024-07-01"), "ACT/ACT"), x("0x1.020001f659761p+6"))
  expect_identical(sas_f_yrdif(-2.5, d("2024-07-01"), "ACTUAL"), x("0x1.02059e5e26f66p+6"))
  expect_identical(sas_f_yrdif(0.5, d("2024-07-01"), "act/act"), x("0x1.01fd33c272b5ep+6"))
  expect_identical(sas_f_yrdif(d("2020-01-01"), d("2023-01-01"), "ACT/ACT"), 3)
  expect_identical(sas_f_yrdif(d("2024-03-01"), d("2024-03-01"), "ACT/ACT"), 0)
})

test_that("YRDIF AGE outside whole years still fails loud", {
  expect_error(sas_f_yrdif(-3293, 19725, "AGE"), class = "sasonr_unsupported")
  expect_identical(sas_f_yrdif(7471, 23542, "AGE"), 44)
})
