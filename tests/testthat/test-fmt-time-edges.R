# Time formats: rounding to whole seconds, narrow widths and values that
# fail loud (fixed expectations).

ft <- function(x, f) sas_format(x, sas_fmt_text(f))

test_that("TIMEAMPM rounds to whole seconds and shows the fields that fit", {
  expect_identical(ft(0.5, "timeampm11."), "12:00:01 AM")
  expect_identical(ft(59.5, "timeampm8."), "12:01 AM")
  expect_identical(ft(3599.5, "timeampm7."), "1:00 AM")
  expect_identical(ft(86399.5, "timeampm5."), "12 AM")
  expect_identical(ft(86399.5, "timeampm2."), "AM")
  expect_identical(ft(-3661.25, "timeampm11."), "10:58:59 PM")
  expect_identical(ft(37815, "timeampm5."), "10 AM")
  expect_identical(ft(-0.5, "timeampm11."), "12:00:00 PM")
  expect_identical(ft(-0.5, "timeampm2."), "PM")
  expect_identical(ft(1e10, "timeampm11."), " 5:46:40 PM")
  expect_error(ft(-0.3, "timeampm11."), class = "sasonr_unsupported")
  expect_error(ft(-1.5, "timeampm11."), class = "sasonr_unsupported")
  expect_error(ft(59.4999999999, "timeampm11."), class = "sasonr_unsupported")
})

test_that("HHMM, MMSS and HOUR round before they drop fields", {
  expect_identical(ft(c(86399.5, 3599.5), "hhmm2."), c("24", " 1"))
  expect_identical(ft(c(3599.5, 59.5), "mmss2."), c("60", " 1"))
  expect_identical(
    ft(c(-3661.25, 86400, 3600000), "mmss8.2"),
    c("-61:01.2", "1440:00.", "60000:00")
  )
  expect_identical(ft(86399.5, "mmss7.1"), "1439:59")
  expect_identical(ft(360000, "hour4.1"), " 100")
  expect_identical(ft(360000, "hour2."), "**")
  expect_identical(ft(3600000, "hour4.1"), "1000")
  expect_identical(ft(0.045, "mmss8.2"), " 0:00.05")
  expect_identical(ft(c(86400, 360000), "mmss2."), c("**", "**"))
})

test_that("1E10 is written; 1E15 and more are asterisks", {
  expect_identical(ft(1e10, "time20."), "       2777777:46:40")
  expect_identical(ft(1e10, "tod8."), "17:46:40")
  expect_identical(ft(c(1e15, -1e15), "time20."), rep(strrep("*", 20), 2))
  expect_identical(ft(1e16, "hhmm5."), "*****")
  expect_identical(ft(1e15, "hour4.1"), "****")
})

test_that("time values that fail loud", {
  expect_error(ft(86399.5, "mmss3."), class = "sasonr_unsupported")
  expect_error(ft(86399.5, "tod8."), class = "sasonr_unsupported")
  expect_error(ft(1e12, "time20."), class = "sasonr_unsupported")
  expect_error(ft(1e9, "hhmm5."), class = "sasonr_unsupported")
  expect_error(ft(1e9, "hour4."), class = "sasonr_unsupported")
  expect_error(ft(36000000, "hour4.1"), class = "sasonr_unsupported")
  expect_error(ft(360000, "hour5.2"), class = "sasonr_unsupported")
  expect_error(ft(86399.95, "mmss7.1"), class = "sasonr_unsupported")
  expect_error(ft(1e10, "hhmm5."), class = "sasonr_unsupported")
  expect_error(ft(86399.95, "datetime21.1"), class = "sasonr_unsupported")
})
