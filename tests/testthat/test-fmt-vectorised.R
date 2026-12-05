# The vectorised format engine (numeric, date and time formats of
# sas_format()): edge values (fixed expectations) and infinite values.

fe_fmt <- function(x, f) sas_format(x, sas_fmt_text(f))

test_that("numeric formats of -0, 1e15 and narrow widths", {
  expect_identical(fe_fmt(-0, "1."), "0")
  expect_identical(fe_fmt(-0, "6.2"), "  0.00")
  expect_identical(fe_fmt(-0, "best4."), "   0")
  expect_identical(fe_fmt(-0, "e7."), "0.0E+00")
  expect_identical(fe_fmt(-0, "e10."), " 0.000E+00")
  expect_identical(fe_fmt(1e15, "comma10."), "      1E15")
  expect_identical(fe_fmt(1e15, "comma1."), "*")
  expect_identical(fe_fmt(1e15, "comma32.4"), "      1,000,000,000,000,000.0000")
})

test_that("date, time and datetime formats at the edges", {
  expect_identical(fe_fmt(c(-0, -138062), "date7."), c("01JAN60", "*******"))
  expect_identical(fe_fmt(-0, "date11."), "01-JAN-1960")
  expect_identical(fe_fmt(-0, "time2."), " 0")
  expect_identical(fe_fmt(-0, "time10.2"), "0:00:00.00")
  expect_identical(fe_fmt(86399.95, "datetime16."), "02JAN60:00:00:00")
  expect_identical(fe_fmt(86399.95, "datetime20.2"), " 01JAN60:23:59:59.95")
})

test_that("empty input gives no texts", {
  expect_identical(fe_fmt(numeric(), "date9."), character())
  expect_identical(fe_fmt(numeric(), "8.2"), character())
})

test_that("infinite values fail loud", {
  for (f in c("e10.", "e12.3", "time8.", "tod8.", "hhmm5.", "hhmm8.1", "mmss5.", "timeampm11.")) {
    for (v in c(Inf, -Inf)) {
      expect_error(sas_format(c(1, v), sas_fmt_text(f)), class = "sasonr_unsupported", info = f)
    }
  }
  expect_error(
    sas_format(Inf, sas_fmt_text("time8.")),
    "format TIME of an infinite value (not supported)",
    fixed = TRUE
  )
})
