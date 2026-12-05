# Ew.d ignores d; E7. of negative values with a three-digit exponent
# (fixed expectations).

fe <- function(x, f) sas_format(x, sas_fmt_text(f))

test_that("Ew.d writes w - 7 decimals whatever d is", {
  expect_identical(fe(1234.5, "e12.0"), " 1.23450E+03")
  expect_identical(fe(-0.5, "e12.0"), "-5.00000E-01")
  expect_identical(fe(0, "e24.15"), " 0.00000000000000000E+00")
  expect_identical(fe(1e300, "e24.15"), "1.00000000000000000E+300")
  expect_identical(fe(1234.5, "e12.5"), fe(1234.5, "e12."))
})

test_that("E7. of a negative value with a three-digit exponent", {
  expect_identical(fe(-1e308, "e7."), " -1E308")
  expect_identical(fe(1e300, "e7."), "1.E+300")
  expect_error(fe(-1e-300, "e7."), class = "sasonr_unsupported")
  expect_error(fe(-5e200, "e7."), class = "sasonr_unsupported")
  expect_error(fe(-1e300, "e7."), class = "sasonr_unsupported")
})
