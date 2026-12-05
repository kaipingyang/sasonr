# NEGPAREN, PERCENT and the COMMA family: values that do not fit the width
# and very large values (fixed expectations).

fn2 <- function(x, f) sas_format(x, sas_fmt_text(f))

test_that("NEGPAREN writes BESTw. when the value does not fit", {
  expect_identical(fn2(123456789.125, "negparen8."), "1.2346E8")
  expect_identical(fn2(1234.5, "negparen3."), "1E3")
  expect_identical(fn2(-1234.5, "negparen6.2"), " -1235")
  expect_identical(fn2(1234.5, "negparen6.2"), "1234.5")
  expect_identical(fn2(-0.5, "negparen6.2"), "(0.50)")
  expect_identical(fn2(999999.5, "negparen10.2"), "999,999.50")
  expect_identical(fn2(1e15, "negparen14."), "          1E15")
  expect_identical(fn2(-1e18, "negparen10.2"), "     -1E18")
  expect_identical(fn2(-0.004, "negparen1."), "0")
  expect_identical(fn2(-1234, "negparen6."), "-1,234")
})

test_that("very large values and negative values that round to 0 fail loud", {
  expect_error(fn2(1e21, "comma32.4"), class = "sasonr_unsupported")
  expect_error(fn2(1e21, "z32.5"), class = "sasonr_unsupported")
  expect_error(fn2(1e19, "percent32.4"), class = "sasonr_unsupported")
  expect_error(fn2(1e308, "percent8.1"), class = "sasonr_unsupported")
  expect_error(fn2(-0.004, "dollar4.2"), class = "sasonr_unsupported")
  expect_error(fn2(-0.004, "negparen2."), class = "sasonr_unsupported")
  expect_error(fn2(-0.004, "negparen4.2"), class = "sasonr_unsupported")
})

test_that("E notation where the digits do not fit; DOLLAR of negative zeros", {
  expect_identical(fn2(1e308, "comma10."), "     1E308")
  expect_identical(fn2(1e308, "z6."), "01E308")
  expect_identical(fn2(939586291501115008, "comma6."), " 94E16")
  expect_identical(fn2(939586291501115008, "percent10.2"), "  9.4E19% ")
  expect_identical(fn2(-0.004, "dollar2."), "$0")
  expect_identical(fn2(-0.004, "dollar."), "   $-0")
  expect_identical(fn2(-1e-10, "dollar12.2"), "      $-0.00")
  expect_identical(fn2(-1234.5, "dollar2."), "**")
})
