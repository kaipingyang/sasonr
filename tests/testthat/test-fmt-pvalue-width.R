# PVALUEw. without decimals in narrow widths (fixed expectations).

fp <- function(x, f) sas_format(x, sas_fmt_text(f))

test_that("PVALUE5. writes 3 decimals", {
  expect_identical(fp(0, "pvalue5."), "<.001")
  expect_identical(fp(-0.5, "pvalue5."), "<.001")
  expect_identical(fp(1e-5, "pvalue5."), "<.001")
  expect_identical(fp(0.5, "pvalue5."), "0.500")
  expect_identical(fp(2.675, "pvalue5."), "2.675")
  expect_identical(fp(1234.5, "pvalue5."), " 1235")
  expect_identical(fp(0, "pvalue."), "<.0001")
  expect_identical(fp(0.5, "pvalue6.4"), "0.5000")
})

test_that("more decimals than fit beside '<.' fail loud", {
  expect_error(fp(0.5, "pvalue5.4"), class = "sasonr_unsupported")
})

test_that("PVALUE below 5 columns without decimals fails in every path", {
  expect_error(fp(0.05, "pvalue3."), class = "sasonr_unsupported")
  expect_error(fp(0.5, "pvalue4."), class = "sasonr_unsupported")
  expect_error(
    sas_fn_put(0.05, sas_fmt_text("pvalue3.")),
    class = "sasonr_unsupported"
  )
  expect_error(sas_fn_putn(0.5, "pvalue4."), class = "sasonr_unsupported")
  expect_identical(fp(0.5, "pvalue4.2"), "0.50")
})
