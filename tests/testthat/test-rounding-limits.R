# Rounding and display limits: values outside the supported domain of w.d,
# BESTw., Ew. and ROUND / ROUNDE / ROUNDZ fail loud.

test_that("w.d integer zeros: only inside the supported domain and at the known points", {
  f <- function(x, fmt) trimws(sas_fn_putn(x, fmt))
  # 16 digits with 4 decimals (1234567890123456.0000) is outside the supported domain
  expect_error(sas_fn_putn(1234567890123456, "32.4"), class = "sasonr_unsupported")
  expect_error(sas_fn_putn(1234567890123456, "COMMA32.4"), class = "sasonr_unsupported")
  expect_error(sas_fn_putn(1234567890123456, "DOLLAR32.4"), class = "sasonr_unsupported")
  expect_error(sas_fn_putn(1234567890123456, "Z32.4"), class = "sasonr_unsupported")
  expect_error(sas_fn_putn(939586291501115008, "32.4"), class = "sasonr_unsupported")
  expect_error(sas_fn_putn(-1e15, "COMMA32.4"), class = "sasonr_unsupported")
  expect_error(
    sas_run("data _null_; x = 1234567890123456; put x 32.4; run;"),
    class = "sasonr_unsupported"
  )
  # the known points
  expect_identical(f(1e15, "COMMA32.4"), "1,000,000,000,000,000.0000")
  expect_identical(f(1e15, "DOLLAR32.4"), "$1,000,000,000,000,000.0000")
  expect_identical(f(939586291501115008, "32.15"), "939586291501115008.0000000000000")
  expect_identical(f(26745296926266265600, "32.20"), "26745296926266265600.00000000000")
  # supported domain: below 1E15 any decimals, 3 decimals below 2^53
  expect_identical(f(123456789012345, "32.10"), "123456789012345.0000000000")
  expect_identical(f(1234567890123456, "32.3"), "1234567890123456.000")
})

test_that("ROUNDE and ROUNDZ fail loud from |x/unit| = 2^49 as ROUND does", {
  # ROUND(507561523905906.125, 0.25) is 507561523905906 (not the nearest multiple)
  expect_error(sas_fn_round(507561523905906.125, 0.25), class = "sasonr_unsupported")
  expect_error(sas_fn_rounde(507561523905906.125, 0.25), class = "sasonr_unsupported")
  expect_error(sas_fn_roundz(507561523905906.125, 0.25), class = "sasonr_unsupported")
  expect_error(
    sas_run("data _null_; y = rounde(507561523905906.125, 0.25); run;"),
    class = "sasonr_unsupported"
  )
})
