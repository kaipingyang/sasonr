# ROUND family, INT/FLOOR/CEIL and w.d-type formats: values and display.

hex <- function(x) {
  toupper(paste(as.character(writeBin(x, raw(), size = 8L, endian = "big")), collapse = ""))
}

test_that("ROUND returns the double nearest to the decimal multiple", {
  expect_identical(sas_fn_round(0.1 + 0.2, 0.1), 0.3)
  expect_identical(sas_fn_round(0.1 + 0.2, 1e-9), 0.3)
  expect_identical(sas_fn_round(2.675, 0.01), 2.68)
  expect_identical(sas_fn_round(-2.5), -3)
  expect_identical(sas_fn_round(10 / 3, 1 / 3), 10 / 3)
  expect_identical(sas_fn_round(1e20, 0.1), 1e20)
})

test_that("ROUND fuzz: about 1e-12 relative below a half, capped at 2e-6 in units", {
  expect_identical(sas_fn_round(2.5 - 1e-13), 3)
  expect_identical(sas_fn_round(0.5 - 2^-30), 0) # far outside the window
  expect_identical(sas_fn_round(1000000000.5 - 2^-24), 1000000001) # 6e-8 below: inside
})

test_that("ROUND signs: a negative value rounding to zero gives -0, -0 gives +0", {
  expect_identical(hex(sas_fn_round(-0.05)), "8000000000000000")
  expect_identical(hex(sas_fn_round(-0)), "0000000000000000")
  # a number below the smallest normal number (only HEX16. stores one) fails loud
  expect_error(sas_fn_round(-5e-324), class = "sasonr_unsupported")
  expect_true(is.na(sas_fn_round(sas_missing(".A"))))
})

test_that("a subnormal rounding unit fails loud", {
  # 2.3e-308 is normal, 2.2e-308 is subnormal
  expect_identical(sas_fn_round(1, 2.3e-308), 1)
  expect_error(sas_fn_round(1, 2.2e-308), class = "sasonr_unsupported")
})

test_that("a subnormal literal is a syntax error", {
  expect_error(sas_run("data a; x = 1e-310; run;"), class = "sasonr_syntax_error")
})

test_that("ROUND fails loud where the result is not determined", {
  # floor(fl(fl(|q| + 0.5) + min(1E-12 |q|, 1E-6)))
  expect_identical(sas_fn_round(1267.7744999989193, 0.001), 1267.774)
  expect_identical(sas_fn_round(0.03499999999996535, 0.01), 0.04) # 0.99E-12 |q| below the half point: up
  expect_identical(sas_fn_round(-0.034999999999964386, 0.01), -0.03) # 1.02E-12 |q| below: down
  expect_error(sas_fn_round(507561523905906.125, 0.25), class = "sasonr_unsupported") # |x/unit| >= 2^49
  expect_error(sas_fn_round(1e15 + 0.5, 0.2), class = "sasonr_unsupported")
})

test_that("ROUNDE and ROUNDZ tie to even; ROUNDZ has no fuzz", {
  expect_identical(sas_fn_rounde(0.15, 0.1), 0.2)
  expect_identical(sas_fn_rounde(0.25, 0.1), 0.2)
  expect_identical(sas_fn_rounde(2.5 - 1e-13), 2)
  expect_identical(sas_fn_roundz(2.5), 2)
  expect_identical(sas_fn_roundz(0.35, 0.1), 0.3)
  expect_identical(sas_fn_roundz(2.675, 0.01), 2.68)
})

test_that("INT/FLOOR/CEIL: absolute fuzz 1.5e-12; signs of zero", {
  expect_identical(sas_fn_int(1 - 1e-12), 1)
  expect_identical(sas_fn_floor(2 - 2e-12), 1)
  expect_identical(sas_fn_floor(-1e-13), 0)
  expect_identical(hex(sas_fn_ceil(1e-13)), "8000000000000000")
  expect_identical(hex(sas_fn_int(0)), "8000000000000000")
  expect_identical(hex(sas_fn_floor(-0)), "0000000000000000")
  expect_error(sas_fn_floorz(-5e-324), class = "sasonr_unsupported")
  expect_identical(sas_fn_floorz(1 - 1e-15), 0)
  expect_identical(sas_fn_int(1e15), 1e15)
})

test_that("w.d: at or above the half point up, the double nearest to it up, 3 ulps below down", {
  f <- function(x, fmt) sas_fn_putn(x, fmt)
  expect_equal(f(1.005, "4.2"), "1.01")
  expect_equal(f(2.675, "8.2"), "    2.68")
  # 1.00: (1.0049999999999997 + 0.005) (1 + 2^-52) stays below 1.01
  expect_equal(f(1.0049999999999997, "4.2"), "1.00")
  expect_equal(f(1.0049999999999992, "4.2"), "1.00")
})

test_that("w.d: minus sign for negatives that round to zero, missing in the units column", {
  f <- function(x, fmt) sas_fn_putn(x, fmt)
  expect_equal(f(-0.05, "2."), "-0")
  expect_equal(f(-0.001, "8.2"), "   -0.00")
  expect_equal(f(NA_real_, "4.2"), " .  ")
  expect_equal(f(sas_missing(".A"), "8.2"), "     A  ")
  expect_equal(f(-0.05, "1."), "0")
})

test_that("narrow widths drop decimals, then use E notation", {
  f <- function(x, fmt) sas_fn_putn(x, fmt)
  expect_equal(f(-1.045, "4.2"), "-1.0")
  expect_equal(f(1234567.891, "6.2"), "1.23E6")
  expect_equal(f(123456789012.5, "6.2"), " 123E9")
  expect_equal(f(-12345.6789, "Z5."), "-12E3")
  expect_equal(f(1e10, "Z8.2"), "00001E10")
  expect_equal(f(1e12, "12."), "        1E12")
})

test_that("COMMA and DOLLAR drop separators and the dollar sign before decimals", {
  f <- function(x, fmt) sas_fn_putn(x, fmt)
  expect_equal(f(12345.6789, "COMMA10.2"), " 12,345.68")
  expect_equal(f(7890.715, "COMMA5.1"), " 7891")
  expect_equal(f(-99.95, "DOLLAR6.2"), "-99.95")
  expect_equal(f(1234567.891, "DOLLAR10.2"), "1234567.89")
})

test_that("PERCENT keeps three columns for the sign and percent sign", {
  f <- function(x, fmt) sas_fn_putn(x, fmt)
  expect_equal(f(99.95, "PERCENT8.1"), "  9995% ")
  expect_equal(f(-1.5, "PERCENT8.1"), "(150.0%)")
  expect_equal(f(9999.5, "PERCENT8.1"), "   1E6% ")
  expect_equal(f(NA_real_, "PERCENT8.1"), "    .   ")
})

test_that("BESTw.: -0 is 0, wide widths keep 15 digits, small widths fail loud", {
  f <- function(x, fmt) sas_fn_putn(x, fmt)
  expect_equal(f(-0, "BEST12."), "           0")
  expect_equal(trimws(f(2 / 3, "BEST32.")), "0.66666666666666")
  expect_equal(trimws(f(2 / 3, "BEST12.")), "0.6666666667")
  expect_equal(trimws(f(.Machine$double.xmax, "BEST32.")), "1.7976931348623E308")
  expect_error(f(0.05, "BEST3."), class = "sasonr_unsupported")
})

test_that("Ew.: positive values use the sign column for a decimal in E7.", {
  f <- function(x, fmt) sas_fn_putn(x, fmt)
  expect_equal(f(0.5, "E7."), "5.0E-01")
  expect_equal(f(-0.5, "E7."), "-5.E-01")
  expect_equal(f(0.125, "E8."), " 1.3E-01")
})

test_that("the exact decimal expansion is platform independent (UCRT printf is not exact beyond 17 digits)", {
  sig <- sasonr.functions:::exact_significant_digits
  expect_identical(sig(123456789012345)$digits, "123456789012345")
  expect_identical(sig(123456789012345)$ex, 14L)
  expect_identical(sig(2^-21)$digits, "476837158203125")
  expect_identical(sig(0.1)$digits, "1000000000000000055511151231257827021181583404541015625")
  expect_identical(sig(0.1)$ex, -1L)
})

test_that("ROUND with a unit near 1/7: 1/n within 14 ulp(n), k * unit from 15 ulp(n)", {
  hexd <- function(h) {
    readBin(
      as.raw(strtoi(substring(h, seq(1, 15, 2), seq(2, 16, 2)), 16L)),
      "double",
      size = 8L,
      endian = "big"
    )
  }
  x <- hexd("400921FB54442D18") # pi
  u <- function(tail) hexd(paste0("3FC24924924924", tail))
  r <- function(tail, xx = x) hex(sas_fn_round(xx, u(tail)))
  # 1/unit is 14, 13, 5, 0 and -12 ulp(7) from 7: k / 7
  for (tl in c("89", "8A", "8F", "92", "9A")) {
    expect_identical(r(tl), "4009249249249249")
  }
  # 15 ulp and more: the double nearest to 22 * unit
  expect_identical(r("85"), "4009249249249237")
  expect_identical(r("85", -x), "C009249249249237")
  expect_identical(r("80"), "4009249249249230")
  expect_identical(r("88"), "400924924924923B")
  expect_identical(r("9C"), "4009249249249256")
  expect_identical(r("A8"), "4009249249249267")
  # 1/unit 10 ulp(4) from 4 is within 14 ulp but beyond 8 eps relative: not supported
  expect_error(sas_fn_round(1, 1 / (4 + 10 * 2^-50)), class = "sasonr_unsupported")
  expect_identical(sas_fn_round(1, 1 / (4 + 4 * 2^-50)), 1)
})
