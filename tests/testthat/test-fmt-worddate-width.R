# WORDDATE and WORDDATX in narrow widths (fixed expectations).

fw <- function(x, f) sas_format(x, sas_fmt_text(f))

test_that("WORDDATE writes the month names in narrow widths", {
  expect_identical(fw(0, "worddate3."), "Jan")
  expect_identical(fw(-0.5, "worddate5."), "  Dec")
  expect_identical(fw(742000, "worddate5."), "  Jul")
  expect_identical(fw(23450, "worddate10."), "     March")
})

test_that("12 and 14 columns write the abbreviated date", {
  expect_identical(fw(742000, "worddate14."), "  Jul 12, 3991")
  expect_identical(fw(0, "worddate14."), "   Jan 1, 1960")
  expect_identical(fw(742000, "worddatx12."), " 12 Jul 3991")
  expect_identical(fw(0, "worddatx14."), "    1 Jan 1960")
  expect_identical(fw(23450, "worddatx3."), "Mar")
  expect_identical(fw(23450, "worddate."), "    March 15, 2024")
})

test_that("the other narrow widths fail loud", {
  expect_error(fw(0, "worddate7."), class = "sasonr_unsupported")
  expect_error(fw(742000, "worddate16."), class = "sasonr_unsupported")
  expect_error(fw(0, "worddatx15."), class = "sasonr_unsupported")
  expect_error(fw(0, "worddate13."), class = "sasonr_unsupported")
  expect_error(fw(0, "worddatx17."), class = "sasonr_unsupported")
  expect_error(fw(0, "worddate2."), class = "sasonr_unsupported")
  expect_error(fw(0, "worddatx5."), class = "sasonr_unsupported")
})
