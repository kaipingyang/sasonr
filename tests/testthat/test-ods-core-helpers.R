# Tests moved with log_wrap and html_center from sasonr.ods test-ods-text-helpers.R.

test_that("log_wrap wraps at explicit line size with indent", {
  lines <- log_wrap("alpha beta gamma delta", indent = 4L, ls = 12L)
  expect_identical(lines, c("alpha beta", "    gamma", "    delta"))
  expect_identical(log_wrap("short one", indent = 2L, ls = 80L), "short one")
})

test_that("html_center reads the center and center_set flags from options", {
  expect_true(html_center(list()))
  expect_true(html_center(list(center = FALSE)))
  expect_false(html_center(list(center_set = TRUE, center = FALSE)))
  expect_true(html_center(list(center_set = TRUE, center = TRUE)))
})
