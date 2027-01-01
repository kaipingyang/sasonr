# Tests moved with html_center from sasonr.ods test-ods-text-helpers.R.

test_that("html_center reads the center and center_set flags from options", {
  expect_true(html_center(list()))
  expect_true(html_center(list(center = FALSE)))
  expect_false(html_center(list(center_set = TRUE, center = FALSE)))
  expect_true(html_center(list(center_set = TRUE, center = TRUE)))
})
