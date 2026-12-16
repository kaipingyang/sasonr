# Vectorised character and date functions: infinite arguments and COMPARE's
# bytes and blanks (fixed expectations).

test_that("INTNX and INTCK treat infinite arguments as invalid", {
  data_errors <- function(r) {
    all(vapply(r$conds, function(c) "sasonr_data_error" %in% c$class, TRUE))
  }
  r <- fn_capture(sas_fn_intnx("month", c(0, Inf, -Inf, 0), c(1, 1, 1, Inf)))
  expect_identical(r$value, c(31, NA, NA, NA))
  expect_true(length(r$conds) > 0 && data_errors(r))
  r <- fn_capture(sas_fn_intck("month", c(0, Inf), c(Inf, 40)))
  expect_identical(r$value, c(NA_real_, NA_real_))
  expect_true(length(r$conds) > 0 && data_errors(r))
  w <- tryCatch(sas_fn_intnx("month", Inf, 1), warning = function(w) conditionMessage(w))
  expect_identical(w, "NOTE: Invalid argument to function INTNX('month',.,1).")
})

test_that("COMPARE fails loud on control characters", {
  compare <- fn_layer_impl[["compare"]]
  for (v in list(
    c("a\t", "a\t "),
    c("\t", "\t\t"),
    c("a", "a\001"),
    c("x\n", "x"),
    c("a\177", "a")
  )) {
    expect_error(compare(v[1], v[2]), class = "sasonr_unsupported")
    expect_error(compare(c("ab", v[1]), v[2], "i"), class = "sasonr_unsupported")
  }
  expect_error(sas_fn_compare("a\t", "a\t "), class = "sasonr_unsupported")
})

test_that("COMPARE pads with blanks and compares bytes", {
  compare <- fn_layer_impl[["compare"]]
  # a backslash is one character (trailing blanks are ignored)
  expect_identical(compare(c("a\\b", "a\\b", "a\\b"), c("a\\b  ", "a\\c", "a\\")), c(0, -3, 3))
  # values outside ASCII: byte positions, bytes compared as unsigned values;
  # the I modifier folds ASCII letters only
  expect_identical(compare("a\u00e9", "a\u00e8"), 3)
  expect_identical(compare("\u00e9", "e"), 1)
  expect_identical(compare("e", "\u00e9"), -1)
  expect_identical(compare(c("\u00c9x", "\u00e9X"), c("\u00e9x", "\u00e9x"), "i"), c(-2, 0))
  expect_identical(compare("ab\u00e9  ", "ab\u00e9"), 0)
  expect_identical(compare(c("A", "b"), c("a", "B"), "i"), c(0, 0))
})
