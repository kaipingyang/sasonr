# The display rounding of one value (display_round_1()) gives the text of the
# vector path for every value it takes.

test_that("display rounding of one value matches the vector path", {
  set.seed(20261205)
  mag <- 10^stats::runif(1000, -12, 15)
  v <- c(
    mag * sample(c(-1, 1), 1000, TRUE),
    0,
    -0,
    1,
    -1,
    0.5,
    0.05,
    0.005,
    0.95,
    0.995,
    9.995,
    99.995,
    0.125,
    2.675,
    1e15 - 0.5,
    999999999999999,
    123456789012.345,
    1e-5,
    4.76837158203125e-7,
    round(stats::runif(200, -1000, 1000), 3),
    1:50 + 0.5
  )
  for (d in 0:14) {
    vec <- display_round_v(c(v, NA), d)
    one <- vapply(v, function(x) display_round_1(x, d) %||% NA_character_, "")
    has <- !is.na(one)
    expect_identical(one[has], vec$text[seq_along(v)][has], label = paste("d =", d))
    expect_true(all(is.na(vec$err[seq_along(v)][has])))
    # values the fast path leaves to the vector path
    expect_true(all(abs(v[!has]) >= 1e15))
    fx <- vapply(v[has], display_fixed, "", d = d)
    expect_identical(fx, display_fixed_v(v[has], d)$text, label = paste("display_fixed d =", d))
  }
  expect_null(display_round_1(NA_real_, 2L))
  expect_null(display_round_1(Inf, 2L))
  expect_identical(display_fixed(-0.004, 2L), "-0.00")
  expect_identical(display_fixed(2.675, 2L), display_fixed_v(c(2.675, 1), 2L)$text[1])
})
