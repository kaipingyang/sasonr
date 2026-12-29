# round_family() fast path (round_value1()) against round_values().

test_that("ROUND of one value matches the general path", {
  set.seed(20261212)
  mag <- 10^stats::runif(400, -300, 300)
  units <- c(1, 10, 100, 0.1, 0.01, 1e-5, 1e10)
  ties <- as.vector(outer(c(0.5, 1.5, 2.5, 7.5, 12345.5, 1e6 + 0.5), units))
  near <- c(2^49, 2^52, 2^49 + 1, 2^52 - 1, 2^52 + 2, 2^49 - 0.5)
  x <- c(
    mag,
    -mag[1:100],
    ties,
    -ties,
    as.vector(outer(near, units)),
    0,
    -0,
    5e-324,
    -5e-324,
    1e-310,
    -1e-310,
    2.2250738585072014e-308,
    1e300,
    -1e300,
    1.7976931348623157e308
  )
  n_fast <- 0L
  n_cmp <- 0L
  for (u in units) {
    for (v in x) {
      fast <- sasonr.functions:::round_value1(v, u)
      if (is.null(fast)) {
        next
      }
      n_fast <- n_fast + 1L
      gen <- tryCatch(sasonr.functions:::round_values(v, u, "round", "round"), error = function(e) {
        NULL
      })
      if (is.null(gen)) {
        # the general path fails loud: the fast path must decline
        fail(sprintf("fast path answered where the general path fails: x=%.17g unit=%g", v, u))
        next
      }
      n_cmp <- n_cmp + 1L
      if (!identical(fast, gen)) {
        fail(sprintf("x=%.17g unit=%g fast=%.17g general=%.17g", v, u, fast, gen))
      }
    }
  }
  expect_gt(n_fast, 1000L)
  expect_identical(n_fast, n_cmp)
  # the public entry point agrees too
  expect_identical(sasonr.functions:::round_family(2.5, 1, "round", "round"), 3)
})
