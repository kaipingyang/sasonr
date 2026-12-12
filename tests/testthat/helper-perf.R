# Performance tests (linearity ratios, scale guards, timing checks) run only on
# request: SASONR_PERF_TESTS=true. Correctness tests never call this.
skip_if_not_perf <- function() {
  testthat::skip_on_cran()
  testthat::skip_if_not(
    identical(Sys.getenv("SASONR_PERF_TESTS"), "true"),
    "performance tests run only with SASONR_PERF_TESTS=true"
  )
}
