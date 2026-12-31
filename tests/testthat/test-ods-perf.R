# Performance tier (run with SASONR_PERF_TESTS=true): session `s$ods` append
# is linear in the number of submissions (50 against 200).

test_that("appending ODS tables over submissions is linear (50 vs 200)", {
  skip_if_not_perf()
  run_n <- function(n) {
    s <- sas_session(work = list(a = data.frame(x = c(1, 2, 3))))
    el <- system.time(
      for (i in seq_len(n)) {
        sas_run("proc means data=a mean; var x; run;", session = s)
      }
    )[["elapsed"]]
    # read once after the submissions (cached until more tables arrive)
    nt <- length(s$ods@tables)
    list(elapsed = el, n = nt, s = s)
  }
  run_n(5)
  r50 <- run_n(50)
  r200 <- run_n(200)
  on.exit(sas_session_close(r50$s), add = TRUE)
  on.exit(sas_session_close(r200$s), add = TRUE)
  expect_equal(r50$n, 50L)
  expect_equal(r200$n, 200L)
  ratio <- r200$elapsed / max(r50$elapsed, 0.01)
  cat(sprintf(
    "s$ods linearity 50 vs 200: t50=%.3f t200=%.3f ratio=%.2f\n",
    r50$elapsed,
    r200$elapsed,
    ratio
  ))
  expect_lt(ratio, 8)
})
