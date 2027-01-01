# Performance tier (run with SASONR_PERF_TESTS=true): per-submission ODS results
# collected and joined into a sas_ods value scale linearly (50 against 200).

test_that("per-submission ODS results assemble linearly without a session store (50 vs 200)", {
  skip_if_not_perf()
  run_n <- function(n) {
    s <- sas_session(work = list(a = data.frame(x = c(1, 2, 3))))
    chunks <- vector("list", n)
    el <- system.time(
      for (i in seq_len(n)) {
        r <- sas_run("proc means data=a mean; var x; run;", session = s)
        chunks[[i]] <- r$ods@tables
      }
    )[["elapsed"]]
    tabs <- if (length(chunks)) do.call(c, chunks) else list()
    val <- sas_ods(tabs)
    nt <- length(val@tables)
    list(elapsed = el, n = nt, s = s, val = val)
  }
  run_n(5)
  r50 <- run_n(50)
  r200 <- run_n(200)
  on.exit(sas_session_close(r50$s), add = TRUE)
  on.exit(sas_session_close(r200$s), add = TRUE)
  expect_equal(r50$n, 50L)
  expect_equal(r200$n, 200L)
  expect_length(r50$val@tables, 50L)
  expect_length(r200$val@tables, 200L)
  expect_true(S7::S7_inherits(r200$val, sas_ods))
  expect_false("ods" %in% names(r200$s))
  expect_false("ods_append" %in% names(r200$s))
  ratio <- r200$elapsed / max(r50$elapsed, 0.01)
  cat(sprintf(
    "per-submission ODS result assembly linearity 50 vs 200: t50=%.3f t200=%.3f ratio=%.2f\n",
    r50$elapsed,
    r200$elapsed,
    ratio
  ))
  expect_lt(ratio, 8)
})
