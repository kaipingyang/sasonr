# Linearity of the PROC REPORT / PROC PRINT renderers (performance tier: run
# with SASONR_PERF_TESTS=true): 4 times the rows take far less than 16 times
# the time.

perf_render_data <- function(n) {
  data.frame(
    ord = rep(seq_len(5L), length.out = n),
    pt = sprintf("Term %05d", seq_len(n)),
    c1 = sprintf("%d (%.1f)", seq_len(n) %% 97L, (seq_len(n) %% 13L) * 7.5),
    c2 = sprintf("%d (%.1f)", seq_len(n) %% 89L, (seq_len(n) %% 11L) * 8.5),
    n1 = (seq_len(n) %% 1000L) / 8,
    stringsAsFactors = FALSE
  )
}

perf_render_ratio <- function(code, small = 250L, large = 1000L) {
  t_of <- function(n) {
    df <- perf_render_data(n)
    system.time(
      for (i in 1:3) {
        sas_run(code, work = list(have = df))
      }
    )[["elapsed"]]
  }
  t_of(50L)
  t_of(large) / max(t_of(small), 0.01)
}

test_that("PROC REPORT listing renders 1000 rows in about 4 times 250", {
  skip_if_not_perf()
  report <- function(ps) {
    paste0(
      "options ls=132 ps=",
      ps,
      " nocenter; title1 'T'; footnote1 'F';\n",
      "proc report data=have nowd headline headskip;\n",
      "column ord pt c1 c2 n1;\n",
      "define ord / order; define pt / display width=12 flow;\n",
      "define c1 / display width=10 center; define c2 / display width=10;\n",
      "define n1 / analysis sum format=8.2;\n",
      "break after ord / skip;\nrun;\n"
    )
  }
  expect_lt(perf_render_ratio(report("60")), 8)
  expect_lt(perf_render_ratio(report("max")), 8)
})

test_that("PROC PRINT listing and ODS RTF render 1000 rows in about 4 times 250", {
  skip_if_not_perf()
  print_step <- "proc print data=have noobs; var pt c1 c2 n1; run;\n"
  expect_lt(perf_render_ratio(paste0("options ls=132 ps=max nocenter;\n", print_step)), 8)
  rtf <- withr::local_tempfile(fileext = ".rtf")
  expect_lt(
    perf_render_ratio(paste0(
      "ods listing close; ods rtf file='",
      rtf,
      "';\n",
      print_step,
      "ods rtf close;\n"
    )),
    8
  )
})
