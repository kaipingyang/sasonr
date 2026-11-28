test_that("sas_freq_tables() checks the TABLES request", {
  t <- sas_freq_tables("arm * sex / chisq nocum")
  expect_s3_class(t, "sas_freq_tables")
  expect_s3_class(t, "sas_stmt_text")
  expect_identical(unclass(t), "arm * sex / chisq nocum")
  expect_error(sas_freq_tables(""), class = "sasonr_error")
  expect_error(sas_freq_tables("a * / b"))
})

test_that("sas_freq_exact() takes the test names", {
  e <- sas_freq_exact(fisher, chisq)
  expect_identical(unclass(e), "fisher chisq")
  expect_identical(unclass(sas_freq_exact("binomial")), "binomial")
  expect_error(sas_freq_exact(notatest), class = "sasonr_error")
  expect_error(sas_freq_exact(), class = "sasonr_error")
})

test_that("sas_proc_freq() runs the step from R arguments", {
  s <- sas_session(work = list(d = data.frame(arm = c("a", "a", "b", "b"), sex = c("f", "m", "f", "f"))))
  s <- sas_proc_freq(s, data = "d", tables = sas_freq_tables("arm"))
  expect_identical(length(sas_listing(s)) > 0L, TRUE)
  # the same step as a program
  s2 <- sas_run("data d; input arm $; datalines;\na\na\nb\n;\nrun;\nproc freq data=d; tables arm; run;")
  expect_identical(length(s2$listing) > 0L, TRUE)
})

test_that("sas_freq_df() keeps its arguments and takes the PROC FREQ switches", {
  d <- data.frame(g = c("a", "a", "b"), x = c(1, 2, 3))
  expect_s3_class(sas_freq_df(d, tables = sas_freq_tables("g")), "sasonr_ods_table")
  expect_error(sas_freq_df(d, tables = 1), class = "sasonr_error")
  expect_error(sas_freq_df(d, tables = "g", weight = c("x", "g")), class = "sasonr_error")
})

test_that("sas_proc_univariate() runs the step from R arguments", {
  s <- sas_session(work = list(d = data.frame(x = c(1, 2, 3, 4))))
  s <- sas_proc_univariate(s, data = "d", var = c(x))
  expect_identical(length(sas_listing(s)) > 0L, TRUE)
})

test_that("sas_univariate_df() is the data level of PROC UNIVARIATE", {
  tb <- sas_univariate_df(data.frame(x = c(1, 2, 3)), var = c(x))
  expect_true(inherits(tb, "sasonr_ods_table") || inherits(tb, "sasonr_ods_list"))
})

test_that("the OUTPUT statement keeps its text when sas_stats_output() cannot hold it", {
  # PCTLPTS= and PCTLPRE= are not part of sas_stats_output(): the step must run
  # as its SAS text, not as a call that silently loses them
  code <- paste(
    "data d; input a; datalines;", "1", "2", "3", "4", ";", "run;",
    "proc univariate data=d noprint; var a; output out=o pctlpts=25 50 pctlpre=p_; run;",
    "proc print data=o; run;", sep = "\n")
  r <- tryCatch(sas_run(code), error = function(e) e)
  expect_false(inherits(r, "error"), info = if (inherits(r, "error")) conditionMessage(r) else "")
})
