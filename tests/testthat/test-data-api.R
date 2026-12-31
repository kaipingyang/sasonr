# Data-level PROC functions: the same tables as the PROC step in sas_run().

api_d <- data.frame(grp = c("a", "a", "b"), x = c(1, 2, 4))
# the reference: the PROC step run by sas_run() on a session holding the same data
api_ref <- function(code) sas_run(code, session = sas_session(work = list(data = api_d)))

test_that("sas_proc_means() returns the table of the same PROC MEANS step", {
  res <- sas_proc_means(api_d, var = "x", class = "grp", stats = c("n", "mean"))
  r <- api_ref("proc means data=data n mean; class grp; var x; run;")
  m <- res$tables[[1]]
  expect_true(sasonr.ods::ods_table_is(m))
  expect_identical(as.data.frame(m), as.data.frame(r$ods@tables[[1]]))
  expect_identical(as.data.frame(m)$x_Mean, c(1.5, 4))
  # res@ods: the same values as the ODS OUTPUT data set
  s <- res@ods@output$Summary
  expect_identical(as.vector(s$x_Mean), c(1.5, 4))
})

test_that("BY groups give one data set, or one per BY group with MATCH_ALL", {
  b <- sas_proc_means(api_d, var = "x", by = "grp", stats = c("mean"))
  expect_true(S7::S7_inherits(b@ods, sasonr.ods::sas_ods))
  expect_length(b@ods@output, 1L)
  expect_length(sasonr:::proc_ods_data(b, match_all = TRUE), 2L)
})

test_that("sas_proc_tabulate() and sas_proc_transpose()", {
  t <- sas_proc_tabulate(
    api_d,
    class = grp,
    var = x,
    table = sas_tabulate_table("grp all, x*(n sum)")
  )@ods@output$Table
  r <- api_ref(
    "ods output Table=t; proc tabulate data=data; class grp; var x; table grp all, x*(n sum); run;"
  )
  expect_identical(
    as.data.frame(lapply(t, as.vector)),
    as.data.frame(lapply(r$work$t, as.vector))
  )
  tr <- sas_proc_transpose(api_d, out = "t", var = x)@out[[1]]
  expect_identical(as.vector(tr$COL3), 4)
})

test_that("sas_log() and sas_ods_html() take the result", {
  m <- sas_proc_means(api_d, var = "x")
  expect_s3_class(sas_log(m), "sasonr_log")
  expect_length(sas_log(m), 0L)
  expect_match(sas_ods_html(m), "<table", fixed = TRUE)
  expect_error(sas_log(m@ods), class = "sasonr_error")
  # the WARNINGs of the computation are its log
  t <- sas_proc_tabulate(api_d, class = grp, table = sas_tabulate_table("grp*grp"))
  expect_match(as.character(sas_log(t)), "crossed with itself", fixed = TRUE)
  # (a class crossed with itself has no Table data set)
  expect_error(t@ods@output, class = "sasonr_unsupported")
})

test_that("arguments are checked", {
  expect_error(sas_proc_means(api_d, var = "x; run; data y"), class = "sasonr_error")
  expect_error(sas_proc_means(list(x = 1), var = "x"), class = "sasonr_error")
  expect_error(
    sas_proc_tabulate(api_d, table = sas_tabulate_table(c("a", "b"))),
    class = "sasonr_error"
  )
})

# The ODS tables of a PROC FREQ procedure result (the computed tables behind
# the listing and the HTML view; strict mode gates them as `res@ods` does):
# one table, or a list of them.
api_freq <- function(df, ...) {
  res <- sas_proc_freq(df, ...)
  suppressWarnings(sasonr:::freq_tables_gate(res$tables))
  tbs <- structure(res$tables, class = "sasonr_ods_list")
  if (length(tbs) == 1L) tbs[[1]] else tbs
}

test_that("res@ods of a PROC FREQ result returns the OneWayFreqs ODS data set", {
  d <- data.frame(g = c("a", "a", "b"))
  res <- sas_proc_freq(d, tables = sas_freq_tables("g"))
  ods <- res@ods@output
  expect_named(ods, "OneWayFreqs")
  expect_identical(ods$OneWayFreqs, tibble::as_tibble(res))
})

test_that("sas_proc_freq() gives the OneWayFreqs table of the program", {
  d <- data.frame(g = c("a", "a", "b", NA), w = c(1, 2, 3, 4))
  tb <- api_freq(d, tables = sas_freq_tables("g"))
  expect_true(sasonr.ods::ods_table_is(tb))
  expect_identical(sasonr.ods::ods_table_get(tb, "name"), "OneWayFreqs")
  expect_identical(sasonr.ods::ods_table_get(tb, "path"), "Freq.Table1.OneWayFreqs")
  expect_equal(sasonr.ods::ods_table_data(tb)$Frequency, c(2, 1))
  expect_equal(sasonr.ods::ods_table_data(tb)$CumPercent, c(200 / 3, 100))
  r <- sas_run(
    "data d; input g $ w; datalines;\na 1\na 2\nb 3\n. 4\n;\nrun;\nproc freq data=d; tables g; run;"
  )
  expect_equal(as.data.frame(r$ods@tables[[1]])[-1], as.data.frame(tb)[-1])
  tw <- api_freq(d, tables = sas_freq_tables("g"), weight = w)
  expect_equal(sasonr.ods::ods_table_data(tw)$Frequency, c(3, 3))
  two <- api_freq(d, tables = sas_freq_tables("g w"))
  expect_s3_class(two, "sasonr_ods_list")
  expect_identical(
    vapply(two, function(tb) sasonr.ods::ods_table_get(tb, "path"), ""),
    c("Freq.Table1.OneWayFreqs", "Freq.Table2.OneWayFreqs")
  )
})

test_that("sas_proc_freq() gives the ODS tables; output without an ODS table yet fails loud", {
  d <- data.frame(g = c("a", "a", "b"), h = c("x", "y", "y"), k = c("u", "u", "v"))
  ct <- api_freq(d, tables = sas_freq_tables("g*h"))
  expect_identical(sasonr.ods::ods_table_get(ct, "name"), "CrossTabFreqs")
  expect_identical(
    sasonr.ods::ods_table_data(ct)[["_TYPE_"]],
    c("11", "11", "10", "11", "11", "10", "01", "01", "00")
  )
  expect_equal(sasonr.ods::ods_table_data(ct)$Frequency, c(1, 1, 2, 0, 1, 1, 1, 2, 3))
  # the statistics tables at full precision are outside the strict registry
  expect_error(
    api_freq(d, tables = sas_freq_tables("g*h / chisq fisher")),
    class = "sasonr_strict_error"
  )
  withr::local_options(sasonr.strict = FALSE)
  st <- api_freq(d, tables = sas_freq_tables("g*h / chisq fisher"))
  expect_identical(
    vapply(st, function(tb) sasonr.ods::ods_table_get(tb, "name"), ""),
    c("CrossTabFreqs", "ChiSq", "FishersExact")
  )
  expect_identical(sasonr.ods::ods_table_data(st[[2]])$Statistic[1], "Chi-Square")
  expect_identical(
    sasonr.ods::ods_table_data(st[[3]])$Name,
    c("FISHER_F", "XPL_FISH", "XPR_FISH", "XPT_FISH", "XP2_FISH")
  )
  expect_identical(
    vapply(
      api_freq(d, tables = sas_freq_tables("g*h*k")),
      function(tb) sasonr.ods::ods_table_get(tb, "name"),
      ""
    ),
    c("CrossTabFreqs", "CrossTabFreqs")
  )
  expect_identical(attr(api_freq(d, tables = sas_freq_tables("g*h / list")), "name"), "List")
  expect_identical(
    attr(api_freq(d, tables = sas_freq_tables("g*h / relrisk"))[[2]], "name"),
    "RelativeRisks"
  )
  expect_identical(
    vapply(api_freq(d, tables = sas_freq_tables("g / chisq")), attr, "", "name"),
    c("OneWayFreqs", "OneWayChiSq")
  )
  expect_identical(
    vapply(api_freq(d, tables = sas_freq_tables("g / binomial")), attr, "", "name"),
    c("OneWayFreqs", "Binomial", "BinomialCLs", "BinomialTest")
  )
  expect_identical(
    vapply(api_freq(d, tables = sas_freq_tables("g / binomial chisq")), attr, "", "name"),
    c("OneWayFreqs", "OneWayChiSq", "Binomial", "BinomialCLs", "BinomialTest")
  )
  expect_identical(
    attr(
      api_freq(d, tables = sas_freq_tables("g"), options = sas_freq_options(nlevels = TRUE))[[1]],
      "name"
    ),
    "NLevels"
  )
  expect_match(
    sas_ods_html(sas_proc_freq(d, tables = sas_freq_tables("g*h"))),
    "Table\u00a0of\u00a0g\u00a0by\u00a0h",
    fixed = TRUE
  )
  expect_match(
    sas_ods_html(sas_proc_freq(d, tables = sas_freq_tables("g / binomial"))),
    "Test of H0: Proportion = 0.5",
    fixed = TRUE
  )
  d2 <- data.frame(g = c("a", "a", "b", "b", "a", "b"), h = c("x", "y", "x", "y", "x", "y"))
  expect_match(
    sas_ods_html(sas_proc_freq(d2, tables = sas_freq_tables("g*h / relrisk(cl=wald)"))),
    "Relative Risk =",
    fixed = TRUE
  )
  # the exact chi-square tests are listing lines only: the result has them in
  # its listing, and its tables fail loud instead of leaving them out
  exc <- sas_proc_freq(d2, tables = sas_freq_tables("g*h / chisq"), exact = sas_freq_exact(chisq))
  expect_true(any(grepl("Pearson Chi-Square Test", sas_ods_listing(exc), fixed = TRUE)))
  expect_error(exc@ods@output, class = "sasonr_unsupported")
  expect_error(tibble::as_tibble(exc), class = "sasonr_unsupported")
  expect_error(sas_ods_html(exc), class = "sasonr_unsupported")
  withr::local_options(sasonr.print = "html")
  expect_identical(capture.output(print(exc)), format(exc))
})

test_that("sas_ods_html() fails loud on PROC COMPARE and PROC FREQ output instead of leaving it out", {
  r <- sas_run(
    "data a; input g $ x; datalines;\na 1\nb 2\n;\nrun;\nproc means data=a; var x; run;\nproc compare base=a compare=a; run;"
  )
  expect_error(
    sas_ods_html(r),
    "the HTML output of PROC COMPARE \\(SAS line 7\\)",
    class = "sasonr_unsupported"
  )
  # FREQ tables without a supported HTML view
  r3 <- sas_run(
    "data a; input s $ g $ h $; datalines;\n1 a x\n1 b y\n2 a y\n;\nrun;\nproc freq data=a; tables s*g*h / chisq; run;"
  )
  expect_match(sas_ods_html(r3), "Controlling for s=1", fixed = TRUE)
  r4 <- sas_run(
    "data a; input g $ h $; datalines;\na x\nb y\na y\nb x\n;\nrun;\nproc freq data=a; tables g / binomial; exact binomial; run;"
  )
  expect_error(sas_ods_html(r4), "binomial test", class = "sasonr_unsupported")
  r2 <- sas_run(
    "data a; x = 1; run;\nods html close;\nproc print data=a; run;\nods html;\nproc means data=a; var x; run;"
  )
  expect_match(sas_ods_html(r2), "sas-table|<table", all = FALSE)
})

test_that("the multiway CMH summary is CMH, CommonRelRisks and BreslowDayTest tables", {
  # the statistic tables reach $ods at full precision only with strict mode off
  withr::local_options(sasonr.strict = FALSE)
  r <- suppressWarnings(sas_run(paste0(
    "data a; input s $ g $ h $ n; datalines;\n",
    "1 a x 3\n1 a y 5\n1 b x 7\n1 b y 2\n2 a x 4\n2 a y 4\n2 b x 6\n2 b y 1\n;\nrun;\n",
    "proc freq data=a; weight n; tables s*g*h / cmh; run;"
  )))
  expect_true(any(grepl("Breslow-Day", r$listing, fixed = TRUE)))
  nm <- vapply(r$ods@tables, function(tb) sasonr.ods::ods_table_get(tb, "name"), "")
  expect_identical(
    nm,
    c("CrossTabFreqs", "CrossTabFreqs", "CMH", "CommonRelRisks", "BreslowDayTest")
  )
  expect_identical(
    sasonr.ods::ods_table_data(r$ods@tables[[4]])$Method,
    rep(c("Mantel-Haenszel", "Logit"), 3L)
  )
})

test_that("TABLES / NOPRINT keeps the statistics and drops the frequency table", {
  prog <- "data a; input g $ h $; datalines;\na x\na y\nb y\nb y\n;\nrun;\nproc freq data=a; tables g*h / chisq noprint; run;"
  r <- sas_run(prog)
  # strict mode (the default) leaves the statistic tables without full-precision support out of $ods
  expect_identical(r$ods_left_out, c("ChiSq", "FishersExact"))
  expect_identical(length(attr(r$ods, "sasonr_left_out") %||% character()), 0L)
  r0 <- withr::with_options(list(sasonr.strict = FALSE), suppressWarnings(sas_run(prog)))
  expect_identical(
    vapply(r0$ods@tables, function(tb) sasonr.ods::ods_table_get(tb, "name"), ""),
    c("ChiSq", "FishersExact")
  )
  expect_false(any(
    grepl("Table of g by h", r$listing, fixed = TRUE) &
      !grepl("Statistics", r$listing, fixed = TRUE)
  ))
  withr::local_options(sasonr.step_notes = TRUE)
  r2 <- sas_run(sub("chisq noprint", "noprint", prog, fixed = TRUE))
  expect_length(r2$listing, 0L)
  expect_true(any(grepl(
    "no valid requests for displayed output",
    as.character(sas_log(r2)),
    fixed = TRUE
  )))
  expect_false(any(grepl("observations read", as.character(sas_log(r2)), fixed = TRUE)))
})

test_that("sas_proc_means() gives the program's table", {
  df <- data.frame(arm = c("A", "A", "B", "B"), aval = c(10.2, 11.8, 10.9, NA))
  m <- tibble::as_tibble(sas_proc_means(df, stats = c(n, mean, std), class = arm, var = aval))
  r <- sas_run(
    "data t; input arm $ aval; datalines;\nA 10.2\nA 11.8\nB 10.9\nB .\n;\nrun;\nods output Summary = s; proc means data=t n mean std; class arm; var aval; run;"
  )
  expect_identical(as.vector(m$aval_Mean), r$work$s$aval_Mean)
  expect_identical(as.vector(m$aval_StdDev), r$work$s$aval_StdDev)
  s <- tibble::as_tibble(sas_proc_summary(
    df,
    options = sas_means_options(print = TRUE),
    var = aval
  ))
  expect_identical(as.vector(s$aval_N), 3)
  expect_error(sas_proc_means(df, data = "t", var = aval), class = "sasonr_error")
})
