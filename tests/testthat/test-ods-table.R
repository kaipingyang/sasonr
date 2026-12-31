test_that("r$ods holds the MEANS Summary tables in output order", {
  r <- sas_run(
    "data a; input grp $ x; datalines;
a 1
a 2
b 3
;
run;
proc means data=a; class grp; var x; run;
proc means data=a noprint; var x; output out=o mean=m; run;
proc means data=a mean; by grp; var x; run;"
  )
  expect_identical(r$status, "ok")
  expect_length(r$ods@tables, 3L)
  expect_identical(
    vapply(r$ods@tables, function(tb) sasonr.ods::ods_table_get(tb, "path"), ""),
    c("Means.Summary", "Means.ByGroup1.Summary", "Means.ByGroup2.Summary")
  )
  t1 <- r$ods@tables[[1]]
  expect_identical(
    names(sasonr.ods::ods_table_data(t1)),
    c("grp", "NObs", "x_N", "x_Mean", "x_StdDev", "x_Min", "x_Max")
  )
  expect_identical(sasonr.ods::ods_table_data(t1)$x_Mean, c(1.5, 3))
  expect_identical(sasonr.ods::ods_table_get(r$ods@tables[[3]], "by")$text, "grp=b")
  expect_identical(trimws(sasonr:::render_listing(t1, 132L)[1]), "Analysis Variable : x")
})

test_that("ODS TRACE ON writes the Output Added lines of MEANS and PRINT tables", {
  r <- sas_run(
    "data a; x = 1; run; ods trace on; proc means data=a; run; proc print data=a; run; ods trace off;"
  )
  m <- as.character(sas_log(r, echo = FALSE))
  k <- which(m == "Output Added:")
  expect_length(k, 2L)
  expect_identical(
    m[k[1] + 1:5],
    c(
      "-------------",
      "Name:       Summary",
      "Label:      Summary statistics",
      "Template:   base.summary",
      "Path:       Means.Summary"
    )
  )
  expect_identical(m[k[2] + 3:4], c("Label:      Data Set WORK.A", "Data Name:  ProcPrintTable"))
  expect_error(
    sas_run("data a; x = 1; run; ods trace on; proc freq data=a; tables x; run;"),
    class = "sasonr_unsupported"
  )
})
