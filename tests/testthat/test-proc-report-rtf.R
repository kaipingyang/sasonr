# PROC REPORT in ODS RTF: the table through the render model and the RTF
# frame (layout_report_rtf(), rtf_report_table()).

report_rtf_doc <- function(body, data = NULL) {
  d <- withr::local_tempdir(.local_envir = parent.frame())
  withr::local_dir(d, .local_envir = parent.frame())
  dir.create("rtf")
  sas_run(paste0(
    "options nocenter ps=60;\n",
    data %||%
      "data t; length g $1 s $2; input g $ s $ x; datalines;\nb s1 3\na s2 2\na s1 1\nb s2 4\n;\nrun;\n",
    "ods listing close;\nods rtf file=\"rtf/out.rtf\";\n",
    body,
    "\nods rtf close;"
  ))
  readLines("rtf/out.rtf")
}

rtf_pars <- function(x) grep("^\\\\pard\\\\plain\\\\intbl", x, value = TRUE)

test_that("DISPLAY columns: a heading row, values left or right, no merges", {
  x <- report_rtf_doc("proc report data=t nowd; column g s x; define x / display; run;")
  p <- rtf_pars(x)
  expect_identical(sum(x == "{\\row}"), 5L)
  expect_match(p[1:3], "\\\\keepn\\\\b\\\\sb60\\\\sa60\\\\qc\\\\f1\\\\fs22")
  expect_match(p[4], "\\\\ql\\\\f1\\\\fs20\\\\cf1\\{b\\\\cell\\}$")
  expect_match(p[6], "\\\\qr\\\\f1\\\\fs20\\\\cf1\\{3\\\\cell\\}$")
  expect_false(any(grepl("clvmgf|clmgf", x)))
  expect_identical(sum(grepl("\\\\trhdr", x)), 1L)
})

test_that("summary rows are italic; repeated ORDER values are empty cells", {
  x <- report_rtf_doc(paste(
    "proc report data=t nowd; column g s x;",
    "define g / order; define x / analysis sum 'Value';",
    "break after g / summarize dol; rbreak after / summarize; run;"
  ))
  p <- rtf_pars(x)
  # heading, a s2, (a) s1, a summary, b s1, (b) s2, b summary, report summary
  expect_identical(length(p), 24L)
  expect_match(p[7], "\\{\\\\cell\\}$")
  expect_match(p[10], "\\\\i\\\\sb60\\\\sa60\\\\ql\\\\f1\\\\fs20\\\\cf1\\{a\\\\cell\\}$")
  expect_match(p[12], "\\{3\\\\cell\\}$")
  expect_match(p[24], "\\\\i\\\\sb60.*\\{10\\\\cell\\}$")
  # the DOL rule is listing output only
  expect_false(any(grepl("=", p)))
})

test_that("LINE rows span the columns; BEFORE _PAGE_ lines are heading rows", {
  x <- report_rtf_doc(paste(
    "proc report data=t nowd split='|'; column g s x;",
    "define g / order noprint; define s / display 'Sub|  ject' width=8 flow;",
    "compute after g; line ' '; endcomp;",
    "compute before _page_; line @1 'Before the table'; endcomp; run;"
  ))
  expect_identical(sum(grepl("\\\\trhdr", x)), 2L)
  p <- rtf_pars(x)
  expect_match(
    p[1],
    "\\\\keepn\\\\sb60\\\\sa60\\\\ql\\\\f1\\\\fs20\\\\cf1\\{Before\\\\~the\\\\~table\\\\cell\\}$"
  )
  expect_true(any(endsWith(x, "{Sub{\\line}")) && any(x == "ject\\cell}"))
  expect_true(any(endsWith(x, "\\qc\\f1\\fs20\\cf1{\\cell}")))
  expect_identical(sum(grepl("cellx", x[grep("^\\\\trowd", x)[2L] + 1L])), 1L)
})

test_that("REPORT forms without evidence fail loud in ODS RTF", {
  fails <- function(body) {
    expect_error(report_rtf_doc(body), class = "sasonr_unsupported")
  }
  fails("proc report data=t nowd; column g s; define g / order; break after g / page; run;")
  fails("proc report data=t nowd; column g s; compute after _page_; line @1 'x'; endcomp; run;")
  fails("proc report data=t nowd; column g s; compute before _page_; line @3 'x'; endcomp; run;")
  fails("proc report data=t nowd; column g s; define s / right; run;")
  fails("proc report data=t nowd noheader; column g s; run;")
  fails("proc report data=t nowd; column g s; run;\nproc report data=t nowd; column s; run;")
})
