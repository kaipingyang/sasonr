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

wide_label <- "NEOPLASMS BENIGN, MALIGNANT AND UNSPECIFIED (INCL CYSTS AND POLYPS) AND MORE WORDS"

wide_doc <- function(values, heads = c("Label", "C")) {
  n <- length(values)
  v <- paste0("v", seq_len(n))
  report_rtf_doc(
    paste0(
      "proc report data=w nowd; column ",
      paste(v, collapse = " "),
      ";\n",
      paste0("define ", v, " / display \"", heads, "\" width=60 flow;", collapse = "\n"),
      "\nrun;"
    ),
    data = paste0(
      "options ls=256;\ndata w; length ",
      paste(v, collapse = " "),
      " $200;\n",
      paste0(v, " = '", values, "';", collapse = " "),
      "\nrun;\n"
    )
  )
}

cellx <- function(x) {
  row <- x[grep("^\\\\trowd", x)[1L]:length(x)]
  as.integer(sub(".*\\\\cellx", "", grep("\\\\cellx", row, value = TRUE)))[
    seq_len(sum(grepl("\\\\cellx", row[seq_len(which(row == "{\\row}")[1L])])))
  ]
}

test_that("a table wider than the page narrows its long column", {
  # widths 9911 + 1744: the table loses round(1.01 * 150) = 152 twips
  x <- wide_doc(c(wide_label, "xxeeeiiiiiiiiiiiiiiiiiiii"))
  expect_identical(cellx(x), c(9759L, 11503L))
  # the long column need not be the first one
  x <- wide_doc(c("x", wide_label, "xxxxxxxxxeeeeeiiiiiiiiiii"), c("A", "Label", "C"))
  expect_identical(cellx(x), c(297L, 9372L, 11497L))
})

test_that("wide tables outside the measured forms fail loud", {
  # two columns to narrow
  expect_error(
    wide_doc(c(wide_label, "xxxxx xxxxx xxxxx xxxxx xxxxx")),
    class = "sasonr_unsupported"
  )
  # nothing to narrow
  expect_error(
    wide_doc(rep(strrep("x", 40), 3), c("A", "B", "C")),
    class = "sasonr_unsupported"
  )
  # a heading between expansion characters
  expect_error(wide_doc("x", "==x=="), class = "sasonr_unsupported")
})

test_that("bold parentheses and equal signs have their own widths", {
  x <- wide_doc("x", "(N=254)")
  expect_identical(cellx(x), 910L)
  x <- wide_doc("x", strrep("(", 30))
  expect_identical(cellx(x), as.integer(10 + 125 + round(30 * 152497 / 2048)))
})

test_that("REPORT RTF table writing is linear in the number of rows", {
  skip_if_not_perf()
  t_of <- function(n) {
    data <- paste0(
      "data t; length g $2 s $4;\n",
      "do i = 1 to ",
      n,
      "; g = put(mod(i, 7), 2.); s = 's' || put(mod(i, 5), 1.); x = i; output; end;\n",
      "run;\n"
    )
    system.time(
      report_rtf_doc(
        "title \"T\"; footnote \"F\"; proc report data=t nowd; column g s x; define x / display; run;",
        data = data
      )
    )[["elapsed"]]
  }
  t_of(200L)
  t1 <- t_of(1000L)
  t2 <- t_of(4000L)
  expect_lt(t2 / max(t1, 0.05), 8)
})
