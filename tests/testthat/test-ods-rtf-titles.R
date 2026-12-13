# ODS RTF titles and footnotes (spec 14 C.1, M5): the header and footer
# tables, J= segments, BODYTITLE and the page fields of ODS ESCAPECHAR.

rtf_title_doc <- function(body) {
  d <- withr::local_tempdir(.local_envir = parent.frame())
  withr::local_dir(d, .local_envir = parent.frame())
  dir.create("rtf")
  sas_run(paste0(
    "options nocenter;\ndata t; input a b; datalines;\n1 2\n3 4\n;\nrun;\n",
    "ods listing close;\n",
    body,
    "\nods rtf file=\"rtf/out.rtf\";\nproc print data=t; run;\nods rtf close;"
  ))
  readLines("rtf/out.rtf")
}

rtf_block <- function(x, from, to) {
  i <- which(x == from)[1L]
  j <- i + which(x[(i + 1L):length(x)] == to)[1L]
  x[i:j]
}

test_that("one title is a one-row table in the header, the footer stays empty", {
  x <- rtf_title_doc("title \"One title\";")
  expect_identical(
    rtf_block(x, "{\\header\\pard\\plain\\qc{", "\\pard{\\par}}}"),
    c(
      "{\\header\\pard\\plain\\qc{",
      "\\trowd\\trkeep\\trql",
      "\\cltxlrtb\\clvertalt\\clcbpat8\\clpadt10\\clpadft3\\clpadr10\\clpadfr3\\cellx11520",
      "\\pard\\plain\\intbl\\b\\i\\sb10\\sa10\\ql\\f1\\fs26\\cf1{One title\\cell}",
      "{\\row}",
      "\\pard{\\par}}}"
    )
  )
  i <- which(x == "{\\footer\\pard\\plain\\qc{")
  expect_identical(x[i + 1L], "}}")
})

test_that("two titles keep the first with the next; a footnote opens with {\\par}", {
  x <- rtf_title_doc(
    "title1 \"First title\";\ntitle2 j=r \"Second title\";\nfootnote1 j=r \"The footnote\";"
  )
  h <- rtf_block(x, "{\\header\\pard\\plain\\qc{", "\\pard{\\par}}}")
  expect_identical(sum(h == "{\\row}"), 2L)
  expect_match(
    h[4],
    "^\\\\pard\\\\plain\\\\intbl\\\\keepn\\\\b\\\\i.*\\\\ql.*\\{First title\\\\cell\\}$"
  )
  expect_match(h[8], "^\\\\pard\\\\plain\\\\intbl\\\\b\\\\i.*\\\\qr.*\\{Second title\\\\cell\\}$")
  f <- rtf_block(x, "{\\footer\\pard\\plain\\qc{", "\\pard}}")
  expect_identical(f[2], "{\\par}\\trowd\\trkeep\\trql")
  expect_match(f[4], "\\\\qr\\\\f1\\\\fs26\\\\cf1\\{The footnote\\\\cell\\}$")
})

test_that("a J=L and a J=R segment are two cells of one row", {
  x <- rtf_title_doc("title j=l \"Left part\" j=r \"Right part\";")
  h <- rtf_block(x, "{\\header\\pard\\plain\\qc{", "\\pard{\\par}}}")
  expect_identical(regmatches(h, regexpr("cellx[0-9]+", h)), c("cellx5730", "cellx11470"))
  expect_identical(sum(grepl("\\\\cell\\}$", h)), 2L)
  expect_identical(sum(h == "{\\row}"), 1L)
})

test_that("ESCAPECHAR thispage and lastpage become PAGE and NUMPAGES fields", {
  x <- rtf_title_doc("ods escapechar='^';\nfootnote \"Page ^{thispage} of ^{lastpage}\";")
  expect_true(any(grepl(
    "{Page {\\field{\\*\\fldinst { PAGE }}} of {\\field{\\*\\fldinst { NUMPAGES }}}\\cell}",
    x,
    fixed = TRUE
  )))
  # without ESCAPECHAR the braces are text
  y <- rtf_title_doc("footnote \"Page {thispage}\";")
  expect_true(any(grepl("{Page \\{thispage\\}\\cell}", y, fixed = TRUE)))
})

test_that("BODYTITLE puts the title in the body and leaves the header empty", {
  d <- withr::local_tempdir()
  withr::local_dir(d)
  dir.create("rtf")
  sas_run(paste0(
    "options nocenter;\ndata t; input a b; datalines;\n1 2\n;\nrun;\nods listing close;\n",
    "title \"In the body\";\n",
    "ods rtf file=\"rtf/out.rtf\" bodytitle;\nproc print data=t; run;\nods rtf close;"
  ))
  x <- readLines("rtf/out.rtf")
  i <- which(x == "{\\header\\pard\\plain\\qc{")
  expect_identical(
    x[i + 0:4],
    c(
      "{\\header\\pard\\plain\\qc{",
      "{ }}}",
      "\\pard\\plain\\b\\i\\sb10\\sa10\\ql\\f1\\fs26\\cf1{In the body}",
      "{\\par}",
      "\\pard{\\par}"
    )
  )
  expect_false(any(grepl("{\\footer", x, fixed = TRUE)))
})

test_that("leading and trailing blanks of a title are dropped", {
  x <- rtf_title_doc("title \"  both ends  \";")
  expect_true(any(grepl("{both ends\\cell}", x, fixed = TRUE)))
})

test_that("title forms without evidence fail loud", {
  fails <- function(body) {
    expect_error(rtf_title_doc(body), class = "sasonr_unsupported")
  }
  fails("title1 \"a\"; title3 \"c\";")
  fails("title1 \"a\"; title2 \"b\"; title3 \"c\";")
  fails("footnote1 \"a\"; footnote2 \"b\";")
  fails("title j=l \"a\" j=c \"b\" j=r \"c\";")
  fails("title h=2 \"big\";")
  fails("ods escapechar='^';\ntitle \"x^{super 2}\";")
  fails("title \"café\";")
  # CENTER: the default justification is not measured
  d <- withr::local_tempdir()
  withr::local_dir(d)
  dir.create("rtf")
  expect_error(
    sas_run(paste0(
      "options center;\ndata t; x = 1; run;\nods listing close;\ntitle \"x\";\n",
      "ods rtf file=\"rtf/out.rtf\";\nproc print data=t; run;\nods rtf close;"
    )),
    class = "sasonr_unsupported"
  )
  # the escape character in values, or in LISTING titles
  expect_error(
    sas_run("data t; s = 'a^b'; run;\nods escapechar='^';\nproc print data=t; run;"),
    class = "sasonr_unsupported"
  )
  expect_error(
    sas_run(
      "data t; s = 'a'; run;\nods escapechar='^';\ntitle 'p^{thispage}';\nproc print data=t; run;"
    ),
    class = "sasonr_unsupported"
  )
})

test_that("title runs split the text around every field", {
  r <- rtf_inline_runs(1L, 1L, "l", strrep("x ^{thispage} ", 50), "^", "TITLE")
  expect_identical(sum(r$kind == "field"), 50L)
  expect_s3_class(
    validate_sasonr_render_doc(new_sasonr_render_doc(titles = r)),
    "sasonr_render_doc"
  )
})
