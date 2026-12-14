# FILE PRINT: PUT lines in the listing, in pages, and their log NOTEs.

# the listing as pages: a form feed starts each page after the first
print_pages <- function(r) {
  x <- as.character(r$listing)
  pg <- cumsum(startsWith(x, "\f"))
  unname(split(sub("^\f", "", x), pg))
}
print_lines <- function(r) unlist(print_pages(r))

test_that("FILE PRINT writes the PUT lines to the listing with two NOTEs", {
  withr::local_options(sasonr.step_notes = TRUE)
  r <- sas_run(
    "title; data _null_; file print; do i = 1 to 3; put 'row ' i; end; run;
data _null_; put 'after'; run;"
  )
  expect_equal(print_lines(r), c("row 1", "row 2", "row 3"))
  expect_equal(
    grep("^NOTE: (3 lines|The DATA)", msgs(r), value = TRUE),
    c("NOTE: 3 lines were written to file PRINT.", "NOTE: The DATA step printed page 1.")
  )
})

test_that("the lines NOTE comes first, the printed-page NOTE after the data set NOTEs", {
  withr::local_options(sasonr.step_notes = TRUE)
  r <- sas_run(
    "data a; input x y $; datalines;\n1 a\n2 b\n;\nrun;
title; data b; set a; file print; put x= y=; run;"
  )
  expect_equal(print_lines(r), c("x=1 y=a", "x=2 y=b"))
  m <- grep("^NOTE:", msgs(r), value = TRUE)
  expect_equal(
    m[-1L],
    c(
      "NOTE: 2 lines were written to file PRINT.",
      "NOTE: There were 2 observations read from the data set WORK.A.",
      "NOTE: The data set WORK.B has 2 observations and 2 variables.",
      "NOTE: The DATA step printed page 1."
    )
  )
})

test_that("one line is '1 lines'; a step that writes none has no page", {
  withr::local_options(sasonr.step_notes = TRUE)
  r <- sas_run(
    "title; data _null_; file print; put 'only'; run;
data _null_; file print; x = 1; if x = 2 then put 'never'; run;"
  )
  expect_equal(print_lines(r), "only")
  m <- grep("^NOTE: ([01] lines|The DATA)", msgs(r), value = TRUE)
  expect_equal(
    m,
    c(
      "NOTE: 1 lines were written to file PRINT.",
      "NOTE: The DATA step printed page 1.",
      "NOTE: 0 lines were written to file PRINT."
    )
  )
})

test_that("under PAGESIZE= the lines fill pages of PAGESIZE lines, TITLE lines included", {
  withr::local_options(sasonr.step_notes = TRUE)
  r <- sas_run(
    "options ps=20;\ntitle;\ndata _null_; file print; do i = 1 to 40; put 'row ' i; end; run;"
  )
  expect_equal(lengths(print_pages(r)), c(20L, 20L))
  expect_true("NOTE: The DATA step printed pages 1-2." %in% msgs(r))
  # a TITLE line heads every page, with no blank line after it
  r <- sas_run(
    "options ps=20;\ntitle 'Rows';\ndata _null_; file print; do i = 1 to 30; put 'row ' i; end; run;"
  )
  pages <- print_pages(r)
  expect_equal(lengths(pages), c(20L, 12L))
  expect_equal(pages[[2]][1:2], c("Rows", "row 20"))
})

test_that("FILE PRINT output that is not modelled fails loud", {
  long <- strrep("x", 140)
  expect_error(
    sas_run(paste0("data _null_; file print; put '", long, "'; run;")),
    class = "sasonr_unsupported"
  )
  # a blank line at the end of a page
  expect_error(
    sas_run("data _null_; file print; put 'a'; put ' '; run;"),
    class = "sasonr_unsupported"
  )
  expect_error(
    sas_run("footnote 'f'; data _null_; file print; put 'a'; run;"),
    class = "sasonr_unsupported"
  )
  expect_error(
    sas_run("options center; data _null_; file print; put 'a'; run;"),
    class = "sasonr_unsupported"
  )
  expect_error(
    sas_run("data _null_; file print lrecl=80; put 'a'; run;"),
    class = "sasonr_unsupported"
  )
})
