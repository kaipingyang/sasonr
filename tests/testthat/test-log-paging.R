paging_run <- function(code, start = 24L) {
  withr::local_options(
    sasonr.center = FALSE,
    sasonr.step_notes = TRUE,
    sasonr.log_start_lines = start
  )
  sas_run(code)
}

test_that("a log of several pages gets a page header at the top of each page", {
  r <- paging_run(paste(
    "options nodate nonumber ps=20 ls=80;",
    "data _null_;",
    "  do i = 1 to 45;",
    "    put 'line ' i;",
    "  end;",
    "run;",
    "data _null_;",
    "  put 'after';",
    "run;",
    sep = "\n"
  ))
  out <- as.character(unclass(sas_log(r, echo = FALSE)))
  out <- out[!startsWith(out, "NOTE:") & nzchar(out)]
  hdr <- "\fThe sasonr System"
  expect_equal(
    out,
    c(
      hdr,
      paste("line", 1:12),
      hdr,
      paste("line", 13:30),
      hdr,
      paste("line", 31:45),
      hdr,
      "after"
    )
  )
  # the view with the echo: each page holds PAGESIZE lines with its header
  full <- as.character(unclass(sas_log(r, echo = TRUE)))
  expect_equal(sum(startsWith(full, "\f")), 4L)
})

test_that("the first page holds the start-up lines; PAGESIZE= applies after its OPTIONS statement", {
  code <- paste0(
    "options nodate nonumber ps=60 ls=80;\n",
    paste0("data b", 1:10, "; x = ", 1:10, "; run;", collapse = "\n")
  )
  full <- as.character(unclass(sas_log(paging_run(code), echo = TRUE)))
  # 24 start-up lines and the OPTIONS line, then 8 lines a step (echo,
  # blank, NOTE, and the timing block and blank line of a batch log): the 60th
  # line is the 5th step's NOTE, the header comes before its timing block
  h <- which(startsWith(full, "\f"))
  expect_equal(length(h), 1L)
  expect_equal(
    full[h + -3:2],
    c(
      "6          data b5; x = 5; run;",
      "",
      "NOTE: The data set WORK.B5 has 1 observations and 1 variables.",
      "\fThe sasonr System",
      "",
      "7          data b6; x = 6; run;"
    )
  )
  # no start-up lines (the default): the 60 lines are reached in the 8th step
  full0 <- as.character(unclass(sas_log(paging_run(code, start = 0L), echo = TRUE)))
  h0 <- which(startsWith(full0, "\f"))
  expect_equal(length(h0), 1L)
  expect_equal(full0[h0 + 2L], "10         data b9; x = 9; run;")
})

test_that("what the log paging does not model fails loud", {
  long <- paste(rep("data _null_; x = 1; run;", 30), collapse = "\n")
  expect_error(
    paging_run(paste("options date ps=20 ls=80;", long, sep = "\n")),
    "DATE or NUMBER",
    class = "sasonr_unsupported"
  )
  expect_error(
    paging_run(paste(
      "options nodate nonumber ps=20 ls=80;",
      "proc sql; create table a as select 1 as x from sashelp.class; quit;",
      long,
      sep = "\n"
    )),
    class = "sasonr_unsupported"
  )
  expect_error(
    paging_run(paste(
      "options nodate nonumber ps=20 ls=80;",
      strrep("data a; x = 1; run; data b; x = 2; run;\n", 15),
      sep = "\n"
    )),
    class = "sasonr_unsupported"
  )
})

test_that("without the step NOTEs the page headers are not modelled", {
  withr::local_options(sasonr.step_notes = FALSE, sasonr.log_start_lines = 24L)
  long <- paste(rep("data _null_; x = 1; run;", 30), collapse = "\n")
  expect_error(
    sas_run(paste("options nodate nonumber ps=20;", long, sep = "\n")),
    "step_notes",
    class = "sasonr_unsupported"
  )
})

test_that("a short log whose lines are not all known runs without page headers", {
  r <- paging_run("options ps=60; data a; x = 1; run; proc sql; select 1 as x from a; quit;")
  expect_false(any(startsWith(unclass(sas_log(r, echo = TRUE)), "\f")))
})

test_that("a log that stays on one page is unchanged", {
  r <- paging_run("options nodate nonumber ps=60; data a; x = 1; run;")
  expect_false(any(startsWith(unclass(sas_log(r, echo = TRUE)), "\f")))
})
