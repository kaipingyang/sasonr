mult_len <- "WARNING: Multiple lengths were specified for the variable dtc by input data set(s). This can cause truncation of data."

test_that("SET and MERGE: a longer length in a later data set gives the WARNING", {
  pre <- paste(
    "data a; length dtc $10; id = 1; dtc = '2020-01-01'; run;",
    "data b; length lbdtc $16; id = 2; lbdtc = '2020-01-02T10:00'; run;"
  )
  hits <- function(code) sum(sas_run(paste(pre, code))$log == mult_len)
  expect_equal(hits("data s1; set a b(rename=(lbdtc=dtc)); run;"), 1L)
  expect_equal(hits("data s2; set b(rename=(lbdtc=dtc)) a; run;"), 0L)
  expect_equal(hits("data s3; set a a b(rename=(lbdtc=dtc)); run;"), 1L)
  expect_equal(hits("data s4; length dtc $20; set a b(rename=(lbdtc=dtc)); run;"), 0L)
  expect_equal(hits("data s5; merge a b(rename=(lbdtc=dtc)); by id; run;"), 1L)
  r <- sas_run("data n1; length x 4; x = 1; run; data n2; x = 2; run; data s6; set n1 n2; run;")
  expect_true(any(grepl("^WARNING: Multiple lengths were specified for the variable x ", r$log)))
})

test_that("PROC SQL: ORDER BY an item that is not selected gives a NOTE", {
  withr::local_options(sasonr.step_notes = TRUE)
  note <- "NOTE: The query as specified involves ordering by an item that doesn't appear in its SELECT clause."
  pre <- "data saf; input u $ t; datalines;\ns1 1\ns2 1\ns3 2\n;\nrun;\n"
  hits <- function(code) sum(sas_run(paste0(pre, code))$log == note)
  expect_equal(
    hits("proc sql noprint; select count(*) into :n1 - :n2 from saf group by t order by t; quit;"),
    1L
  )
  expect_equal(hits("proc sql; create table t1 as select u from saf order by t, u; quit;"), 1L)
  expect_equal(
    hits("proc sql; create table t2 as select distinct u, t from saf order by t, u; quit;"),
    0L
  )
  expect_equal(
    hits("proc sql; create table t3 as select a.u from saf as a order by a.u; quit;"),
    0L
  )
})

test_that("PROC REPORT: the NOTE on the page it printed, numbered over the session", {
  withr::local_options(sasonr.step_notes = TRUE)
  code <- paste(
    "options nocenter; data h; input g $ x; datalines;\na 1\nb 2\n;\nrun;",
    "proc report data=h nowd; column g x; run;",
    "proc report data=h nowd; column g x; run;"
  )
  r <- sas_run(code)
  expect_equal(
    grep("printed page", r$log, value = TRUE),
    c("NOTE: The PROCEDURE REPORT printed page 1.", "NOTE: The PROCEDURE REPORT printed page 2.")
  )
  i <- which(r$log == "NOTE: The PROCEDURE REPORT printed page 1.")
  expect_match(r$log[i - 1L], "^NOTE: There were 2 observations read")
})

test_that("every procedure that printed pages writes the printed-page NOTE once, at its end", {
  withr::local_options(sasonr.step_notes = TRUE)
  code <- paste(
    "options nocenter; data h; input g $ x; datalines;\na 1\nb 2\n;\nrun;",
    "proc print data=h; run;",
    "proc freq data=h noprint; tables g / out=f; run;",
    "proc sql; select * from h; select g from h; quit;",
    "ods listing close; proc print data=h; run; ods listing;",
    "proc means data=h n; var x; run;",
    "proc sql; select x from h;",
    "proc print data=h; run;"
  )
  r <- sas_run(code)
  pp <- grep("printed page", r$log, value = TRUE)
  expect_equal(
    pp,
    c(
      "NOTE: The PROCEDURE PRINT printed page 1.",
      "NOTE: The PROCEDURE SQL printed pages 2-3.",
      "NOTE: The PROCEDURE MEANS printed page 4.",
      "NOTE: The PROCEDURE SQL printed page 5.",
      "NOTE: The PROCEDURE PRINT printed page 6."
    )
  )
  # after the step's other NOTEs
  i <- which(r$log == pp[1L])
  expect_match(r$log[i - 1L], "^NOTE: There were 2 observations read")
})

test_that("a script's PROC SQL step split by TITLE statements writes one printed-page NOTE", {
  withr::local_options(sasonr.step_notes = TRUE)
  code <- paste(
    "options nocenter; data h; input g $ x; datalines;\na 1\nb 2\n;\nrun;",
    "proc sql; title 'a'; select * from h; title 'b'; select g from h;",
    "create table z as select * from h; quit;"
  )
  notes <- function(log) grep("^NOTE", as.character(log), value = TRUE)
  r <- sas_run(code)
  expect_equal(
    tail(notes(r$log), 2L),
    c(
      "NOTE: Table WORK.Z created, with 2 rows and 2 columns.",
      "NOTE: The PROCEDURE SQL printed pages 1-2."
    )
  )
  env <- new.env(parent = globalenv())
  suppressMessages(eval(parse(text = as.character(sas_script(sas_translate(code)))), env))
  expect_equal(notes(sas_log(env$s)), notes(r$log))
})

test_that("PROC SQL without QUIT at the end of the program writes its NOTE at the end", {
  withr::local_options(sasonr.step_notes = TRUE)
  code <- "options nocenter; data h; input g $ x; datalines;\na 1\nb 2\n;\nrun;\nproc sql;\n  select * from h;"
  notes <- function(log) grep("^NOTE", as.character(log), value = TRUE)
  r <- sas_run(code)
  expect_equal(tail(notes(r$log), 1L), "NOTE: The PROCEDURE SQL printed page 1.")
  # the script of the program writes it too
  s <- sas_script(sas_translate(code))
  expect_true(any(grepl("end = TRUE", as.character(s), fixed = TRUE)))
  env <- new.env(parent = globalenv())
  suppressMessages(eval(parse(text = as.character(s)), env))
  expect_equal(notes(sas_log(env$s)), notes(r$log))
  # a piece that is not the last one keeps the step open
  expect_false(isTRUE(sas_src(1L, "proc sql; select 1;")$end))
  expect_error(sas_src(1L, "x", end = NA), class = "sasonr_error")
})

test_that("PROC REPORT: a heading piece after the split character loses one leading blank", {
  r <- sas_run(paste(
    "options nocenter; data h; input g $; datalines;\nab\n;\nrun;",
    "proc report data=h nowd split='|'; column g;",
    "define g / display 'System Organ Class|  Preferred Term' width=30; run;"
  ))
  x <- unlist(strsplit(r$listing, "\n", fixed = TRUE))
  a <- regexpr("System Organ Class", x, fixed = TRUE)
  b <- regexpr("Preferred Term", x, fixed = TRUE)
  expect_equal(max(b) - max(a), 1L)
})
