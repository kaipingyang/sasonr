# Iterative DO bounds, UPDATE iterations, SET data set lists and the order
# of PUT _ALL_.

put_lines <- function(r, tag) {
  i <- which(r$log == tag)
  r$log[i + 1L]
}

test_that("an index carried just past the stop value by a fractional BY still runs", {
  r <- sas_run(
    "data g;
  n = 0; do f = 0 to 0.3 by 0.1; n + 1; end; output;
  n = 0; do f = 0 to 0.6 by 0.2; n + 1; end; output;
  n = 0; do f = 0.3 to 0 by -0.1; n + 1; end; output;
  n = 0; do f = 0 to 1 by 0.1; n + 1; end; output;
  n = 0; t = 0.3; b = 0.1; do f = 0 to t by b; n + 1; end; output;
  keep n f;
run;"
  )
  g <- r$work$g
  expect_identical(g$n, c(4, 4, 4, 11, 4))
  # the index is the running sum of BY
  expect_identical(g$f[1], 0.1 + 0.1 + 0.1 + 0.1)
  expect_identical(g$f[3], 0.3 - 0.1 - 0.1 - 0.1 - 0.1)
  expect_identical(g$f[5], g$f[1])
})

test_that("the tolerance of the bound test is a fraction of BY, fail loud near its edge", {
  run_n <- function(r) {
    code <- sprintf(
      "data g; a = 3; e = a - %s; n = 0; do f = 0 to e by 1; n + 1; end; run;",
      format(r, digits = 17)
    )
    sas_run(code)$work$g$n
  }
  expect_identical(run_n(1.02e-8), 4)
  expect_identical(run_n(1.06e-8), 3)
  expect_identical(run_n(1e-6), 3)
  expect_error(run_n(1.052e-8), class = "sasonr_unsupported")
  # a start value just above the stop value runs once
  r <- sas_run("data g; s = 1 + 1e-9; n = 0; do f = s to 1 by 0.1; n + 1; end; run;")
  expect_identical(r$work$g$n, 1)
})

test_that("UPDATE runs one iteration per transaction observation", {
  withr::local_options(sasonr.step_notes = TRUE)
  prog <- "data master; input k v w; datalines;
1 100 10
2 200 20
5 50 5
;
data trans; input k v w; datalines;
1 . 11
1 500 .
1 600 12
3 300 30
3 . 33
5 700 .
5 . 55
;
data out1; update master trans; by k; output; run;
data out2; update master trans; by k; run;
data out3(drop = fk lk); update master trans; by k; fk = first.k; lk = last.k; output; run;"
  r <- sas_run(prog)
  o1 <- r$work$out1
  expect_identical(o1$k, c(1, 1, 1, 2, 3, 3, 5, 5))
  expect_identical(o1$v, c(100, 500, 600, 200, 300, 300, 700, 700))
  expect_identical(o1$w, c(11, 11, 12, 20, 30, 33, 5, 55))
  o2 <- r$work$out2
  expect_identical(o2$k, c(1, 2, 3, 5))
  expect_identical(o2$v, c(600, 200, 300, 700))
  expect_identical(o2$w, c(12, 20, 33, 55))
  expect_identical(nrow(r$work$out3), 8L)
  expect_true(any(grepl("NOTE: The data set WORK.OUT1 has 8 observations", r$log, fixed = TRUE)))
})

test_that("UPDATE iterations carry FIRST. and LAST.", {
  r <- sas_run(
    "data master; input k v; datalines;
1 100
2 200
;
data trans; input k v; datalines;
1 .
1 500
;
data o; update master trans; by k; f = first.k; l = last.k; output; run;"
  )
  expect_identical(r$work$o$f, c(1, 0, 1))
  expect_identical(r$work$o$l, c(0, 1, 1))
})

test_that("every missing member of a SET data set list is an ERROR", {
  withr::local_options(sasonr.step_notes = TRUE)
  r <- sas_run(
    "data a1; x = 1; run;
data a3; y = 3; run;
data a5; z = 5; run;
data b; w = 7; run;
data bad;
  set a1-a5 b;
run;",
    on_error = "sas"
  )
  errs <- grep("^ERROR", r$log, value = TRUE)
  expect_identical(
    errs,
    c("ERROR: File WORK.A2.DATA does not exist.", "ERROR: File WORK.A4.DATA does not exist.")
  )
  # the data sets that exist give their variables
  expect_identical(names(r$work$bad), c("x", "y", "z", "w"))
  expect_identical(nrow(r$work$bad), 0L)
  r <- sas_run(
    "data a1; x = 1; run;
data a2; y = 2; run;
data bad;\n  z = 9;\n  set a0-a2;\nrun;",
    on_error = "sas"
  )
  expect_identical(grep("^ERROR", r$log, value = TRUE), "ERROR: File WORK.A0.DATA does not exist.")
  expect_identical(names(r$work$bad), c("z", "x", "y"))
})

test_that("PUT _ALL_ lists IN=, END= and NOBS= before the data set variables", {
  r <- sas_run(
    "data p; input x y; datalines;
1 2
;
data q; input x z; datalines;
1 3
;
data _null_; t = 5; set p(in=a); put 'S1'; put _all_; stop; run;
data _null_; merge q(in=b) p(in=a); by x; put 'M1'; put _all_; run;
data _null_; set p nobs=nn end=e; put 'T1'; put _all_; stop; run;
data _null_; set p(in=a) end=e nobs=nn; put 'T2'; put _all_; stop; run;
data _null_; x = 0; set p(in=a); put 'T3'; put _all_; stop; run;"
  )
  expect_identical(put_lines(r, "S1"), "t=5 a=1 x=1 y=2 _ERROR_=0 _N_=1")
  expect_identical(
    put_lines(r, "M1"),
    "b=1 a=1 x=1 z=3 y=2 FIRST.x=1 LAST.x=1 _ERROR_=0 _N_=1"
  )
  expect_identical(put_lines(r, "T1"), "nn=1 e=1 x=1 y=2 _ERROR_=0 _N_=1")
  expect_identical(put_lines(r, "T2"), "a=1 e=1 nn=1 x=1 y=2 _ERROR_=0 _N_=1")
  expect_identical(put_lines(r, "T3"), "x=1 a=1 y=2 _ERROR_=0 _N_=1")
})

test_that("a data set of a SET list that no read reached has no read NOTE", {
  withr::local_options(sasonr.step_notes = TRUE)
  r <- sas_run(
    "data p; x = 1; run;
data q; x = 2; run;
data _null_; set p q; stop; run;"
  )
  reads <- grep("observations read from", r$log, value = TRUE)
  expect_identical(reads, "NOTE: There were 1 observations read from the data set WORK.P.")
})
