test_that("SUM/MEAN/MIN/MAX of several arguments write a NOTE per call when one returns a missing value", {
  withr::local_options(sasonr.step_notes = TRUE)
  r <- sas_run(paste(
    "data t; input x y; datalines;",
    ". .",
    ". .",
    "1 .",
    ".A .B",
    ";",
    "run;",
    "proc sql;",
    "create table u as select * from t where x ne .A;",
    "create table p1 as select sum(x,y) as s1, sum(y,x) as s2, max(x,y) as mx from u;",
    "create table p2 as select x from u where sum(x,y) is missing;",
    "create table p3 as select sum(x,1) as s from t;",
    "create table p4 as select mean(x,y) as m from t where x = 1;",
    "create table p5 as select min(x,y) as mn, max(x,y) as mx from t where x = .A;",
    "quit;",
    sep = "\n"
  ))
  m <- msgs(r)
  m <- m[grepl("^NOTE: (Invalid|Table)", m)]
  note <- function(fn) {
    paste0(
      "NOTE: Invalid (or missing) arguments to the ",
      fn,
      " function have caused the function to return a missing value."
    )
  }
  expect_identical(
    m,
    c(
      "NOTE: Table WORK.U created, with 3 rows and 2 columns.",
      note("SUM"),
      note("SUM"),
      note("MAX"),
      "NOTE: Table WORK.P1 created, with 3 rows and 3 columns.",
      "NOTE: Table WORK.P2 created, with 2 rows and 1 columns.",
      "NOTE: Table WORK.P3 created, with 4 rows and 1 columns.",
      "NOTE: Table WORK.P4 created, with 1 rows and 1 columns.",
      note("MIN"),
      note("MAX"),
      "NOTE: Table WORK.P5 created, with 1 rows and 2 columns."
    )
  )
})

test_that("an unknown function in PROC SQL could not be located", {
  r <- sas_run(
    paste(
      "data t; x = 1; y = 2; run;",
      "proc sql;",
      "create table r3 as select avg(x,y) as a_xy from t;",
      "quit;",
      sep = "\n"
    ),
    on_error = "sas"
  )
  m <- msgs(r)
  i <- which(m == "ERROR: Function AVG could not be located.")
  expect_length(i, 1L)
  expect_identical(
    m[i + 1L],
    "NOTE: PROC SQL set option NOEXEC and will continue to check the syntax of statements."
  )
  expect_false(any(grepl("68-185", m)))
})
