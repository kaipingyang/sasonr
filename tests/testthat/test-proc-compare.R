test_that("sas_compare_df() compares two data frames at the data level", {
  a <- data.frame(id = 1:3, x = c(1, 2, 3), y = c("a", "b", "c"), stringsAsFactors = FALSE)
  b <- a
  b$x[2] <- 9
  r <- sas_compare_df(a, b, id = "id")
  expect_identical(r$total_unequal, 1L)
  expect_identical(r$nunequal_vars, 1L)
  expect_identical(r$n_common, 3L)
  expect_identical(r$sysinfo, 4096L)
  expect_identical(r$pairs$base, c("x", "y"))
})

test_that("sas_compare_df() matches observations by position without ID", {
  a <- data.frame(x = c(1, 2, 3))
  b <- data.frame(x = c(1, 5, 3))
  r <- sas_compare_df(a, b)
  expect_false(r$id_mode)
  expect_identical(r$total_unequal, 1L)
})

test_that("sas_compare_df() separates the special missing values", {
  a <- data.frame(x = c(1, NA_real_))
  b <- data.frame(x = c(1, sas_missing(".A")))
  r <- sas_compare_df(a, b)
  expect_identical(r$total_unequal, 1L)
  # two plain missing values are equal
  expect_identical(sas_compare_df(data.frame(x = NA_real_), data.frame(x = NA_real_))$total_unequal, 0L)
})

test_that("sas_compare_df() applies METHOD and CRITERION", {
  a <- data.frame(x = c(10, 100))
  b <- data.frame(x = c(10.0001, 100.05))
  expect_identical(sas_compare_df(a, b)$total_unequal, 2L)
  expect_identical(sas_compare_df(a, b, method = "absolute", criterion = 1e-4)$total_unequal, 1L)
  expect_identical(sas_compare_df(a, b, method = "relative", criterion = 0.001)$total_unequal, 0L)
  expect_identical(sas_compare_df(a, b, method = "percent", criterion = 0.1)$total_unequal, 0L)
})

test_that("PROC COMPARE runs and reports through the step verb", {
  code <- paste(
    "data base; input id a b; datalines;",
    "1 10 100", "2 20 200", "3 30 300", ";", "run;",
    "data comp; set base; if id=2 then b=205; run;",
    "proc compare base=base compare=comp; run;", sep = "\n")
  r <- sas_run(code)
  expect_true(any(grepl("The COMPARE Procedure", r$listing, fixed = TRUE)))
  expect_true(any(grepl("Total Number of Values which Compare Unequal: 1.", r$listing, fixed = TRUE)))
  expect_false(any(grepl("No unequal values were found", r$listing, fixed = TRUE)))
})

test_that("PROC COMPARE prints the equal-case NOTE and sets SYSINFO", {
  code <- paste(
    "data base; input id a; datalines;", "1 10", "2 20", ";", "run;",
    "proc compare base=base compare=base; run;",
    "%put SYSINFO=&sysinfo;", sep = "\n")
  r <- sas_run(code)
  expect_true(any(grepl("No unequal values were found", r$listing, fixed = TRUE)))
  expect_true(any(grepl("SYSINFO=0", r$log, fixed = TRUE)))
})

test_that("PROC COMPARE writes the OUT= data set", {
  code <- paste(
    "data base; input id a; datalines;", "1 10", "2 20", "3 30", ";", "run;",
    "data comp; set base; if id=2 then a=25; run;",
    "proc compare base=base compare=comp out=d; run;", sep = "\n")
  s <- sas_session(work = list(
    base = data.frame(id = 1:3, a = c(10, 20, 30)),
    comp = data.frame(id = 1:3, a = c(10, 25, 30))))
  s <- sas_proc_compare(s, base = "base", compare = "comp", out = "d")
  d <- sas_work(s)$d
  expect_identical(names(d), c("_TYPE_", "_OBS_", "id", "a"))
  expect_identical(nrow(d), 3L)
  expect_identical(d$a, c(0, 5, 0))
})

test_that("the step verb takes the R arguments of PROC COMPARE", {
  s <- sas_session(work = list(
    base = data.frame(id = 1:2, a = c(1, 2)),
    comp = data.frame(id = 1:2, a = c(1, 9))))
  s <- sas_proc_compare(s, base = "base", compare = "comp", id = "id")
  expect_true(any(grepl("Total Number of Values which Compare Unequal: 1.", sas_listing(s), fixed = TRUE)))
})

test_that("OUTSTATS= fails loud under strict mode because PROBT is approximate", {
  code <- paste(
    "data b; input id a; datalines;", "1 1", "2 2", "3 3", ";", "run;",
    "proc compare base=b compare=b outstats=os; run;", sep = "\n")
  old <- options(sasonr.strict = TRUE)
  on.exit(options(old), add = TRUE)
  expect_error(sas_run(code), class = "sasonr_unsupported")
})

test_that("OUTSTATS= computes with strict mode off and notes the approximate function", {
  code <- paste(
    "data b; input id a; datalines;", "1 1", "2 2", "3 3", ";", "run;",
    "proc compare base=b compare=b outstats=os; run;", sep = "\n")
  old <- options(sasonr.strict = FALSE)
  on.exit(options(old), add = TRUE)
  r <- sas_run(code)
  expect_true(any(grepl("approximate", r$log, ignore.case = TRUE)))
})

test_that("PROC COMPARE fails loud on what is not implemented", {
  one <- function(...) {
    a <- data.frame(id = 1:2, x = c(1, 2))
    b <- data.frame(id = 1:2, x = c(1, 9))
    sas_compare_df(a, b, ...)
  }
  # BY and an output data set
  expect_error(sas_run(paste("data a; input g $ x; datalines;", "a 1", "b 2", ";", "run;",
    "proc compare base=a compare=a out=o; by g; run;", sep = "\n")), class = "sasonr_unsupported")
  # a duplicate ID warns and the first observation takes part
  d <- data.frame(id = c(1, 1), x = c(1, 2))
  dup <- sas_compare_df(d, d, id = "id")
  expect_true(length(dup$dup_base) > 0L)
  expect_identical(dup$total_unequal, 0L)
  # a variable present on one side only
  a <- data.frame(id = 1:2, x = 1:2); b <- data.frame(id = 1:2, y = 1:2)
  expect_error(sas_compare_df(a, b, var = c("x", "y")), class = "sasonr_unsupported")
  # a character/numeric clash: counted and listed, not compared
  c1 <- data.frame(id = 1:2, x = c("5", "6")); c2 <- data.frame(id = 1:2, x = c(5, 6))
  cl <- sas_compare_df(c1, c2, id = "id")
  expect_identical(cl$conflicting, "x")
  expect_identical(nrow(cl$pairs), 0L)
  # PERCENT against a zero base: equal values are equal
  z1 <- data.frame(id = 1:2, x = c(0, 1)); z2 <- data.frame(id = 1:2, x = c(0, 2))
  expect_identical(sas_compare_df(z1, z2, method = "percent")$total_unequal, 1L)
})

test_that("MAXPRINT= limits the printed values and says so", {
  code <- paste("data b; do i=1 to 20; a=i; output; end; run;",
    "data c; set b; if i in (5,10,15) then a=a+100; run;",
    "proc compare base=b compare=c maxprint=2 nosummary; run;", sep = "\n")
  r <- sas_run(code)
  expect_true(any(grepl("MAXPRINT=(2,2) printing limit has been reached", r$listing, fixed = TRUE)))
  # LISTALL is implemented: it lists the variables that are only in one data set
  code2 <- paste("data b; input id a b; datalines;", "1 10 100", "2 20 200", ";", "run;",
    "data c; input id a; datalines;", "1 10", "2 20", ";", "run;",
    "proc compare base=b compare=c listall; run;", sep = "\n")
  r2 <- sas_run(code2)
  expect_true(any(grepl("Listing of Variables in WORK.B", r2$listing, fixed = TRUE)))
  # a documented option this does not implement still fails loud
  code3 <- paste("data a; input x; datalines;", "1", "2", ";", "run;",
    "proc compare base=a compare=a allstats; run;", sep = "\n")
  expect_error(sas_run(code3), class = "sasonr_unsupported")
})

test_that("PROC COMPARE turns a factor into its labels", {
  a <- data.frame(id = 1:2, f = factor(c("a", "b")))
  b <- data.frame(id = 1:2, f = factor(c("a", "c"), levels = c("a", "b", "c")))
  out <- sas_compare_df(a, b, id = "id", var = "f")
  expect_identical(out$total_unequal, 1L)
})

test_that("the Data Set Summary prints a real date-time", {
  code <- paste("data a; input x; datalines;", "1", "2", ";", "run;",
    "proc compare base=a compare=a; run;", sep = "\n")
  r <- sas_run(code)
  sm <- grep("^WORK\\.A", r$listing, value = TRUE)
  expect_true(length(sm) > 0L)
  expect_false(any(grepl("<datetime>", sm, fixed = TRUE)))
  expect_true(any(grepl("[0-9]{2}[A-Z]{3}[0-9]{2}:[0-9]{2}:[0-9]{2}", sm)))
})
