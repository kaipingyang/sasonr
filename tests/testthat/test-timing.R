# options(sasonr.timing = TRUE): the time of each step in `$timing`.

test_that("without the option a run measures nothing and has no $timing", {
  withr::local_options(sasonr.timing = NULL)
  # (no clock is read when the option is off)
  local_mocked_bindings(timing_clock = function() stop("clock read"))
  r <- sas_run("data a; x = 1; run; proc sort data=a; by x; run;")
  expect_false("timing" %in% names(unclass(r)))
  expect_null(r$timing)
})

test_that("$timing has a row per step and one for the end of the run", {
  withr::local_options(sasonr.timing = TRUE)
  r <- sas_run(
    "data a; do i = 1 to 5; x = i * 2; output; end; run;
proc sort data=a; by descending i; run;
proc sql; create table b as select i, x from a where i > 2; quit;
data c; set b; retain s 0; s = s + x; if s > 10 then put s=; run;"
  )
  tm <- r$timing
  expect_s3_class(tm, "tbl_df")
  expect_named(
    tm,
    c("step", "line", "kind", "level", "translate", "read", "execute", "write", "log", "total")
  )
  expect_identical(
    tm$kind,
    c("DATA", "PROC SORT", "PROC SQL CREATE_TABLE", "DATA", "(end of run)")
  )
  expect_identical(tm$line, c(1L, 2L, 3L, 4L, NA))
  expect_identical(tm$level[2:3], c("PROC", "SQL"))
  expect_true(all(tm$level[c(1, 4)] %in% c("L1", "L2", "L3")))
  expect_true(is.na(tm$level[5]))
  phases <- as.matrix(tm[c("translate", "read", "execute", "write", "log")])
  expect_true(all(phases >= 0))
  expect_equal(tm$total, rowSums(phases))
})

test_that("the rows add up to the time of the run", {
  withr::local_options(sasonr.timing = TRUE)
  t0 <- proc.time()[[3L]]
  r <- sas_run(
    "data a; do i = 1 to 100; output; end; run; proc means data=a noprint; var i; output out=m mean=mi; run;"
  )
  elapsed <- proc.time()[[3L]] - t0
  expect_lte(sum(r$timing$total), elapsed + 1e-6)
})

test_that("reading and writing members of a permanent library are timed apart", {
  testthat::skip_if_not(haven_writes_sas(), "haven cannot write formats to .sas7bdat files")
  d <- withr::local_tempdir()
  withr::local_options(sasonr.timing = TRUE)
  r <- sas_run(paste0(
    "libname out '",
    d,
    "';\ndata out.a; do i = 1 to 50; output; end; run;\n",
    "data b; set out.a; run;"
  ))
  tm <- r$timing
  expect_identical(tm$kind, c("DATA", "DATA", "(end of run)"))
  expect_gt(tm$write[1], 0)
  # a new session reads the file
  r2 <- sas_run(paste0("libname out '", d, "';\ndata b; set out.a; run;"))
  expect_gt(r2$timing$read[1], 0)
})

test_that("a PROC SQL statement that reads a library member times the read", {
  testthat::skip_if_not(haven_writes_sas(), "haven cannot write formats to .sas7bdat files")
  d <- withr::local_tempdir()
  sas_run(paste0("libname out '", d, "';\ndata out.a; do i = 1 to 20; output; end; run;"))
  withr::local_options(sasonr.timing = TRUE)
  r <- sas_run(paste0(
    "libname out '",
    d,
    "';\nproc sql; create table out.b as select i from out.a where i > 5; quit;"
  ))
  tm <- r$timing
  expect_identical(tm$kind[1], "PROC SQL CREATE_TABLE")
  expect_gt(tm$read[1], 0)
  expect_gt(tm$write[1], 0)
})
