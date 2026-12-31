# A data error in a vectorised L1 step re-runs only the rows with an error
# (rerun_rows.R): the log, the data sets and the listing are those of the
# row-by-row run of the whole step.

# The run with the whole step re-run row by row and the run with only the
# rows with an error re-run; `used`: how many steps took the second path.
rerun_ab <- function(code, work = list()) {
  withr::local_options(sasonr.step_notes = TRUE, sasonr.on_error = "sas")
  full <- withr::with_options(
    list(sasonr.rerun_rows = FALSE),
    sas_run(code, work = work)
  )
  used <- 0L
  real <- rerun_rows
  local_mocked_bindings(
    rerun_rows = function(...) {
      env <- real(...)
      if (!is.null(env)) {
        used <<- used + 1L
      }
      env
    }
  )
  rows <- withr::with_options(
    list(sasonr.rerun_rows = TRUE, sasonr.rerun_rows_min = 0L),
    sas_run(code, work = work)
  )
  list(full = full, rows = rows, used = used)
}

expect_rerun_same <- function(r, used) {
  expect_identical(r$rows$log, r$full$log)
  expect_identical(r$rows$work, r$full$work)
  expect_identical(r$rows$listing_pages, r$full$listing_pages)
  expect_identical(r$used, used)
}

test_that("a SET step re-runs only its rows with a data error", {
  # 1000 rows (the errors at rows 777, 778 and 900 to 902; fewer rows leave
  # too small a search budget, max(32, rows / 16) runs, for these errors)
  code <- "data a;
  do i = 1 to 1000;
    x = (i not in (777, 778)) * mod(i, 97) + (mod(i, 97) = 0);
    y = 1 + 8 * (900 <= i <= 902);
    s = put(i, z5.);
    output;
  end;
run;
data b(rename = (z = ratio) drop = i);
  set a(where = (i > 5) firstobs = 2);
  label z = 'Ratio';
  format z 8.3;
  z = i / x;
  t = substr(s, y, 2);
  if x > 95 then w = log(x - 95);
  v = z + 1;
run;
proc print data = b(firstobs = 770 obs = 775); run;"
  r <- rerun_ab(code)
  expect_rerun_same(r, 1L)
  expect_match(r$rows$log, "^i=777 .*_ERROR_=1 _N_=771$", all = FALSE)
})

test_that("an INPUT step with invalid data is re-run as a whole", {
  recs <- sprintf("%d %s", 1:600, ifelse(1:600 %in% c(307, 309, 310), "abc", "12"))
  code <- paste0(
    "data c;\n  input id v;\n  w = v * 2;\ndatalines;\n",
    paste(recs, collapse = "\n"),
    "\n;\nrun;"
  )
  r <- rerun_ab(code)
  expect_rerun_same(r, 0L)
  expect_identical(sum(startsWith(r$rows$log, "RULE:")), 1L)
})

test_that("the ERRORS= limit and the merged NOTEs count all rows", {
  code <- "data a;
  do i = 1 to 2000;
    x = (i < 1000 or i > 1030) * i;
    output;
  end;
run;
data b;
  set a;
  y = 1 / x;
  z = log(x) + y;
run;"
  r <- rerun_ab(code)
  expect_rerun_same(r, 1L)
  expect_match(r$rows$log, "Limit set by ERRORS= option reached", all = FALSE)
})

test_that("NONOTES and a data set read by sas_run() keep the full re-run's log", {
  r <- rerun_ab(
    "options nonotes; data b; set big; z = x / y; run; options notes;",
    work = list(big = data.frame(x = as.numeric(1:200), y = rep(c(1, 0, 2, 3), 50)))
  )
  expect_rerun_same(r, 0L)
  r <- rerun_ab(
    "data b; set big; z = x / y; run;",
    work = list(big = data.frame(x = as.numeric(1:200), y = c(0, rep(1, 199))))
  )
  expect_rerun_same(r, 1L)
})

test_that("steps that do not qualify are re-run as a whole", {
  base <- "data a; do i = 1 to 100; x = mod(i, 50); output; end; run;\n"
  # a subsetting IF (not one observation per iteration), _N_, PUT, a data
  # error on every row
  for (step in c(
    "data b; set a; if i > 3; y = 1 / x; run;",
    "data b; set a; y = 1 / x; n = _n_; run;",
    "data _null_; set a; y = 1 / x; put y=; run;",
    "data b; set a; y = log(-1 - x); run;"
  )) {
    r <- rerun_ab(paste0(base, step))
    expect_rerun_same(r, 0L)
  }
})

test_that("the readers and functions of a step decide whether it qualifies", {
  tr <- list(level = "L1", exprs = list(quote(x <- sas_rt_ds(work, "a"))))
  expect_true(rerun_rows_qualifies(tr, tr))
  tr2 <- tr
  tr2$level <- "L2"
  expect_false(rerun_rows_qualifies(tr2, tr))
  tr3 <- list(level = "L1", exprs = list(quote(y <- sas_rt_hash_lookup(h, k)), tr$exprs[[1]]))
  expect_false(rerun_rows_qualifies(tr3, tr))
  tr4 <- list(
    level = "L1",
    exprs = list(quote(x <- sas_rt_ds(work, "a")), quote(f(x[, 1], function(a, b) a)))
  )
  expect_true(rerun_rows_qualifies(tr4, tr))
})
