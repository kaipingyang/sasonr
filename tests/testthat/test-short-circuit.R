# AND / OR in the condition of an IF statement: the right operand is not
# evaluated where the left one decides the result (no NOTE, no _ERROR_, no
# missing-value place); LAG in the right operand still updates its queue on
# every row.  In an assignment both operands are evaluated.  IFN evaluates all
# its arguments.

sc_prog <- "data a; input x @@; datalines;
0 2 -1 5
;
data b; set a;
  if x ne 0 and 10 / x > 1 then f = 1; else f = 0;
  if x = 0 or 10 / x > 1 then g = 1; else g = 0;
  if x > 0 and lag(x) > 0 then h = 1; else h = 0;
  l = lag(x);
run;
data c; set a; y = ifn(x ne 0, 10 / x, 0); run;
data d; set a; if x ne 0 and (x > 0 and 10 / x > 1) then f = 1; run;
"

test_that("the right operand of AND / OR runs only on the rows the left one does not decide", {
  seen <- NULL
  b <- function(i) {
    seen <<- i
    c(1, 0)
  }
  expect_identical(sas_and(c(0, 1, NA, 1), b), c(0, 1, 0, 0))
  expect_identical(seen, c(2L, 4L))
  expect_identical(sas_or(c(1, 0, 1, NA), b), c(1, 1, 1, 0))
  expect_identical(seen, c(2L, 4L))
  # a decided scalar left operand: the right one is not evaluated
  seen <- NULL
  expect_identical(sas_and(0, b), 0)
  expect_identical(sas_or(5, b), 1)
  expect_null(seen)
  # the values of LAG calls are passed in for every row
  expect_identical(
    sas_and(c(1, 0, 1), function(i, p) p[[1]][i], list(c(0, 7, 3))),
    c(0, 0, 1)
  )
})

test_that("sas_and / sas_or masked form agrees with the plain form on the domain", {
  vals <- c(0, 1, NA, 2, -1, 1e-300, -1e-300)
  for (op in c("and", "or")) {
    for (a in vals) {
      for (b in vals) {
        plain <- if (op == "and") sas_and(a, b) else sas_or(a, b)
        masked <- if (op == "and") {
          sas_and(a, function(i) b)
        } else {
          sas_or(a, function(i) b)
        }
        expect_identical(masked, plain, info = paste(op, a, b))
      }
    }
  }
})

test_that("short-circuit AND / OR in vectorised steps: no NOTE, LAG queue on every row", {
  withr::local_options(sasonr.step_notes = TRUE)
  tr <- sas_translate(sc_prog)
  lv <- vapply(tr$steps, `[[`, "", "level")
  expect_true(all(lv[2:4] %in% c("L1", "L2")))
  expect_true(grepl("sas_and(", tr$steps[[2]]$code, fixed = TRUE))
  expect_true(grepl("sas_or(", tr$steps[[2]]$code, fixed = TRUE))
  for (level in c("auto", "L3")) {
    res <- sas_run(sc_prog, level = level)
    b <- res$work$b
    expect_identical(b$f, c(0, 1, 0, 1), info = level)
    expect_identical(b$g, c(1, 1, 0, 1), info = level)
    expect_identical(b$h, c(0, 0, 0, 0), info = level)
    expect_identical(b$l, c(NA_real_, 0, 2, -1), info = level)
    expect_identical(res$work$c$y, c(0, 5, -10, 2), info = level)
    expect_identical(res$work$d$f, c(NA_real_, 1, NA_real_, 1), info = level)
    m <- msgs(res)
    # only IFN (line 10) divides by zero
    expect_identical(
      grep("Division by zero", m, value = TRUE),
      "NOTE: Division by zero detected at line 10 column 35.",
      info = level
    )
    expect_identical(sum(grepl("_ERROR_=1", m)), 1L, info = level)
    # the division's place in the step-end NOTE
    expect_identical(
      sum(grepl("^NOTE: Mathematical operations could not be performed", m)),
      1L,
      info = level
    )
    expect_true(any(grepl("^ +1 at 10:35 *$", m)), info = level)
  }
})

test_that("a LAG next to a division in a skipped right operand still updates its queue", {
  # LAG runs on every row (queue ., 0, 2, -1): k is 1 on row 4 only; were it
  # run only where x > 0, row 4 would see 2
  code <- "data a; input x @@; datalines;
0 2 -1 5
;
data b; set a; if x > 0 and (10 / x > 1 and lag(x) = -1) then k = 1; else k = 0; run;
"
  for (level in c("auto", "L3")) {
    res <- sas_run(code, level = level)
    expect_identical(res$work$b$k, c(0, 0, 0, 1), info = level)
    expect_false(any(grepl("Division by zero", msgs(res))), info = level)
  }
  code_l3 <- sas_translate(code, level = "L3")$steps[[2]]$code
  expect_true(grepl("sas_and(", code_l3, fixed = TRUE))
  expect_true(grepl("list(sas_rt_lag(.lags", code_l3, fixed = TRUE))
})

test_that("the skipped right operand of AND records no missing-value place", {
  code <- "data a; input x @@; datalines;
. 1
;
data b; set a; if x ne . and x + 1 > 1 then f = 1; else f = 0; run;
data c; set a; if x = . or x + 1 > 1 then f = 1; else f = 0; run;
"
  for (level in c("auto", "L3")) {
    res <- sas_run(code, level = level)
    expect_identical(res$work$b$f, c(0, 1), info = level)
    expect_identical(res$work$c$f, c(1, 1), info = level)
    expect_false(any(grepl("Missing values were generated", msgs(res))), info = level)
  }
})

test_that("a right operand of comparisons only keeps the plain AND / OR", {
  tr <- sas_translate("data a; x = 1; y = 2; z = x > 0 and y > 1; run;")
  expect_false(grepl("_sc(", tr$steps[[1]]$code, fixed = TRUE))
})

test_that("AND / OR in an assignment evaluate both operands", {
  withr::local_options(sasonr.step_notes = TRUE)
  code <- "data d; a = 0; b = 0; c = 0;
  r = a & not b ** c;
run;
"
  for (level in c("auto", "L3")) {
    res <- sas_run(code, level = level)
    expect_identical(res$work$d$r, 0, info = level)
    expect_true(
      any(grepl(
        "Invalid argument\\(s\\) to the exponential operator .* at line 2 column",
        msgs(res)
      )),
      info = level
    )
  }
})
