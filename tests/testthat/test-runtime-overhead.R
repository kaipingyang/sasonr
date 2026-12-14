test_that("has_subnormal() finds a subnormal number among zeros and missing values", {
  tiny <- 2.2250738585072014e-308 / 4
  expect_false(has_subnormal(c(1, 0, NA, -3)))
  expect_false(has_subnormal(c(NA_real_, NA_real_)))
  expect_false(has_subnormal(c(0, 0, -0)))
  expect_true(has_subnormal(c(0, NA, 5, -tiny)))
  expect_true(has_subnormal(c(tiny, 2)))
})

test_that("a truth value skips the subnormal scan only for 0/1 operators", {
  tiny <- 2.2250738585072014e-308 / 4
  x <- c(1, tiny)
  # a raw value still fails loud, also inside AND / OR / NOT
  expect_error(sas_true(x), class = "sasonr_unsupported")
  expect_error(sas_and(x, 1), class = "sasonr_unsupported")
  expect_error(sas_or(c(0, 0), x), class = "sasonr_unsupported")
  expect_error(sas_not(x), class = "sasonr_unsupported")
  # the comparison checks its operands
  expect_error(sas_true(sas_gt(x, 0)), class = "sasonr_unsupported")
  y <- c(1, NA, 3)
  expect_identical(sas_true(sas_gt(y, 2)), c(FALSE, FALSE, TRUE))
  expect_identical(sas_and(sas_gt(y, 0), sas_lt(y, 3)), c(1, 0, 0))
  expect_identical(sas_true(sas_f_missing(y)), c(FALSE, TRUE, FALSE))
})

test_that("an ELSE IF chain without effects runs each branch on undecided rows", {
  code <- "data a; input x @@; datalines;
1 5 . 9 3
;
data b; set a; length g $2;
if missing(x) then g = 'm'; else if x < 3 then g = 'lo';
else if x < 7 then g = 'md'; else g = 'hi';
select; when (x > 4) z = 1; when (x > 2) z = 2; otherwise z = 3; end;
if x > 2 then do; if x > 6 then w = 1; else w = 0; end;
run;"
  r <- sas_run(code)
  rows <- sas_run(code, level = "L3")
  expect_identical(r$work, rows$work)
  expect_identical(unclass(sas_log(r)), unclass(sas_log(rows)))
  txt <- paste(as.character(sas_script(r)), collapse = "\n")
  expect_false(grepl("case_when(", txt, fixed = TRUE))
  expect_match(txt, "(function(.i) sas_true(sas_lt(x[.i], 3)))", fixed = TRUE)
  expect_identical(r$work$b$g, c("lo", "md", "m", "hi", "md"))
  expect_identical(r$work$b$w, c(NA, 0, NA, 1, 0))
})
