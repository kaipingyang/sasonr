test_that("has_subnormal() finds a subnormal number among zeros and missing values", {
  tiny <- 2.2250738585072014e-308 / 4
  expect_false(has_subnormal(c(1, 0, NA, -3)))
  expect_false(has_subnormal(c(NA_real_, NA_real_)))
  expect_false(has_subnormal(c(0, 0, -0)))
  expect_true(has_subnormal(c(0, NA, 5, -tiny)))
  expect_true(has_subnormal(c(tiny, 2)))
  # base min() without collapse: all-missing vectors stay quiet, infinities
  # and the smallest normal number are not subnormal
  expect_no_warning(expect_false(has_subnormal(c(NA_real_, NaN, NA_real_))))
  expect_false(has_subnormal(c(Inf, -Inf, NaN)))
  expect_false(has_subnormal(c(2.2250738585072014e-308, -2.2250738585072014e-308)))
  expect_true(has_subnormal(c(NaN, Inf, 5e-324, NA)))
})

test_that("a truth value skips the subnormal scan only for 0/1 operators", {
  tiny <- 2.2250738585072014e-308 / 4
  x <- c(1, tiny)
  # a raw value still fails loud, also inside AND / OR / NOT
  expect_error(sas_true(x), class = "sasonr_unsupported")
  expect_error(sas_and(x, 1), class = "sasonr_unsupported")
  expect_error(sas_or(c(0, 0), x), class = "sasonr_unsupported")
  expect_error(sas_not(x), class = "sasonr_unsupported")
  # the comparison checks its operands: a number below the smallest normal
  # number compares as 0 with any other number, two of them fail loud
  expect_identical(sas_true(sas_gt(x, 0)), c(TRUE, FALSE))
  expect_error(sas_gt(x, tiny), class = "sasonr_unsupported")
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
  expect_false(grepl("dplyr::case_when(", txt, fixed = TRUE))
  expect_match(txt, "sas_true(sas_lt(x, 3)) ~ sas_as_char(\"lo\", 2L)", fixed = TRUE)
  expect_false(grepl("function(.i)", txt, fixed = TRUE))
  expect_identical(r$work$b$g, c("lo", "md", "m", "hi", "md"))
  expect_identical(r$work$b$w, c(NA, 0, NA, 1, 0))
})

test_that("masked chains are linear in arms and rows", {
  skip_if_not_perf()
  chain <- function(k) {
    arms <- paste0("else if x < ", seq_len(k), " then g = ", seq_len(k), ";")
    paste(
      "data b; set a; if missing(x) then g = 0;",
      paste(arms, collapse = "\n"),
      "else g = -1; run;"
    )
  }
  best <- function(code, n) {
    d <- tibble::tibble(x = rep_len(c(NA, 0.5, 3.5, 150, 400), n))
    min(vapply(1:3, function(k) system.time(sas_run(code, work = list(a = d)))[["elapsed"]], 0))
  }
  best(chain(5), 100)
  # arms: 50 vs 200 (linear: about 4)
  expect_lt(best(chain(200), 1000) / best(chain(50), 1000), 8)
  # rows: 5e4 vs 2e5
  expect_lt(best(chain(20), 2e5) / best(chain(20), 5e4), 6)
})

test_that("comparisons take a number below the smallest normal number as 0", {
  code <- "data p; input hx $16.; x = input(hx, hex16.); datalines;
0000000000000001
8000000000000001
0000000000000000
0010000000000000
;
data o; set p; gt0 = (x > 0); eq0 = (x = 0); le0 = (x <= 0); lt1 = (x < 1);
  if x > 0 then c = 1; else if x < 0 then c = -1; else c = 0; drop hx; run;
data w; set p; where x > 0; run;"
  r <- sas_run(code)
  o <- r$work$o
  expect_identical(o$gt0, c(0, 0, 0, 1))
  expect_identical(o$eq0, c(1, 1, 1, 0))
  expect_identical(o$le0, c(1, 1, 1, 0))
  expect_identical(o$lt1, c(1, 1, 1, 1))
  expect_identical(o$c, c(0, 0, 0, 1))
  expect_identical(nrow(r$work$w), 1L)
  rows <- sas_run(code, level = "L3")
  expect_identical(r$work, rows$work)
})
