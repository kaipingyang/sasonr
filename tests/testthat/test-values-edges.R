# The value layer: DIF with special missing values and overflow, character
# missing values, logical NA and recycling, the sum statement kernel.

dif_codes <- function(x) ifelse(is.na(x), sasonr.functions:::sas_miss_code(x), -1L)

dif_x <- c(1, sas_missing(".A"), 3, sas_missing(".Z"), sas_missing("._"), 5, NA, 8)

test_that("DIF of a special missing value is the ordinary missing value, in every kind of step", {
  a <- sas_missing(".A")
  z <- sas_missing(".Z")
  u <- sas_missing("._")
  want_l <- dif_codes(c(1, a, 3, z, u))
  # vectorised (an unconditional call) and row by row (a call inside IF)
  for (stmt in c("d = dif(x); l = lag(x);", "if x ne 99 then d = dif(x); l = lag(x);")) {
    for (level in c("auto", "L3")) {
      info <- paste(stmt, level)
      r <- sas_run(
        paste("data o; set a;", stmt, "run;"),
        work = list(a = data.frame(x = dif_x)),
        level = level
      )
      d <- r$work$o$d
      expect_true(all(is.na(d)), info = info)
      expect_identical(unique(dif_codes(d)), 1L, info = info)
      # LAG returns the value as stored
      expect_identical(dif_codes(r$work$o$l)[2:6], want_l, info = info)
      # DIF writes no missing-value NOTE
      expect_false(
        any(grepl("Missing values were generated", sas_log(r, echo = FALSE))),
        info = info
      )
    }
  }
  r <- sas_run("data o; set a; d2 = dif2(x); run;", work = list(a = data.frame(x = dif_x)))
  expect_identical(r$work$o$d2, c(NA, NA, 2, NA, NA, NA, NA, 3))
  expect_identical(sasonr.functions:::sas_miss_code(sas_fn_dif(c(1, a, 3)))[2:3], c(1L, 1L))
})

test_that("DIF whose subtraction overflows: a missing value and the data error of a too large number", {
  prog <- "data a;
  input x;
  datalines;
1e308
-1e308
5
1e308
-1e308
;
run;
data o;
  set a;
  d = dif(x);
run;
data p;
  set a;
  if x ne 99 then d = dif(x);
run;"
  withr::local_options(sasonr.step_notes = TRUE)
  r <- sas_run(prog)
  for (ds in c("o", "p")) {
    expect_identical(r$work[[ds]]$d, c(NA, NA, 5 + 1e308, 1e308 - 5, NA), info = ds)
  }
  l <- sas_log(r, echo = FALSE)
  expect_true(
    "NOTE: A number has become too large at line 13 column 7. The number is >1.80E+308 or <-1.80E+308." %in%
      l
  )
  expect_true(
    "NOTE: A number has become too large at line 17 column 23. The number is >1.80E+308 or <-1.80E+308." %in%
      l
  )
  expect_true("x=-1E308 d=. _ERROR_=1 _N_=2" %in% l)
  expect_true(any(grepl("2 at 13:7", l, fixed = TRUE)))
  expect_true(any(grepl("2 at 17:23", l, fixed = TRUE)))
  w <- expect_warning(v <- sas_fn_dif(c(1e308, -1e308)), class = "sasonr_data_error")
  expect_identical(v, c(NA_real_, NA_real_))
  expect_match(conditionMessage(w), "A number has become too large", fixed = TRUE)
})

test_that("NA in a character vector is the blank value", {
  expect_identical(sas_eq(NA_character_, "X"), 0)
  expect_identical(sas_eq(NA_character_, "  "), 1)
  expect_identical(sas_lt(NA_character_, "a"), 1)
  expect_identical(sas_in(c("a", NA), "b"), c(0, 0))
  expect_identical(sas_in(c("a", NA), ""), c(0, 1))
  expect_identical(sas_between(NA_character_, "b", "c"), 0)
  expect_identical(sas_first(c("a", NA, "")), c(1, 1, 0))
  expect_identical(sas_last(c(NA, "")), c(0, 1))
  expect_identical(sas_max_op(NA_character_, "a"), "a")
  # the blank value " " (the missing value of a $1 variable)
  expect_identical(sas_min_op(NA_character_, "a"), " ")
  expect_identical(sas_fn_lag(c(NA, "b")), c(" ", " "))
  expect_identical(sas_eq(NA_character_, "a", colon = TRUE), sas_eq(" ", "a", colon = TRUE))
  expect_identical(sas_concat(NA_character_, "a"), " a")
  expect_identical(sas_as_char(NA_character_, 3), "   ")
  # the sas_fn_* functions read it as the blank value " " too (TRIMN of a
  # blank value is the zero-length value)
  expect_identical(sas_fn_trimn(NA_character_), "")
})

test_that("a logical NA is the numeric missing value; lengths recycle with the values", {
  expect_identical(sas_concat(NA, "a"), "           .a")
  expect_identical(sas_as_char(NA, 12), "           .")
  expect_identical(sas_as_char(NA, 12), sas_as_char(NA_real_, 12))
  expect_identical(sas_as_char("a", c(2, 3)), c("a ", "a  "))
  expect_identical(sas_as_char(c("abc", "d"), 2), c("ab", "d "))
  expect_identical(sas_as_char(character(), 2), character())
})

test_that("sas_cumsum() is the running total of the sum statement of translated code", {
  set.seed(5)
  x <- c(runif(50, -1e6, 1e6), NA, sas_missing(".B"), 1e16, -1e16)
  expect_identical(sas_cumsum(x, 3), sas_rt_cumsum(x, 3, length(x)))
  b <- body(sasonr.functions:::fn_layer_value_impl$sas_cumsum)
  expect_true("sas_rt_cumsum" %in% all.names(b))
  expect_false("fcumsum" %in% all.names(b))
})

test_that("an operator whose result overflows: the data error of a too large number per value", {
  prog <- "data a;
  input b;
  c = b * b;
  d = 2 * b * b;
  e = b / 1e-300;
  f = c + 1;
  datalines;
1e300
1
-1e300
;
run;"
  withr::local_options(sasonr.step_notes = TRUE)
  r <- sas_run(prog)
  w <- r$work$a
  expect_identical(w$c, c(NA, 1, NA))
  expect_identical(w$f, c(NA, 2, NA))
  l <- sas_log(r, echo = FALSE)
  big <- function(line, col) {
    sprintf(
      "NOTE: A number has become too large at line %d column %d. The number is >1.80E+308 or <-1.80E+308.",
      line,
      col
    )
  }
  expect_identical(sum(l == big(3, 9)), 2L)
  expect_identical(sum(l == big(4, 13)), 2L)
  expect_identical(sum(l == big(5, 9)), 2L)
  expect_true("b=1E300 c=. d=. e=. f=. _ERROR_=1 _N_=1" %in% l)
  expect_true(any(grepl("2 at 6:9", l, fixed = TRUE)))
  expect_true(any(grepl("^ +2 at 3:9 +2 at 4:13 +2 at 5:9 *$", l)))
  w <- expect_warning(v <- sas_mul(1e300, c(1e300, 2)), class = "sasonr_data_error")
  expect_identical(v, c(NA, 2e300))
  expect_match(conditionMessage(w), "A number has become too large", fixed = TRUE)
})

test_that("a constant operation on a constant folded to a missing value is folded too", {
  prog <- "data a;
  input a;
  y1 = 5 + 1 / 0;
  y2 = 2 * (3 + 1 / 0);
  y3 = -(1 / 0) + 4;
  y4 = a * (2 + 1 / 0);
  y5 = 5 + 1e200 * 1e200;
  y6 = a + -1e300 * 1e300;
  y7 = 1e200 * 1e200;
  datalines;
1
2
;
run;"
  withr::local_options(sasonr.step_notes = TRUE)
  r <- sas_run(prog)
  w <- r$work$a
  expect_true(all(is.na(unlist(w[paste0("y", 1:7)]))))
  l <- sas_log(r, echo = FALSE)
  expect_identical(sum(grepl("Division by zero detected during the compilation phase", l)), 4L)
  expect_true(
    "NOTE: A number has become too large during the compilation phase, detected at line 7 column 18." %in%
      l
  )
  expect_true(
    "NOTE: A number has become too large during the compilation phase, detected at line 8 column 19." %in%
      l
  )
  expect_identical(sum(l == "      The number is >1.80E+308 or <-1.80E+308."), 3L)
  # compile time: the outer operation before the inner one, without counts
  expect_true(any(grepl("^ +3:10 +4:10 +4:15 +6:15 +7:10 *$", l)))
  # run time: the unary minus of a folded missing value and the operations
  # with a variable operand
  expect_true(any(grepl("^ +2 at 5:12 +2 at 6:10 +2 at 8:10 *$", l)))
  expect_false(any(grepl("Mathematical operations", l, fixed = TRUE)))
  expect_false(any(grepl("_ERROR_=1", l, fixed = TRUE)))
})
