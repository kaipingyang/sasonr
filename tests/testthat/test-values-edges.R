# The value layer: DIF with special missing values and overflow, character
# missing values, logical NA and recycling, the sum statement kernel.

dif_codes <- function(x) ifelse(is.na(x), sasonr:::sas_miss_code(x), -1L)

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
  expect_identical(sasonr:::sas_miss_code(sas_f_dif(c(1, a, 3)))[2:3], c(1L, 1L))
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
  w <- expect_warning(v <- sas_f_dif(c(1e308, -1e308)), class = "sasonr_data_error")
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
  expect_identical(sas_by_first(c("a", NA, "")), c(1, 1, 0))
  expect_identical(sas_by_last(c(NA, "")), c(0, 1))
  expect_identical(sas_max_op(NA_character_, "a"), "a")
  # the blank value " " (the missing value of a $1 variable)
  expect_identical(sas_min_op(NA_character_, "a"), " ")
  expect_identical(sas_f_lag(c(NA, "b")), c(" ", " "))
  expect_identical(sas_eq(NA_character_, "a", colon = TRUE), sas_eq(" ", "a", colon = TRUE))
  expect_identical(sas_concat(NA_character_, "a"), " a")
  expect_identical(sas_as_char(NA_character_, 3), "   ")
  # the sas_f_* functions read it as the blank value " " too (TRIMN of a
  # blank value is the zero-length value)
  expect_identical(sas_f_trimn(NA_character_), "")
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
  b <- body(sasonr:::fn_layer_value_impl$sas_cumsum)
  expect_true("sas_rt_cumsum" %in% all.names(b))
  expect_false("fcumsum" %in% all.names(b))
})
