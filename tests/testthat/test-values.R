# The value layer (R/values.R): SAS operators and value rules as public
# functions.  Unit tests of the SAS semantics and the checker of the function
# layer.

test_that("every public value function passes the checker of the function layer", {
  fns <- sasonr.functions:::fn_layer_values
  fs <- mget(fns, envir = asNamespace("sasonr.functions"))
  expect_identical(
    vapply(fs, function(f) as.character(body(f)[[2]][[3]][[2]][[2]][[1]]), ""),
    stats::setNames(rep("fn_layer_value_call", length(fns)), fns)
  )
  expect_identical(
    lapply(fs, formals),
    lapply(mget(fns, envir = sasonr.functions:::fn_layer_value_impl), formals)
  )
  # LAG and DIF are functions of the function layer without a registry entry
  lagdif <- mget(c("sas_fn_lag", "sas_fn_dif"), envir = asNamespace("sasonr.functions"))
  expect_identical(
    vapply(lagdif, function(f) as.character(body(f)[[3]][[1]]), ""),
    c(sas_fn_lag = "fn_layer_call", sas_fn_dif = "fn_layer_call")
  )
  withr::local_options(sasonr.strict = TRUE)
  expect_identical(sas_fn_lag(1:2 + 0), c(NA, 1))
})

test_that("comparisons: missing values sort lowest, special missing values by kind", {
  a <- sas_na(".A")
  u <- sas_na("._")
  z <- sas_na(".Z")
  expect_identical(sas_lt(NA, -1e308), 1)
  expect_identical(sas_lt(u, NA), 1)
  expect_identical(sas_lt(NA, a), 1)
  expect_identical(sas_lt(a, z), 1)
  expect_identical(sas_eq(c(NA, a, u), c(NA, a, u)), c(1, 1, 1))
  expect_identical(sas_eq(a, NA), 0)
  expect_identical(sas_ne(a, NA), 1)
  expect_identical(sas_ge(c(1, NA), NA), c(1, 1))
  expect_identical(sas_gt(c(1, NA), NA), c(1, 0))
  expect_identical(sas_le(-0, 0), 1)
  # a logical vector counts as numeric
  expect_identical(sas_eq(NA, NA), 1)
  expect_identical(sas_eq(TRUE, 1), 1)
  # the result is a number, never missing
  testthat::expect_type(sas_eq(NA, 1), "double")
  expect_identical(sas_eq(numeric(), 1), numeric())
})

test_that("character comparisons ignore trailing blanks and compare bytes", {
  expect_identical(sas_eq("AB  ", "AB"), 1)
  expect_identical(sas_eq("", " "), 1)
  expect_identical(sas_lt(" A", "A"), 1)
  expect_identical(sas_lt("B", "a"), 1)
  expect_identical(sas_gt("\u00e9", "z"), 1)
  expect_error(sas_eq("1", 1), class = "sasonr_unsupported")
  expect_error(sas_lt(list(1), 1), class = "sasonr_error")
  expect_error(sas_eq("a", "b", colon = NA), class = "sasonr_error")
})

test_that("the colon modifier cuts both values to the shorter length in bytes", {
  expect_identical(sas_eq(c("ABC", "AXC", "A", "B", ""), "AB", colon = TRUE), c(1, 0, 1, 0, 1))
  expect_identical(sas_ne("ABC", "AB", colon = TRUE), 0)
  expect_identical(sas_lt("ABC", "AC", colon = TRUE), 1)
  expect_identical(sas_gt("B", "ABC", colon = TRUE), 1)
  expect_identical(sas_le("ABZ", "AB", colon = TRUE), 1)
  expect_identical(sas_ge("AA", "AB", colon = TRUE), 0)
  # trailing blanks count before the cut: "A " is cut to 2 bytes
  expect_identical(sas_eq("A ", "AB", colon = TRUE), 0)
  # lengths count bytes: "\u00e9" holds 2, so "\u00e9a" equals it cut to 2
  expect_identical(sas_eq("\u00e9a", "\u00e9", colon = TRUE), 1)
  # the cut may split a character: its first byte compares with "x"
  expect_identical(sas_gt("\u00e9", "x", colon = TRUE), 1)
  expect_error(sas_eq(1, 2, colon = TRUE), class = "sasonr_unsupported")
})

test_that("IN and BETWEEN-AND", {
  expect_identical(sas_in(c("A  ", "C", ""), c("A", "B", " ")), c(1, 0, 1))
  expect_identical(sas_in(c(NA, 1, sas_na(".A")), c(NA, 2)), c(1, 0, 0))
  expect_identical(sas_in(c(1, 3), list(1, 2)), c(1, 0))
  expect_identical(sas_in(c("AB1", "C", "XY"), c("AB", "X"), colon = TRUE), c(1, 0, 1))
  expect_identical(sas_in(1, numeric()), 0)
  expect_error(sas_in(1, "1"), class = "sasonr_unsupported")
  expect_identical(sas_between(c(NA, 1, 2, 3, 4), 1, 3), c(0, 1, 1, 1, 0))
  expect_identical(sas_between(c(1, 2, 3), 3, 1), c(1, 1, 1))
  expect_identical(sas_between(NA, NA, 1), 1)
  expect_identical(sas_between(c("b ", "d"), "a", "c"), c(1, 0))
})

test_that("truth values and logical operators: missing and 0 are false, results are 1 or 0", {
  expect_identical(sas_true(c(1, 0, NA, -2, sas_na(".A"))), c(TRUE, FALSE, FALSE, TRUE, FALSE))
  expect_identical(sas_true(c(TRUE, NA, FALSE)), c(TRUE, FALSE, FALSE))
  expect_error(sas_true("1"), class = "sasonr_unsupported")
  expect_identical(sas_and(c(1, 1, NA, 0), c(2, NA, 1, 1)), c(1, 0, 0, 0))
  expect_identical(sas_or(c(NA, 0, NA), c(NA, 0, 5)), c(0, 0, 1))
  expect_identical(sas_not(c(NA, 0, 3)), c(1, 1, 0))
  expect_identical(sas_not(numeric()), numeric())
})

test_that("BETWEEN orders special missing values among themselves, below numbers", {
  sm <- sas_na
  x <- c(sm(".A"), sm(".B"), sm("._"), NA, 1, sm(".Z"))
  expect_identical(sas_between(x, sm(".A"), sm(".B")), c(1, 1, 0, 0, 0, 0))
  expect_identical(sas_between(x, sm(".B"), sm(".A")), c(1, 1, 0, 0, 0, 0))
  expect_identical(sas_between(x, sm("._"), sm("._")), c(0, 0, 1, 0, 0, 0))
  expect_identical(sas_between(x, sm(".Z"), 1), c(0, 0, 0, 0, 1, 1))
})

test_that("arithmetic: missing operands, special missing values, overflow and division by 0", {
  a <- sas_na(".A")
  expect_identical(sas_add(c(1, NA), 2), c(3, NA))
  # a special missing operand gives the ordinary missing value
  r <- sas_mul(a, 2)
  expect_identical(sasonr.functions:::sas_miss_code(r), 1L)
  expect_identical(sasonr.functions:::sas_miss_code(sas_sub(1, a)), 1L)
  expect_identical(sasonr.functions:::sas_miss_code(sas_div(a, 2)), 1L)
  expect_identical(sasonr.functions:::sas_miss_code(sas_pow(a, 2)), 1L)
  expect_identical(sasonr.functions:::sas_miss_code(sas_neg(a)), 1L)
  expect_identical(sas_neg(c(2, -0)), c(-2, 0))
  expect_identical(sas_sub(0.3, 0.1), 0.3 - 0.1)
  # division by 0: a missing value and a data error
  w <- expect_warning(r <- sas_div(c(1, 0, NA), 0), class = "sasonr_data_error")
  expect_identical(r, c(NA_real_, NA_real_, NA_real_))
  expect_identical(conditionMessage(w), "Division by zero detected.")
  expect_no_warning(sas_div(NA, 0))
  # overflow
  w <- expect_warning(r <- sas_mul(1e200, c(1e200, 1)), class = "sasonr_data_error")
  expect_identical(r, c(NA, 1e200))
  expect_match(conditionMessage(w), "A number has become too large", fixed = TRUE)
  expect_warning(expect_identical(sas_add(1e308, 1e308), NA_real_), class = "sasonr_data_error")
  # invalid powers
  for (args in list(c(0, 0), c(0, -1), c(-8, 1 / 3))) {
    w <- expect_warning(r <- sas_pow(args[1], args[2]), class = "sasonr_data_error")
    expect_identical(r, NA_real_)
    expect_match(conditionMessage(w), "exponential operator", fixed = TRUE)
  }
  expect_identical(sas_pow(-8, 3), -512)
  expect_identical(sas_pow(NA, 0), NA_real_)
  expect_error(sas_add("1", 1), class = "sasonr_error")
  expect_identical(sas_add(TRUE, NA), NA_real_)
})

test_that("a data error inside a step goes to its log, not to a warning of the call", {
  s <- sas_session()
  sas_run("data dm; input age; datalines;\n45\n70\n;\nrun;", session = s)
  old <- sasonr:::sas_rt_active()
  sasonr:::sas_rt_active(s)
  on.exit(sasonr:::sas_rt_active(old), add = TRUE)
  expect_no_warning(r <- sas_div(1, 0))
  expect_identical(r, NA_real_)
})

test_that("concatenation, MIN and MAX operators", {
  expect_identical(sas_concat("AB  ", "C"), "AB  C")
  expect_identical(sas_concat("n=", 5), "n=           5")
  expect_identical(sas_concat(NA, "x"), "           .x")
  expect_identical(sas_concat(NA_character_, "x"), " x")
  expect_identical(sas_concat(c("a", "b"), character()), character())
  expect_identical(sas_min_op(c(NA, 3, sas_na(".A")), 1), c(NA, 1, sas_na(".A")))
  expect_identical(sas_max_op(c(NA, 3), 1), c(1, 3))
  expect_identical(sas_max_op("b ", "a"), "b ")
  expect_identical(sas_min_op("b", "a  "), "a  ")
})

test_that("FIRST. and LAST. flags", {
  g <- c("a", "a ", "b", "b", "c")
  expect_identical(sas_first(g), c(1, 0, 1, 0, 1))
  expect_identical(sas_last(g), c(0, 1, 0, 1, 1))
  a <- sas_na(".A")
  expect_identical(sas_first(c(NA, NA, a, a, 1)), c(1, 0, 1, 0, 1))
  expect_identical(sas_first(c(1, 1, 2), c(5, 6, 6)), c(1, 1, 1))
  expect_identical(sas_last(c(1, 1, 2), c(5, 5, 5)), c(0, 1, 1))
  expect_identical(sas_first(numeric()), numeric())
  expect_identical(sas_last(numeric()), numeric())
  expect_error(sas_first(), class = "sasonr_error")
  expect_error(sas_first(1:2 + 0, 1), class = "sasonr_error")
})

test_that("LAG and DIF over a whole vector", {
  expect_identical(sas_fn_lag(c(1, 2, 3)), c(NA, 1, 2))
  expect_identical(sas_fn_lag(c(1, 2, 3), 2), c(NA, NA, 1))
  expect_identical(sas_fn_lag(c("a", "b")), c(" ", "a"))
  a <- sas_na(".A")
  # LAG returns the value as stored, a special missing value included
  expect_identical(
    sasonr.functions:::sas_miss_code(sas_fn_lag(c(a, 1))[2]),
    sasonr.functions:::sas_miss_code(a)
  )
  expect_identical(sas_fn_dif(c(1, 4, 9, NA, 25)), c(NA, 3, 5, NA, NA))
  expect_identical(sas_fn_dif(c(1, 4, 9, 16), 2), c(NA, NA, 8, 12))
  expect_identical(sasonr.functions:::sas_miss_code(sas_fn_dif(c(1, a))[2]), 1L)
  expect_identical(sas_fn_lag(numeric()), numeric())
  expect_error(sas_fn_lag(1, 0), class = "sasonr_error")
  expect_error(sas_fn_lag(1, 1.5), class = "sasonr_error")
  expect_error(sas_fn_dif("a"), class = "sasonr_error")
  # with characters outside ASCII
  expect_identical(sas_fn_lag(c("\u00e9", "b")), c(" ", "\u00e9"))
})

test_that("the value of a character variable: cut and padded in bytes, numbers with BEST12.", {
  expect_identical(sas_as_char("ABCDE", 3), "ABC")
  expect_identical(sas_as_char(c("A", NA), 3), c("A  ", "   "))
  expect_identical(sas_as_char(3.5, 12), "         3.5")
  expect_identical(sas_as_char(NA_real_, 4), "    ")
  expect_identical(sas_as_char(c("abc", "d"), c(1, 2)), c("a", "d "))
  expect_identical(sas_as_char("x", 0), "")
  # lengths count bytes; a cut inside a character is not supported
  expect_identical(nchar(sas_as_char("\u00e9\u00e9", 4), "bytes"), 4L)
  expect_identical(sas_as_char("\u00e9", 3), "\u00e9 ")
  expect_error(sas_as_char("\u00e9\u00e9", 3), class = "sasonr_unsupported")
  expect_error(sas_as_char("a", -1), class = "sasonr_error")
  expect_error(sas_as_char("a", NA), class = "sasonr_error")
})

test_that("sas_cumsum() adds one row after the other in double precision", {
  seq_total <- function(x, init) {
    acc <- init
    out <- numeric(length(x))
    for (i in seq_along(x)) {
      if (!is.na(x[i])) {
        acc <- acc + x[i]
      }
      out[i] <- acc
    }
    out
  }
  x <- c(0.1, 0.2, NA, 1e16, 1, -1e16, sas_na(".A"), 0.3, -0, 2.5, 1e-300, -0.1, 7)
  for (init in c(0, 10, -2.5, 1e16)) {
    expect_identical(sas_cumsum(x, init), seq_total(x, init), info = init)
    expect_identical(sas_cumsum(rev(x), init), seq_total(rev(x), init), info = init)
  }
  expect_identical(sas_cumsum(numeric(), 3), numeric())
  expect_identical(sas_cumsum(rep(0.1, 10))[10], Reduce(`+`, rep(0.1, 10)))
  expect_error(sas_cumsum(c(1e308, 1e308)), class = "sasonr_unsupported")
})

test_that("the run-time names of earlier versions are gone", {
  ns <- getNamespaceExports("sasonr")
  expect_false(any(c("sas_rt_eq", "sas_rt_true", "sas_rt_rtrim", "sas_rt_iter_run") %in% ns))
  expect_false("chr_rtrim" %in% ns)
})

test_that("translated code calls the public functions", {
  code <- sas_translate(
    "data b; set a; by g; c = (x = 1) and not (s =: 'AB') or x in (1, 2);
     d = s || 't'; m = x <> 2; f = first.g; l = lag(x); k = dif(x); run;",
    work = list(a = data.frame(g = 1, x = 1, s = "ABC"))
  )$steps[[1]]$code
  for (fn in c("sas_eq", "sas_and", "sas_not", "sas_or", "sas_in", "sas_concat", "sas_max_op")) {
    expect_match(code, paste0(fn, "("), fixed = TRUE, info = fn)
  }
  expect_match(code, "colon = TRUE", fixed = TRUE)
  expect_match(code, "sas_first(g)", fixed = TRUE)
  expect_match(code, "sas_fn_lag(x, 1L)", fixed = TRUE)
  expect_match(code, "sas_fn_dif(x, 1L)", fixed = TRUE)
  expect_no_match(
    code,
    "sas_rt_(eq|and|not|or|in|concat|max_op|first|lag_vec|cmp_trunc|true|char)\\("
  )
})
