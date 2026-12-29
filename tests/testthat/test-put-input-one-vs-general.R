# The one-value paths of PUT() and INPUT() (row-wise code) against the general
# paths: put_value1() and the whole-number branch of sas_fmt_best() against
# sas_format() of two values, the one-field branch of input_read() against two
# fields, and the wrapper branch fn_layer_fast_fmt() against the general call
# of the function layer (values, log and _ERROR_ of a whole step).

err_text <- function(e) paste("error:", conditionMessage(e))

put_input_values <- function() {
  set.seed(20261212)
  mag <- 10^stats::runif(300, -12, 17)
  ints <- c(
    0,
    1,
    9,
    10,
    99,
    100,
    12345,
    999999,
    1e6,
    99999999,
    1e8,
    2^31,
    2^53,
    2^53 + 2,
    1e15,
    1e16,
    1e17
  )
  ties <- c(
    0.5,
    1.5,
    2.5,
    0.125,
    0.005,
    0.015,
    1.005,
    2.675,
    12345.5,
    0.05,
    0.45,
    9.995,
    99.5,
    999.95
  )
  dates <- c(-138062, -138061, -1, 0, 1, 22000, 22000.7, 2936548, 2936549, 6999999)
  dts <- c(dates * 86400, 1.9e9, 1.9e9 + 0.5, -0.5, 86399.5, 86399.95, 1e9 + 0.4999999)
  c(
    mag,
    -mag[1:150],
    ints,
    -ints,
    ties,
    -ties,
    dates,
    dts,
    -0,
    5e-324,
    -5e-324,
    1e-310,
    2.2250738585072014e-308,
    1e300,
    -1e300,
    .Machine$double.xmax,
    Inf,
    -Inf,
    NA_real_,
    sas_missing(".A"),
    sas_missing("._")
  )
}

test_that("PUT of one number agrees with the general path", {
  fmts <- c(
    "8.",
    "8.2",
    "12.4",
    "3.",
    "5.1",
    "f10.3",
    "20.14",
    "z6.",
    "z8.2",
    "z3.",
    "comma12.2",
    "comma8.",
    "comma5.",
    "comma20.3",
    "best12.",
    "best8.",
    "best4.",
    "best16.",
    "best20.",
    "date9.",
    "date7.",
    "date11.",
    "date5.",
    "yymmdd10.",
    "yymmdd8.",
    "yymmddn8.",
    "yymmdds10.",
    "mmddyy10.",
    "ddmmyy10.",
    "e8601da10.",
    "datetime20.",
    "datetime16.",
    "datetime19.2",
    "e8601dt19.",
    "is8601da10."
  )
  x <- put_input_values()
  n_fast <- 0L
  for (ft in fmts) {
    f <- sasonr.functions:::sas_fmt_text(ft)
    for (v in x) {
      # an error is part of the answer (BESTw. fails loud as the general path)
      fast <- tryCatch(sasonr.functions:::put_value1(v, f), error = err_text)
      if (is.null(fast)) {
        next
      }
      n_fast <- n_fast + 1L
      gen <- tryCatch(sasonr.functions:::sas_format(c(v, v), f)[1], error = err_text)
      if (!identical(fast, gen)) {
        fail(sprintf("%s %.17g fast='%s' general='%s'", ft, v, fast, gen))
      }
    }
  }
  expect_gt(n_fast, 5000L)
  # what the fast path leaves to the general path
  f8 <- sasonr.functions:::sas_fmt_text("8.")
  expect_null(sasonr.functions:::put_value1(NA_real_, f8))
  expect_null(sasonr.functions:::put_value1(1e-310, f8))
  expect_null(sasonr.functions:::put_value1(1e20, f8))
  expect_null(sasonr.functions:::put_value1(123456789, f8))
  expect_null(sasonr.functions:::put_value1(3, sasonr.functions:::sas_fmt_text("date.")))
  expect_identical(sas_fn_put(3.14159, "8.2"), "    3.14")
  expect_identical(sas_fn_put(-42, "z6."), "-00042")
})

test_that("BEST of one whole number agrees with the general path", {
  x <- put_input_values()
  for (w in c(1L, 2L, 4L, 8L, 12L, 16L, 17L, 20L, 32L)) {
    for (v in x[!is.na(x)]) {
      one <- tryCatch(sasonr.functions:::sas_fmt_best(v, w), error = function(e) {
        conditionMessage(e)
      })
      gen <- tryCatch(sasonr.functions:::sas_fmt_best(c(v, v), w)[1], error = function(e) {
        conditionMessage(e)
      })
      expect_identical(one, gen, info = sprintf("BEST%d. %.17g", w, v))
    }
  }
})

test_that("PUT of one character value agrees with the general path", {
  set.seed(7)
  chars <- c(letters, LETTERS, 0:9, " ", ".", "'", "-")
  x <- vapply(
    sample(0:25, 300, replace = TRUE),
    function(n) paste(sample(chars, n, replace = TRUE), collapse = ""),
    ""
  )
  x <- c(x, "", " ", "   abc  ", "abcdefghij", "abcdefghijk", "café", NA_character_)
  n_fast <- 0L
  for (ft in c("$10.", "$char5.", "$1.", "$200.", "$char10.", "$upcase8.", "$quote10.")) {
    f <- sasonr.functions:::sas_fmt_text(ft)
    for (v in x) {
      fast <- sasonr.functions:::put_value1(v, f)
      if (is.null(fast)) {
        next
      }
      n_fast <- n_fast + 1L
      gen <- tryCatch(sasonr.functions:::sas_format(c(v, v), f)[1], error = function(e) NULL)
      expect_identical(fast, gen, info = paste(ft, v))
    }
  }
  expect_gt(n_fast, 1000L)
  expect_null(sasonr.functions:::put_value1("café", sasonr.functions:::sas_fmt_text("$10.")))
})

test_that("INPUT of one field agrees with the general path", {
  num <- put_input_values()
  num <- num[is.finite(num)]
  fields <- c(
    sprintf("%.15g", num[1:300]),
    sprintf("%.2f", num[301:400]),
    format(num[1:100], big.mark = ","),
    sprintf("%d", c(0L, 1L, 12L, 123L, 12345L, -7L)),
    c("12345", "  12.5 ", "-1e5", "1d3", ".5", "5.", "+.5e-3", "-0", "1e-310", "1e400"),
    c(
      "abc",
      ".",
      "",
      "   ",
      ".A",
      "._",
      ".a",
      "1 2",
      "1e",
      "--1",
      "(1,234)",
      "$1,234.50",
      "12%",
      "1,2,3"
    ),
    c(
      "01JAN2020",
      "1jan20",
      "31DEC9999",
      "29FEB2021",
      "29FEB2020",
      "01-JAN-2020",
      "15OCT1582",
      "05OCT1582"
    ),
    c("2020-01-02", "20200102", "200102", "2020/1/2", "2020-13-01", "9999-12-31", "1581-12-31"),
    c("01/02/2020", "12/31/1999", "02.01.2020"),
    c("01JAN2020:10:20:30", "01JAN1960:00:00:00", "31DEC9999:23:59:59", "2020-01-02T10:20:30")
  )
  infmts <- c(
    "8.",
    "8.2",
    "best32.",
    "32.",
    "comma12.",
    "comma10.2",
    "dollar12.2",
    "date9.",
    "date11.",
    "yymmdd10.",
    "yymmdd8.",
    "mmddyy10.",
    "ddmmyy10.",
    "datetime20.",
    "e8601da10.",
    "e8601dt19.",
    "$10.",
    "$char8.",
    "$5.",
    "3."
  )
  rd <- function(s, f) {
    tryCatch(sasonr.functions:::input_read(s, f), error = function(e) {
      paste("error:", conditionMessage(e))
    })
  }
  n <- 0L
  for (ft in infmts) {
    f <- sasonr.functions:::sas_fmt_text(ft)
    for (s in fields) {
      one <- rd(s, f)
      gen <- rd(c(s, s), f)
      n <- n + 1L
      if (is.character(one) || is.character(gen)) {
        expect_identical(one, gen, info = paste(ft, s))
        next
      }
      ok <- identical(one$v, gen$v[1], num.eq = FALSE) &&
        identical(2L * one$nbad, gen$nbad) &&
        identical(one[c("is_char", "w")], gen[c("is_char", "w")])
      if (!ok) {
        fail(sprintf("%s '%s' one=%s general=%s", ft, s, format(one$v), format(gen$v[1])))
      }
    }
  }
  expect_gt(n, 10000L)
})

test_that("the wrapper branch of PUT and INPUT gives the step of the general call", {
  code <- "
data a;
  length c $12 d $12 e $3;
  input s $ 1-12 x;
  c = put(x, 8.2);
  d = put(x, comma12.2);
  e = put(s, $3.);
  y = input(s, 8.);
  z = input(s, ?? comma12.);
  k = input(s, date9.);
  u = input(s, ? 8.);
  q = put(x, date9.);
datalines;
12.5        1.005
abc         -0.004
01JAN2020   22000
            .
.A          100000
1,234       2.5
;
run;
"
  steps <- function() {
    r <- sas_run(code, level = "L3")
    list(work = as.data.frame(r$work$a), log = format(r$log))
  }
  fast <- steps()
  taken <- 0L
  local_mocked_bindings(
    fn_layer_fast_fmt = function(name, x, fmt, at = NULL, qq = "") {
      taken <<- taken + 1L
      FALSE
    },
    .package = "sasonr.functions"
  )
  gen <- steps()
  expect_gt(taken, 0L)
  expect_identical(fast, gen)
})

test_that("the standard number test of one string agrees with the regular expression", {
  set.seed(11)
  alpha <- strsplit("0123456789+-.eEdD xa", "")[[1]]
  s <- vapply(
    sample(0:8, 5000, replace = TRUE),
    function(n) paste(sample(alpha, n, replace = TRUE), collapse = ""),
    ""
  )
  s <- c(
    s,
    "1",
    "-1",
    "+.5",
    "5.",
    ".",
    "-.",
    "1e",
    "1e+",
    "1e+5",
    "1d-3",
    ".e1",
    "1.2.3",
    "½",
    "1\n"
  )
  one <- vapply(s, sasonr.functions:::std_num_is1, NA, USE.NAMES = FALSE)
  expect_identical(one, grepl(sasonr.functions:::std_num_re, s))
})
