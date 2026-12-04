# The vectorised format engine (numeric, date and time formats of
# sas_format()) against its previous value-by-value implementation
# (helper-fmt-previous.R): identical texts and conditions.

# Compare the engines on `x` with the format `f`: the values that the previous
# engine writes on their own (all at once), each value it rejects on its own
# (the same condition), and the whole vector (the first rejected value fails).
fmt_diff <- function(x, f, max_err = 4L) {
  spec <- sas_fmt_text(f)
  each <- lapply(x, function(v) fn_capture(prev_sas_format(v, spec)))
  bad <- vapply(each, function(e) length(e$conds) > 0L, TRUE)
  expect_same_as_prev(sas_format(x[!bad], spec), prev_sas_format(x[!bad], spec), info = f)
  msgs <- vapply(each[bad], function(e) e$conds[[1L]]$msg, "")
  for (j in utils::head(which(bad)[!duplicated(msgs)], max_err)) {
    expect_same_as_prev(sas_format(x[j], spec), prev_sas_format(x[j], spec), info = f)
  }
  expect_same_as_prev(sas_format(x, spec), prev_sas_format(x, spec), info = f)
  invisible(sum(!bad))
}

fmt_num_inputs <- function(n = 90L) {
  set.seed(20261204)
  c(
    NA,
    sas_missing(".A"),
    sas_missing(".Z"),
    sas_missing("._"),
    0,
    -0,
    5e-324,
    -5e-324,
    2.2e-308,
    -1e-310,
    0.5,
    -0.5,
    1.5,
    2.5,
    0.125,
    0.045,
    -0.045,
    2.675,
    1.005,
    1234.5,
    -1234.5,
    0.0049999,
    -0.004,
    99.995,
    999999.5,
    1e-5,
    -1e-10,
    123456789.125,
    1e15,
    -1e15,
    1e15 + 2,
    2^53,
    -(2^53),
    2^53 + 2,
    1e16,
    1e17,
    -1e17,
    1e18,
    -1e18,
    123456789012345678848,
    1e19,
    939586291501115008,
    26745296926266265600,
    1e21,
    9.99e22,
    1e23,
    -1e23,
    1e25,
    1e300,
    -1e300,
    fn_num_mix(n)[sample(n)]
  )
}

fmt_date_inputs <- function(n = 70L) {
  set.seed(1582)
  c(
    NA,
    sas_missing(".B"),
    -0,
    0,
    0.5,
    -0.5,
    21915,
    -138061,
    -138062,
    -200000,
    -1e6,
    742000,
    744018,
    744019,
    744077,
    2936549,
    2936550,
    3e6,
    6999999,
    7e6,
    7000001,
    -7000001,
    round(runif(n, -150000, 800000)),
    runif(10, -1e5, 1e5)
  )
}

fmt_dt_inputs <- function(n = 70L) {
  set.seed(86400)
  d <- fmt_date_inputs(n)
  d <- d[abs(d) < 3e6 | is.na(d)]
  s <- c(
    0,
    0.5,
    59.5,
    86399.5,
    86399.95,
    3599.999,
    0.05,
    0.25,
    12.345,
    runif(length(d) - 9L, 0, 86400)
  )
  c(d * 86400 + s, -0.5, 86399.5, 1e15, -1e15, 6e11, 6.1e11, -2e11)
}

fmt_time_inputs <- function(n = 80L) {
  set.seed(3600)
  c(
    NA,
    sas_missing(".T"),
    0,
    -0,
    0.5,
    -0.5,
    59.5,
    59.95,
    3599.5,
    86399.5,
    86399.95,
    86400,
    -86400,
    -1,
    -3661.25,
    360000,
    3600000,
    1e10,
    1e15,
    -1e15,
    1e16,
    0.045,
    12.345,
    0.0049999,
    runif(n, -1e5, 2e5),
    round(runif(20, 0, 1e6), 1)
  )
}

test_that("w.d, Z, COMMA, COMMAX, DOLLAR and DOLLARX match the previous engine", {
  x <- c(fmt_num_inputs(), Inf, -Inf)
  fmts <- c(
    paste0(1:12, ".0"),
    "w",
    "8.",
    "12.",
    paste0(c(4, 6, 8, 10, 12, 16), ".2"),
    paste0(c(3, 5, 7, 9), ".1"),
    paste0(c(6, 10, 14), ".4"),
    "20.3",
    "20.8",
    "32.",
    "32.3",
    "32.4",
    "32.5",
    "32.10",
    "32.15",
    "32.20",
    "32.30",
    "25.15",
    paste0("z", c(1, 3, 5, 8, 10, 12), "."),
    paste0("z", c(5, 8, 12), ".2"),
    "z32.4",
    paste0("comma", c(3, 5, 6, 8, 10, 12, 20, 32), "."),
    paste0("comma", c(6, 8, 10, 12, 20), ".2"),
    "comma32.4",
    "comma32.3",
    paste0("commax", c(6, 10, 14), ".2"),
    "commax32.",
    paste0("dollar", c(2, 4, 6, 8, 10, 12, 20), ".2"),
    paste0("dollar", c(3, 6, 10, 32), "."),
    "dollar32.4",
    paste0("dollarx", c(6, 10, 14), ".2"),
    "dollarx32."
  )
  for (f in fmts) {
    fmt_diff(x, f)
  }
})

test_that("PERCENT, NEGPAREN, PVALUE, E, D and HEX match the previous engine", {
  x <- fmt_num_inputs()
  fmts <- c(
    paste0("percent", c(4, 5, 6, 8, 10, 12), "."),
    paste0("percent", c(6, 8, 10), ".1"),
    paste0("percent", c(8, 12), ".3"),
    paste0("negparen", c(3, 5, 6, 8, 10, 14), "."),
    paste0("negparen", c(6, 8, 12), ".2"),
    paste0("pvalue", c(4, 5, 6, 8), "."),
    paste0("pvalue", c(4, 6, 8), ".2"),
    "pvalue6.4",
    "pvalue8.6",
    paste0("e", c(7, 8, 9, 10, 12, 15, 18, 19, 20, 21, 24, 32), "."),
    "e10.3",
    "e12.5",
    "e20.13",
    "e24.15",
    "e12.0",
    paste0("d", 6:14, ".3"),
    paste0("d", c(6, 8, 10, 12), "."),
    paste0("d10.", c(1, 2, 4, 6)),
    "d14.6",
    "d7.5",
    "hex16.",
    "hex8."
  )
  for (f in fmts) {
    fmt_diff(x, f)
  }
  # infinite values where the previous engine wrote a text
  for (f in c("percent8.1", "negparen10.2", "pvalue6.4", "d10.3", "hex16.")) {
    fmt_diff(c(1, Inf, -Inf), f)
  }
})

test_that("date formats match the previous engine", {
  x <- c(fmt_date_inputs(), Inf, -Inf)
  w_of <- function(base, ws) paste0(base, ws, ".")
  fmts <- c(
    w_of("date", 5:11),
    w_of("dtdate", c(5, 7, 9)),
    unlist(lapply(c("yymmdd", "mmddyy", "ddmmyy"), w_of, ws = 2:10)),
    unlist(lapply(
      c(outer(c("yymmdd", "mmddyy", "ddmmyy"), c("b", "c", "d", "n", "p", "s"), paste0)),
      w_of,
      ws = c(4, 5, 6, 8, 10)
    )),
    "e8601da.",
    "is8601da.",
    "b8601da.",
    "e8601dn.",
    w_of("monyy", 5:7),
    w_of("monname", c(1, 3, 9)),
    w_of("downame", c(1, 3, 9)),
    w_of("worddate", c(3, 5, 12, 14, 18, 32)),
    w_of("worddatx", c(12, 14, 18, 32)),
    w_of("weekdate", c(29, 32, 37)),
    w_of("weekdatx", c(29, 32, 37)),
    w_of("year", 2:4),
    "qtr.",
    w_of("month", 1:2),
    w_of("day", 2),
    w_of("weekday", 1),
    w_of("yymm", 5:7),
    w_of("yymmn", 4:6),
    w_of("yymmd", c(5, 7)),
    w_of("yymmn", 6),
    w_of("mmyy", 5:7),
    w_of("mmyys", c(5, 7)),
    w_of("mmyyn", c(4, 6)),
    w_of("yyq", 4:6),
    w_of("julian", 5:7)
  )
  for (f in fmts) {
    fmt_diff(x, f)
  }
})

test_that("datetime formats match the previous engine", {
  x <- c(fmt_dt_inputs(), Inf, -Inf)
  fmts <- c(
    paste0("datetime", c(7, 10, 13, 16, 18, 19, 20, 22, 24, 26, 40), "."),
    paste0("datetime", c(20, 21, 22, 24, 26), ".1"),
    paste0("datetime", c(22, 23, 25), ".2"),
    "datetime26.6",
    "datetime8.",
    paste0("e8601dt", c(16, 19, 20, 22, 26), "."),
    "e8601dt22.2",
    "e8601dt26.6",
    "e8601dt23.3",
    "is8601dt19.",
    "is8601dt23.3",
    "dtmonyy5.",
    "dtmonyy7.",
    "dtyear2.",
    "dtyear4.",
    "dtdate9."
  )
  for (f in fmts) {
    fmt_diff(x, f)
  }
})

test_that("time formats match the previous engine", {
  x <- fmt_time_inputs()
  fmts <- c(
    paste0("time", c(2, 4, 5, 6, 7, 8, 10, 12, 20), "."),
    paste0("time", c(8, 10, 11, 12, 20), ".2"),
    "time12.6",
    "time10.1",
    paste0("tod", c(2, 4, 5, 7, 8, 10, 12), "."),
    "tod11.2",
    "tod12.3",
    paste0("hhmm", c(2, 3, 4, 5, 6, 8, 10), "."),
    paste0("hhmm", c(6, 8, 10), ".1"),
    "hhmm8.2",
    paste0("hour", c(2, 3, 5, 8), "."),
    paste0("hour", c(4, 6, 8), ".1"),
    "hour8.3",
    paste0("mmss", c(2, 3, 5, 6, 8, 10), "."),
    paste0("mmss", c(7, 9), ".1"),
    "mmss10.2",
    paste0("e8601tm", c(8, 10, 12, 15), "."),
    "e8601tm12.3",
    "is8601tm8.",
    "is8601tm11.2",
    paste0("timeampm", c(2, 3, 5, 7, 8, 9, 11, 12), ".")
  )
  for (f in fmts) {
    fmt_diff(x, f)
  }
  # infinite values where the previous engine wrote a text or failed loud
  for (f in c("hour5.", "e8601tm8.", "is8601tm8.")) {
    fmt_diff(c(1, Inf, -Inf), f)
  }
})

test_that("infinite values fail loud where the previous engine stopped or wrote no number", {
  for (f in c("e10.", "e12.3", "time8.", "tod8.", "hhmm5.", "hhmm8.1", "mmss5.", "timeampm11.")) {
    for (v in c(Inf, -Inf)) {
      expect_error(sas_format(c(1, v), sas_fmt_text(f)), class = "sasonr_unsupported", info = f)
    }
  }
  expect_error(
    sas_format(Inf, sas_fmt_text("time8.")),
    "format TIME of an infinite value (not supported)",
    fixed = TRUE
  )
})

test_that("long mixed vectors give the texts of their values one by one", {
  set.seed(7)
  num <- fmt_num_inputs(400L)
  for (f in c("8.2", "comma12.2", "z8.", "e10.", "percent8.1", "dollar10.2", "12.4")) {
    spec <- sas_fmt_text(f)
    ok <- vapply(
      num,
      function(v) !inherits(try(prev_sas_format(v, spec), silent = TRUE), "try-error"),
      TRUE
    )
    x <- sample(num[ok], 3000L, replace = TRUE)
    expect_identical(sas_format(x, spec), prev_sas_format(x, spec), info = f)
  }
  dts <- fmt_dt_inputs(300L)
  for (f in c("datetime20.", "datetime22.2", "e8601dt19.", "time8.", "tod10.2")) {
    spec <- sas_fmt_text(f)
    ok <- vapply(
      dts,
      function(v) !inherits(try(prev_sas_format(v, spec), silent = TRUE), "try-error"),
      TRUE
    )
    x <- sample(dts[ok], 3000L, replace = TRUE)
    expect_identical(sas_format(x, spec), prev_sas_format(x, spec), info = f)
  }
  ds <- fmt_date_inputs(300L)
  for (f in c("date9.", "yymmdd10.", "mmddyy8.", "weekdate29.", "worddate18.", "monyy7.")) {
    spec <- sas_fmt_text(f)
    ok <- vapply(
      ds,
      function(v) !inherits(try(prev_sas_format(v, spec), silent = TRUE), "try-error"),
      TRUE
    )
    x <- sample(ds[ok], 3000L, replace = TRUE)
    expect_identical(sas_format(x, spec), prev_sas_format(x, spec), info = f)
  }
  expect_identical(sas_format(numeric(), sas_fmt_text("date9.")), character())
  expect_identical(sas_format(numeric(), sas_fmt_text("8.2")), character())
})

test_that("the single-value helpers keep their results", {
  for (v in c(0.5, 0.00001, 0.04999, 2, 1)) {
    expect_same_as_prev(fmt_pvalue(v, 6L, 4L), prev_fmt_pvalue(v, 6L, 4L))
  }
  for (v in c(1.5, -12.25, 0.001234, 123456, 1e-12)) {
    expect_same_as_prev(fmt_d(v, 10L, 3L), prev_fmt_d(v, 10L, 3L))
  }
  expect_same_as_prev(fit_number(-0.004, 4L, 2L), prev_fit_number(-0.004, 4L, 2L))
})
