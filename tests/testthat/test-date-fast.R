# The fast paths of INTNX/INTCK (clock), MDY (make_date), the DATE7./DATE9./
# YYMMDD10./MMDDYY10. writer and the fixed forms of the yymmdd-like informats
# give the same values (identical()) and the same errors as the
# general code, which the tests reach by mocking the fast path away.

date_fast_result <- function(f) {
  tryCatch(suppressWarnings(suppressMessages(f())), error = function(e) {
    paste("ERROR:", conditionMessage(e))
  })
}

date_fast_days <- function() {
  set.seed(20261212)
  ends <- c(
    "1582-01-01",
    "1582-01-31",
    "1600-02-29",
    "1700-02-28",
    "1900-02-28",
    "1959-12-31",
    "1960-01-01",
    "2000-02-29",
    "2023-02-28",
    "2024-02-29",
    "2024-03-31",
    "2024-04-30",
    "2024-12-31",
    "3999-01-31",
    "3999-12-31"
  )
  c(
    as.numeric(as.Date(ends)) + 3653,
    sample(-138061:745094, 60),
    sample(-21915:14609, 40),
    -138062, # before 1582
    745095, # 1 January 4000
    745155, # in the year 4000
    800000,
    6589335,
    6589336,
    365.5,
    -0.5,
    -0,
    1e-310,
    NA,
    NaN,
    sas_missing(".A"),
    sas_missing("._"),
    Inf,
    -Inf
  )
}

test_that("INTNX fast path equals the general code", {
  x <- date_fast_days()
  n <- c(-13:13, 1.5, -0.5, 400, -400, 1e8, NA)
  nn <- rep_len(sample(n, length(x), TRUE), length(x))
  ivs <- c(
    "month",
    "QTR",
    "year",
    "day",
    "month2",
    "month3.2",
    "qtr2",
    "year3",
    " Month ",
    "month2.3"
  )
  als <- c("b", "m", "e", "s", "beginning", "SAMEDAY", "x")
  fast <- intnx_fast
  use_general <- FALSE
  local_mocked_bindings(
    intnx_fast = function(...) if (use_general) NULL else fast(...)
  )
  general <- function(...) {
    use_general <<- TRUE
    on.exit(use_general <<- FALSE)
    sas_fn_intnx(...)
  }
  checked <- 0L
  for (iv in ivs) {
    for (al in als) {
      full_too <- al %in% c("e", "s", "x")
      # a clean vector (targets inside 1582-3999: the fast path runs, with
      # missing values) and the full one (the general code)
      clean <- c(
        x[!is.na(x) & x >= -129000 & x < 735000 & (x == 0 | abs(x) > 1e-300)],
        NA,
        sas_missing(".B")
      )
      k_clean <- rep_len(c(-5:5, 1.5, -0.5), length(clean))
      k_clean[length(clean) - 2L] <- NA
      if (al != "x" && iv != "month2.3") {
        expect_false(is.null(intnx_fast(iv, clean, k_clean, al)), info = paste(iv, al))
      }
      for (v in if (full_too) list(clean, x) else list(clean)) {
        k <- if (identical(v, clean)) {
          k_clean
        } else {
          rep_len(nn[!is.na(nn) & abs(nn) <= 400], length(v))
        }
        a <- date_fast_result(function() sas_fn_intnx(iv, v, k, al))
        b <- date_fast_result(function() general(iv, v, k, al))
        expect_identical(a, b, info = paste(iv, al))
        checked <- checked + length(v)
      }
    }
    # the default alignment and an increment of length one
    expect_identical(
      date_fast_result(function() sas_fn_intnx(iv, x, 2)),
      date_fast_result(function() general(iv, x, 2)),
      info = iv
    )
  }
  expect_gt(checked, 1000L)
  # the fast path covers clean vectors (not only the fallback)
  expect_false(is.null(intnx_fast("month", x[1:14], 1, "s")))
  expect_null(intnx_fast("month", c(x[1:20], 800000), 1, "s"))
})

test_that("INTCK fast path equals the general code", {
  x <- date_fast_days()
  set.seed(7)
  y <- sample(x)
  fast <- intck_fast
  use_general <- FALSE
  local_mocked_bindings(
    intck_fast = function(...) if (use_general) NULL else fast(...)
  )
  general <- function(...) {
    use_general <<- TRUE
    on.exit(use_general <<- FALSE)
    sas_fn_intck(...)
  }
  clean <- x >= -138061 & x < 745095 & y >= -138061 & y < 745095 & abs(x) > 1e-300 & abs(y) > 1e-300
  clean[is.na(clean)] <- TRUE
  for (iv in c("month", "qtr", "year", "day", "month2", "month3.2", "qtr2", "year3", "week")) {
    for (k in list(clean, rep(TRUE, length(x)))) {
      expect_identical(
        date_fast_result(function() sas_fn_intck(iv, x[k], y[k])),
        date_fast_result(function() general(iv, x[k], y[k])),
        info = iv
      )
    }
    # an explicit method takes the general code
    expect_identical(
      date_fast_result(function() sas_fn_intck(iv, x[clean], y[clean], "d")),
      date_fast_result(function() general(iv, x[clean], y[clean], "d"))
    )
  }
  expect_false(is.null(intck_fast("qtr", x[clean], y[clean])))
  expect_false(is.null(intck_fast("day", x[clean], y[clean])))
})

test_that("MDY fast path equals the general code", {
  fast <- mdy_fast
  use_general <- FALSE
  local_mocked_bindings(
    mdy_fast = function(...) if (use_general) NULL else fast(...)
  )
  general <- function(...) {
    use_general <<- TRUE
    on.exit(use_general <<- FALSE)
    sas_fn_mdy(...)
  }
  yy <- c(
    -1,
    -0.5,
    -0,
    0,
    0.5,
    1,
    39,
    39.9,
    40,
    99,
    99.5,
    100,
    1000,
    1581,
    1581.9,
    1582,
    1900,
    2000,
    2024,
    3999,
    3999.5,
    4000,
    8000,
    20000,
    20001,
    NA,
    NaN,
    Inf,
    -Inf
  )
  mm <- c(-1, 0, 0.5, 1, 2, 2.5, 12, 12.9, 13, NA, Inf)
  dd <- c(-1, 0, 0.5, 1, 28, 29, 29.5, 30, 31, 31.9, 32, NA)
  g <- expand.grid(y = yy, m = mm, d = dd)
  g$y[1:3] <- sas_missing(".A")
  expect_gt(nrow(g), 1000L)
  expect_identical(sas_fn_mdy(g$m, g$d, g$y), general(g$m, g$d, g$y))
  # clean data (the one-pass path), two-digit years, one row at a time,
  # recycled arguments
  set.seed(3)
  y <- c(sample(1582:3999, 800, TRUE), sample(0:99, 400, TRUE))
  m <- sample(1:12, 1200, TRUE) + 0
  d <- sample(1:31, 1200, TRUE) + 0
  expect_identical(sas_fn_mdy(m, d, y + 0), general(m, d, y + 0))
  expect_identical(sas_fn_mdy(m, d, y + 0.5), general(m, d, y + 0.5))
  expect_identical(
    sas_fn_mdy(m[1:800], d[1:800], y[1:800] + 0),
    general(m[1:800], d[1:800], y[1:800] + 0)
  )
  expect_identical(
    sas_fn_mdy(2, 29, c(1900, 2000, 2024, 23, 0)),
    general(2, 29, c(1900, 2000, 2024, 23, 0))
  )
  for (i in 1:30) {
    expect_identical(sas_fn_mdy(m[i], d[i], y[i] + 0), general(m[i], d[i], y[i] + 0))
  }
  expect_false(is.null(mdy_fast(m, d, y + 0)))
})

test_that("DATE7., DATE9., YYMMDD10. and MMDDYY10. fast writer equals the general one", {
  x <- date_fast_days()
  x <- c(x, 2936548, 2936549, 6999998, 6999999, 7e6, 1e9, -1e9, 1e300)
  fast <- fmt_date_fast
  use_general <- FALSE
  local_mocked_bindings(
    fmt_date_fast = function(...) if (use_general) NULL else fast(...)
  )
  general <- function(...) {
    use_general <<- TRUE
    on.exit(use_general <<- FALSE)
    sas_format(...)
  }
  for (t in c(
    "date9.",
    "date7.",
    "yymmdd10.",
    "mmddyy10.",
    "date11.",
    "date9.2",
    "yymmdd8.",
    "mmddyy."
  )) {
    f <- putn_spec(t, NULL, NULL)
    clean <- x[!is.na(x) & x >= -138061 & x < 745095 & (x == 0 | abs(x) > 1e-300)]
    expect_identical(sas_format(clean, f), general(clean, f), info = t)
    for (v in x[c(1:15, 116:length(x))]) {
      expect_identical(
        date_fast_result(function() sas_format(v, f)),
        date_fast_result(function() general(v, f)),
        info = paste(t, v)
      )
    }
    expect_identical(
      date_fast_result(function() sas_format(x, f)),
      date_fast_result(function() general(x, f)),
      info = t
    )
    expect_identical(
      date_fast_result(function() sas_format(x[-length(x) + 0:7], f)),
      date_fast_result(function() general(x[-length(x) + 0:7], f)),
      info = t
    )
  }
  expect_false(is.null(fmt_date_fast(
    clean,
    list(name = "date", w = 9L, d = NA_integer_, char = FALSE)
  )))
})

test_that("yymmdd-like informats: fixed forms equal the general reader", {
  set.seed(11)
  d <- sample(-138061:745094, 100)
  dt <- as.Date(d - 3653)
  s <- c(
    format(dt, "%Y-%m-%d"),
    format(dt[1:100], "%Y/%m/%d"),
    format(dt[1:100], "%Y %m %d"),
    format(dt[1:100], "%Y%m%d"),
    format(dt[1:100], "%y%m%d"),
    format(dt[1:100], "%m-%d-%Y"),
    format(dt[1:100], "%d.%m.%Y"),
    format(dt[1:100], "%m%d%Y"),
    format(dt[1:100], "%d%m%y"),
    sprintf("%04d-%02d-%02d", 2024, rep(0:13, each = 3), c(0, 29, 30)),
    sprintf("%02d/%02d/%04d", rep(0:13, each = 3), c(0, 29, 31), 2023),
    "2024-02-30",
    "2023-02-29",
    "2000-02-29",
    "1900-02-29",
    "1581-12-31",
    "4000-02-29",
    "4000-03-01",
    "9999-12-31",
    "0000-01-01",
    "2024-3-15",
    "2024-03-1 ",
    "2024-03-15x",
    "2024a03-15",
    "2024é03-15",
    "24-03-15",
    "15MAR2024",
    "15-MAR-2024",
    "2024031500",
    "000101",
    "391231",
    "400101",
    "991231",
    "abcdefghij",
    "",
    NA
  )
  expect_gt(length(s), 1000L)
  for (o in c("ymd", "mdy", "dmy")) {
    expect_identical(read_date3_vec(s, o), read_date3_general(s, o), info = o)
    for (v in s[c(1:5, (length(s) - 111):length(s))]) {
      expect_identical(read_date3_vec(v, o), read_date3_general(v, o), info = paste(o, v))
    }
  }
  fast <- read_date3_fixed
  use_general <- FALSE
  local_mocked_bindings(
    read_date3_fixed = function(...) if (use_general) NULL else fast(...)
  )
  general <- function(...) {
    use_general <<- TRUE
    on.exit(use_general <<- FALSE)
    sas_fn_input(...)
  }
  for (inf in c("yymmdd10.", "mmddyy10.", "ddmmyy10.", "yymmdd8.", "e8601da.", "anydtdte10.")) {
    expect_identical(
      date_fast_result(function() sas_fn_input(s[!is.na(s)], inf, "??")),
      date_fast_result(function() general(s[!is.na(s)], inf, "??")),
      info = inf
    )
  }
})
