# The third batch of vectorised functions against their previous
# implementations (helper-fn-previous-3.R): identical values and conditions.

impl3 <- function(name) fn_layer_impl[[name]]

test_that("COALESCE and COALESCEC match the previous implementation", {
  set.seed(301)
  for (k in 1:4) {
    cols <- fn_stat_cols(500, k)
    expect_same_as_prev(
      rlang::exec(impl3("coalesce"), !!!cols),
      rlang::exec(prev_coalesce, !!!cols)
    )
  }
  expect_same_as_prev(
    impl3("coalesce")(NA, sas_missing(".A")),
    prev_coalesce(NA, sas_missing(".A"))
  )
  expect_same_as_prev(impl3("coalesce")(1:3, c(NA, 2)), prev_coalesce(1:3, c(NA, 2)))
  expect_same_as_prev(impl3("coalesce")(numeric(), 1), prev_coalesce(numeric(), 1))
  expect_same_as_prev(impl3("coalesce")("3", NA), prev_coalesce("3", NA))
  x <- fn_rand_ascii(400)
  y <- fn_rand_ascii(400)
  x[sample(400, 100)] <- "   "
  y[sample(400, 50)] <- ""
  expect_same_as_prev(impl3("coalescec")(x, y, "z"), prev_coalescec(x, y, "z"))
  expect_error(impl3("coalescec")(x, NA, y), class = "sasonr_argument_error")
  expect_same_as_prev(impl3("coalescec")(" ", ""), prev_coalescec(" ", ""))
  expect_same_as_prev(impl3("coalescec")(character(), "a"), prev_coalescec(character(), "a"))
  expect_same_as_prev(impl3("coalescec")(c(1, NA), "a"), prev_coalescec(c(1, NA), "a"))
})

test_that("MIN, MAX, N and NMISS match the previous implementation", {
  set.seed(302)
  for (k in 1:6) {
    cols <- fn_stat_cols(700, k)
    for (mx in c(TRUE, FALSE)) {
      expect_same_as_prev(min_max(cols, mx), prev_min_max(cols, mx), paste(k, mx))
    }
    expect_same_as_prev(rlang::exec(impl3("n"), !!!cols), rlang::exec(prev_n, !!!cols))
    expect_same_as_prev(rlang::exec(impl3("nmiss"), !!!cols), rlang::exec(prev_nmiss, !!!cols))
  }
  # zeros of both signs in every order, all missing, recycling, integers
  z <- expand.grid(a = c(0, -0, NA, 1), b = c(-0, 0, NA), c = c(0, -0, sas_missing(".A")))
  for (mx in c(TRUE, FALSE)) {
    expect_same_as_prev(min_max(as.list(z), mx), prev_min_max(as.list(z), mx))
    expect_same_as_prev(min_max(list(1:3, 2), mx), prev_min_max(list(1:3, 2), mx))
    expect_same_as_prev(
      min_max(list(c(1, 2), numeric()), mx),
      prev_min_max(list(c(1, 2), numeric()), mx)
    )
    expect_same_as_prev(min_max(list(-0, 0), mx), prev_min_max(list(-0, 0), mx))
    expect_same_as_prev(min_max(list(Inf, NA, -Inf), mx), prev_min_max(list(Inf, NA, -Inf), mx))
    expect_same_as_prev(min_max(list(), mx), prev_min_max(list(), mx))
  }
  expect_identical(1 / impl3("min")(c(0, -0), c(-0, 0)), c(Inf, -Inf))
  expect_same_as_prev(impl3("n")(NA, 1:3), prev_n(NA, 1:3))
  expect_same_as_prev(impl3("nmiss")(numeric(), 1), prev_nmiss(numeric(), 1))
  expect_same_as_prev(impl3("n")(), prev_n())
})

test_that("RANGE, LARGEST, SMALLEST and PCTL match the previous implementation", {
  set.seed(303)
  for (k in 1:7) {
    cols <- fn_stat_cols(600, k)
    m <- rlang::exec(num_args, !!!cols)
    expect_same_as_prev(rlang::exec(impl3("range"), !!!cols), rlang::exec(prev_range, !!!cols))
    kk <- sample(c(-1, 0, 1, 1.7, 2, 3, 9, NA), 600, replace = TRUE)
    for (dec in c(TRUE, FALSE)) {
      expect_same_as_prev(kth(kk, m, dec), prev_kth(kk, m, dec))
      expect_same_as_prev(kth(2, m, dec), prev_kth(2, m, dec))
    }
    pp <- sample(c(-1, 0, 10, 25, 33.3, 40, 50, 75, 100, 101, NA), 600, replace = TRUE)
    expect_same_as_prev(
      rlang::exec(impl3("pctl"), pp, !!!cols),
      rlang::exec(prev_pctl, pp, !!!cols)
    )
    expect_same_as_prev(
      rlang::exec(impl3("pctl"), 50, !!!cols),
      rlang::exec(prev_pctl, 50, !!!cols)
    )
  }
  # ties of zeros of both signs keep the argument order
  z <- as.list(expand.grid(a = c(0, -0, NA), b = c(-0, 0), c = c(0, -0, 1), d = c(-0, -1)))
  m <- rlang::exec(num_args, !!!z)
  for (j in 1:4) {
    for (dec in c(TRUE, FALSE)) {
      expect_same_as_prev(kth(j, m, dec), prev_kth(j, m, dec))
    }
    expect_same_as_prev(
      rlang::exec(impl3("pctl"), j * 25 - 10, !!!z),
      rlang::exec(prev_pctl, j * 25 - 10, !!!z)
    )
  }
  expect_same_as_prev(rlang::exec(impl3("range"), !!!z), rlang::exec(prev_range, !!!z))
  expect_same_as_prev(impl3("range")(Inf, Inf), prev_range(Inf, Inf))
  expect_same_as_prev(impl3("range")(NA, NA), prev_range(NA, NA))
  expect_same_as_prev(impl3("range")(numeric(), 1), prev_range(numeric(), 1))
  expect_same_as_prev(impl3("largest")(1, numeric()), prev_kth(1, num_args(numeric()), TRUE))
  expect_same_as_prev(impl3("pctl")(50, 1e308, 1e308), prev_pctl(50, 1e308, 1e308))
  expect_same_as_prev(impl3("pctl")(c(10, 90), 3), prev_pctl(c(10, 90), 3))
})

test_that("MEDIAN matches the previous implementation where the mean of two values was exact", {
  set.seed(304)
  # values whose sums of two are exact and no zero of both signs: the
  # previous mean() of the two middle values is the rounded sum over 2
  pool <- c(0, 1, -1, 2.5, -2.5, 0.25, 1024, -7, 3e5)
  for (k in 1:8) {
    cols <- fn_stat_cols(500, k, pool)
    cols <- lapply(cols, function(v) ifelse(!is.na(v), round(v * 4) / 4, v))
    cols <- lapply(cols, function(v) {
      v[!is.na(v) & v == 0] <- 0
      v
    })
    expect_same_as_prev(rlang::exec(impl3("median"), !!!cols), rlang::exec(prev_median, !!!cols))
  }
  expect_same_as_prev(impl3("median")(NA, sas_missing(".A")), prev_median(NA, sas_missing(".A")))
  expect_same_as_prev(impl3("median")(numeric(), 1), prev_median(numeric(), 1))
  expect_same_as_prev(impl3("median")(7), prev_median(7))
})

test_that("MEDIAN rounds the sum of the two middle values once", {
  hex <- function(h) {
    vapply(
      h,
      function(s) {
        readBin(
          as.raw(strtoi(substring(s, seq(1, 15, 2), seq(2, 16, 2)), 16L)),
          "double",
          endian = "big"
        )
      },
      0
    )
  }
  x <- unname(hex(c("3FE5C50B49700000", "4102995998600000", "40C0500D76800000")))
  y <- unname(hex(c("3D32C40042FAC281", "401938555DB14002", "3D70011F2CEB2383")))
  expect_identical(
    impl3("median")(x, y),
    unname(hex(c("3FD5C50B49700259", "40F2998C090ABB63", "40B0500D76800001")))
  )
  expect_identical(impl3("median")(x, y), (x + y) / 2)
  # two negative zeros: -0
  expect_identical(1 / impl3("median")(-0, -0), -Inf)
  expect_identical(1 / impl3("median")(-0, 0), Inf)
})

test_that("order statistics: overflow is an invalid argument, mixed zeros fail loud", {
  withr::local_options(sasonr.strict = TRUE)
  expect_warning(
    r <- sas_f_median(1e308, 1e308),
    "Invalid argument to function MEDIAN",
    class = "sasonr_data_error"
  )
  expect_identical(r, NA_real_)
  expect_warning(r <- sas_f_median(1e308, -1e308, 1e308, 1e308), "Invalid argument")
  expect_identical(r, NA_real_)
  expect_warning(
    r <- sas_f_pctl(25, 1e308, 1e308, 1e308, 1e308),
    "Invalid argument to function PCTL"
  )
  expect_identical(r, NA_real_)
  expect_identical(sas_f_median(1e308, 1e300, 1), 1e300)
  expect_identical(sas_f_pctl(50, -1.7e308, -1.7e308, 1, 2), (-1.7e308 + 1) / 2)
  # which of several zeros of both signs is the result is not established
  expect_error(sas_f_median(0, 0, -0, -1, 1), class = "sasonr_strict_error")
  expect_error(sas_f_largest(2, 0, -2, -0, -1), class = "sasonr_strict_error")
  expect_error(sas_f_smallest(3, 0, -2, -0, -1), class = "sasonr_strict_error")
  expect_error(sas_f_pctl(50, 0, -0, -0), class = "sasonr_strict_error")
  expect_identical(1 / sas_f_pctl(50, 0, -0), Inf)
  expect_error(sas_f_median(-0, -0, 0, 1), class = "sasonr_strict_error")
  expect_error(sas_f_median(5e-324, 0), class = "sasonr_strict_error")
  # determined: the mean of -0 and 0, one sign only, a non-zero result
  expect_identical(1 / sas_f_median(-0, 0), Inf)
  expect_identical(1 / sas_f_median(-0, 0, 1, -1), Inf)
  expect_identical(1 / sas_f_median(-0, -0, 1), -Inf)
  expect_identical(sas_f_largest(1, 0, -0, 3), 3)
  expect_identical(sas_f_median(c(1, 0), c(2, 0), c(3, 5)), c(2, 0))
})

test_that("YEAR, MONTH and DAY match the previous implementation", {
  set.seed(305)
  d <- c(
    sample(-200000:3000000, 3000, replace = TRUE),
    runif(500, -1e7, 1e7),
    -138061,
    6589335,
    0,
    -1,
    1e10,
    -1e10,
    3e9,
    1e300,
    -1e300,
    Inf,
    -Inf,
    NA,
    NaN,
    sas_missing(".A"),
    # the years without 29 February (divisible by 4000) and their neighbours
    from_ymd(
      c(4000, 4000, 8000, 3999, 4001, 1582, 1600),
      c(2, 3, 3, 12, 1, 10, 2),
      c(28, 1, 1, 31, 1, 15, 29)
    )
  )
  d <- c(d, d[1:20] + 0.5, -d[1:20])
  for (w in c("year", "month", "day", "wday")) {
    expect_same_as_prev(date_part(d, w), prev_date_part(d, w), w)
    expect_same_as_prev(date_part(d[1], w), prev_date_part(d[1], w), w)
    # one kernel at every length: each value as in a long vector
    for (len in c(1L, 31L, 32L, 1000L)) {
      dd <- d[seq(3521L - len, length.out = len)]
      expect_same_as_prev(date_part(dd, w), prev_date_part(dd, w), paste(w, len))
      expect_identical(date_part(dd, w), date_part(d, w)[seq(3521L - len, length.out = len)])
    }
    expect_same_as_prev(date_part(numeric(), w), prev_date_part(numeric(), w), w)
    expect_same_as_prev(date_part(c(a = 100), w), prev_date_part(c(a = 100), w), w)
  }
  expect_same_as_prev(date_part(1:10, "year"), prev_date_part(1:10, "year"))
})

test_that("INDEX and TRANSLATE match the previous implementation", {
  set.seed(306)
  x <- fn_rand_ascii(800)
  x[sample(800, 30)] <- NA
  pats <- c("a", "ab", " ", "", ",", ".", "a b", "\t", "zz", NA)
  for (p in pats) {
    expect_same_as_prev(impl3("index")(x, p), prev_index(x, p), p)
  }
  pp <- sample(pats, 800, replace = TRUE)
  expect_same_as_prev(impl3("index")(x, pp), prev_index(x, pp))
  expect_same_as_prev(
    impl3("index")("abcab", c("b", "ca", "")),
    prev_index("abcab", c("b", "ca", ""))
  )
  expect_same_as_prev(impl3("index")(character(), "a"), prev_index(character(), "a"))
  expect_same_as_prev(impl3("index")(123.5, 3), prev_index(123.5, 3))
  xm <- fn_rand_mixed(300)
  expect_same_as_prev(impl3("index")(xm, "a"), prev_index(xm, "a"))
  # TRANSLATE: one from/to pair (repeated from characters, short to lists,
  # ranges, empty lists), several pairs, per-row pairs
  y <- fn_rand_ascii(800)
  froms <- c("ab", "aa", "a-c", "-a", "abc", "", " ", "\\", "ba-")
  tos <- c("XY", "X", "", "-", "1234", "  ", "a")
  for (f in froms) {
    for (t in tos) {
      expect_same_as_prev(impl3("translate")(y, t, f), prev_translate3(y, t, f), paste(t, f))
    }
  }
  expect_same_as_prev(
    impl3("translate")(y, "XY", "ab", "Z", "c"),
    prev_translate3(y, "XY", "ab", "Z", "c")
  )
  expect_same_as_prev(impl3("translate")(y, "X"), prev_translate3(y, "X"))
  tt <- sample(tos, 800, TRUE)
  ff <- sample(froms, 800, TRUE)
  expect_same_as_prev(impl3("translate")(y, tt, ff), prev_translate3(y, tt, ff))

  y2 <- y
  y2[3] <- NA
  expect_same_as_prev(impl3("translate")(y2, "X", "a"), prev_translate3(y2, "X", "a"))
  expect_same_as_prev(
    impl3("translate")(c(k = "abc"), "X", "a"),
    prev_translate3(c(k = "abc"), "X", "a")
  )
  expect_same_as_prev(
    impl3("translate")(character(), "X", "a"),
    prev_translate3(character(), "X", "a")
  )
  expect_same_as_prev(impl3("translate")(xm, "X", "a"), prev_translate3(xm, "X", "a"))
  expect_same_as_prev(impl3("translate")(y, NA, "a"), prev_translate3(y, NA, "a"))
  expect_same_as_prev(impl3("translate")(12, "X", "1"), prev_translate3(12, "X", "1"))
  # repeated from characters, short and empty lists, blanks, ranges
  x6 <- c("abcabc", "  a b ", "", "AAA", "xyz   ", "a-b.c")
  for (tf in list(
    c("xy", "aa"),
    c("XYZ", "aab"),
    c("", "ab"),
    c("1", "abc"),
    c("12345", "ab"),
    c(" ", " "),
    c("Q", ""),
    c("ab", "a a"),
    c("-", "a-c")
  )) {
    expect_same_as_prev(
      translate_pair(x6, tf[1], tf[2]),
      prev_translate_pair(x6, tf[1], tf[2]),
      paste(tf, collapse = " ")
    )
  }
  # missing values in every argument, alone and per row
  na3 <- c("aNA", NA, "", "N A")
  for (tt in list("X", NA_character_, c("X", NA, "YZ", ""))) {
    for (ff in list("a", NA_character_, "NA", c(NA, "a", "N", ""))) {
      expect_same_as_prev(translate_pair(na3, tt, ff), prev_translate_pair(na3, tt, ff))
    }
  }
  # values outside ASCII: from and to lists with characters outside ASCII
  # (byte text) and per-row lists
  wl <- c("é", "aé", "ßé", "Éb", "中")
  for (f in wl) {
    for (t in c("X", "èê", "")) {
      expect_same_as_prev(impl3("translate")(xm, t, f), prev_translate3(xm, t, f), paste(t, f))
    }
  }
  tw <- sample(c("X", "è"), 300, TRUE)
  fw <- sample(wl, 300, TRUE)
  expect_same_as_prev(impl3("translate")(xm, tw, fw), prev_translate3(xm, tw, fw))
  expect_same_as_prev(
    impl3("translate")(xm, "è", "é", "Y", "a"),
    prev_translate3(xm, "è", "é", "Y", "a")
  )
})

test_that("the policy domains of the statistics match the previous row-wise code", {
  set.seed(307)
  pool <- c(0, -0, 1, 1, -1, 2.5, 1e300, -1e300, 1e200, 1e151, 1e150, 1e101, 1e-101, 1e-300, 5)
  for (k in 1:6) {
    cols <- fn_stat_cols(400, k, pool)
    for (need in 1:4) {
      for (zv in c(FALSE, TRUE)) {
        for (zm in c(FALSE, TRUE)) {
          expect_identical(dom_stat(need, zv, zm)(cols), prev_dom_stat(need, zv, zm)(cols))
        }
      }
    }
    expect_identical(mean_extreme(cols), prev_mean_extreme(cols))
    expect_identical(mean_neg(cols), prev_mean_neg(cols))
  }
  expect_identical(dom_stat(2, TRUE, TRUE)(list(1, -1)), prev_dom_stat(2, TRUE, TRUE)(list(1, -1)))
  expect_identical(dom_stat(2, TRUE)(list(0, -0)), prev_dom_stat(2, TRUE)(list(0, -0)))
  expect_identical(dom_stat(1)(list(numeric())), prev_dom_stat(1)(list(numeric())))
})

test_that("STD of a vector with missing values in a row", {
  withr::local_options(sasonr.strict = FALSE)
  v <- sas_f_std(c(NA, 18.4), c(-202.3, 67.9), c(109.6, 53.3), c(-47.1, -112.2))
  expect_identical(v, c(sas_f_std(NA, -202.3, 109.6, -47.1), sas_f_std(18.4, 67.9, 53.3, -112.2)))
  k <- sas_f_kurtosis(c(NA, 1, 2), c(2, 5, 1), c(4, 2, 9), c(8, 7, 3), c(1, NA, 4))
  expect_identical(
    k,
    c(sas_f_kurtosis(2, 4, 8, 1), sas_f_kurtosis(1, 5, 2, 7), sas_f_kurtosis(2, 1, 9, 3, 4))
  )
})
