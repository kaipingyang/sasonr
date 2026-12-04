# Vectorised character and date functions against their previous row-wise
# implementations (helper-fn-previous.R): identical values and conditions.

test_that("ANY* and NOT* match the row-wise implementation", {
  set.seed(101)
  x <- fn_rand_ascii(600)
  st <- c(fn_edge_num, sample(-15:15, 571, replace = TRUE))
  st[sample(600, 20)] <- sas_missing(".A")
  mods <- list(
    c("a", FALSE),
    c("d", FALSE),
    c("ad", FALSE),
    c("s", FALSE),
    c("w", FALSE),
    c("p", FALSE),
    c("u", FALSE),
    c("l", FALSE),
    c("a", TRUE),
    c("w", TRUE),
    c("s", TRUE),
    c("p", TRUE)
  )
  for (m in mods) {
    neg <- as.logical(m[2])
    info <- paste(m, collapse = " ")
    expect_same_as_prev(class_pos(x, m[1], neg, st), prev_class_pos(x, m[1], neg, st), info)
    expect_same_as_prev(class_pos(x, m[1], neg, 1), prev_class_pos(x, m[1], neg, 1), info)
    expect_same_as_prev(
      class_pos(x[7], m[1], neg, st),
      prev_class_pos(x[7], m[1], neg, st),
      info
    )
    expect_same_as_prev(
      class_pos(1234.5, m[1], neg, st),
      prev_class_pos(1234.5, m[1], neg, st),
      info
    )
    expect_same_as_prev(class_pos(x, m[1], neg, -3L), prev_class_pos(x, m[1], neg, -3L), info)
    expect_same_as_prev(
      class_pos(character(), m[1], neg, st),
      prev_class_pos(character(), m[1], neg, st),
      info
    )
    expect_same_as_prev(
      class_pos(x, m[1], neg, numeric()),
      prev_class_pos(x, m[1], neg, numeric()),
      info
    )
  }
  # missing values, non-numeric starts, values outside ASCII, byte text
  expect_same_as_prev(
    class_pos(c("a1", NA), "d", FALSE, 1),
    prev_class_pos(c("a1", NA), "d", FALSE, 1)
  )
  expect_identical(
    sas_f_anydigit(c("ab1", "  x9 "), c(-3, 2)),
    prev_class_pos(c("ab1", "  x9 "), "d", FALSE, c(-3, 2))
  )
  xa <- fn_rand_ascii(600)
  xa[sample(600, 40)] <- NA
  xw <- fn_rand_mixed(600)
  xn <- xw
  xn[sample(600, 3)] <- NA
  xu <- xw
  xu[c(200, 400)] <- "a\u4e2db"
  xi <- xw
  xi[300] <- "a\xffb"
  for (m in mods) {
    neg <- as.logical(m[2])
    info <- paste(m, collapse = " ")
    for (v in list(xa, xw, xn, xu, xi, xw[1:5])) {
      expect_same_as_prev(class_pos(v, m[1], neg, st), prev_class_pos(v, m[1], neg, st), info)
      expect_same_as_prev(class_pos(v, m[1], neg, 1), prev_class_pos(v, m[1], neg, 1), info)
    }
    big <- c(2^31, -2^31, rep(1, 598))
    expect_same_as_prev(class_pos(xn, m[1], neg, big), prev_class_pos(xn, m[1], neg, big), info)
    for (sc in list(c("1", NA), c(NA_character_, NA), c(TRUE, NA))) {
      expect_same_as_prev(
        class_pos(xa[1:2], m[1], neg, sc),
        prev_class_pos(xa[1:2], m[1], neg, sc),
        info
      )
    }
    expect_same_as_prev(
      fn_in_bytes(class_pos(chr_to_bytes(xw), m[1], neg, st)),
      fn_in_bytes(prev_class_pos(chr_to_bytes(xw), m[1], neg, st)),
      info
    )
  }
})

test_that("byte text conversion matches the previous implementation", {
  all <- c(intToUtf8(c(0xE9, 0x41), multiple = FALSE), fn_rand_mixed(300), NA, "abc", "")
  bytes <- vapply(1:255, function(b) intToUtf8(b), "")
  expect_same_as_prev(chr_to_bytes(all), prev_chr_to_bytes(all))
  expect_same_as_prev(
    chr_from_bytes(chr_to_bytes(all), "x"),
    prev_chr_from_bytes(prev_chr_to_bytes(all), "x")
  )
  expect_same_as_prev(chr_from_bytes(bytes, "x"), prev_chr_from_bytes(bytes, "x"))
  expect_same_as_prev(
    chr_from_bytes(c("a", "\u4e2d"), "x"),
    prev_chr_from_bytes(c("a", "\u4e2d"), "x")
  )
  expect_same_as_prev(
    chr_from_bytes(c("a", "\u00c3"), "x"),
    prev_chr_from_bytes(c("a", "\u00c3"), "x")
  )
})

test_that("CATX matches the row-wise implementation", {
  set.seed(102)
  catx <- fn_layer_impl[["catx"]]
  n <- 400
  a <- fn_rand_ascii(n, 8)
  a[sample(n, 60)] <- "   "
  b <- sample(c(fn_edge_num, sas_missing(".A"), sas_missing("._"), 12.5, -3), n, replace = TRUE)
  cc <- fn_rand_ascii(n, 5)
  seps <- list(" ", ",", "--", "", sample(c("/", "; ", "  "), n, replace = TRUE))
  for (sp in seps) {
    expect_same_as_prev(catx(sp, a, b, cc), prev_catx(sp, a, b, cc))
    expect_same_as_prev(
      catx(sp, a, b, cc, .len = 9L, .at = c(4L, 7L)),
      prev_catx(sp, a, b, cc, .len = 9L, .at = c(4L, 7L))
    )
    expect_same_as_prev(catx(sp, a[1:3], "x", .len = 1L), prev_catx(sp, a[1:3], "x", .len = 1L))
    expect_same_as_prev(
      catx(sp, a, .len = 5L, .self = TRUE),
      prev_catx(sp, a, .len = 5L, .self = TRUE)
    )
  }
  expect_same_as_prev(catx(" ", "a", character(), "b"), prev_catx(" ", "a", character(), "b"))
  expect_same_as_prev(catx(" "), prev_catx(" "))
  expect_same_as_prev(catx(character(), "a"), prev_catx(character(), "a"))
  expect_same_as_prev(catx(NA_character_, "a", "b"), prev_catx(NA_character_, "a", "b"))
  expect_same_as_prev(catx(",", c("a", NA), "b"), prev_catx(",", c("a", NA), "b"))
  expect_same_as_prev(catx(",", "a", "b", .len = NULL), prev_catx(",", "a", "b", .len = NULL))
  expect_same_as_prev(catx(1, "a", "b"), prev_catx(1, "a", "b"))
  wide <- "\u00e9t\u00e9"
  expect_same_as_prev(
    catx("-", wide, "b", .len = 4L, .at = c(1L, 1L)),
    prev_catx("-", wide, "b", .len = 4L, .at = c(1L, 1L))
  )
  # long vectors: values outside ASCII, missing separators and items, numbers
  # of every magnitude, overflow rows, invalid separators and buffer lengths
  xm <- fn_rand_mixed(700, 9)
  xm[sample(700, 20)] <- NA
  nums <- c(fn_num_mix(500), fn_edge_num, sas_missing(".Z"))
  nm <- sample(nums, 700, replace = TRUE)
  sp <- sample(c(" ", ",", "\u00e9", "--"), 700, replace = TRUE)
  expect_same_as_prev(catx(sp, xm, nm, xm), prev_catx(sp, xm, nm, xm))
  expect_same_as_prev(
    catx(sp, xm, nm, .len = 12L, .at = c(2L, 3L)),
    prev_catx(sp, xm, nm, .len = 12L, .at = c(2L, 3L))
  )
  spn <- sp
  spn[300] <- NA
  expect_same_as_prev(
    catx(spn, xm, nm, .len = 12L, .at = c(2L, 3L)),
    prev_catx(spn, xm, nm, .len = 12L, .at = c(2L, 3L))
  )
  for (len in list(NA_integer_, 1:2, integer(), "9")) {
    expect_same_as_prev(catx(",", xm[1:9], .len = len), prev_catx(",", xm[1:9], .len = len))
  }
  expect_same_as_prev(catx(TRUE, "a"), prev_catx(TRUE, "a"))
  expect_same_as_prev(catx(",", TRUE, NA), prev_catx(",", TRUE, NA))
  expect_same_as_prev(
    fn_in_bytes(catx(",", chr_to_bytes(xm), .len = 9L, .at = c(1L, 1L))),
    fn_in_bytes(prev_catx(",", chr_to_bytes(xm), .len = 9L, .at = c(1L, 1L)))
  )
})

test_that("the text of numbers in CAT functions matches the previous implementation", {
  set.seed(1021)
  x <- c(fn_num_mix(3000), fn_edge_num, sas_missing(".A"), sas_missing("._"))
  expect_same_as_prev(cat_num_text(x), prev_cat_num_text(x))
  for (v in as.list(x[sample(length(x), 200)])) {
    expect_same_as_prev(cat_num_text(v), prev_cat_num_text(v))
  }
  expect_same_as_prev(cat_num_text(numeric()), prev_cat_num_text(numeric()))
})

test_that("SCAN and COUNTW match the row-wise implementation", {
  set.seed(103)
  scan <- fn_layer_impl[["scan"]]
  countw <- fn_layer_impl[["countw"]]
  n <- 300
  x <- fn_rand_ascii(n, 16)
  x[1:3] <- c("", "   ", strrep("w ", 260))
  k <- c(fn_edge_num, sas_missing(".A"), sample(-6:6, n - length(fn_edge_num) - 1L, replace = TRUE))
  dlms <- list(scan_default_dlm, " ", ",", "", "ab", "-/", "]^\\", c(" ", ","), NA_character_, NULL)
  mods <- list(
    "",
    "b",
    "i",
    "k",
    "a",
    "ad",
    "s",
    "p",
    "ib",
    "kd",
    "m",
    "q",
    "bm",
    " ",
    "B",
    "K",
    "kas",
    c("", "b")
  )
  for (d in dlms) {
    for (md in mods) {
      info <- paste(deparse(d), deparse(md))
      expect_same_as_prev(
        scan(x, k, d, md, .at = c(2L, 3L)),
        prev_scan(x, k, d, md, .at = c(2L, 3L)),
        info
      )
      expect_same_as_prev(scan(x, 2, d, md), prev_scan(x, 2, d, md), info)
      expect_same_as_prev(scan(x, -1, d, md), prev_scan(x, -1, d, md), info)
      expect_same_as_prev(countw(x, d, md), prev_countw(x, d, md), info)
    }
  }
  expect_same_as_prev(scan(x[1:3], c(201, -201, 250)), prev_scan(x[1:3], c(201, -201, 250)))
  expect_same_as_prev(
    scan(x[3], c(200, -200, 199, 260, -260)),
    prev_scan(x[3], c(200, -200, 199, 260, -260))
  )
  expect_same_as_prev(scan(x[1:5], 1:4), prev_scan(x[1:5], 1:4))
  expect_same_as_prev(scan(character(), 1), prev_scan(character(), 1))
  expect_same_as_prev(scan(x, numeric()), prev_scan(x, numeric()))
  expect_same_as_prev(scan(c("a b", NA), 1), prev_scan(c("a b", NA), 1))
  expect_same_as_prev(scan(1234.5, 1, "."), prev_scan(1234.5, 1, "."))
  expect_same_as_prev(countw(-12.5, "."), prev_countw(-12.5, "."))
  expect_same_as_prev(scan("a b", "1"), prev_scan("a b", "1"))
  expect_same_as_prev(scan("a,b", 1, ",", "o"), prev_scan("a,b", 1, ",", "o"))
  wide <- "\u00e9 b c"
  expect_same_as_prev(scan(wide, 2), prev_scan(wide, 2))
  expect_same_as_prev(countw(wide), prev_countw(wide))
  # long vectors: per-row delimiters and modifiers (M, Q, B, K, I, classes),
  # quotes, missing values, values outside ASCII, byte text
  qpool <- c("a", "b", "A", " ", ",", "'", "\"", "-", ".")
  xq <- c(fn_rand_ascii(500, 14, qpool), fn_rand_mixed(400, 12))
  xq[sample(900, 25)] <- NA
  dq <- sample(c(" ", ",", " ,", "", "'", "aA", NA, scan_default_dlm), 900, replace = TRUE)
  mq <- sample(
    c("", "m", "q", "mq", "b", "bm", "k", "i", "ia", "s", "kd", "qb", "MQ", " ", NA),
    900,
    replace = TRUE
  )
  kq <- sample(c(-4:4, NA, 2.5, 250, -250), 900, replace = TRUE)
  expect_same_as_prev(countw(xq, dq, mq), prev_countw(xq, dq, mq))
  expect_same_as_prev(
    scan(xq, kq, dq, mq, .at = c(1L, 2L)),
    prev_scan(xq, kq, dq, mq, .at = c(1L, 2L))
  )
  for (md in c("m", "q", "mq", "bq", "k", "")) {
    expect_same_as_prev(scan(xq, kq, " ,", md), prev_scan(xq, kq, " ,", md), md)
    expect_same_as_prev(countw(xq, " ,", md), prev_countw(xq, " ,", md), md)
  }
  expect_same_as_prev(scan(xq[1:50], 1, 5), prev_scan(xq[1:50], 1, 5))
  expect_same_as_prev(scan(c("", " "), 1, 5), prev_scan(c("", " "), 1, 5))
  expect_same_as_prev(countw(c("", "a"), 5), prev_countw(c("", "a"), 5))
  xb <- chr_to_bytes(fn_rand_mixed(300, 12))
  expect_same_as_prev(
    fn_in_bytes(scan(xb, kq[1:300], dq[1:300], mq[1:300])),
    fn_in_bytes(prev_scan(xb, kq[1:300], dq[1:300], mq[1:300]))
  )
})

test_that("FIND matches the row-wise implementation", {
  set.seed(104)
  find <- fn_layer_impl[["find"]]
  n <- 400
  pool <- c("a", "b", "A", "B", " ", ",", "\n")
  x <- fn_rand_ascii(n, 14, pool)
  sub <- fn_rand_ascii(n, 3, pool)
  sub[sub == ""] <- " "
  st <- c(
    fn_edge_num,
    sas_missing(".B"),
    sample(-16:16, n - length(fn_edge_num) - 1L, replace = TRUE)
  )
  for (md in list(
    "",
    "i",
    "t",
    "it",
    "I",
    "T",
    "xyz",
    sample(c("", "i", "t", "ti"), n, replace = TRUE)
  )) {
    info <- deparse(md)
    expect_same_as_prev(find(x, sub, md, st), prev_find(x, sub, md, st), info)
    expect_same_as_prev(find(x, sub, st, md), prev_find(x, sub, st, md), info)
    expect_same_as_prev(find(x, "a", md), prev_find(x, "a", md), info)
    expect_same_as_prev(find(x, "b  ", md, -5), prev_find(x, "b  ", md, -5), info)
    expect_same_as_prev(find(x, sub), prev_find(x, sub), info)
  }
  expect_same_as_prev(find("aaaa", "aa", -4), prev_find("aaaa", "aa", -4))
  expect_same_as_prev(find(c("x", NA), "x"), prev_find(c("x", NA), "x"))
  expect_same_as_prev(find("x", NA_character_), prev_find("x", NA_character_))
  expect_same_as_prev(find(12345, "3"), prev_find(12345, "3"))
  expect_same_as_prev(find("abc", "c", 2L), prev_find("abc", "c", 2L))
  expect_same_as_prev(find(character(), "c"), prev_find(character(), "c"))
  expect_same_as_prev(find("abc", character()), prev_find("abc", character()))
  expect_same_as_prev(find("abc", "c", NA_character_), prev_find("abc", "c", NA_character_))
  wide <- "\u00e9a\u00e9a"
  expect_same_as_prev(find(wide, "a", -6), prev_find(wide, "a", -6))
  # long vectors mixing values outside ASCII, per-row modifiers and starts,
  # missing values
  xm <- fn_rand_mixed(800, 14)
  sm <- substr(fn_rand_mixed(800, 3), 1L, 2L)
  sm[sm == ""] <- " "
  stm <- sample(c(-16:16, NA, 2.5, -2.5, 1e300, -Inf), 800, replace = TRUE)
  mdm <- sample(c("", "i", "t", "it", NA), 800, replace = TRUE)
  expect_same_as_prev(find(xm, sm, mdm, stm), prev_find(xm, sm, mdm, stm))
  expect_same_as_prev(find(xm, sm, stm, mdm), prev_find(xm, sm, stm, mdm))
  expect_same_as_prev(find(xm, "\u00e9", -3), prev_find(xm, "\u00e9", -3))
  xn <- xm
  xn[sample(800, 30)] <- NA
  sn <- sm
  sn[sample(800, 30)] <- NA
  for (stv in list(-3, 0, 5, c(-2, 0, 3, 9), stm)) {
    expect_same_as_prev(find(xn, sm, stv), prev_find(xn, sm, stv))
    expect_same_as_prev(find(xm, sn, stv), prev_find(xm, sn, stv))
    expect_same_as_prev(find(xn, sn, "t", stv), prev_find(xn, sn, "t", stv))
  }
})

test_that("INTNX and INTCK match the row-wise implementation", {
  set.seed(105)
  intnx <- fn_layer_impl[["intnx"]]
  intck <- fn_layer_impl[["intck"]]
  n <- 120
  edge_d <- c(
    NA,
    NaN,
    -0,
    0,
    0.5,
    -0.5,
    21000.7,
    -138061,
    -138062,
    6589335,
    6589336,
    1e300,
    1e299,
    -1e299,
    -1
  )
  d <- c(edge_d, sas_missing(".A"), sample(-3000:30000, n - length(edge_d) - 1L, replace = TRUE))
  d2 <- sample(c(edge_d, sample(-3000:30000, 100)), n, replace = TRUE)
  dt <- c(d[1:20] * 86400, runif(n - 20, -1e8, 2e9))
  k <- c(
    fn_edge_num[!is.infinite(fn_edge_num)],
    sas_missing(".B"),
    1e7,
    1e7 + 1,
    -1e7,
    sample(-30:30, n - length(fn_edge_num) - 2L, replace = TRUE)
  )
  ivs <- c(
    "day",
    "week",
    "week.3",
    "week2",
    "month",
    "MONTH ",
    "month2",
    "month2.2",
    "qtr",
    "qtr2",
    "semiyear",
    "year",
    "year2",
    "tenday",
    "semimonth",
    "weekday",
    "bad",
    "month0",
    "week2.3"
  )
  dtivs <- c(
    "dtday",
    "dtmonth",
    "dtweek",
    "dtyear",
    "dtqtr2",
    "hour",
    "minute",
    "second",
    "hour2",
    "minute15"
  )
  for (iv in c(ivs, dtivs)) {
    v <- if (iv %in% dtivs) dt else d
    for (al in c("b", "e", "m", "s", "same", "sameday", "end", "x", "B", "middle")) {
      info <- paste(iv, al)
      expect_same_as_prev(
        intnx(iv, v, k, al, .at = c(3L, 9L)),
        prev_intnx(iv, v, k, al, .at = c(3L, 9L)),
        info
      )
    }
    expect_same_as_prev(intnx(iv, v, k), prev_intnx(iv, v, k), iv)
    expect_same_as_prev(intnx(iv, v, 1), prev_intnx(iv, v, 1), iv)
    expect_same_as_prev(intnx(iv, v[30], k), prev_intnx(iv, v[30], k), iv)
    v2 <- if (iv %in% dtivs) rev(dt) else d2
    # (the continuous method of calendar intervals counts step by step: near dates)
    near <- c(
      v[1:16],
      v[17:40] + sample(-400:400, 24, replace = TRUE) * (if (iv %in% dtivs) 3600 else 1)
    )
    for (m in c("d", "c", "discrete", "cont", "C", "x", "")) {
      info <- paste(iv, m)
      expect_same_as_prev(
        intck(iv, v[1:40], near, m, .at = c(3L, 9L)),
        prev_intck(iv, v[1:40], near, m, .at = c(3L, 9L)),
        info
      )
    }
    for (m in c("d", "discrete", "x")) {
      expect_same_as_prev(
        intck(iv, v, v2, m, .at = c(3L, 9L)),
        prev_intck(iv, v, v2, m, .at = c(3L, 9L)),
        paste(iv, m)
      )
    }
    expect_same_as_prev(intck(iv, v, v2), prev_intck(iv, v, v2), iv)
    expect_same_as_prev(intck(iv, 0, v2), prev_intck(iv, 0, v2), iv)
  }
  for (iv in c("year.3", "yearv", "qtr.2")) {
    expect_same_as_prev(intnx(iv, d, 1), prev_intnx(iv, d, 1), iv)
    expect_same_as_prev(intck(iv, d, d2), prev_intck(iv, d, d2), iv)
  }
  expect_same_as_prev(intnx(c("month", "year"), d, 1), prev_intnx(c("month", "year"), d, 1))
  expect_same_as_prev(intnx("month", d, 1L:3L), prev_intnx("month", d, 1L:3L))
  expect_same_as_prev(intnx("month", numeric(), 1), prev_intnx("month", numeric(), 1))
  expect_same_as_prev(intck("month", d, numeric()), prev_intck("month", d, numeric()))
  expect_same_as_prev(intnx("month", c(1, NA), "1"), prev_intnx("month", c(1, NA), "1"))
  # long vectors: per-row intervals and alignments or methods (calendar,
  # narrow, WEEKDAY, invalid, failing loud), dates in and out of range
  ivm <- c(
    "day",
    "week.2",
    "month",
    "month2.2",
    "qtr",
    "year",
    "semimonth",
    "tenday",
    "weekday",
    "bad",
    "dtmonth",
    "hour2",
    "MONTH "
  )
  iv_r <- sample(ivm, 600, replace = TRUE)
  dd <- sample(c(d[!is.na(d) & abs(d) < 1e6], sample(-3000:30000, 300)), 600, replace = TRUE)
  dd[iv_r %in% c("dtmonth", "hour2")] <- dd[iv_r %in% c("dtmonth", "hour2")] * 86400 + 3600
  kk <- sample(c(-40:40, 0.5, NA, 1e7 + 1), 600, replace = TRUE)
  alr <- sample(c("b", "e", "m", "s", "x", "BEGINNING", NA), 600, replace = TRUE)
  ok <- !iv_r %in% c("semimonth", "tenday") & !(iv_r == "weekday" & kk %in% 0)
  expect_same_as_prev(
    intnx(iv_r[ok], dd[ok], kk[ok], alr[ok], .at = c(2L, 2L)),
    prev_intnx(iv_r[ok], dd[ok], kk[ok], alr[ok], .at = c(2L, 2L))
  )
  expect_same_as_prev(
    intnx(iv_r, dd, kk, .at = c(2L, 2L)),
    prev_intnx(iv_r, dd, kk, .at = c(2L, 2L))
  )
  expect_same_as_prev(intnx(iv_r, dd, kk, alr), prev_intnx(iv_r, dd, kk, alr))
  expect_same_as_prev(intnx("weekday", dd, kk), prev_intnx("weekday", dd, kk))
  near <- dd +
    sample(-500:500, 600, replace = TRUE) * ifelse(iv_r %in% c("dtmonth", "hour2"), 3600, 1)
  mr <- sample(c("d", "c", "x", "cont", NA), 600, replace = TRUE)
  ok2 <- !is.na(mr)
  expect_same_as_prev(
    intck(iv_r[ok2], dd[ok2], near[ok2], mr[ok2], .at = c(4L, 1L)),
    prev_intck(iv_r[ok2], dd[ok2], near[ok2], mr[ok2], .at = c(4L, 1L))
  )
  expect_same_as_prev(
    intck(iv_r, dd, near, .at = c(4L, 1L)),
    prev_intck(iv_r, dd, near, .at = c(4L, 1L))
  )
  expect_same_as_prev(intck(iv_r, dd, near, mr), prev_intck(iv_r, dd, near, mr))
  expect_same_as_prev(intck("weekday", dd, near), prev_intck("weekday", dd, near))
  expect_same_as_prev(intck("weekday", dd + 0.5, near), prev_intck("weekday", dd + 0.5, near))
  for (iv in c("month", "qtr2", "year", "dtmonth", "semiyear", "month2.2")) {
    v <- if (startsWith(iv, "dt")) dd * 86400 else dd
    w <- if (startsWith(iv, "dt")) near * 86400 + 7 else near
    expect_same_as_prev(intck(iv, v, w, "c"), prev_intck(iv, v, w, "c"), iv)
  }
})

test_that("INTNX and INTCK treat infinite arguments as invalid", {
  data_errors <- function(r) {
    all(vapply(r$conds, function(c) "sasonr_data_error" %in% c$class, TRUE))
  }
  r <- fn_capture(sas_f_intnx("month", c(0, Inf, -Inf, 0), c(1, 1, 1, Inf)))
  expect_identical(r$value, c(31, NA, NA, NA))
  expect_true(length(r$conds) > 0 && data_errors(r))
  r <- fn_capture(sas_f_intck("month", c(0, Inf), c(Inf, 40)))
  expect_identical(r$value, c(NA_real_, NA_real_))
  expect_true(length(r$conds) > 0 && data_errors(r))
  w <- tryCatch(sas_f_intnx("month", Inf, 1), warning = function(w) conditionMessage(w))
  expect_identical(w, "NOTE: Invalid argument to function INTNX('month',.,1).")
})

test_that("INPUT matches the row-wise implementation", {
  set.seed(106)
  input <- fn_layer_impl[["input"]]
  n <- 500
  num <- c(
    "12.5",
    " 3",
    "-0.25",
    "1e3",
    "1E-2",
    "1d3",
    "+.5",
    "5.",
    "-",
    "+",
    ".",
    "",
    "   ",
    ".a",
    ".A",
    "._",
    ".z ",
    "..",
    "abc",
    "1,234",
    "1e999",
    "-1e999",
    "0",
    "-0",
    "00012",
    "9007199254740993",
    "1.5e308",
    "12345678901",
    " 12 34",
    "1e",
    "e5",
    ".5e1",
    "3.14159265358979323846"
  )
  x <- c(
    num,
    sample(c(num, sprintf("%.6g", runif(50, -1e6, 1e6))), n - length(num), replace = TRUE)
  )
  for (f in c(
    "8.",
    "best12.",
    "best32.",
    "8.2",
    "f5.1",
    "3.",
    "1.",
    "32.3",
    "comma10.",
    "bz8.",
    "date9.",
    "yymmdd10."
  )) {
    for (qq in c("", "?", "??")) {
      info <- paste(f, qq)
      expect_same_as_prev(
        input(x, f, qq, .at = c(5L, 2L)),
        prev_input(x, f, qq, .at = c(5L, 2L)),
        info
      )
    }
  }
  d <- c(
    "01JAN1960",
    "31dec2023",
    "29FEB2023",
    "1jan60",
    "x",
    "",
    "2020-02-29",
    "2021-13-01",
    "20200229"
  )
  dd <- sample(d, n, replace = TRUE)
  for (f in c(
    "date9.",
    "date11.",
    "yymmdd10.",
    "yymmdd8.",
    "anydtdte20.",
    "e8601da.",
    "$8.",
    "$char5.",
    "$upcase3.",
    "$hex4.",
    "$quote9.",
    "$1."
  )) {
    expect_same_as_prev(input(dd, f), prev_input(dd, f), f)
    expect_same_as_prev(input(x, f, "?"), prev_input(x, f, "?"), f)
  }
  tm <- c("25:00:00", "10:30", "1:02:03.5", "x")
  expect_same_as_prev(input(tm, "e8601tm."), prev_input(tm, "e8601tm."))
  expect_same_as_prev(input(tm, "time8."), prev_input(tm, "time8."))
  expect_same_as_prev(
    input(c(12.5, NA, -3, 1e15), "8."),
    prev_input(c(12.5, NA, -3, 1e15), "8.")
  )
  expect_same_as_prev(input(c("1", NA), "8."), prev_input(c("1", NA), "8."))
  expect_same_as_prev(input(c("1", NA), "1."), prev_input(c("1", NA), "1."))
  expect_same_as_prev(input(character(), "8."), prev_input(character(), "8."))
  expect_same_as_prev(input(character(), "$8."), prev_input(character(), "$8."))
  expect_same_as_prev(input(NA, "8."), prev_input(NA, "8."))
  expect_same_as_prev(input("12", sas_fmt_text("4.1")), prev_input("12", sas_fmt_text("4.1")))
  expect_same_as_prev(input("\u00e9", "8."), prev_input("\u00e9", "8."))
  # every informat on long vectors of mixed fields
  fld <- c(
    num,
    d,
    tm,
    "12:30PM",
    "12:30 AM",
    "1:5",
    "23.59.59",
    "10:30:00.25",
    "-1:30",
    "1230",
    "123",
    "1234567",
    "2020-02-29T10:20:30",
    "2020-02-29 10:20",
    "2021-02-29T10:20",
    "01JAN2020:10:20:30",
    "01jan20 5:06",
    "01-jan-2020",
    "jan2020",
    "JAN20",
    "202002",
    "2002",
    "20Q3",
    "2020q1",
    "20021",
    "2020366",
    "1981200",
    "2021365",
    "2021366",
    "3/15/2",
    "15.03.2002",
    "2002/3/15",
    "20200315",
    "15MAR2002:",
    "(1,234.5)",
    "$1,234",
    "12%",
    "1.234,5",
    "12-",
    "12+",
    "0A",
    "FF",
    "7FF0000000000000",
    "3FF0000000000000",
    "3ff00000",
    "1234567890ABCDEF0",
    "'ab''c'",
    "\"x\"\"y\"",
    "'a",
    "  .  ",
    " 1 2 ",
    "12e",
    NA
  )
  fldm <- sample(fld[!is.na(fld)], 900, replace = TRUE)
  infs <- c(
    "8.",
    "8.2",
    "bz8.",
    "e10.",
    "nlnum10.",
    "comma10.",
    "comma10.2",
    "dollar10.",
    "commax10.",
    "dollarx10.",
    "percent8.",
    "trailsgn8.",
    "hex8.",
    "hex16.",
    "date9.",
    "date11.",
    "yymmdd10.",
    "yymmdd8.",
    "mmddyy10.",
    "ddmmyy10.",
    "e8601da.",
    "is8601da.",
    "b8601da.",
    "e8601dt19.",
    "is8601dt.",
    "datetime20.",
    "time8.",
    "hhmmss8.",
    "monyy7.",
    "yymmn6.",
    "yyq6.",
    "julian7.",
    "anydtdte20.",
    "anydtdtm20.",
    "anydttme20.",
    "$8.",
    "$char5.",
    "$upcase3.",
    "$quote9.",
    "$hex4.",
    "$hex.",
    "$5."
  )
  for (f in infs) {
    expect_same_as_prev(input(fldm, f, .at = c(3L, 4L)), prev_input(fldm, f, .at = c(3L, 4L)), f)
    expect_same_as_prev(input(fldm, f, "??"), prev_input(fldm, f, "??"), f)
    expect_same_as_prev(input(c(fldm[1:20], NA), f), prev_input(c(fldm[1:20], NA), f), f)
    expect_same_as_prev(
      input(c(fldm[1:20], NA), sub("[0-9]+\\.$", ".", f)),
      prev_input(c(fldm[1:20], NA), sub("[0-9]+\\.$", ".", f)),
      f
    )
  }
  expect_same_as_prev(
    input(c("41", "4100", "41E9"), "$hex4."),
    prev_input(c("41", "4100", "41E9"), "$hex4.")
  )
  expect_same_as_prev(input(c(1, NA, 2), "8."), prev_input(c(1, NA, 2), "8."))
  expect_same_as_prev(input(c(TRUE, NA), "$5."), prev_input(c(TRUE, NA), "$5."))
  expect_same_as_prev(input("x", "nosuch8."), prev_input("x", "nosuch8."))
  expect_same_as_prev(input(c("", "x"), "nosuch8."), prev_input(c("", "x"), "nosuch8."))
  # user informats (PROC FORMAT INVALUE)
  sess <- SasSession$new()
  on.exit(sess$close(), add = TRUE)
  sas_run(
    "proc format;
      invalue yn 'Y' = 1 'N' = 0 other = .;
      invalue rd 'A' = .A 'B' = .B 'N' = . other = _same_;
      invalue rng 1-10 = 1 10<-high = 2 low-<1 = 3 other = _error_;
      invalue $up 'A'-'M' = 'LOW' 'N'-'Z' = 'HIGH' other = _same_;
    run;",
    session = sess
  )
  uin <- c(
    "Y",
    "N",
    "y",
    "",
    ".",
    "A",
    "B",
    "12",
    "abc",
    " 5",
    "0.5",
    "10",
    "10.5",
    "-3",
    "Q",
    "z",
    NA
  )
  ux <- sample(uin, 300, replace = TRUE)
  with_fmt_catalog(sess$formats, {
    for (f in c("yn.", "rd.", "rng.", "$up.", "rng5.", "$up2.")) {
      expect_same_as_prev(input(ux[!is.na(ux)], f), prev_input(ux[!is.na(ux)], f), f)
      expect_same_as_prev(input(ux, f), prev_input(ux, f), f)
    }
  })
})

test_that("FINDC matches the row-wise implementation", {
  set.seed(107)
  findc <- fn_layer_impl[["findc"]]
  n <- 400
  x <- fn_rand_ascii(n, 14)
  st <- c(
    fn_edge_num,
    sas_missing(".C"),
    2.5,
    -2.5,
    sample(-16:16, n - length(fn_edge_num) - 3L, replace = TRUE)
  )
  for (cs in c("", "ab", "a ", " ", "]^-\\", "AbC")) {
    for (md in c(
      "",
      "i",
      "t",
      "k",
      "v",
      "b",
      "kb",
      "it",
      "ad",
      "s",
      "p",
      "c",
      "x",
      "ikt",
      "B",
      "zz"
    )) {
      info <- paste(deparse(cs), md)
      expect_same_as_prev(findc(x, cs, md, st), prev_findc(x, cs, md, st), info)
      expect_same_as_prev(findc(x, cs, st, md), prev_findc(x, cs, st, md), info)
      expect_same_as_prev(findc(x, cs, md), prev_findc(x, cs, md), info)
    }
    expect_same_as_prev(findc(x, cs), prev_findc(x, cs), cs)
    expect_same_as_prev(findc(x, cs, -3L), prev_findc(x, cs, -3L), cs)
  }
  expect_same_as_prev(findc(x, c("a", "b")), prev_findc(x, c("a", "b")))
  expect_same_as_prev(findc(x, "a", c("", "b")), prev_findc(x, "a", c("", "b")))
  expect_same_as_prev(findc(c("a", NA), "a"), prev_findc(c("a", NA), "a"))
  expect_same_as_prev(findc(12.5, "5"), prev_findc(12.5, "5"))
  expect_same_as_prev(findc(character(), "a"), prev_findc(character(), "a"))
  expect_same_as_prev(findc("abc", "c", numeric()), prev_findc("abc", "c", numeric()))
  expect_same_as_prev(findc("abc", NA_character_), prev_findc("abc", NA_character_))
  expect_same_as_prev(findc("\u00e9a", "a", -9), prev_findc("\u00e9a", "a", -9))
  # long vectors: per-row lists and modifiers, values outside ASCII, missing
  # values, numeric lists
  xm <- fn_rand_mixed(900, 12)
  xm[sample(900, 30)] <- NA
  csm <- substr(fn_rand_mixed(900, 4), 1L, 3L)
  csm[sample(900, 20)] <- NA
  mdm <- sample(
    c("", "i", "t", "k", "b", "kb", "ad", "is", "pv", "it", "ux", "lc", "nf", "h", NA),
    900,
    replace = TRUE
  )
  stm <- sample(c(-12:12, NA, 2.5, -2.5, 1e300, -Inf, Inf), 900, replace = TRUE)
  expect_same_as_prev(findc(xm, csm, mdm, stm), prev_findc(xm, csm, mdm, stm))
  expect_same_as_prev(findc(xm, csm, stm, mdm), prev_findc(xm, csm, stm, mdm))
  expect_same_as_prev(findc(xm, csm, mdm), prev_findc(xm, csm, mdm))
  expect_same_as_prev(findc(xm, csm), prev_findc(xm, csm))
  expect_same_as_prev(findc(xm[1:200], 12, "t"), prev_findc(xm[1:200], 12, "t"))
  expect_same_as_prev(findc(xm[1:200], 12, "i"), prev_findc(xm[1:200], 12, "i"))
  expect_same_as_prev(findc(xm[1:200], 1.5, c("t", "it")), prev_findc(xm[1:200], 1.5, c("t", "it")))
  expect_same_as_prev(findc(c("ab", NA), NA_character_), prev_findc(c("ab", NA), NA_character_))
  expect_same_as_prev(
    fn_in_bytes(findc(chr_to_bytes(xm), chr_to_bytes(csm), mdm, stm)),
    fn_in_bytes(prev_findc(chr_to_bytes(xm), chr_to_bytes(csm), mdm, stm))
  )
})

test_that("COMPARE matches the row-wise implementation", {
  set.seed(108)
  compare <- fn_layer_impl[["compare"]]
  n <- 400
  # printable ASCII characters (the previous code padded a backslash wrongly:
  # values with one are tested on their own below)
  pool <- c("a", "b", "A", "B", " ", "!", "~", "0", "'", "n", ":")
  x <- fn_rand_ascii(n, 8, pool)
  x[sample(n, 8)] <- strrep("ab, c.", 40)
  y <- x
  ch <- sample(n, 300)
  y[ch] <- fn_rand_ascii(300, 8, pool)
  y[1:20] <- paste0(x[1:20], "  ")
  y[21:40] <- paste0("  ", x[21:40])
  y[41:60] <- toupper(x[41:60])
  y[61:80] <- substr(x[61:80], 1L, 3L)
  x[81:100] <- paste0("'", x[81:100], "'n")
  for (md in c("", "i", "l", ":", "il", "i:", "l:", "IL:", "x", ":l", "n", "nl")) {
    expect_same_as_prev(compare(x, y, md), prev_compare(x, y, md), md)
    expect_same_as_prev(compare(y, x, md), prev_compare(y, x, md), md)
  }
  mdx <- sample(c("", "i", "l", ":", "n", "nl", "i:", "IL", NA), n, replace = TRUE)
  expect_same_as_prev(compare(x, y, mdx), prev_compare(x, y, mdx))
  expect_same_as_prev(compare(x, "ab"), prev_compare(x, "ab"))
  expect_same_as_prev(compare("'ab'n", "AB", "n"), prev_compare("'ab'n", "AB", "n"))
  expect_same_as_prev(compare(c("a", NA), "a"), prev_compare(c("a", NA), "a"))
  expect_same_as_prev(compare(12, 12.5), prev_compare(12, 12.5))
  expect_same_as_prev(compare(character(), "a"), prev_compare(character(), "a"))
  expect_same_as_prev(compare("", " "), prev_compare("", " "))
})

test_that("COMPARE fails loud on control characters", {
  compare <- fn_layer_impl[["compare"]]
  for (v in list(
    c("a\t", "a\t "),
    c("\t", "\t\t"),
    c("a", "a\001"),
    c("x\n", "x"),
    c("a\177", "a")
  )) {
    expect_error(compare(v[1], v[2]), class = "sasonr_unsupported")
    expect_error(compare(c("ab", v[1]), v[2], "i"), class = "sasonr_unsupported")
  }
  expect_error(sas_f_compare("a\t", "a\t "), class = "sasonr_unsupported")
})

test_that("COMPARE pads with blanks and compares bytes", {
  compare <- fn_layer_impl[["compare"]]
  # a backslash is one character (trailing blanks are ignored)
  expect_identical(compare(c("a\\b", "a\\b", "a\\b"), c("a\\b  ", "a\\c", "a\\")), c(0, -3, 3))
  # values outside ASCII: byte positions, bytes compared as unsigned values;
  # the I modifier folds ASCII letters only
  expect_identical(compare("a\u00e9", "a\u00e8"), 3)
  expect_identical(compare("\u00e9", "e"), 1)
  expect_identical(compare("e", "\u00e9"), -1)
  expect_identical(compare(c("\u00c9x", "\u00e9X"), c("\u00e9x", "\u00e9x"), "i"), c(-2, 0))
  expect_identical(compare("ab\u00e9  ", "ab\u00e9"), 0)
  expect_identical(compare(c("A", "b"), c("a", "B"), "i"), c(0, 0))
})

test_that("INPUT reads different values per row like the row-wise implementation", {
  set.seed(109)
  input <- fn_layer_impl[["input"]]
  n <- 400
  dd <- as.Date("1960-01-01") + sample(-20000:40000, n, replace = TRUE)
  tt <- sample(0:86399, n, replace = TRUE)
  hms <- sprintf("%02d:%02d:%02d", tt %/% 3600, tt %/% 60 %% 60, tt %% 60)
  hm12 <- sprintf(
    "%d:%02d%s",
    (tt %/% 3600 + 11) %% 12 + 1,
    tt %/% 60 %% 60,
    ifelse(tt < 43200, "AM", "PM")
  )
  f <- function(fmt) toupper(format(dd, fmt))
  cases <- list(
    "date9." = f("%d%b%Y"),
    "date7." = f("%d%b%y"),
    "date11." = f("%d-%b-%Y"),
    "yymmdd10." = f("%Y-%m-%d"),
    "yymmdd8." = f("%Y%m%d"),
    "yymmdd6." = f("%y%m%d"),
    "mmddyy10." = f("%m/%d/%Y"),
    "mmddyy6." = f("%m%d%y"),
    "ddmmyy10." = f("%d.%m.%Y"),
    "ddmmyy8." = f("%d%m%Y"),
    "e8601da." = f("%Y-%m-%d"),
    "b8601da." = f("%Y%m%d"),
    "monyy7." = f("%b%Y"),
    "monyy5." = f("%b%y"),
    "yymmn6." = f("%Y%m"),
    "yymmn4." = f("%y%m"),
    "yyq6." = paste0(format(dd, "%Y"), "Q", (as.integer(format(dd, "%m")) - 1L) %/% 3L + 1L),
    "yyq4." = paste0(format(dd, "%y"), "Q", (as.integer(format(dd, "%m")) - 1L) %/% 3L + 1L),
    "julian7." = f("%Y%j"),
    "julian5." = f("%y%j"),
    "time8." = hms,
    "time8.2" = paste0(hms, ".", sample(0:99, n, replace = TRUE)),
    "time10." = hm12,
    "hhmmss6." = gsub(":", "", hms),
    "hhmmss8." = hms,
    "e8601tm." = hms,
    "e8601dt19." = paste0(f("%Y-%m-%d"), "T", hms),
    "datetime20." = paste0(f("%d%b%Y"), ":", hms),
    "anydtdte20." = sample(
      c(f("%d%b%Y"), f("%Y-%m-%d"), f("%Y%m%d"), f("%m/%d/%Y"), f("%Y%j"), f("%b%Y")),
      n
    ),
    "anydtdtm20." = sample(
      c(paste0(f("%Y-%m-%d"), "T", hms), paste0(f("%d%b%Y"), ":", hms), hms, f("%d%b%Y")),
      n
    ),
    "anydttme20." = sample(c(hms, hm12, paste0(f("%d%b%Y"), ":", hms)), n),
    "comma12.2" = formatC(runif(n, -1e6, 1e6), format = "f", digits = 2, big.mark = ","),
    "dollar12." = paste0("$", formatC(sample(0:1e6, n), big.mark = ",", format = "d")),
    "percent8." = paste0(sample(-200:200, n, replace = TRUE), "%"),
    "commax12." = sub(".", ",", sprintf("%.2f", runif(n, 0, 1e4)), fixed = TRUE),
    "hex8." = sprintf("%X", sample(0:1e6, n)),
    "bz8." = sprintf("%3d %2d", sample(0:999, n, replace = TRUE), sample(0:99, n, replace = TRUE)),
    "8.2" = sprintf("%d", sample(-99999:99999, n)),
    "e12." = sprintf("%.3e", runif(n, -1e9, 1e9)),
    "$quote10." = paste0(
      "'",
      sample(letters, n, replace = TRUE),
      "''",
      sample(letters, n, replace = TRUE),
      "'"
    ),
    "$hex4." = sprintf(
      "%02X%02X",
      sample(65:90, n, replace = TRUE),
      sample(97:122, n, replace = TRUE)
    ),
    "$upcase5." = sample(c("abc", "xYz", " q", "Hi"), n, replace = TRUE)
  )
  for (inf in names(cases)) {
    x <- cases[[inf]]
    expect_same_as_prev(input(x, inf, .at = c(1L, 1L)), prev_input(x, inf, .at = c(1L, 1L)), inf)
    expect_identical(length(unique(input(x, inf, "??"))) > 1L, TRUE, info = inf)
  }
  # the case of the review: four-digit YYMMN fields with different years
  expect_identical(input(c("0002", "2402", "9912"), "yymmn4."), c(14641, 23407, 14579))
  expect_identical(
    input(c("0002", "2402", "9912"), "yymmn4."),
    prev_input(c("0002", "2402", "9912"), "yymmn4.")
  )
})

# BESTw. -------------------------------------------------------------------

# Values for the BESTw. engine: every magnitude, few and many digits, whole
# numbers around 2^53, halves, powers of ten and two, 14-digit mantissas.
fn_best_values <- function(n) {
  k <- sample(9, n, replace = TRUE)
  sgn <- sample(c(-1, 1), n, replace = TRUE)
  x <- sgn * 10^runif(n, -25, 35)
  m <- function(j) sum(k == j)
  x[k == 1] <- round(x[k == 1], sample(0:16, m(1), replace = TRUE))
  x[k == 2] <- signif(x[k == 2], sample(1:17, m(2), replace = TRUE))
  x[k == 3] <- sgn[k == 3] * round(runif(m(3), 0, 1e6))
  x[k == 4] <- sgn[k == 4] * sample(2^(-30:70), m(4), replace = TRUE)
  x[k == 5] <- sgn[k == 5] *
    (sample(0:2000, m(5), replace = TRUE) +
      sample(c(0.5, 0.25, 0.125, 0.05, 0.005), m(5), replace = TRUE)) *
    10^sample(-8:12, m(5), replace = TRUE)
  x[k == 6] <- sgn[k == 6] * 10^sample(-20:33, m(6), replace = TRUE)
  x[k == 7] <- sgn[k == 7] * runif(m(7)) * 10^sample(-7:2, m(7), replace = TRUE)
  x[k == 8] <- sgn[k == 8] * (2^53 + sample(-5:5, m(8), replace = TRUE) * 2)
  x[k == 9] <- sgn[k == 9] *
    as.numeric(sprintf("%.14e", runif(m(9)))) *
    10^sample(-12:20, m(9), replace = TRUE)
  x[sample(n, n %/% 20)] <- 0
  x[sample(n, n %/% 40)] <- -0
  x[sample(n, n %/% 40)] <- sas_missing(".A")
  x[sample(n, n %/% 40)] <- NA
  x
}

test_that("BESTw. matches the value-by-value engine", {
  set.seed(2024)
  one <- function(f, v, w) {
    tryCatch(f(v, w), error = function(e) paste0("ERR:", conditionMessage(e)))
  }
  for (w in 1:32) {
    x <- fn_best_values(240)
    old <- vapply(x, function(v) one(prev_sas_fmt_best, v, w), "", USE.NAMES = FALSE)
    expect_identical(
      vapply(x, function(v) one(sas_fmt_best, v, w), "", USE.NAMES = FALSE),
      old,
      info = paste("w", w)
    )
    # whole vectors: the texts, or the error of the first value that fails
    for (ch in split(seq_along(x), ceiling(seq_along(x) / 24))) {
      e <- grep("^ERR:", old[ch])
      want <- if (length(e)) old[ch][e[1]] else old[ch]
      expect_identical(one(sas_fmt_best, x[ch], w), want, info = paste("w", w))
    }
    ok <- !grepl("^ERR:", old)
    expect_same_as_prev(sas_fmt_best(x[ok], w), prev_sas_fmt_best(x[ok], w), paste("w", w))
  }
  # edge values, empty and integer input
  edge <- c(
    fn_edge_num,
    2^-21,
    -2^-21,
    4.76837158203125e-7,
    1e15 + 0.5,
    99999999999.5,
    0.999999999999999,
    9.9999999999999e-6,
    1e-5,
    123456789012345678,
    2^60,
    .Machine$double.xmax,
    .Machine$double.xmin,
    5e-324
  )
  for (w in c(1L, 6L, 8L, 12L, 16L, 20L, 32L)) {
    for (v in edge) {
      expect_same_as_prev(sas_fmt_best(v, w), prev_sas_fmt_best(v, w), paste(w, v))
    }
    expect_same_as_prev(sas_fmt_best(edge, w), prev_sas_fmt_best(edge, w), w)
  }
  expect_identical(sas_fmt_best(numeric(), 12L), prev_sas_fmt_best(numeric(), 12L))
  expect_identical(sas_fmt_best(c(1L, -20L, NA), 8L), prev_sas_fmt_best(c(1L, -20L, NA), 8L))
  # an infinite value fails loud (the previous engine stopped with an R error)
  expect_error(sas_fmt_best(c(1, Inf), 12L), "infinite value", class = "sasonr_unsupported")
})

test_that("the display helpers match their value-by-value versions", {
  set.seed(77)
  x <- fn_best_values(150)
  x <- x[!is.na(x)]
  one <- function(expr) {
    tryCatch(expr, error = function(e) paste0("ERR:", conditionMessage(e)))
  }
  for (d in c(0L, 1L, 2L, 3L, 4L, 6L, 9L, 12L, 14L, 15L, 16L)) {
    for (edge in c("abort", "up")) {
      for (exact in c(FALSE, TRUE)) {
        for (v in x) {
          expect_identical(
            one(display_round_text(v, d, edge, exact)),
            one(prev_display_round_text(v, d, edge, exact)),
            info = paste(v, d, edge, exact)
          )
        }
      }
    }
    for (v in x) {
      expect_identical(one(display_fixed(v, d)), one(prev_display_fixed(v, d)), info = v)
    }
  }
  for (k in c(0L, 1L, 2L, 5L, 12L, 13L, 14L, 16L)) {
    for (v in x[x != 0]) {
      for (edge in c("abort", "up")) {
        expect_identical(
          one(sci_dec_text(v, k, edge)),
          one(prev_sci_dec_text(v, k, edge)),
          info = paste(v, k, edge)
        )
      }
    }
  }
  for (w in c(1L, 3L, 5L, 7L, 9L, 12L, 15L, 20L)) {
    for (v in x[x != 0]) {
      expect_identical(one(sci_fit(v, w)), one(prev_sci_fit(v, w)), info = paste(v, w))
    }
  }
  # exact ties at the 15th digit (exact decimal values ending in 5)
  ties <- c(2^-21, 2^-22, 3 * 2^-25, 1.00000000000005, 123456789012345 * 2^-10, 2^49 + 0.5)
  for (v in c(ties, -ties)) {
    for (k in 0:12) {
      for (edge in c("abort", "up")) {
        expect_identical(
          one(sci_dec_text(v, k, edge)),
          one(prev_sci_dec_text(v, k, edge)),
          info = paste(v, k)
        )
      }
    }
  }
  s <- c("0", "9", "99", "1299", "999999999999999", "123", "")
  for (v in s) {
    expect_identical(incr_decimal(v), prev_incr_decimal(v), info = v)
  }
  expect_identical(incr_decimal(s), vapply(s, prev_incr_decimal, "", USE.NAMES = FALSE))
})
