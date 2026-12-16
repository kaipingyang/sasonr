# Vectorized semantics and linearity guard tests for GCD, LCM, REVERSE, RANK,
# BYTE, WHICHN, WHICHC, CHOOSEN, CHOOSEC, GEOMEAN, HARMEAN and CATX.

test_that("vectorized GCD and LCM match exact multi-row, missing and overflow semantics", {
  expect_identical(sas_fn_gcd(numeric(), numeric()), numeric())
  expect_identical(sas_fn_lcm(numeric(), numeric()), numeric())

  a <- c(12, -18, 0, 0, NA_real_, sas_missing("A"), 2^41)
  b <- c(18, 24, 5, 0, 6, 6, 4)
  c_v <- c(30, 30, -15, 0, 9, 9, 8)
  expect_identical(
    suppressWarnings(sas_fn_gcd(a, b, c_v)),
    c(6, 6, 5, 0, NA_real_, NA_real_, NA_real_)
  )
  expect_error(
    rlang::with_options(sasonr.strict = TRUE, sas_fn_gcd(2^53, 4)),
    class = "sasonr_strict_error"
  )

  la <- c(4, 6, 0, NA_real_, 99999989, 2^41)
  lb <- c(6, 15, 5, 5, 99999971, 2)
  expect_identical(
    suppressWarnings(sas_fn_lcm(la, lb)),
    c(12, 30, NA_real_, NA_real_, NA_real_, 2^41)
  )
})

test_that("vectorized REVERSE, RANK and BYTE handle empty, ASCII, multi-row and special cases", {
  expect_identical(sas_fn_reverse(character()), character())
  expect_identical(
    sas_fn_reverse(c("", "a", "abc", "  xy ", "1234567890")),
    c("", "a", "cba", " yx  ", "0987654321")
  )
  # Byte-reversed palindrome in UTF-8 passes chr_bytes_call; non-palindrome fails loud
  expect_error(sas_fn_reverse("\u00e9"), class = "sasonr_unsupported")

  expect_identical(sas_fn_rank(character()), numeric())
  expect_identical(sas_fn_rank(c("", " ", "A", "z0", "0")), c(32, 32, 65, 122, 48))
  expect_error(
    rlang::with_options(sasonr.strict = TRUE, sas_fn_rank("\u00e9")),
    class = "sasonr_strict_error"
  )

  expect_identical(sas_fn_byte(numeric()), character())
  expect_identical(
    suppressWarnings(sas_fn_byte(c(65, 97.9, 48, NA_real_, -1, 256))),
    c("A", "a", "0", "", "", "")
  )
  expect_error(
    rlang::with_options(sasonr.strict = TRUE, sas_fn_byte(0)),
    class = "sasonr_strict_error"
  )
})

test_that("vectorized WHICHN, WHICHC, CHOOSEN and CHOOSEC preserve exact row semantics", {
  expect_identical(sas_fn_whichn(numeric(), numeric()), numeric())
  expect_identical(sas_fn_whichc(character(), character()), numeric())

  x <- c(20, 99, NA_real_, sas_missing("A"), -0.0)
  v1 <- c(10, 10, 10, 10, 0.0)
  v2 <- c(20, 20, NA_real_, sas_missing("A"), 20)
  v3 <- c(20, 30, 30, 30, 30)
  expect_identical(sas_fn_whichn(x, v1, v2, v3), c(2, 0, NA_real_, NA_real_, 1))

  cx <- c("b", "z", "", "a  ")
  c1 <- c("a ", "a", "   ", "a")
  c2 <- c("b  ", "b", "x", "b")
  expect_identical(sas_fn_whichc(cx, c1, c2), c(2, 0, 1, 1))

  k <- c(1, -1, 2.9, 0, 5, NA_real_)
  expect_identical(
    suppressWarnings(sas_fn_choosen(k, c(10, 20, 30, 40, 50, 60), c(100, 200, 300, 400, 500, 600))),
    c(10, 200, 300, NA_real_, NA_real_, NA_real_)
  )
  # CHOOSEN preserves special missing payloads
  sp_out <- sas_fn_choosen(c(1, 2), c(sas_missing("A"), 1), c(2, sas_missing("Z")))
  expect_identical(sas_miss_code(sp_out), c(2L, 27L))

  expect_identical(
    suppressWarnings(sas_fn_choosec(
      k,
      c("a1", "a2", "a3", "a4", "a5", "a6"),
      c("b1", "b2", "b3", "b4", "b5", "b6")
    )),
    c("a1", "b2", "b3", "", "", "")
  )
})

test_that("vectorized GEOMEAN, HARMEAN and CATX match exact multi-row and overflow semantics", {
  x <- c(1, 0, -2, NA_real_, sas_missing("A"))
  y <- c(4, 5, 3, NA_real_, 9)
  z <- c(16, 9, 4, NA_real_, 9)
  gm <- suppressWarnings(rlang::with_options(sasonr.strict = FALSE, sas_fn_geomean(x, y, z)))
  expect_equal(gm[1L], 4)
  expect_identical(gm[2L], 0)
  expect_true(is.na(gm[3L]) && is.na(gm[4L]))
  expect_equal(gm[5L], 9)

  hm <- suppressWarnings(sas_fn_harmean(x, y, z))
  expect_equal(hm[1L], 3 / (1 + 1 / 4 + 1 / 16))
  expect_identical(hm[2L], 0)
  expect_true(is.na(hm[3L]) && is.na(hm[4L]))
  expect_equal(hm[5L], 9)

  # CATX: scalar and varying separators, blank skipping, overflow logging
  expect_identical(
    sas_fn_catx("-", c("  a ", " ", "x"), c(" b  ", " ", "  "), c("c", "d", "y")),
    c("a-b-c", "d", "x-y")
  )
  expect_identical(
    sas_fn_catx(c("-", "|"), c("a", "b"), c("c", "d")),
    c("a-c", "b|d")
  )
  expect_identical(
    suppressWarnings(sas_fn_catx("-", c("ab", "abcd"), c("cd", "efgh"), .len = 5L)),
    c("ab-cd", "")
  )
})

test_that("BYTE of a value between 0 and 1 is an empty string on its own row", {
  expect_identical(
    lenient(sas_fn_byte(c(0.3, 65, 0.999, 66))),
    c("", "A", "", "B")
  )
  expect_identical(lenient(sas_fn_byte(0.5)), "")
  expect_identical(
    lenient(sas_fn_byte(c(0, -0, 0.5, 255.5))),
    c(" ", " ", "", " ")
  )
  prog <- "data a; input x @@; y = byte(x); datalines;\n0.3 65 66 0.7 67\n;\nrun;"
  for (level in c("auto", "L3")) {
    r <- suppressWarnings(lenient(sas_run(prog, level = level)))
    expect_identical(r$work$a$y, c("", "A", "B", "", "C"))
  }
  r <- suppressWarnings(lenient(sas_run("data a; y = byte(0.5); z = byte(66); run;")))
  expect_identical(c(r$work$a$y, r$work$a$z), c("", "B"))
})

test_that("GCD and LCM of a single argument keep its sign", {
  expect_identical(sas_fn_gcd(c(-6, 6, 0)), c(-6, 6, 0))
  # a single 0 is a missing LCM, with a NOTE
  expect_identical(suppressWarnings(lenient(sas_fn_lcm(c(-6, 6, 0)))), c(-6, 6, NA))
  expect_identical(suppressWarnings(lenient(sas_fn_gcd(c(-6, 6.7, -0.5)))), c(-6, NA, NA))
  expect_identical(sas_fn_gcd(c(-6, -6), c(0, -4)), c(6, 2))
  expect_identical(suppressWarnings(lenient(sas_fn_lcm(c(-6, -6), c(4, 0)))), c(12, NA))
})

test_that("RANK reads each value on its own", {
  l1 <- iconv(c("\u00e9a", "a\u00e9"), "UTF-8", "latin1")
  b <- "\u00e9a"
  Encoding(b) <- "bytes"
  x <- c("A", l1, b, "\u00e9", "\u4e2d", NA, "", "z")
  expect_identical(
    lenient(sas_fn_rank(x)),
    c(65, NA, 97, NA, 233, 20013, 32, 32, 122)
  )
  # a value that is not valid UTF-8 stops the call
  bad <- rawToChar(as.raw(c(0xe9, 0x61)))
  expect_error(lenient(sas_fn_rank(c("a", bad))), "invalid multibyte")
})

test_that("vectorized scalar functions scale linearly on all-varying rows", {
  skip_if_not_perf()
  run <- function(n) {
    a <- as.double(seq_len(n) + 100L)
    b <- as.double((seq_len(n) * 3L) %% 9973L + 2L)
    s1 <- sprintf("v%05d_%s", seq_len(n), LETTERS[(seq_len(n) %% 26L) + 1L])
    s2 <- sprintf("w%05d", rev(seq_len(n)))
    k <- as.double((seq_len(n) %% 2L) + 1L) + (seq_len(n) - 1) * (0.4 / n)
    bn <- 1 + (seq_len(n) - 1) * (126 / n)
    t0 <- proc.time()[["elapsed"]]
    invisible(sas_fn_gcd(a, b))
    invisible(sas_fn_lcm(b, b + 1))
    invisible(sas_fn_reverse(s1))
    invisible(sas_fn_rank(s1))
    invisible(sas_fn_byte(bn))
    invisible(sas_fn_whichn(b, a, b))
    invisible(sas_fn_whichc(s2, s1, s2))
    invisible(sas_fn_choosen(k, a, b))
    invisible(sas_fn_choosec(k, s1, s2))
    invisible(lenient(sas_fn_geomean(a, b)))
    invisible(sas_fn_harmean(a, b))
    invisible(sas_fn_catx("-", s1, s2))
    proc.time()[["elapsed"]] - t0
  }
  run(1000L)
  small <- run(5000L)
  large <- run(20000L)
  # four times the rows: far below the 16 times of quadratic work
  expect_lt(large, 8 * max(small, 0.05))
})

test_that("vectorized MOD, MDY, SCAN, COMPARE, COMPRESS and STRIP keep edge semantics", {
  # MOD: signed zero on negative integer dividend, mixed integer/fractional/zero/missing
  r_mod <- suppressWarnings(sas_fn_mod(
    c(-6, 6, -7, 7, 0, -0.0, 5, 1.5, NA, sas_missing(".A")),
    c(3, -3, 3, -3, 5, 5, 0, 0.5, 3, 3)
  ))
  expect_identical(r_mod, c(-0.0, 0.0, -1.0, 1.0, 0.0, 0.0, NA_real_, 0.0, NA_real_, NA_real_))
  expect_true(identical(1 / r_mod[1], -Inf))
  expect_true(identical(1 / r_mod[2], Inf))
  expect_identical(sas_fn_mod(numeric(), numeric()), numeric())

  # MDY & date boundaries (year 4000 skip, 2-digit cutoff, invalid dates)
  r_mdy <- suppressWarnings(sas_fn_mdy(
    c(1, 2, 2, 1, 1, 2, 13, 1),
    c(1, 29, 29, 1, 1, 29, 1, 1),
    c(1960, 2024, 2023, 25, 40, 4000, 2020, 1581)
  ))
  expect_identical(r_mdy, c(0, 23435, NA_real_, 23742, -7305, NA_real_, NA_real_, NA_real_))
  expect_identical(
    sas_fn_intnx("month", c(0, 22000, 22005, NA), c(0, 1, -1, 3), "e"),
    c(30, 22035, 21974, NA_real_)
  )

  # STRIP preserves tabs/newlines and removes only ASCII space
  ss <- c("  abc  ", "\t a \t", " a\n ", "   ", "")
  expect_identical(sas_fn_strip(ss), c("abc", "\t a \t", "a\n", "", ""))

  # COMPRESS with regex/ICU metacharacters and modifiers
  expect_identical(
    sas_fn_compress(c("a]b-c^d\\e[f g", "12a34"), "]-^\\[", ""),
    c("abcdef g", "12a34")
  )
  expect_identical(sas_fn_compress(c("Subj-00123", "abc"), "", "kd"), c("00123", ""))

  # SCAN with positive, negative, M, B, I, empty and metachar delimiters
  sc <- c("--a--b--c--", "a-b-c", "-a-", "---", "", "abc", "a--b")
  expect_identical(sas_fn_scan(sc, 2, "-"), c("b", "b", "", "", "", "", "b"))
  expect_identical(sas_fn_scan(sc, -1, "-"), c("c", "c", "a", "", "", "abc", "b"))
  expect_identical(sas_fn_scan(sc, 2, "-", "m"), c("", "b", "a", "", "", "", ""))
  expect_identical(sas_fn_scan(sc, 2, "-", "b"), c("b", "b", "", "", "", "", "a"))
  expect_identical(
    sas_fn_scan(sc, 1, ""),
    c("--a--b--c--", "a-b-c", "-a-", "---", "", "abc", "a--b")
  )

  # COMPARE with equal/unequal widths and modifiers
  ca <- c("abc", "abc  ", "Abc", "  abc", "xyz", "", "abc123")
  cb <- c("abc", "abc", "abc", "abc", "xyZ", " ", "abc124")
  expect_identical(sas_fn_compare(ca, cb), c(0, 0, -1, -1, 3, 0, -6))
  expect_identical(sas_fn_compare(ca, cb, "i"), c(0, 0, 0, -1, 0, 0, -6))
  expect_identical(sas_fn_compare(ca, cb, "l"), c(0, 0, -1, 0, 3, 0, -6))
  expect_identical(sas_fn_compare(ca, cb, ":"), c(0, 0, -1, -1, 3, 0, -6))

  # COMPARE with non-ASCII bytes on both sides of 0x80 (UTF-8 and latin1),
  # mixed ASCII/non-ASCII vectors, and both strict = TRUE / FALSE
  compare <- fn_layer_impl[["compare"]]
  l1_ea <- iconv("\u00c9x", "UTF-8", "latin1")
  l1_eb <- iconv("\u00e9x", "UTF-8", "latin1")
  for (strict in c(TRUE, FALSE)) {
    rlang::with_options(sasonr.strict = strict, {
      expect_identical(
        compare(
          c("\u00c9x", "\u00e9X", "a\u00e9", "\u00e9", "e", "~", "\u0080", "abc", l1_ea),
          c("\u00e9x", "\u00e9x", "a\u00e8", "e", "\u00e9", "\u0080", "~", "abd", l1_eb),
          "i"
        ),
        c(-2, 0, 3, 1, -1, -1, 1, -3, -2)
      )
      expect_identical(
        compare(c("\u00c9x", "abc"), c("\u00e9x", "abc  ")),
        c(-2, 0)
      )
    })
  }
  expect_error(
    rlang::with_options(sasonr.strict = TRUE, sas_fn_compare("\u00c9x", "\u00e9x")),
    class = "sasonr_strict_error"
  )
  expect_identical(
    suppressWarnings(lenient(sas_fn_compare("\u00c9x", "\u00e9x"))),
    -2
  )

  # Non-ASCII UTF-8 and latin1 on SCAN, COMPRESS, STRIP
  l1_s <- iconv("  \u00e9-\u00e8  ", "UTF-8", "latin1")
  expect_identical(sas_fn_strip(c("  \u00e9  ", l1_s)), c("\u00e9", "\u00e9-\u00e8"))
  expect_identical(sas_fn_scan(c("a\u00e9b", l1_s), 1, "-"), c("a\u00e9b", "  \u00e9"))
  expect_identical(
    sas_fn_compress(c("a\u00e9b", "\u00e9-\u00e8"), "-"),
    c("a\u00e9b", "\u00e9\u00e8")
  )

  # Scalar "ok" from code_if() must not truncate os_dom() in multi-row PCTL/LARGEST/SMALLEST
  r_pctl <- suppressWarnings(sas_fn_pctl(c(50, 50), c(1, 1e308), c(3, 1e308)))
  expect_identical(r_pctl, c(2, NA_real_))
  expect_error(
    rlang::with_options(
      sasonr.strict = TRUE,
      sas_fn_largest(c(1, 1), c(1, 0.0), c(2, -0.0))
    ),
    class = "sasonr_strict_error"
  )
  expect_error(
    rlang::with_options(
      sasonr.strict = TRUE,
      sas_fn_smallest(c(1, 1), c(1, 0.0), c(2, -0.0))
    ),
    class = "sasonr_strict_error"
  )
})

test_that("vectorized COUNTW, FINDW, INDEXW, VERIFY, PRXCHANGE, QUOTE and stats_moments keep edge parity", {
  # COUNTW: M, I, D, empty delimiter, metacharacters
  sc <- c("--a--b--c--", "a-b-c", "-a-", "---", "", "   ", "abc", "a--b")
  expect_identical(sas_fn_countw(sc, "-"), c(3, 3, 1, 0, 0, 1, 1, 2))
  expect_identical(sas_fn_countw(sc, "-", "m"), c(9, 3, 3, 4, 1, 1, 1, 3))
  expect_identical(sas_fn_countw(sc, ""), c(1, 1, 1, 1, 0, 1, 1, 1))
  expect_identical(sas_fn_countw(sc, "", "m"), rep(1, length(sc)))

  # FINDW & INDEXW: forward, backward, case-insensitive, E modifier, boundaries
  fw <- c(
    "alpha beta gamma",
    "alpha-beta",
    "xalpha beta",
    "beta alpha beta",
    "",
    "alpha",
    "ALPHA beta"
  )
  expect_identical(sas_fn_findw(fw, "alpha", " -"), c(1, 1, 0, 6, 0, 1, 0))
  expect_identical(sas_fn_findw(fw, "alpha", " -", "i"), c(1, 1, 0, 6, 0, 1, 1))
  expect_identical(sas_fn_findw(fw, "beta", " -", "", 7), c(7, 7, 8, 12, 0, 0, 7))
  expect_identical(sas_fn_findw(fw, "beta", " -", "", -10), c(7, 7, 0, 1, 0, 0, 7))
  expect_identical(sas_fn_indexw(fw, "alpha"), c(1, 0, 0, 6, 0, 1, 0))
  expect_identical(sas_fn_indexw(fw, "alpha", " -"), c(1, 1, 0, 6, 0, 1, 0))

  # VERIFY: constant set, ICU metacharacters, empty set
  vs <- c("12345", "123a5", "", "   ", "a]b-c^d\\e[f")
  expect_identical(sas_fn_verify(vs, "0123456789"), c(0, 4, 0, 1, 1))
  expect_identical(sas_fn_verify(vs, "a]-^\\[bcdef"), c(1, 1, 0, 1, 0))
  expect_identical(sas_fn_verify(vs, ""), c(1, 1, 0, 1, 1))

  # PRXCHANGE times = 1 fast path + QUOTE scalar fast path
  ps <- c("alpha beta alpha", "no match", "foo123bar456")
  expect_identical(
    sas_fn_prxchange("s/alpha/gamma/", 1, ps),
    c("gamma beta alpha", "no match", "foo123bar456")
  )
  expect_identical(
    sas_fn_prxchange("s/([a-z]+)([0-9]+)/$2-$1/", 1, ps),
    c("alpha beta alpha", "no match", "123-foobar456")
  )
  # PRXCHANGE times = 1 and times = 2 stay consistent on lookarounds
  expect_identical(
    sas_fn_prxchange("s/(?<=a)b/X/", 1, c("ab", "abc")),
    sas_fn_prxchange("s/(?<=a)b/X/", 2, c("ab", "abc"))
  )
  expect_identical(sas_fn_quote(c("a\"b", "plain", "")), c("\"a\"\"b\"", "\"plain\"", "\"\""))
  expect_identical(sas_fn_quote(c("a'b", "plain"), "'"), c("'a''b'", "'plain'"))

  # FINDW / INDEXW with non-ASCII before/after/inside words, backward search, custom delimiters
  expect_identical(sas_fn_indexw("\u00e9b b", "b"), 5)
  expect_identical(sas_fn_findw("\u00e9b b", "b"), 5)
  expect_identical(sas_fn_findw("b \u00e9b", "b"), 1)
  expect_identical(sas_fn_findw("\u00e9\u00e9 b", "b", " ", "", -10), 6)
  expect_identical(sas_fn_findw("\u00e9xab", "ab", "x"), 4)
  expect_identical(sas_fn_findw("a \u00e9b c", "\u00e9b", " "), 3)
  expect_identical(sas_fn_findw(iconv("\u00e9b b", "UTF-8", "latin1"), "b"), 5)

  # USS preserves fail-loud behavior outside the safe FMA range
  expect_error(
    sas_fn_uss(1e-140, 1e-140 * (1 + 2^-52), 1e-140),
    class = "sasonr_unsupported"
  )
  expect_error(
    sas_fn_uss(0, 1e-155, 2e-155),
    "fused multiply-add"
  )

  # Moments (on-demand stats_moments + sql method without apply())
  a <- c(1, -2, NA, sas_missing(".A"), 100)
  b <- c(2, -2, 5, NA, 102)
  c1 <- c(3, -2, 7, NA, 105)
  d1 <- c(9, -2, 20, NA, 101)
  full <- stats_moments(cbind(a, b, c1, d1), method = "datastep")
  expect_identical(sas_fn_uss(a, b, c1, d1), full$uss)
  expect_identical(sas_fn_var(a, b, c1, d1), full$var)
  expect_identical(sas_fn_std(a, b, c1, d1), full$std)
  expect_identical(sas_fn_css(a, b, c1, d1), full$css)
  expect_identical(sas_fn_stderr(a, b, c1, d1), full$stderr)
  expect_identical(sas_fn_cv(a, b, c1, d1), full$cv)
  m_sql <- stats_moments(cbind(a, b, c1, d1), method = "sql")
  expect_identical(m_sql$n, c(4, 4, 3, 0, 4))
  expect_true(is.na(m_sql$mean[4]))
})
