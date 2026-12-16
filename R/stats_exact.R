# Moment statistics computed with a fixed sequence of double operations:
#
# * Sums are plain sequential double additions in observation order (PROC
#   MEANS, PROC SQL).  R's sum()/cumsum() accumulate in long double and differ.
# * PROC SQL keeps, per group, the first non-missing value c0 and the
#   sequential sums Sd = sum(x - c0) and Sdd = sum((x - c0)^2), and closes them
#   with fused multiply-adds:
#     MEAN = fma(n, c0, Sd) / n
#     CSS  = fma(-Sd, Sd / n, Sdd),  VAR = CSS / (n - 1),  STD = sqrt(VAR)
#     USS  = fma(c0, fma(n, c0, 2 * Sd), Sdd)
# * PROC MEANS / SUMMARY: see stats_means_moments(); every moment statistic is
#   exact except SKEWNESS, which is approximate.
# The fused multiply-add is emulated exactly in double arithmetic (Dekker's
# product and Boldo-Melquiond rounding to odd); it is exact when no partial
# product overflows or underflows: stats_fma() checks its arguments and fails
# loud outside that range (stats_fma_check()).

eft_two_sum <- function(a, b) {
  s <- a + b
  bb <- s - a
  list(s = s, e = (a - (s - bb)) + (b - bb))
}

eft_split <- function(a) {
  t <- 134217729 * a # 2^27 + 1 (Veltkamp)
  hi <- t - (t - a)
  list(hi = hi, lo = a - hi)
}

eft_two_prod <- function(a, b) {
  p <- a * b
  A <- eft_split(a)
  B <- eft_split(b)
  list(p = p, e = ((A$hi * B$hi - p) + A$hi * B$lo + A$lo * B$hi) + A$lo * B$lo)
}

dbl_words <- function(x) {
  matrix(readBin(writeBin(as.double(x), raw()), "integer", n = 2L * length(x)), nrow = 2L)
}
dbl_from_words <- function(w, n) readBin(writeBin(as.vector(w), raw()), "double", n = n)

# 32-bit words as R integers: v + delta modulo 2^32.  The word 0x80000000
# reads as NA_integer_ and is written from it.
u32_add <- function(v, delta) {
  u <- as.double(v)
  u[is.na(v)] <- -2^31
  u <- u + delta
  u[u > 2^31 - 1] <- u[u > 2^31 - 1] - 2^32
  u[u < -2^31] <- u[u < -2^31] + 2^32
  out <- rep(NA_integer_, length(u))
  ok <- u != -2^31
  out[ok] <- as.integer(u[ok])
  out
}

# next double away from zero / toward zero (finite, non-zero x)
dbl_step <- function(x, away) {
  w <- dbl_words(x)
  lo <- w[1L, ]
  if (away) {
    carry <- !is.na(lo) & lo == -1L
    w[1L, ] <- u32_add(lo, 1)
    w[2L, ] <- u32_add(w[2L, ], carry)
  } else {
    borrow <- !is.na(lo) & lo == 0L
    w[1L, ] <- u32_add(lo, -1)
    w[2L, ] <- u32_add(w[2L, ], -borrow)
  }
  dbl_from_words(w, length(x))
}

# a + b rounded to odd
ro_sum <- function(a, b) {
  t <- eft_two_sum(a, b)
  s <- t$s
  fix <- which(!is.na(t$e) & t$e != 0 & is.finite(s))
  if (length(fix)) {
    lo <- dbl_words(s[fix])[1L, ]
    even <- is.na(lo) | bitwAnd(lo, 1L) == 0L
    idx <- fix[even]
    if (length(idx)) {
      away <- (t$e[idx] > 0) == (s[idx] > 0)
      if (any(away)) {
        s[idx[away]] <- dbl_step(s[idx[away]], TRUE)
      }
      if (any(!away)) s[idx[!away]] <- dbl_step(s[idx[!away]], FALSE)
    }
  }
  s
}

# Range of the emulated fused multiply-add: Dekker's product a * b = p + e is
# exact when both factors are below 2^995 in magnitude (the Veltkamp split
# does not overflow) and a non-zero product is at least 2^-960 (the error
# term and the products of the split halves stay normal).
fma_max_factor <- 2^995
fma_min_product <- 2^-960

# Fail loud: an intermediate value of the moment arithmetic left the range in
# which the emulated arithmetic is exact.
stats_range_fail <- function(what) {
  abort_unsupported(paste0(
    "moment statistics: ",
    what,
    " (outside the range of exact arithmetic; not supported)"
  ))
}

# Missing values (NA, and the special missing values .A-.Z ._, which are NaN
# payloads) are SAS missing values.  An infinite value is an arithmetic
# accident (overflow) and must never become one silently; where the inputs
# cannot be missing (PROC MEANS) a NaN is one too (`nan = TRUE`).
stats_finite_check <- function(x, what, nan = FALSE) {
  bad <- is.infinite(x) | (nan & is.nan(x))
  if (any(bad)) {
    stats_range_fail(paste0(what, " overflowed or is undefined (NaN)"))
  }
  invisible(x)
}

# a * b where neither factor is missing; fails loud when a product of non-zero
# factors overflows or is not a normal double (underflow).
stats_mul <- function(a, b) {
  p <- a * b
  stats_finite_check(c(a, b, p), "a product")
  nz <- !is.na(p) & !is.na(a) & !is.na(b) & a != 0 & b != 0
  if (any(nz & abs(p) < 2^-1022)) {
    stats_range_fail("a product underflowed")
  }
  p
}

# Exactly rounded c + (p + e), where p + e is the exact product split by
# eft_two_prod(): the shared core of stats_fma() and stats_fma_accumulate().
fma_add_split <- function(p, e, c) {
  t <- eft_two_sum(c, p)
  t$s + ro_sum(t$e, e)
}

# The arguments of an emulated fma are inside its exact range (else fail loud).
stats_fma_check <- function(a, b, c) {
  stats_finite_check(c(a, b, c), "an argument of a fused multiply-add")
  nz <- a != 0 & b != 0
  if (any(nz)) {
    aa <- abs(a[nz])
    bb <- abs(b[nz])
    p <- aa * bb
    if (any(aa >= fma_max_factor | bb >= fma_max_factor | !is.finite(p) | p < fma_min_product)) {
      stats_range_fail("a product inside a fused multiply-add overflowed or underflowed")
    }
  }
  invisible()
}

# Exactly rounded a * b + c (vectorised).  A missing argument gives a missing
# result; arguments or products outside the exact range, or a non-finite
# result, fail loud.
stats_fma <- function(a, b, c) {
  n <- max(length(a), length(b), length(c))
  a <- rep_len(as.double(a), n)
  b <- rep_len(as.double(b), n)
  c <- rep_len(as.double(c), n)
  out <- rep(NA_real_, n)
  ok <- !(is.na(a) | is.na(b) | is.na(c))
  if (!any(ok)) {
    return(out)
  }
  a <- a[ok]
  b <- b[ok]
  c <- c[ok]
  stats_fma_check(a, b, c)
  u <- eft_two_prod(a, b)
  out[ok] <- stats_finite_check(fma_add_split(u$p, u$e, c), "a fused multiply-add")
  out
}

# Sequential acc = fma(a[i], b[i], acc) from acc = 0 (PROC MEANS sums): the
# same arithmetic as stats_fma() step by step (the products are split once,
# vectorised; tests/testthat/test-stats-exact.R checks the equality).
stats_fma_accumulate <- function(a, b) {
  n <- length(a)
  if (n == 0L) {
    return(0)
  }
  a <- as.double(a)
  b <- as.double(b)
  stats_fma_check(a, b, 0)
  u <- eft_two_prod(a, b)
  p <- u$p
  e <- u$e
  acc <- 0
  for (i in seq_len(n)) {
    acc <- fma_add_split(p[i], e[i], acc)
  }
  stats_finite_check(acc, "a fused multiply-add sum")
}

# Values for which the moment statistics are supported (magnitudes 0 or
# 1E-140..1E140; the guards above catch what still leaves the exact range).
stats_fma_range_ok <- function(x) {
  ax <- abs(x[!is.na(x)])
  all(ax == 0 | (ax >= 1e-140 & ax <= 1e140))
}

# Sequential double sum in observation order (no long double accumulator).
stats_seq_sum <- function(x) {
  n <- length(x)
  if (n == 0L) {
    return(0)
  }
  if (n == 1L) {
    return(x[1])
  }
  # short vectors (PROC MEANS cells, BY groups): the same additions in a loop,
  # acc = x[i] + acc from acc = 0 as filter() does, without its set-up cost.
  # A missing value or a NaN on the way (filter() then gives NA_real_ for the
  # rest) takes filter() itself.
  if (n <= 256L && !anyNA(x)) {
    acc <- 0
    for (v in x) {
      acc <- v + acc
    }
    if (!is.nan(acc)) return(acc)
  }
  as.numeric(stats::filter(x, 1, method = "recursive"))[n]
}

# PROC SQL moment statistics of one group (non-missing values in order):
# the moment kernel with the PROC SQL derivation.
stats_sql_moment <- function(fn, x) {
  if (length(x) == 0L) {
    return(NA_real_)
  }
  if (fn == "sum") {
    return(stats_seq_sum(x))
  }
  k <- stats_moments(x, "sql")
  switch(
    fn,
    avg = ,
    mean = k$mean,
    css = k$css,
    uss = k$uss,
    var = k$var,
    std = k$std,
    # not exact: `approximate` in the PROC statistics registry
    stderr = k$stderr,
    cv = k$cv,
    abort_unsupported(paste0("summary function ", toupper(fn), "()"))
  )
}

# Can an order-dependent statistic be computed without knowing the order in
# which the rows are read?  Integer values whose sums (of values, squares) are
# exact give the same SUM, MEAN and USS in every order.
stats_order_free <- function(fn, x) {
  if (!fn %in% c("sum", "avg", "mean", "uss")) {
    return(FALSE)
  }
  if (!all(x == trunc(x))) {
    return(FALSE)
  }
  if (sum(abs(x)) >= 2^53) {
    return(FALSE)
  }
  if (fn == "uss" && sum(x * x) >= 2^53) {
    return(FALSE)
  }
  TRUE
}

# ---- grouped kernels (PROC SQL GROUP BY) ----------------------------------------
#
# The groups are stored one after the other: group k holds
# y[st[k] + 0:(sz[k] - 1)] (sz >= 1), its values in the order of summation.
# Every group gets exactly the double operations of the one-group kernels
# above, one vectorised operation per position over all groups at once, so
# the work is proportional to length(y) (plus the length of the longest
# group).

# Sequential sums of the groups: stats_seq_sum() of every group (finite
# values; a group of one value keeps it, -0 included).  Position j adds the
# j-th value of every group that is at least j values long (the groups
# sorted by length, longest first); when only a few long groups are left,
# each finishes its tail in one stats::filter() call (the same additions).
stats_grouped_seq_sum <- function(y, st, sz) {
  G <- length(sz)
  out <- rep(0, G)
  if (G == 0L) {
    return(out)
  }
  o <- order(sz, decreasing = TRUE, method = "radix")
  szo <- sz[o]
  sto <- st[o]
  m <- szo[1L]
  # active[j]: the number of groups with at least j values
  active <- rev(cumsum(rev(tabulate(szo, m))))
  acc <- rep(0, G)
  for (j in seq_len(m)) {
    k <- active[j]
    if (k <= 8L && m - j >= 64L) {
      for (s in seq_len(k)) {
        tail <- y[sto[s] + ((j - 1L):(szo[s] - 1L))]
        acc[s] <- as.numeric(stats::filter(tail, 1, method = "recursive", init = acc[s]))[
          length(tail)
        ]
      }
      break
    }
    s <- seq_len(k)
    acc[s] <- y[sto[s] + (j - 1L)] + acc[s]
  }
  out[o] <- acc
  one <- sz == 1L
  out[one] <- y[st[one]]
  out
}

# Exactly rounded a * b + c without the range checks of stats_fma() (the
# caller flags the elements outside the range with fma_bad()).
fma_raw <- function(a, b, c) {
  u <- eft_two_prod(a, b)
  fma_add_split(u$p, u$e, c)
}

# Elements for which stats_fma(a, b, c) would fail loud (r = fma_raw(a, b, c)).
fma_bad <- function(a, b, c, r) {
  aa <- abs(a)
  bb <- abs(b)
  p <- aa * bb
  rng <- a != 0 &
    b != 0 &
    (aa >= fma_max_factor | bb >= fma_max_factor | !is.finite(p) | p < fma_min_product)
  !is.finite(a) | !is.finite(b) | !is.finite(c) | !is.finite(r) | (!is.na(rng) & rng)
}

# PROC SQL moment statistic `fn` of every group (stats_sql_moment() of each
# group, for finite values in the exact range).  Returns the values and the
# groups (`bad`) for which the one-group kernel could fail loud (or could
# take a path not followed here): the caller computes those with
# stats_sql_moment(), which gives their exact value or error.
stats_sql_moment_grouped <- function(fn, y, st, sz) {
  G <- length(sz)
  gi <- rep.int(seq_len(G), sz)
  bad_el <- !is.finite(y)
  if (fn == "sum") {
    return(list(value = stats_grouped_seq_sum(y, st, sz), bad = unique(gi[bad_el])))
  }
  n <- as.double(sz)
  c0 <- y[st]
  d <- y - c0[gi]
  dd <- d * d
  # stats_mul(d, d): overflow or underflow of a square
  bad_el <- bad_el | !is.finite(d) | !is.finite(dd) | (d != 0 & abs(dd) < 2^-1022)
  bad <- rep(FALSE, G)
  bad[gi[bad_el]] <- TRUE
  sd <- stats_grouped_seq_sum(d, st, sz)
  sdd <- stats_grouped_seq_sum(dd, st, sz)
  q <- sd / n
  css <- fma_raw(-sd, q, sdd)
  bad <- bad | fma_bad(-sd, q, sdd, css) | (!is.na(css) & css < 0)
  nc <- fma_raw(n, c0, sd)
  bad <- bad | fma_bad(n, c0, sd, nc)
  mean <- nc / n
  inner <- fma_raw(n, c0, 2 * sd)
  bad <- bad | fma_bad(n, c0, 2 * sd, inner)
  uss <- fma_raw(c0, inner, sdd)
  bad <- bad | fma_bad(c0, inner, sdd, uss)
  # the same derivation as stats_moments(method = "sql")
  div <- n - 1
  var <- ifelse(div > 0, css / div, NA_real_)
  std <- sqrt(var)
  stderr <- ifelse(n > 1, std / sqrt(n), NA_real_)
  cv <- ifelse(!is.na(std) & mean != 0, 100 * std / mean, NA_real_)
  bad <- bad |
    is.infinite(mean) |
    is.infinite(css) |
    is.infinite(uss) |
    is.infinite(var) |
    is.infinite(std) |
    is.infinite(stderr) |
    is.infinite(cv)
  value <- switch(
    fn,
    avg = ,
    mean = mean,
    css = css,
    uss = uss,
    var = var,
    std = std,
    stderr = stderr,
    cv = cv,
    abort_unsupported(paste0("summary function ", toupper(fn), "()"))
  )
  list(value = value, bad = which(bad))
}

# stats_order_free() of every group (the same verdict: the sums of absolute
# values and of squares are compared with 2^53 and are exact below it in any
# order of summation).
stats_order_free_grouped <- function(fn, y, st, sz) {
  G <- length(sz)
  if (!fn %in% c("sum", "avg", "mean", "uss")) {
    return(rep(FALSE, G))
  }
  gi <- rep.int(seq_len(G), sz)
  free <- rep(TRUE, G)
  free[gi[y != trunc(y)]] <- FALSE
  free[rowsum(abs(y), gi, reorder = TRUE)[, 1L] >= 2^53] <- FALSE
  if (fn == "uss") {
    free[rowsum(y * y, gi, reorder = TRUE)[, 1L] >= 2^53] <- FALSE
  }
  free
}

# ---- the moment kernel -------------------------------------------------------------
#
# One kernel for N, SUM, MEAN, CSS, USS, VAR, STD, STDERR, CV, SKEWNESS and
# KURTOSIS, shared by the DATA step functions, the PROC SQL summary functions
# and PROC MEANS / SUMMARY.  The callers differ only in how the moments are
# derived (`method`):
#   datastep  `m` is a matrix with one group per row (the arguments in order,
#             NA = missing), vectorised over the rows.  MEAN = SUM / N;
#             CSS = sum of fma(d, d, .) over d = x - MEAN; USS = sequential
#             sum of x * x; STDERR = sqrt(CSS / (N (N - 1))); CV = STD / MEAN * 100
#             (exact for at most 9 non-missing arguments; with more, the last
#             bit of CSS can differ, so the CSS-based DATA step functions run
#             up to 9 values).
#   sql       `m` as for datastep.  Shifted sums: MEAN = fma(N, c0, Sd) / N,
#             CSS = fma(-Sd, Sd / N, Sdd), USS = fma(c0, fma(N, c0, 2 Sd), Sdd).
#   means     `m` the values of one PROC MEANS cell, see stats_means_moments().
# VAR = CSS / div (div = N - 1 unless the caller passes its divisor),
# STD = sqrt(VAR).  The emulated fma is exact only inside its range
# (stats_fma_check()); every intermediate product and sum is checked, and a
# non-finite value fails loud instead of becoming a missing value.

# Sequential double sum of the non-missing values of every row (NA: none).
stats_row_seq_sum <- function(m) {
  nr <- nrow(m)
  if (nr == 1L) {
    v <- m[1L, !is.na(m[1L, ])]
    return(if (length(v)) stats_seq_sum(v) else NA_real_)
  }
  s <- rep(NA_real_, nr)
  has <- logical(nr)
  for (j in seq_len(ncol(m))) {
    x <- m[, j]
    ok <- !is.na(x)
    if (!any(ok)) {
      next
    }
    first <- ok & !has
    if (any(first)) {
      s[first] <- x[first]
      has[first] <- TRUE
    }
    add <- ok & !first
    if (any(add)) {
      s[add] <- s[add] + x[add]
    }
  }
  s
}

# Sum of fma(d, d, .) over the non-missing values of every row (from 0).
stats_row_fma_sq <- function(d) {
  acc <- rep(0, nrow(d))
  for (j in seq_len(ncol(d))) {
    x <- d[, j]
    ok <- !is.na(x)
    if (any(ok)) acc[ok] <- stats_fma(x[ok], x[ok], acc[ok])
  }
  acc
}

stats_moments <- function(m, method = c("datastep", "sql", "means"), div = NULL, need = NULL, ...) {
  method <- rlang::arg_match(method)
  if (method == "means") {
    return(
      if (is.null(need)) stats_means_moments(m, ...) else stats_means_moments(m, need = need, ...)
    )
  }
  if (!is.matrix(m)) {
    m <- matrix(as.numeric(m), nrow = 1L)
  }
  stats_finite_check(m, "an argument")
  nr <- nrow(m)
  n <- rowSums(!is.na(m))
  none <- n == 0
  # Single-statistic fast path for DATA step USS (plain sequential sum of
  # squares) when all non-zero values lie well inside the exact FMA range so
  # skipping CSS/FMA cannot change any fail-loud condition or error message.
  if (
    identical(method, "datastep") &&
      identical(need, "uss") &&
      !any(!is.na(m) & m != 0 & (abs(m) < 1e-100 | abs(m) > 1e100))
  ) {
    uss <- stats_row_seq_sum(m * m)
    uss[none] <- NA_real_
    stats_finite_check(uss, "USS")
    return(list(uss = uss))
  }
  want_all <- is.null(need)
  want_uss <- want_all || "uss" %in% need
  want_var <- want_all || any(c("var", "std", "stderr", "cv", "skew", "kurt") %in% need)
  want_std <- want_all || any(c("std", "stderr", "cv", "skew", "kurt") %in% need)
  want_stderr <- want_all || "stderr" %in% need
  want_cv <- want_all || "cv" %in% need
  want_higher <- identical(method, "datastep") && (want_all || any(c("skew", "kurt") %in% need))
  sum <- stats_row_seq_sum(m)
  if (method == "datastep") {
    mean <- sum / n
    d <- m - mean
    css <- stats_row_fma_sq(d)
    # plain squares: an underflowed square adds 0 (USS(1E-300, 2, 3))
    uss <- if (want_uss) stats_row_seq_sum(m * m)
  } else {
    c0 <- rep(NA_real_, nr)
    for (j in seq_len(ncol(m))) {
      x <- m[, j]
      fill <- is.na(c0) & !is.na(x)
      if (any(fill)) c0[fill] <- x[fill]
    }
    d <- m - c0
    sd <- stats_row_seq_sum(d)
    sdd <- stats_row_seq_sum(stats_mul(d, d))
    css <- stats_fma(-sd, sd / n, sdd)
    # a negative CSS (cancellation) is not supported for PROC SQL
    if (any(!is.na(css) & css < 0)) {
      stats_range_fail("PROC SQL CSS of nearly constant values came out negative")
    }
    mean <- stats_fma(n, c0, sd) / n
    uss <- if (want_uss) stats_fma(c0, stats_fma(n, c0, 2 * sd), sdd)
  }
  var <- if (want_var) {
    div <- div %||% (n - 1)
    v <- rep(NA_real_, nr)
    pos <- div > 0
    if (any(pos)) {
      v[pos] <- css[pos] / div[pos]
    }
    v
  }
  std <- if (want_std) sqrt(var)
  stderr <- if (want_stderr) {
    se <- rep(NA_real_, nr)
    gt1 <- n > 1
    if (any(gt1)) {
      se[gt1] <- if (method == "datastep") {
        sqrt(css[gt1] / (n[gt1] * (n[gt1] - 1)))
      } else {
        std[gt1] / sqrt(n[gt1])
      }
    }
    se
  }
  cv <- if (want_cv) {
    cv_v <- rep(NA_real_, nr)
    ok_cv <- !is.na(std) & mean != 0
    if (any(ok_cv)) {
      cv_v[ok_cv] <- if (method == "datastep") {
        std[ok_cv] / mean[ok_cv] * 100
      } else {
        100 * std[ok_cv] / mean[ok_cv]
      }
    }
    # a zero CV of negative values is +0 in the DATA step
    if (method == "datastep") {
      cv_v[!is.na(cv_v) & cv_v == 0] <- 0
    }
    cv_v
  }
  # skewness and kurtosis (VARDEF=DF), DATA step (at most 9 arguments):
  # r = (N - 1) / CSS; SKEWNESS = N A3 / ((N - 1)(N - 2)) with A3 the sum of
  # fma(z z, z, .) over z = d sqrt(r) (see also sas_fn_skewness());
  # KURTOSIS = fma(N (N + 1) / ((N - 1)(N - 2)(N - 3)), A4, -3 (N - 1)**2 /
  # ((N - 2)(N - 3))) with A4 the sum of fma(t, t, .) over t = d (d r)
  # (approximate).  Only the DATA step functions use them.
  skew <- kurt <- if (want_higher || want_all) rep(NA_real_, nr)
  if (want_higher) {
    ok <- !is.na(std) & std > 0
    if (any(ok)) {
      r <- (n[ok] - 1) / css[ok]
      dd <- d[ok, , drop = FALSE]
      need_skew <- want_all || "skew" %in% need
      need_kurt <- want_all || "kurt" %in% need
      z <- if (need_skew) dd * sqrt(r)
      a3 <- if (need_skew) rep(0, sum(ok))
      a4 <- if (need_kurt) rep(0, sum(ok))
      for (j in seq_len(ncol(m))) {
        dj <- dd[, j]
        use <- !is.na(dj)
        if (any(use)) {
          if (need_skew) {
            zj <- z[use, j]
            a3[use] <- stats_fma(stats_mul(zj, zj), zj, a3[use])
          }
          if (need_kurt) {
            tj <- stats_mul(dj[use], stats_mul(dj[use], r[use]))
            a4[use] <- stats_fma(tj, tj, a4[use])
          }
        }
      }
      nn <- n[ok]
      if (need_skew) {
        skew[ok] <- ifelse(nn > 2, nn * a3 / ((nn - 1) * (nn - 2)), NA_real_)
      }
      if (need_kurt) {
        # the kurtosis of the rows with 4 or more values only (its coefficients
        # divide by N - 3)
        k4 <- nn > 3
        ku <- rep(NA_real_, length(nn))
        if (any(k4)) {
          n4 <- nn[k4]
          ku[k4] <- stats_fma(
            n4 * (n4 + 1) / ((n4 - 1) * (n4 - 2) * (n4 - 3)),
            a4[k4],
            -3 * (n4 - 1)^2 / ((n4 - 2) * (n4 - 3))
          )
        }
        kurt[ok] <- ku
      }
    }
  }
  out <- list(
    n = n,
    sum = sum,
    mean = mean,
    css = css,
    uss = uss,
    var = var,
    std = std,
    stderr = stderr,
    cv = cv,
    skew = skew,
    kurt = kurt
  )
  out <- out[!vapply(out, is.null, logical(1))]
  for (k in setdiff(names(out), "n")) {
    out[[k]][none] <- NA_real_
  }
  for (k in names(out)) {
    stats_finite_check(out[[k]], toupper(k))
  }
  out
}

# ---- PROC MEANS / SUMMARY --------------------------------------------------------
#
# The moment statistics of one cell and how they are accumulated (also with
# FREQ, WEIGHT, VARDEF=, CLASS and BY groups, zero-weight first observations
# and nearly constant data).
# `x` are the values of the observations that take part (non-missing value,
# non-missing weight, frequency >= 1) in observation order, `freq` their
# frequencies (NULL: no FREQ statement) and `weight` their weights (NULL: no
# WEIGHT statement; negative weights as 0); wt = freq * weight.  With
# c0 = x[1] (the first such observation, also when its weight is 0),
# d = x - c0 and per observation wd = wt * d, t2 = wd * d, t3 = t2 * d:
#   W  = sequential sum of wt          S  = fma(wt, x, S)  (SUM)
#   S1 = sequential sum of wd          S2 = sequential sum of t2
#   S3 = sequential sum of t3          S4 = fma(t3, d, S4)
# MEAN = S / W and q = MEAN - c0 (the shift of the provisional to the final
# mean); sasonr sets q to 0 up to the lower limit (relative to |c0|, in the
# code below) and keeps it from the upper limit on; between them it fails loud.
# The central sums are a
# polynomial in q evaluated by Horner's rule with fused multiply-adds:
#   CSS = fma(q, W q - 2 S1, S2)       (0 when S2 = 0; missing when negative,
#                                       and then USS, VAR, STD, STDERR and CV
#                                       are missing too)
#   M3  = fma(q, fma(q, 3 S1 - W q, -3 S2), S3)
#   M4  = fma(q, q fma(q, W q - 4 S1, 6 S2) - 4 S3, S4)
#   USS = fma(S, MEAN, CSS)
# `need`: the statistics the step computes (proc_means.R names).
stats_means_moments <- function(x, freq = NULL, weight = NULL, vardef = "df", need = character()) {
  f <- freq %||% rep(1, length(x))
  w <- weight %||% rep(1, length(x))
  wt <- if (is.null(weight)) f else stats_mul(w, f)
  css_family <- c(
    "css",
    "uss",
    "var",
    "std",
    "stderr",
    "cv",
    "skew",
    "kurt",
    "t",
    "prt",
    "lclm",
    "uclm"
  )
  if (
    (!stats_fma_range_ok(x) || !stats_fma_range_ok(wt)) &&
      any(need %in% c("sum", "mean", "sumwgt", css_family))
  ) {
    abort_unsupported(
      "PROC MEANS moment statistics of values or weights beyond 1E140 or below 1E-140 in magnitude (not supported)"
    )
  }
  n <- sum(f)
  W <- stats_seq_sum(wt)
  S <- if (all(wt == 1)) stats_seq_sum(x) else stats_fma_accumulate(wt, x)
  out <- list(
    n = n,
    W = W,
    sum = S,
    mean = NA_real_,
    css = NA_real_,
    uss = NA_real_,
    var = NA_real_,
    std = NA_real_,
    stderr = NA_real_,
    cv = NA_real_,
    skew = NA_real_,
    kurt = NA_real_
  )
  if (!(W > 0)) {
    return(stats_means_checked(out))
  }
  mean <- S / W
  out$mean <- mean
  if (!any(need %in% css_family)) {
    return(stats_means_checked(out))
  }
  c0 <- x[1]
  d <- x - c0
  wd <- stats_mul(wt, d)
  t2 <- stats_mul(wd, d)
  s1 <- stats_seq_sum(wd)
  s2 <- stats_seq_sum(t2)
  q <- mean - c0
  # (with S2 = 0 the CSS is 0 and q does not matter)
  if (s2 != 0 && q != 0 && c0 != 0) {
    rq <- abs(q) / abs(c0)
    if (rq <= 9.9751031807342009e-15) {
      if (any(wt != 1)) {
        abort_unsupported(
          "PROC MEANS moment statistics of nearly constant weighted data (the rounding of the mean shift is supported only without weights)"
        )
      }
      q <- 0
    } else if (rq < 1.0005986172898007e-14) {
      abort_unsupported(
        "PROC MEANS moment statistics of nearly constant data (a mean shift between 9.98E-15 and 1.0006E-14 relative is not supported)"
      )
    }
  }
  css <- if (s2 == 0) 0 else stats_fma(q, stats_mul(W, q) - 2 * s1, s2)
  if (css < 0) {
    css <- NA_real_
  }
  out$css <- css
  out$uss <- stats_fma(S, mean, css)
  div <- switch(vardef, df = n - 1, n = n, wdf = W - 1, weight = W)
  var <- if (div > 0 && !is.na(css)) css / div else NA_real_
  std <- sqrt(var)
  cut <- FALSE
  if (!is.na(var) && var > 0 && mean != 0) {
    ratio <- var / stats_mul(mean, mean)
    if (ratio < STD_CUT_MIN) {
      if (any(need %in% c("std", "cv", "stderr", "t", "prt", "lclm", "uclm", "skew", "kurt"))) {
        abort_unsupported(sprintf(
          "PROC MEANS STD of a variance below %s times the squared mean (not supported)",
          format(STD_CUT_MIN, digits = 4)
        ))
      }
    }
    if (ratio <= STD_CUT_ZERO) {
      std <- 0
      cut <- TRUE
    } else if (ratio < STD_CUT_KEEP) {
      if (any(need %in% c("std", "cv", "skew", "kurt"))) {
        abort_unsupported(sprintf(
          "PROC MEANS STD of a variance between %s and %s times the squared mean (the cut-off of STD to 0 is not supported there)",
          format(STD_CUT_ZERO, digits = 4),
          format(STD_CUT_KEEP, digits = 4)
        ))
      }
    }
  }
  if (cut) {
    stats_std_cut_check(need, freq, weight, vardef)
  }
  out$var <- var
  out$std <- std
  out$cv <- if (!is.na(std) && mean != 0) 100 * std / mean else NA_real_
  # a zero CV of a negative mean is +0
  if (!is.na(out$cv) && out$cv == 0) {
    out$cv <- 0
  }
  if (vardef == "df" && n > 1 && !is.na(var)) {
    out$stderr <- sqrt(var / W)
  }
  if (any(need %in% c("skew", "kurt")) && !is.na(std) && std > 0) {
    if (is.null(weight) && vardef %in% c("df", "n")) {
      t3 <- stats_mul(t2, d)
      s3 <- stats_seq_sum(t3)
      s4 <- stats_fma_accumulate(t3, d)
      Wq <- stats_mul(W, q)
      m3 <- stats_fma(q, stats_fma(q, 3 * s1 - Wq, -3 * s2), s3)
      m4 <- stats_fma(q, stats_mul(q, stats_fma(q, Wq - 4 * s1, 6 * s2)) - 4 * s3, s4)
      stats_finite_check(c(s3, s4, m3, m4), "a central moment sum")
      vs <- stats_mul(var, std)
      vv <- stats_mul(var, var)
      if (vardef == "df") {
        # SKEWNESS approximate (registry); KURTOSIS exact
        if (n > 2) {
          out$skew <- n * m3 / ((n - 1) * (n - 2)) / vs
        }
        if (n > 3) {
          out$kurt <- stats_fma(
            n * (n + 1) / ((n - 1) * (n - 2) * (n - 3)),
            m4 / vv,
            -3 * (n - 1)^2 / ((n - 2) * (n - 3))
          )
        }
      } else {
        # VARDEF=N
        out$skew <- m3 / stats_mul(n, vs)
        out$kurt <- m4 / vv / n - 3
      }
    } else if (vardef %in% c("df", "n")) {
      # WEIGHT: the documented formulas, not exact (the registry has no
      # supported SKEWNESS / KURTOSIS with WEIGHT: gated)
      z <- (x - mean) / std
      s3w <- sum(f * w^1.5 * z^3)
      s4w <- sum(f * w^2 * z^4)
      if (vardef == "df") {
        if (n > 2) {
          out$skew <- n / ((n - 1) * (n - 2)) * s3w
        }
        if (n > 3) {
          out$kurt <- n *
            (n + 1) /
            ((n - 1) * (n - 2) * (n - 3)) *
            s4w -
            3 * (n - 1)^2 / ((n - 2) * (n - 3))
        }
      } else {
        out$skew <- s3w / n
        out$kurt <- s4w / n - 3
      }
    } else {
      abort_unsupported(paste0("SKEWNESS/KURTOSIS with VARDEF=", toupper(vardef)))
    }
  }
  stats_means_checked(out)
}

stats_means_checked <- function(out) {
  for (k in names(out)) {
    stats_finite_check(out[[k]], toupper(k), nan = TRUE)
  }
  out
}

# STD (and CV) are reported as 0 when VAR (with the VARDEF= divisor) is
# negligible against the squared mean: sasonr sets STD to 0 up to
# VAR/MEAN**2 = STD_CUT_ZERO and keeps it from STD_CUT_KEEP on.  Below
# STD_CUT_MIN the statistics that depend on STD fail loud, as they do between
# the two limits.
STD_CUT_MIN <- 2.2713562904522125e-33
STD_CUT_ZERO <- 1.1965683145884955e-26
STD_CUT_KEEP <- 1.4312245245430491e-26

# In the cut-off region STD is 0 but VAR is kept; the statistics that
# follow from them are supported there only under these conditions (FREQ /
# WEIGHT statement and VARDEF=).  Others fail loud.
STD_CUT_SUPPORTED <- list(
  "df" = c("std", "cv", "stderr", "t", "skew", "kurt"),
  "n" = c("std", "cv", "stderr", "skew", "kurt"),
  "weight/df" = c("std", "cv", "stderr", "t", "prt", "lclm", "uclm"),
  "freq/weight/df" = c("std", "cv", "stderr"),
  "weight/wdf" = c("std", "cv"),
  "weight/weight" = c("std", "cv")
)

stats_std_cut_check <- function(need, freq, weight, vardef) {
  key <- paste(
    c(if (!is.null(freq)) "freq", if (!is.null(weight)) "weight", vardef),
    collapse = "/"
  )
  dependent <- c("std", "cv", "stderr", "t", "prt", "lclm", "uclm", "skew", "kurt")
  open <- setdiff(intersect(need, dependent), STD_CUT_SUPPORTED[[key]])
  if (length(open)) {
    abort_unsupported(paste0(
      "PROC MEANS ",
      paste(toupper(open), collapse = ", "),
      " of data whose STD is cut to 0 (not supported under ",
      gsub("/", ", ", toupper(key), fixed = TRUE),
      ")"
    ))
  }
  invisible()
}
