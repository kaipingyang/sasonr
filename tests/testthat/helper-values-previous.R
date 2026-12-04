# Differential tests of the value layer (R/values.R): the run-time helpers
# that the public functions replaced, as they were, are kept here as
# references.  Each public function (and the place-recording form of the
# arithmetic operators) must give identical() values, conditions and run-time
# diagnostics on random and edge inputs.

prev_rt_char <- function(x, len) {
  # one plain ASCII value and one whole length (row-wise code): cut or pad it
  if (
    is.numeric(len) &&
      length(len) == 1L &&
      !is.na(len) &&
      len >= 0 &&
      len == trunc(len) &&
      chr_ascii1(x)
  ) {
    n <- nchar(x)
    if (n > len) {
      return(substr(x, 1L, len))
    }
    k <- len - n
    return(paste0(x, if (k <= 256) chr_blanks[k + 1] else strrep(" ", k)))
  }
  if (is.numeric(x)) {
    x <- sas_fmt_best(x, 12L)
  }
  if (anyNA(x)) {
    x[is.na(x)] <- ""
  }
  wide <- chr_wide(x)
  if (any(wide)) {
    return(sas_char_bytes(x, len, wide))
  }
  if (length(len) != 1L) {
    x <- substr(x, 1L, len)
    return(paste0(x, strrep(" ", pmax(0L, len - nchar(x)))))
  }
  # ASCII values: cut only when a value is longer than `len`
  n <- nchar(x)
  if (any(n > len)) {
    x <- substr(x, 1L, len)
    n <- pmin(n, len)
  }
  k <- pmax(0L, len - n)
  # short lengths: the blanks are looked up (strrep() per value is slower)
  if (len <= 256L) {
    return(paste0(x, strrep(" ", seq.int(0L, max(0L, len)))[k + 1L]))
  }
  paste0(x, strrep(" ", k))
}

prev_rt_concat <- function(a, b) paste0(as_sas_chr(a), as_sas_chr(b))

prev_rt_eq <- function(a, b) as.numeric(sas_cmp(a, b) == 0L)

prev_rt_ne <- function(a, b) as.numeric(sas_cmp(a, b) != 0L)

prev_rt_lt <- function(a, b) as.numeric(sas_cmp(a, b) < 0L)

prev_rt_le <- function(a, b) as.numeric(sas_cmp(a, b) <= 0L)

prev_rt_gt <- function(a, b) as.numeric(sas_cmp(a, b) > 0L)

prev_rt_ge <- function(a, b) as.numeric(sas_cmp(a, b) >= 0L)

prev_rt_cmp_trunc <- function(op, a, b) {
  ab <- recycle2(a, b)
  # the prefix length counts bytes (byte text; the prefix may cut a character)
  if (
    is.character(ab[[1]]) &&
      is.character(ab[[2]]) &&
      any(chr_wide(ab[[1]]) | chr_wide(ab[[2]]), na.rm = TRUE)
  ) {
    ab <- lapply(ab, chr_to_bytes)
  }
  len <- pmin(nchar(ab[[1]]), nchar(ab[[2]]))
  prev_cmp_fun(op)(substr(ab[[1]], 1L, len), substr(ab[[2]], 1L, len))
}

prev_rt_between <- function(x, lo, hi) {
  n <- if (length(x) == 0 || length(lo) == 0 || length(hi) == 0) {
    0L
  } else {
    max(length(x), length(lo), length(hi))
  }
  x <- rep_len(x, n)
  lo <- rep_len(lo, n)
  hi <- rep_len(hi, n)
  sw <- sas_cmp(lo, hi) > 0L
  l <- lo
  h <- hi
  l[sw] <- hi[sw]
  h[sw] <- lo[sw]
  as.numeric(sas_cmp(x, l) >= 0L & sas_cmp(x, h) <= 0L)
}

prev_rt_in <- function(x, values) {
  res <- rep(FALSE, length(x))
  for (v in values) {
    res <- res | sas_cmp(x, v) == 0L
  }
  as.numeric(res)
}

prev_rt_true <- function(x) {
  if (is.logical(x)) {
    return(!is.na(x) & x)
  }
  if (is.character(x)) {
    abort_unsupported_construct("character value used as a condition")
  }
  !is.na(x) & x != 0
}

prev_rt_not <- function(x) as.numeric(!prev_rt_true(x))

prev_rt_and <- function(a, b) as.numeric(prev_rt_true(a) & prev_rt_true(b))

prev_rt_or <- function(a, b) as.numeric(prev_rt_true(a) | prev_rt_true(b))

prev_rt_div <- function(a, b, .at = NULL, .exact = TRUE, .gen_a = FALSE, .gen_b = FALSE) {
  if (anyNA(a) || anyNA(b)) {
    n <- max(length(a), length(b))
    ma <- rep_len(is.na(a), n)
    mb <- rep_len(is.na(b), n)
    # rows where a missing operand is the missing result of an earlier operation
    # are not counted (the place of that operation was already recorded)
    cnt <- (ma | mb) & !(.gen_a & ma) & !(.gen_b & mb)
    if (any(cnt)) sas_mv_count(.at, ifelse(cnt, NA_real_, 0), .exact = .exact)
  }
  zero <- !is.na(b) & b == 0
  dz <- zero & !is.na(a)
  if (any(dz)) {
    rt_error(paste0("NOTE: Division by zero detected", at_text(.at), "."))
    # the place is also listed in the step's "Mathematical operations could
    # not be performed" NOTE
    if (length(.at) >= 2L && !anyNA(.at)) log_place("math.failed", at = .at, n = sum(dz))
  }
  bb <- rep_len(b, max(length(a), length(b)))
  bb[rep_len(zero, length(bb))] <- NA_real_
  out <- sas_rt_num(a / bb, .at)
  out
}

prev_rt_pow <- function(a, b, .at = NULL, .exact = TRUE) {
  # ** records its place also when an operand is a generated missing value
  # ((a + b) ** 2)
  if (anyNA(a) || anyNA(b)) {
    sas_mv_count(.at, a, b, .exact = .exact)
  }
  # 0**0, 0**-n and a negative base with a non-integer exponent: an invalid
  # argument (NOTE, _ERROR_) and a mathematical operation that could not be
  # performed at the place of the operator
  bad <- !is.na(a) & !is.na(b) & ((a == 0 & b <= 0) | (a < 0 & b != trunc(b)))
  if (any(bad)) {
    rt_error(paste0(
      "NOTE: Invalid argument(s) to the exponential operator \"**\"",
      at_text(.at),
      "."
    ))
    note_math(.at, sum(bad))
  }
  x <- a^b
  x[rep_len(bad, length(x))] <- NA_real_
  out <- sas_rt_num(x, .at)
  out[is.na(a) | is.na(b)] <- NA_real_
  out
}

prev_rt_neg <- function(x, .at = NULL, .exact = TRUE, .gen_a = FALSE) {
  if (anyNA(x)) {
    n <- length(x)
    ma <- rep_len(is.na(x), n)
    cnt <- ma & !(.gen_a & ma)
    if (any(cnt)) {
      # the place is the operand's position; without one it cannot be written
      if (is.null(.at)) {
        abort_unsupported(
          "missing-value NOTE of a unary minus whose operand has no source position"
        )
      }
      sas_mv_count(.at, ifelse(cnt, NA_real_, 0), .exact = .exact)
    }
  }
  sas_rt_num(-x, .at)
}

prev_rt_min_op <- function(a, b) {
  ab <- recycle2(a, b)
  ifelse(sas_cmp(ab[[1]], ab[[2]]) <= 0L, ab[[1]], ab[[2]])
}

prev_rt_max_op <- function(a, b) {
  ab <- recycle2(a, b)
  ifelse(sas_cmp(ab[[1]], ab[[2]]) >= 0L, ab[[1]], ab[[2]])
}

prev_rt_lag_vec <- function(x, n = 1L) {
  dplyr::lag(x, n, default = if (is.character(x)) "" else NA_real_)
}

prev_rt_first <- function(...) as.numeric(key_change(...))

prev_rt_last <- function(...) {
  chg <- key_change(...)
  as.numeric(c(chg[-1L], length(chg) > 0))[seq_along(chg)]
}

prev_rt_arith <- function(a, b, op, .at = NULL, .exact = TRUE, .gen_a = FALSE, .gen_b = FALSE) {
  r <- switch(op, "+" = a + b, "-" = a - b, "*" = a * b)
  # two numbers, neither missing, and a finite result (row-wise code)
  if (is.double(r) && length(r) == 1L && !is.object(r) && is.finite(r) && !is.na(a) && !is.na(b)) {
    return(r)
  }
  if (anyNA(a) || anyNA(b)) {
    n <- max(length(a), length(b))
    ma <- rep_len(is.na(a), n)
    mb <- rep_len(is.na(b), n)
    # rows where a missing operand is the missing result of an earlier operation are not counted
    cnt <- (ma | mb) & !(.gen_a & ma) & !(.gen_b & mb)
    if (any(cnt)) sas_mv_count(.at, ifelse(cnt, NA_real_, 0), .exact = .exact)
  }
  sas_rt_num(r, .at)
}

prev_rt_cumsum <- function(x, init, n, first = NULL) {
  inc <- sas_rt_sum_incr(x, init, first, n)
  g <- if (!is.null(first)) sas_rt_runs(first)
  sas_rt_sum_total(collapse::fcumsum(inc, g = g, na.rm = TRUE))
}

prev_cmp_fun <- function(op) {
  switch(
    op,
    "=" = prev_rt_eq,
    "^=" = prev_rt_ne,
    "<" = prev_rt_lt,
    "<=" = prev_rt_le,
    ">" = prev_rt_gt,
    ">=" = prev_rt_ge
  )
}

prev_sas_eq <- function(x, y) {
  # NA (logical) is the missing value
  na_num <- function(v) if (is.logical(v) && all(is.na(v))) as.numeric(v) else v
  x <- na_num(x)
  y <- na_num(y)
  if (!(is.character(x) || is.numeric(x)) || !(is.character(y) || is.numeric(y))) {
    rlang::abort("`sas_eq()` compares character or numeric vectors.", class = "sasonr_error")
  }
  sas_cmp(x, y) == 0L
}
