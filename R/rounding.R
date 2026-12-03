# SAS rounding and truncation functions: ROUND, ROUNDE, ROUNDZ, INT, INTZ,
# FLOOR, FLOORZ, CEIL, CEILZ.
#
# Rules:
#  * subnormal arguments count as zero (denormals-are-zero);
#  * q = x / unit (double); the multiple k = |q| rounded, with a fuzz below a
#    half-integer (ROUND: away from zero, the fuzz W = min(1E-12 |q|, 1E-6)
#    added to |q| + 0.5; ROUNDE: an exact or fuzzed tie within
#    W = min(1.1e-12 * |q|, 2e-6) goes to the even multiple; ROUNDZ: no fuzz,
#    ties to even);
#  * the result is the double nearest to k times the decimal value of the
#    unit when the unit has at most 15 significant digits (ROUND(x, 0.1) gives
#    the literal 0.3, not 3 * 0.1), k / n when the unit is 1/n (1/unit in
#    double within 14 ulp(n) and 8 eps relative of the integer n), the
#    double nearest to k * unit when 1/unit is 15 ulp(n) and 60/7 eps
#    relative or more (up to 1E-9 relative) away from n, and the sign is
#    that of x (x < 0 gives -0 for a zero result);
#  * |q| >= 2^52: x is returned unchanged;
#  * FLOOR / CEIL / INT have an absolute fuzz of 1.5e-12 towards the next
#    integer; FLOOR returns +0 for a zero result, CEIL(x) = -FLOOR(-x),
#    INT(x) = FLOOR(x) for x > 0 and -FLOOR(-x) otherwise; FLOORZ / CEILZ
#    have no fuzz.
# Points where these rules do not determine the result fail loud
# (`sasonr_unsupported`): for ROUNDE a quotient within 0.8-1.25 times the
# fuzz width below a half-integer (also anything up to 2E-6 below it once
# 1.1E-12 |q| > 1E-6), a fractional unit that is not a power of ten with a
# non-integer 1e15 <= |x| < 2^53, a fractional unit with a non-integer
# |x/unit| >= 2^49 (ROUND, ROUNDE, ROUNDZ), a unit whose reciprocal lies
# between those two distances from an integer, and a unit that is neither a
# short decimal nor within 1E-9 relative of 1/n.

sas_tiny <- 2.2250738585072014e-308

daz <- function(x) ifelse(!is.na(x) & abs(x) < sas_tiny, x * 0, x)

# Shortest decimal form of each unit (finite, positive): list(mant, exp) with
# unit == mant * 10^exp (mant the digits of an integer below 1e15, exp an
# integer), NA for a unit that needs more than 15 significant digits.
unit_decimal <- function(u) {
  m <- length(u)
  mant <- rep(NA_character_, m)
  ex <- rep(NA_integer_, m)
  todo <- seq_len(m)
  for (p in 1:15) {
    if (!length(todo)) {
      break
    }
    s <- sprintf("%.*e", p - 1L, u[todo])
    hit <- as.numeric(s) == u[todo]
    if (any(hit)) {
      s <- s[hit]
      e <- as.integer(sub("^.*e", "", s))
      digits <- sub("0+$", "", gsub(".", "", sub("e.*$", "", s), fixed = TRUE))
      digits[!nzchar(digits)] <- "0"
      mant[todo[hit]] <- digits
      ex[todo[hit]] <- e - (nchar(digits) - 1L)
      todo <- todo[!hit]
    }
  }
  list(mant = mant, exp = ex)
}

# unit_decimal() of the units of the last call (the rounding unit is usually
# one constant); compared bitwise.
unit_decimal_last <- new.env(parent = emptyenv())
unit_decimal_of <- function(unit) {
  uu <- if (length(unit) == 1L) unit else unique(unit)
  if (identical(uu, unit_decimal_last$u, num.eq = FALSE)) {
    dec <- unit_decimal_last$dec
  } else {
    dec <- unit_decimal(uu)
    unit_decimal_last$u <- uu
    unit_decimal_last$dec <- dec
  }
  if (length(uu) == 1L) {
    return(list(mant = rep_len(dec$mant, length(unit)), exp = rep_len(dec$exp, length(unit))))
  }
  j <- match(unit, uu)
  list(mant = dec$mant[j], exp = dec$exp[j])
}

# Integer-valued doubles (0 <= v < 2^53) split into `n` limbs of base 1e7,
# least significant first (every step exact in double precision).
limbs7 <- function(v, n) {
  out <- vector("list", n)
  for (i in seq_len(n)) {
    h <- floor(v / 1e7)
    l <- v - h * 1e7
    lo <- l < 0
    h[lo] <- h[lo] - 1
    l[lo] <- l[lo] + 1e7
    hi <- l >= 1e7
    h[hi] <- h[hi] + 1
    l[hi] <- l[hi] - 1e7
    out[[i]] <- l
    v <- h
  }
  out
}

# Decimal digits (no leading zeros) of k * m for integer-valued doubles
# 0 < k < 2^53 and 0 < m < 1e15: the exact product in base-1e7 limbs.
unit_mul_digits <- function(k, m) {
  a <- limbs7(k, 3L)
  b <- limbs7(m, 3L)
  cols <- vector("list", 6L)
  for (i in 1:6) {
    cols[[i]] <- numeric(length(k))
  }
  for (i in 1:3) {
    for (j in 1:3) {
      cols[[i + j - 1L]] <- cols[[i + j - 1L]] + a[[i]] * b[[j]]
    }
  }
  carry <- numeric(length(k))
  txt <- character(length(k))
  for (i in 1:6) {
    c <- cols[[i]] + carry
    l <- limbs7(c, 1L)[[1L]]
    carry <- (c - l) / 1e7
    txt <- paste0(sprintf("%07.0f", l), txt)
  }
  sub("^0+", "", txt)
}

rounding_abort <- function(fname, x, unit, what) {
  abort_unsupported(paste0(
    toupper(fname),
    "(",
    format(x, digits = 17),
    ", ",
    format(unit, digits = 17),
    "): ",
    what
  ))
}

# The rounding of values `x` (not missing) to units `unit` (positive, normal
# or infinite), element by element as one vector computation: mode "round"
# (half away from zero, fuzz), "even" (ROUNDE), "zero" (ROUNDZ, no fuzz).
# A value outside the supported domain fails loud with the message of the
# first such value.
round_values <- function(x, unit, mode, fname) {
  n <- length(x)
  # subnormal values count as zero
  tiny <- which(abs(x) < sas_tiny)
  x[tiny] <- x[tiny] * 0
  fin <- is.finite(unit)
  mant <- rep(NA_character_, n)
  dexp <- rep(NA_integer_, n)
  if (any(fin)) {
    dec <- unit_decimal_of(unit[fin])
    mant[fin] <- dec$mant
    dexp[fin] <- dec$exp
  }
  if (!all(fin)) {
    # the decimal form of an infinite unit: the warning of its exponent
    as.integer(rep("Inf", sum(!fin)))
  }
  has_dec <- !is.na(mant)
  p10 <- has_dec & mant == "1"
  frac <- unit != floor(unit)
  ax <- abs(x)
  big_x <- frac & !p10 & ax >= 1e15 & ax < 2^53 & x != floor(x)
  q <- x / unit
  keep <- !is.finite(q) | abs(q) >= 2^52
  a <- abs(q)
  k <- floor(a)
  # From |q| = 2^49 on, a fractional unit is not supported: fail loud for
  # ROUND, ROUNDE and ROUNDZ, as for |x| >= 1E15 above, unless x/unit is an
  # integer (x is a multiple: ROUND(123456789012.5, 1E-4)).
  big_q <- !keep & frac & a >= 2^49 & a != k
  edge <- rep(FALSE, n)
  if (mode == "round") {
    # ROUND rounds up exactly when floor(fl(fl(|q| + 0.5) + W)) > floor(|q|),
    # W = min(1E-12 |q|, 1E-6) - the fuzz is added to |q| + 0.5 in double
    # precision.
    fz <- 1e-12 * a
    fz[which(fz > 1e-6)] <- 1e-6
    up <- !keep & floor((a + 0.5) + fz) > k
  } else {
    d <- (a - k) - 0.5
    w <- 1.1e-12 * a
    w[which(w > 2e-6)] <- 2e-6
    if (mode == "zero") {
      w <- 0
    }
    # ROUNDE: the window W = min(1.1E-12 |q|, 2E-6); its edges fail loud.  The
    # fuzz of ROUND is capped at 1E-6 (above); a cap for ROUNDE is not
    # implemented, so every value up to 2E-6 below a half point fails loud
    # once 1.1E-12 |q| > 1E-6
    edge <- !keep &
      w > 0 &
      ((d <= -0.8 * w & d >= -1.25 * w) | (1.1e-12 * a > 1e-6 & d >= -2e-6 & d < 0))
    tie <- abs(d) <= w
    # (the parity of the values rounded: k %% 2 of a kept huge value warns)
    odd <- rep(FALSE, n)
    odd[!keep] <- k[!keep] %% 2 != 0
    up <- !keep & ((tie & odd) | (!tie & d > 0))
  }
  k[up] <- k[up] + 1
  # the multiple k * unit: the double nearest to k times the decimal value of
  # the unit, k / n for a unit 1/n, else the double nearest to k * unit
  v <- numeric(n)
  mult <- !keep & k != 0
  dm <- which(mult & has_dec)
  if (length(dm)) {
    one <- mant[dm] == "1"
    digits <- character(length(dm))
    digits[one] <- sprintf("%.0f", k[dm[one]])
    if (!all(one)) {
      digits[!one] <- unit_mul_digits(k[dm[!one]], as.numeric(mant[dm[!one]]))
    }
    v[dm] <- as.numeric(paste0(digits, "e", dexp[dm]))
  }
  nd <- which(mult & !has_dec)
  band <- none <- rep(FALSE, n)
  if (length(nd)) {
    u <- unit[nd]
    r <- 1 / u
    nn <- round(r)
    near <- nn >= 2 & abs(r - nn) <= 1e-9 * nn
    # 1/n only when 1/unit (in double) is close enough to n: within 14
    # ulp(n) and 8 eps relative; from 15 ulp(n) and 60/7 eps relative on the
    # result is the double nearest to k * unit.  The two measures coincide
    # for n = 7; where they disagree, or in the band between, fail loud.
    dist <- abs(r - nn)
    ulp_n <- 2^(floor(log2(nn)) - 52)
    rel <- dist / (nn * .Machine$double.eps)
    inv <- near & dist <= 14 * ulp_n & rel <= 8
    lin <- near & !inv & dist >= 15 * ulp_n & rel >= 60 / 7
    v[nd[inv]] <- k[nd[inv]] / nn[inv]
    v[nd[lin]] <- k[nd[lin]] * u[lin]
    band[nd] <- near & !inv & !lin
    none[nd] <- !near
  }
  stop_at <- big_x | big_q | edge | band | none
  if (any(stop_at)) {
    i <- which(stop_at)[1L]
    if (big_x[i]) {
      rounding_abort(
        fname,
        x[i],
        unit[i],
        "a non-integer value of 1E15 or more with a fractional unit is not supported"
      )
    }
    if (big_q[i]) {
      rounding_abort(
        fname,
        x[i],
        unit[i],
        "x/unit of 2^49 or more with a fractional unit is not supported"
      )
    }
    if (edge[i]) {
      rounding_abort(
        fname,
        x[i],
        unit[i],
        "the value lies at the edge of the SAS fuzz window (not supported)"
      )
    }
    r <- 1 / unit[i]
    nn <- round(r)
    if (band[i]) {
      ulp_n <- 2^(floor(log2(nn)) - 52)
      abort_unsupported(paste0(
        "ROUND with rounding unit ",
        format(unit[i], digits = 17),
        ": 1/unit is ",
        format(abs(r - nn) / ulp_n, digits = 3),
        " ulp from ",
        format(nn),
        " (whether the unit counts as 1/",
        format(nn),
        " is not supported)"
      ))
    }
    abort_unsupported(paste0(
      "ROUND with rounding unit ",
      format(unit[i], digits = 17),
      " (neither a short decimal nor 1/n): not supported"
    ))
  }
  neg <- x < 0
  v[neg] <- -v[neg]
  v[keep] <- x[keep]
  v
}

round_family <- function(x, unit, mode, fname, .at = NULL, note = TRUE) {
  n <- max(length(x), length(unit))
  if (n == 0) {
    return(numeric())
  }
  x <- rep_len(as.numeric(x), n)
  unit <- rep_len(as.numeric(unit), n)
  # a unit that is not a normal double (a subnormal unit) is invalid too
  # (ROUND, ROUNDE and ROUNDZ).
  sub <- !is.na(unit) & unit > 0 & unit < .Machine$double.xmin
  if (any(sub)) {
    # a subnormal literal is an ERROR; a computed subnormal unit fails loud
    abort_unsupported(paste0(toupper(fname), " with a subnormal rounding unit (not supported)"))
  }
  bad <- !is.na(unit) & (unit <= 0 | sub)
  if (any(bad) && note) {
    # ROUND writes "Argument 2 ... is invalid"; ROUNDE/ROUNDZ only count the place
    if (fname == "round") {
      note_invalid_arg(fname, 2L, .at, list(x, unit), bad, numbered = TRUE)
    } else {
      note_math(.at, sum(bad))
    }
  }
  ok <- !is.na(x) & !is.na(unit) & !bad
  # every argument present and valid (row-wise code, most columns): no
  # missing results to place
  if (all(ok)) {
    return(round_values(x, unit, mode, fname))
  }
  # missing arguments (special missing values included) give an ordinary missing
  out <- rep(NA_real_, n)
  if (any(ok)) {
    out[ok] <- round_values(x[ok], unit[ok], mode, fname)
  }
  out
}

#' @export
sas_f_round <- function(x, unit = 1, .at = NULL) round_family(x, unit, "round", "round", .at)

#' @export
sas_f_rounde <- function(x, unit = 1, .at = NULL) round_family(x, unit, "even", "rounde", .at)

#' @export
sas_f_roundz <- function(x, unit = 1, .at = NULL) round_family(x, unit, "zero", "roundz", .at)

# FLOOR with the absolute fuzz; a zero result is +0
floor_fuzz <- function(x) {
  x[is.na(x)] <- NA_real_
  x <- daz(x)
  k <- floor(x)
  k <- ifelse(!is.na(x) & (x - k) >= 1 - 1.5e-12, k + 1, k)
  k + 0
}

#' @export
sas_f_floor <- function(x) floor_fuzz(as.numeric(x))

#' @export
sas_f_ceil <- function(x) -floor_fuzz(-as.numeric(x))

#' @export
sas_f_int <- function(x) {
  x <- as.numeric(x)
  y <- daz(x)
  ifelse(!is.na(y) & y > 0, floor_fuzz(x), -floor_fuzz(-x))
}

#' @export
sas_f_floorz <- function(x) {
  x <- as.numeric(x)
  x[is.na(x)] <- NA_real_ # special missing values give an ordinary missing
  floor(daz(x))
}

#' @export
sas_f_ceilz <- function(x) {
  x <- as.numeric(x)
  x[is.na(x)] <- NA_real_ # special missing values give an ordinary missing
  ceiling(daz(x))
}

#' @export
sas_f_intz <- function(x) {
  x <- as.numeric(x)
  x[is.na(x)] <- NA_real_ # special missing values give an ordinary missing
  trunc(daz(x))
}

# Display rounding of w.d-type formats (w.d, Z, COMMA, DOLLAR, PERCENT, ...)
# and BESTw.: SAS 9.4's decimal conversion:
#
#   t = fl( fl(|x| + h) * (1 + 2^-52) ),  h = the double nearest 0.5 * 10^-d
#
# (two double operations, in this order), then the exact binary value of t
# truncated to d decimals - but to at most 15 significant digits for
# |x| >= 1 (the integer digits always) and at most 14 - E decimals for
# |x| < 1 (E = the decimal exponent; 14 for 0.1 <= |x| < 1), the rest
# written as zeros.  PERCENT applies the same closed form to fl(100 |x|).
# Integers are written with their exact digits.
#
# Supported domain (outside it: fail loud, or NA for the E form):
#  * |x| >= 1, non-integer, below 1E15: every d; 1E15 or more: d <= 3;
#  * integers: no decimals below 1E18, d <= 3 below 2^53, any d below 1E15
#    (the w.d format itself writes integers from 1E18 with up to 23 digits
#    exactly, see fit_number());
#  * |x| < 1: d <= 14, and d <= 16 when |x| < 0.01 (decimal exponent <= -3);
#    more decimals (0.01 <= |x| < 0.1 with d >= 15, 0.1 <= |x| < 1 with
#    d >= 16) fail loud.
#
# Returns the absolute value with exactly `d` decimals (digits, ".", no
# sign), or NA when |v| >= 1e17 (the callers write the E form).  `exact =
# TRUE`: half away from zero on the exact binary value without the display
# adjustment (PROC MEANS MAXDEC=).  `edge` ("abort", "up", "down"): what an
# unsupported rounding does - fail loud, or (callers that only need the width)
# give a text of the same length.  `down_rel` is accepted for compatibility and
# ignored (PERCENT follows the same rule on fl(100 |x|)).
display_round_text <- function(v, d, edge = "abort", exact = FALSE, down_rel = 0) {
  a <- abs(v)
  if (!is.finite(a)) {
    return(NA_character_)
  }
  if (a == 0) {
    return(paste0("0", if (d > 0L) paste0(".", strrep("0", d))))
  }
  not_supported <- function(why) {
    if (!identical(edge, "abort")) {
      return(TRUE)
    }
    abort_unsupported(paste0(
      "format rounding of ",
      format(v, digits = 17),
      " to ",
      d,
      " decimals: ",
      why
    ))
  }
  fmt_d <- function(keep) {
    if (d > 0) {
      paste0(
        substr(keep, 1L, nchar(keep) - d),
        ".",
        substr(keep, nchar(keep) - d + 1L, nchar(keep))
      )
    } else {
      keep
    }
  }
  # exact decimal digits of a double: integer part and fraction digits
  digits_of <- function(x, nd) {
    s <- sprintf("%.*f", nd, x) # glibc prints the exact binary value
    dot <- regexpr(".", s, fixed = TRUE)
    if (dot < 0) {
      return(list(ip = s, fr = ""))
    }
    list(ip = substr(s, 1L, dot - 1L), fr = substr(s, dot + 1L, nchar(s)))
  }
  if (a == floor(a) && a >= 1 && !exact) {
    # integers are written with their exact digits (no decimals: supported
    # below 1E18; from 1E18 to 1E21 only at the listed point; elsewhere fail
    # loud, and callers that only need the width get the digits)
    if (
      (d == 0L && a < 1e18) ||
        a < 1e15 ||
        (d <= 3L && a < 2^53) ||
        (d == 0L && a == 26745296926266265600)
    ) {
      return(paste0(sprintf("%.0f", a), if (d > 0L) paste0(".", strrep("0", d))))
    }
    if (d == 0L && a < 1e21) {
      not_supported("an integer from 1E18 to 1E21 without decimals is not supported")
      return(sprintf("%.0f", a))
    }
    if (a < 1e17) {
      not_supported("an integer of 16 or more digits with more than 3 decimals is not supported")
      return(paste0(sprintf("%.0f", a), ".", strrep("0", d)))
    }
  }
  if (a >= 1e17) {
    return(NA_character_)
  }
  if (exact) {
    p <- digits_of(a, d + 30L)
    keep <- paste0(p$ip, substr(p$fr, 1L, d))
    f <- as.numeric(paste0("0.", substring(p$fr, d + 1L)))
    return(fmt_d(if (f >= 0.5) incr_decimal(keep) else keep))
  }
  if (a >= 1e15 && d > 3L) {
    not_supported("a non-integer of 1E15 or more with more than 3 decimals is not supported")
  }
  if (a < 1) {
    ea <- floor(log10(a))
    if (10^(ea + 1) <= a) {
      ea <- ea + 1
    } # log10 rounding at a power of ten
    if (d >= 15L && !(d <= 16L && ea <= -3L)) {
      not_supported(
        "15 or more decimals of a value below 0.01 in magnitude (16 or more below 1) are not supported"
      )
    }
  }
  h <- as.numeric(paste0("5e-", d + 1L))
  t <- (a + h) * (1 + .Machine$double.eps)
  if (!is.finite(t)) {
    t <- a + h
  } # the largest doubles (never with decimals)
  p <- digits_of(t, d + 30L)
  ip <- p$ip
  if (a >= 1 || t >= 1) {
    keep_dec <- max(0L, 15L - nchar(ip))
  } else {
    et <- -attr(regexpr("^0*", p$fr), "match.length") - 1L
    keep_dec <- if (et == -1L) 14L else 14L - et
    if (et <= -2L && d >= 15L && et > -3L) {
      not_supported("the decimal exponent changes when the value is rounded")
    }
  }
  k <- min(d, keep_dec)
  fr <- paste0(substr(p$fr, 1L, k), strrep("0", d - k))
  fmt_d(paste0(ip, fr))
}

# The value SAS 9.4 formats: |x| * (1 + 2^-52) rounded to a double (BEST32.
# and 32.30 show its first 15 digits truncated, and rounding to 0 decimals is
# exact on it).
display_value <- function(a) {
  b <- a * (1 + .Machine$double.eps)
  ifelse(is.finite(b), b, a) # the largest double: the product overflows
}

# A digit string truncated to 15 significant digits (the rest zeros).
digits15 <- function(keep) {
  lead <- regexpr("[1-9]", keep)
  if (lead < 0) {
    return(keep)
  }
  last <- lead + 14L
  if (nchar(keep) <= last) {
    return(keep)
  }
  paste0(substr(keep, 1L, last), strrep("0", nchar(keep) - last))
}

# Add one to a string of decimal digits (keeps at least d+1 digits).
incr_decimal <- function(s) {
  x <- as.integer(strsplit(s, "")[[1]])
  i <- length(x)
  repeat {
    if (i == 0) {
      x <- c(1L, x)
      break
    }
    if (x[i] < 9L) {
      x[i] <- x[i] + 1L
      break
    }
    x[i] <- 0L
    i <- i - 1L
  }
  s <- paste(x, collapse = "")
  s
}

# Exact significant decimal digits of a finite positive double, computed from
# its IEEE 754 bits with base R only.  Needed because sprintf is exact beyond
# 17 significant digits only with glibc; the Windows UCRT prints the tail from
# a truncated approximation, so the E-notation tie detection must not rely on
# it.  Returns list(digits = significant digits without leading/trailing
# zeros, ex = decimal exponent of the first significant digit).
exact_significant_digits <- function(a) {
  stopifnot(is.finite(a), a > 0)
  rw <- as.integer(writeBin(as.double(a), raw(), size = 8L, endian = "little"))
  # value = m * 2^p, from the 52-bit fraction, the 11-bit exponent and the sign
  f <- rw[1L] +
    rw[2L] * 2^8 +
    rw[3L] * 2^16 +
    rw[4L] * 2^24 +
    rw[5L] * 2^32 +
    rw[6L] * 2^40 +
    (rw[7L] %% 16L) * 2^48
  expfield <- (rw[8L] %% 128L) * 16L + (rw[7L] %/% 16L)
  if (expfield == 0L) {
    m <- f
    p <- -1074L
  } else {
    m <- f + 2^52
    p <- expfield - 1075L
  }
  mul_digits <- function(d, k) {
    carry <- 0L
    for (i in rev(seq_along(d))) {
      t <- d[i] * k + carry
      d[i] <- t %% 10L
      carry <- t %/% 10L
    }
    while (carry > 0L) {
      d <- c(carry %% 10L, d)
      carry <- carry %/% 10L
    }
    d
  }
  d <- as.integer(strsplit(sprintf("%.0f", m), "", fixed = TRUE)[[1]])
  if (p >= 0L) {
    for (i in seq_len(p)) {
      d <- mul_digits(d, 2L)
    }
    ex <- length(d) - 1L
  } else {
    q <- -p
    for (i in seq_len(q)) {
      d <- mul_digits(d, 5L)
    } # m / 2^q = m * 5^q / 10^q
    n <- length(d)
    ex <- if (n > q) n - q - 1L else -(q - n + 1L)
  }
  n <- length(d)
  while (n > 1L && d[n] == 0L) {
    n <- n - 1L
  }
  list(digits = paste(d[seq_len(n)], collapse = ""), ex = ex)
}

# Signed fixed-point display text of v with d decimals (the one display
# engine, display_round_text): "-" for a negative value, also when it rounds
# to zero ("-0.00").  Values of 1E17 or more have no
# supported fixed-point text: fail loud.
display_fixed <- function(v, d, edge = "abort", exact = FALSE) {
  t <- display_round_text(v, d, edge = edge, exact = exact)
  if (is.na(t)) {
    abort_unsupported(paste0(
      "fixed-point display of ",
      format(v, digits = 17),
      " with ",
      d,
      " decimals: values of 1E17 or more are not supported"
    ))
  }
  paste0(if (v < 0) "-", t)
}

# Scientific forms used when a number does not fit its width (w.d, Z,
# COMMA, DOLLAR fall back to these; BESTw. chooses among them):
#   sci_dec_text(v, k)  "-1.23E6", "5E-4"   (k mantissa decimals: 14 significant
#                                             digits, then half up to k decimals)
sci_dec_text <- function(v, k, edge = "abort") {
  a <- abs(v)
  if (k >= 13L) {
    # at most 14 significant digits
    g <- e14_digits(NULL, v, k)
    ex <- g$ex
    keep <- paste0(g$keep, strrep("0", k - 13L))
    m <- paste0(substr(keep, 1L, 1L), ".", substring(keep, 2L))
    ms <- sub("\\.$", "", sub("0+$", "", m))
    return(list(
      text = paste0(if (v < 0) "-", ms, "E", if (ex < 0) "-", abs(ex)),
      sig = nchar(gsub(".", "", ms, fixed = TRUE)),
      mant = m,
      ex = ex
    ))
  }
  # Ew. with w = 7..19 (values from 2^-61 to 2^60): sasonr rounds the value
  # to 14 significant digits (correctly, from its exact binary value), then
  # those digits half up to k mantissa decimals (a double rounding).
  s <- sprintf("%.13e", a)
  ex <- as.integer(sub("^.*e", "", s))
  dg <- gsub(".", "", sub("e.*$", "", s), fixed = TRUE)
  round_k <- function(dg, ex) {
    keep <- substr(dg, 1L, k + 1L)
    if (substr(dg, k + 2L, k + 2L) >= "5") {
      keep <- incr_decimal(keep)
    }
    if (nchar(keep) > k + 1L) {
      keep <- substr(keep, 1L, k + 1L)
      ex <- ex + 1L
    }
    list(keep = keep, ex = ex)
  }
  r <- round_k(dg, ex)
  # An exact tie at the 15th digit (2^-21 = 4.76837158203125E-7): if the exact
  # binary value ends at 15 significant digits with a trailing 5, the 14-digit
  # rounding step is ambiguous (no direction is implemented) - fail loud when
  # the two directions give different digits.  Detect it from exact arithmetic:
  # sprintf beyond 17 significant digits is exact only on glibc, the Windows
  # UCRT prints the tail from a truncated approximation (a value ending in
  # ...450000 then looks like ...4499999).  The 17-digit pre-check is cheap
  # and only candidates reach the exact expansion.
  d17 <- gsub(".", "", sub("e.*$", "", sprintf("%.16e", a)), fixed = TRUE)
  if (substr(d17, 15L, 15L) == "5" && substr(d17, 16L, 17L) == "00") {
    sig <- exact_significant_digits(a)
    if (nchar(sig$digits) == 15L && substr(sig$digits, 15L, 15L) == "5") {
      ex30 <- sig$ex
      lo <- substr(sig$digits, 1L, 14L)
      hi <- incr_decimal(lo)
      ehi <- ex30
      if (nchar(hi) > 14L) {
        hi <- substr(hi, 1L, 14L)
        ehi <- ehi + 1L
      }
      r_lo <- round_k(lo, ex30)
      r_hi <- round_k(hi, ehi)
      if (!identical(r_lo, r_hi)) {
        if (identical(edge, "abort")) {
          abort_unsupported(paste0(
            "E notation of ",
            format(v, digits = 17),
            " with ",
            k,
            " mantissa decimals: an exact tie ",
            "at the 15th significant digit is not supported"
          ))
        }
        r <- r_hi
      }
    }
  }
  keep <- r$keep
  ex <- r$ex
  m <- if (k > 0) paste0(substr(keep, 1L, 1L), ".", substring(keep, 2L)) else keep
  ms <- if (k > 0) sub("\\.$", "", sub("0+$", "", m)) else m
  list(
    text = paste0(if (v < 0) "-", ms, "E", if (ex < 0) "-", abs(ex)),
    sig = nchar(gsub(".", "", ms, fixed = TRUE)),
    mant = m,
    ex = ex
  )
}

# The E form written for a value that does not fit in w columns in fixed
# notation: the decimal-mantissa form with as many digits as fit, unless it
# shows fewer than three significant digits and an integer mantissa
# ("123E9") shows more.  NA when nothing fits.
sci_fit <- function(v, w) {
  for (k in seq(max(w - 3L, 0L), 0L)) {
    if (nchar(sci_dec_text(v, k, edge = "up")$text) > w) {
      next
    }
    dec <- sci_dec_text(v, k)
    if (dec$sig >= 3L) {
      return(dec$text)
    }
    # an integer mantissa with more digits ("1.23E11" -> "123E9"); when two
    # lengths fit, sasonr fails loud
    fit_int <- character()
    for (nd in seq(3L, dec$sig + 1L)) {
      if (nd <= dec$sig) {
        break
      }
      alt <- sci_dec_text(v, nd - 1L, edge = "up")
      digits <- gsub(".", "", alt$mant, fixed = TRUE)
      d2 <- sub("0+$", "", digits)
      ex2 <- alt$ex - (nchar(digits) - 1L) + (nchar(digits) - nchar(d2))
      t0 <- paste0(if (v < 0) "-", d2, if (ex2 > 0) paste0("E", ex2))
      if (
        nzchar(d2) &&
          ex2 >= 0L &&
          (nchar(d2) > dec$sig || (nchar(d2) == dec$sig && nchar(t0) < nchar(dec$text))) &&
          nchar(t0) <= w
      ) {
        fit_int <- c(fit_int, d2)
      }
    }
    if (length(unique(fit_int)) > 1L) {
      abort_unsupported(paste0(
        "E notation of ",
        format(v, digits = 17),
        " in ",
        w,
        " columns: the integer-mantissa length is not supported"
      ))
    }
    for (nd in seq(3L, dec$sig + 1L)) {
      if (nd <= dec$sig) {
        break
      }
      alt <- sci_dec_text(v, nd - 1L, edge = "up")
      digits <- gsub(".", "", alt$mant, fixed = TRUE)
      d2 <- sub("0+$", "", digits)
      ex2 <- alt$ex - (nchar(digits) - 1L) + (nchar(digits) - nchar(d2))
      t <- paste0(if (v < 0) "-", d2, if (ex2 > 0) paste0("E", ex2))
      # more digits, or as many in fewer columns ("75E4" rather than "7.5E5")
      if (
        !nzchar(d2) ||
          ex2 < 0L ||
          nchar(d2) < dec$sig ||
          (nchar(d2) == dec$sig && nchar(t) >= nchar(dec$text))
      ) {
        next
      }
      if (nchar(t) <= w) {
        sci_dec_text(v, nd - 1L) # fail loud at the fuzz edge
        return(t)
      }
    }
    return(dec$text)
  }
  NA_character_
}

# 15 significant digits of |v| as list(digits = "ddd...", ex = decimal
# exponent, rest = the digits after the 14th as a fraction of the 14th)
sig15 <- function(a) {
  # the first 15 digits of the display value fl(a * (1 + 2^-52)), truncated
  # (as BEST32. and 32.30 show them)
  s <- sprintf("%.*e", 40L, display_value(a))
  ex <- as.integer(sub("^.*e", "", s))
  dg <- gsub(".", "", sub("e.*$", "", s), fixed = TRUE)
  list(digits = substr(dg, 1L, 15L), ex = ex, rest = as.numeric(paste0("0.", substring(dg, 15L))))
}
