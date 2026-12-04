# Differential tests of the vectorised format engine (test-fmt-vectorised.R):
# the value-by-value implementations of the numeric, date and time formats
# that prev_sas_format() replaced are kept here as references.  The vectorised
# engine must give identical() texts and the same conditions on random and
# edge inputs.

prev_fixed_body <- function(v, d, commas = FALSE, edge = "abort", down_rel = 0) {
  s <- display_round_text(v, d, edge, down_rel = down_rel)
  if (is.na(s)) {
    return(NA_character_)
  }
  if (commas) {
    s <- prev_add_commas(s)
  }
  # a negative value that rounds to zero keeps its minus sign ("-0.00")
  list(s = s, neg = v < 0)
}

prev_add_commas <- function(s) {
  ip <- sub("\\..*$", "", s)
  rest <- substring(s, nchar(ip) + 1L)
  n <- nchar(ip)
  if (n > 3) {
    starts <- rev(seq(n - 2L, 1L - 2L, by = -3L))
    ip <- paste(substring(ip, pmax(starts, 1L), starts + 2L), collapse = ",")
  }
  paste0(ip, rest)
}

# Integers with decimal zeros beyond the supported domain whose text is
# supported (exact value, width, decimals, form): the points listed below (as
# many zeros as fit); elsewhere fail loud.
prev_int_zeros_listed <- function(v, w, d, commas, dollar, zero, swap) {
  if (v <= 0 || zero || swap || w != 32L) {
    return(FALSE)
  }
  (v == 1e15 && d == 4L && commas) ||
    (v %in%
      c(939586291501115008, 26745296926266265600) &&
      d %in% c(15:18, 20L, 25L, 30L) &&
      !commas &&
      !dollar)
}

# Fit ladder shared by w.d / Z / COMMA / DOLLAR:
# for each number of decimals from d down to 0 try the full form, then
# without the leading zero, then without thousands separators, then without
# the dollar sign; then the E form (sci_fit); then asterisks.  A rounding at
# the edge of the display fuzz only fails loud when the text would fit.
prev_fit_number <- function(
  v,
  w,
  d,
  commas = FALSE,
  dollar = FALSE,
  zero = FALSE,
  swap = FALSE,
  down_rel = 0,
  wd = FALSE
) {
  if (is.finite(v) && v != 0 && abs(v) < sas_tiny) {
    # w.d: a subnormal value is written as an unsigned zero; the other
    # formats sharing this ladder are not supported for a negative one
    if (wd) {
      v <- 0
    } else if (v < 0) {
      abort_unsupported(paste0(
        "format ",
        w,
        ".",
        d,
        " of a negative subnormal value is not supported"
      ))
    }
  }
  if (wd && is.finite(v) && v == trunc(v) && abs(v) >= 1e18) {
    # w.d of an integer from 1E18 with at most 23 digits: the exact digits of
    # the double, with min(d, w - length - 1) decimal zeros; the E form when
    # the sign and the digits do not fit in w
    sig <- exact_significant_digits(abs(v))
    ip <- paste0(sig$digits, strrep("0", sig$ex + 1L - nchar(sig$digits)))
    len <- nchar(ip) + (v < 0)
    if (nchar(ip) > 23L) {
      if (len <= w) {
        abort_unsupported(paste0(
          "format ",
          w,
          ".",
          d,
          " of an integer of more than 23 digits is not supported"
        ))
      }
    } else if (len <= w) {
      dd <- min(d, w - len - 1L)
      return(just_right(paste0(if (v < 0) "-", ip, if (dd > 0L) paste0(".", strrep("0", dd))), w))
    } else {
      # the double nearest a power of ten is written 1E<p> (1E23 is
      # 99999999999999991611392); other values take the general E form
      p <- nchar(ip) - 1L + (substr(ip, 1L, 1L) == "9")
      s <- if (abs(v) == as.numeric(paste0("1e", p))) {
        paste0(if (v < 0) "-", "1E", p)
      } else {
        sci_fit(v, w)
      }
      if (!is.na(s) && nchar(s) > w) {
        s <- NA_character_
      }
      return(if (is.na(s)) stars(w) else just_right(s, w))
    }
  }
  # an integer beyond 2^53 / 10^d: the decimals are zeros (fewer zeros when
  # they do not fit)
  # Supported only where display_round_text is (below 1E15; 3 decimals below
  # 2^53) and at the points of prev_int_zeros_listed(); elsewhere fail loud when a
  # fixed-point text could fit.
  if (
    d > 0 &&
      is.finite(v) &&
      v == trunc(v) &&
      abs(v) * 10^d >= 2^53 &&
      abs(v) < 1e21 &&
      !(abs(v) < 1e15 ||
        (d <= 3L && abs(v) < 2^53) ||
        prev_int_zeros_listed(v, w, d, commas, dollar, zero, swap)) &&
      nchar(sprintf("%.0f", abs(v))) + (v < 0) <= w
  ) {
    abort_unsupported(paste0(
      "format ",
      w,
      ".",
      d,
      " of the integer ",
      sprintf("%.0f", v),
      ": an integer of 16 or more digits with more than 3 decimals is not supported"
    ))
  }
  if (
    d > 0 &&
      is.finite(v) &&
      v == trunc(v) &&
      abs(v) * 10^d >= 2^53 &&
      abs(v) < 1e21 &&
      (abs(v) < 1e15 ||
        (d <= 3L && abs(v) < 2^53) ||
        prev_int_zeros_listed(v, w, d, commas, dollar, zero, swap))
  ) {
    ip <- sprintf("%.0f", abs(v))
    for (dd in seq(d, 1L)) {
      forms <- c(
        if (commas && dd == d) paste0(prev_add_commas(ip), ".", strrep("0", dd)),
        paste0(ip, ".", strrep("0", dd))
      )
      for (s in forms) {
        if (swap) {
          s <- chartr(",.", ".,", s)
        }
        s <- paste0(if (dollar && dd == d) "$", if (v < 0) "-", s)
        if (nchar(s) <= w) return(just_right(s, w))
      }
    }
  }
  build <- function(dd, cm, dl, lead0 = TRUE, edge = "abort") {
    b <- prev_fixed_body(v, dd, cm, edge, down_rel)
    if (identical(b, NA_character_)) {
      return(NA_character_)
    }
    s <- b$s
    if (!lead0 && startsWith(s, "0.")) {
      s <- substring(s, 2L)
    }
    if (swap) {
      s <- chartr(",.", ".,", s)
    }
    paste0(if (dl) "$", if (b$neg) "-", s)
  }
  fits <- function(...) {
    a <- build(..., edge = "up")
    b <- build(..., edge = "down")
    !is.na(a) && !is.na(b) && (nchar(a) <= w || nchar(b) <= w)
  }
  pad <- function(s) {
    if (!zero) {
      return(just_right(s, w))
    }
    neg <- startsWith(s, "-")
    body <- if (neg) substring(s, 2L) else s
    paste0(if (neg) "-", strrep("0", max(0L, w - nchar(s))), body)
  }
  forms <- list(list(cm = commas, dl = dollar))
  if (commas) {
    forms <- c(forms, list(list(cm = FALSE, dl = dollar)))
  }
  if (dollar) {
    forms <- c(forms, list(list(cm = FALSE, dl = FALSE)))
  }
  for (dd in seq(d, 0L)) {
    # with fewer decimals than d the separators and the dollar sign are dropped
    for (f in if (dd == d) forms else list(list(cm = FALSE, dl = FALSE))) {
      for (lead0 in c(TRUE, FALSE)) {
        if (!fits(dd, f$cm, f$dl, lead0)) {
          next
        }
        s <- build(dd, f$cm, f$dl, lead0)
        if (!is.na(s) && nchar(s) <= w) return(pad(s))
      }
    }
  }
  if (is.finite(v) && v != 0) {
    # a negative value that rounds to zero and has no room for its sign is "0"
    if (v < 0 && w >= 1L && identical(display_round_text(v, 0L, edge = "up"), "0")) {
      return(pad("0"))
    }
    s <- sci_fit(v, w)
    # COMMAX/DOLLARX write the E form with a decimal comma (1,23E6)
    if (!is.na(s) && swap) {
      s <- chartr(".", ",", s)
    }
    if (!is.na(s)) return(pad(s))
  }
  stars(w)
}

# Ew.d: [-]m.ddddE+nn.  Without d the mantissa gets w - 7 decimals (sign,
# digit, point and a two-digit exponent take 7 columns); a positive value
# with no room for decimals uses the sign column for one ("5.0E-01" in E7.,
# "-5.E-01" for the negative).  More than 14 decimals are padded with zeros.
prev_fmt_e <- function(v, w, d) {
  neg <- v < 0
  k <- if (is.na(d)) w - 7L else d
  if (!neg && is.na(d) && k == 0L) {
    k <- 1L
  }
  repeat {
    # the mantissa comes from 15 significant digits (sig15); at 14 or more
    # decimals 14 significant digits are shown, padded with zeros
    kk <- max(min(k, 13L), 0L)
    if (v == 0) {
      m <- if (kk > 0) paste0("0.", strrep("0", kk)) else "0"
      ex <- 0L
    } else {
      if (k >= 13L) {
        g <- e14_digits(NULL, v, k)
        ex <- g$ex
        keep <- g$keep
      } else {
        g <- sci_dec_text(v, kk)
        ex <- g$ex
        keep <- gsub(".", "", g$mant, fixed = TRUE)
      }
      m <- if (nchar(keep) > 1L) paste0(substr(keep, 1L, 1L), ".", substring(keep, 2L)) else keep
    }
    if (k > 13L) {
      m <- paste0(m, strrep("0", k - 13L))
    }
    if (k == 0L) {
      m <- paste0(m, ".")
    }
    edig <- max(2L, nchar(as.character(abs(ex))))
    body <- paste0(
      if (neg) "-",
      m,
      "E",
      if (ex < 0) "-" else "+",
      formatC(abs(ex), width = edig, flag = "0")
    )
    if (nchar(body) <= w) {
      return(just_right(body, w))
    }
    if (k <= 0L) {
      return(stars(w))
    }
    k <- k - 1L
  }
}

# PERCENTw.d: the number (x * 100, written as w.d would write it in w - 3
# columns, E notation included) followed by "% ", or "(" number "%)" for a
# negative value.
prev_fmt_percent <- function(v, w, d) {
  if (w < 4L) {
    return(stars(w))
  }
  # the w.d rule on fl(100 |x|) (PERCENTw.d with d = 0..4, values from 2^-31
  # to 2^29)
  num <- trimws(prev_fit_number(abs(v) * 100, w - 3L, d))
  if (v < 0) {
    return(paste0("(", formatC(num, width = w - 3L), "%)"))
  }
  paste0(" ", formatC(num, width = w - 3L), "% ")
}

prev_fmt_negparen <- function(v, w, d) {
  for (dd in seq(d, 0L)) {
    for (cm in c(TRUE, FALSE)) {
      b <- prev_fixed_body(v, dd, cm)
      if (identical(b, NA_character_)) {
        return(stars(w))
      }
      # a positive value keeps a column for ")" only when the negative form would fit
      s <- if (b$neg) paste0("(", b$s, ")") else paste0(b$s, " ")
      if (nchar(b$s) + 2L <= w) {
        return(just_right(s, w))
      }
      # no room for the parentheses (or the trailing column): a minus sign (NEGPAREN6. of -1234 is -1,234)
      s <- if (b$neg) paste0("-", b$s) else b$s
      if (nchar(s) <= w) return(just_right(s, w))
    }
  }
  stars(w)
}

prev_fmt_pvalue <- function(v, w, d) {
  if (v < 10^-d) {
    return(just_right(paste0("<", substring(display_fixed(10^-d, d), 2L)), w))
  }
  prev_fit_number(v, w, d)
}

prev_fmt_date_value <- function(v, base, w, sep = NULL, d = NA_integer_) {
  dt <- base %in% c("datetime", "e8601dt", "is8601dt", "e8601dn", "dtdate", "dtmonyy", "dtyear")
  # datetime values are rounded to the decimals shown (86399.5 is 02JAN60:00:00:00 with DATETIME16.)
  if (base %in% c("datetime", "e8601dt", "is8601dt")) {
    v <- prev_round_half_away(v, if (is.na(d)) 0L else d)
  }
  dd <- if (dt) floor(v / 86400) else floor(v)
  if (base %in% c("time", "tod", "hhmm", "hour", "mmss", "e8601tm", "is8601tm", "timeampm")) {
    return(prev_fmt_time_value(v, base, w, d))
  }
  if (abs(dd) > 7e6) {
    return(stars(w))
  }
  p <- civil(dd)
  if (
    p$y > 9999 &&
      base %in%
        c(
          "date",
          "yymmdd",
          "mmddyy",
          "ddmmyy",
          "datetime",
          "e8601da",
          "is8601da",
          "b8601da",
          "e8601dt",
          "is8601dt",
          "e8601dn"
        )
  ) {
    abort_unsupported(sprintf("format %s for a year beyond 9999 (not supported)", toupper(base)))
  }
  if (base == "month" && w < 2 && p$m >= 10) {
    abort_unsupported("MONTH1. for October to December")
  }
  if ((base %in% c("weekdate", "weekdatx") && w < 29) || (base == "worddatx" && w < 12)) {
    abort_unsupported(sprintf("%s%d. (narrow widths not supported)", toupper(base), w))
  }
  y2 <- two(p$y %% 100)
  body <- switch(
    base,
    date = ,
    dtdate = {
      if (w < 5) {
        return(stars(w))
      }
      if (w >= 11) {
        paste0(two(p$d), "-", month_abb[p$m], "-", four(p$y))
      } else if (w >= 9) {
        paste0(two(p$d), month_abb[p$m], four(p$y))
      } else if (w >= 7) {
        paste0(two(p$d), month_abb[p$m], y2)
      } else {
        paste0(two(p$d), month_abb[p$m])
      }
    },
    yymmdd = ,
    mmddyy = ,
    ddmmyy = {
      parts <- switch(
        base,
        yymmdd = c(NA, p$m, p$d),
        mmddyy = c(p$m, p$d, NA),
        ddmmyy = c(p$d, p$m, NA)
      )
      s <- if (is.null(sep)) (if (base == "yymmdd") "-" else "/") else sep
      prev_date3_text(base, p, w, s, explicit = !is.null(sep))
    },
    e8601da = ,
    is8601da = ,
    e8601dn = paste0(four(p$y), "-", two(p$m), "-", two(p$d)),
    b8601da = paste0(four(p$y), two(p$m), two(p$d)),
    e8601dt = ,
    is8601dt = {
      sec <- v - floor(v / 86400) * 86400
      h <- floor(sec / 3600)
      mi <- floor((sec - h * 3600) / 60)
      s <- sec - h * 3600 - mi * 60
      out <- paste0(four(p$y), "-", two(p$m), "-", two(p$d), "T", two(h), ":", two(mi))
      if (w >= 19) {
        nd <- if (is.na(d)) 0L else min(d, max(0L, w - 20L))
        out <- paste0(out, ":", prev_sec_text(s, nd))
      }
      out
    },
    datetime = {
      sec <- v - floor(v / 86400) * 86400
      h <- floor(sec / 3600)
      mi <- floor((sec - h * 3600) / 60)
      s <- sec - h * 3600 - mi * 60
      # four-digit year only when the full value with a 4-digit year fits with one column to spare
      nd0 <- if (is.na(d)) 0L else d
      fy <- w >= 19L + if (nd0 > 0) nd0 + 1L else 0L
      if (w < 16 && w > 7 && w != 10 && w != 13) {
        abort_unsupported(sprintf("DATETIME%d.", w))
      }
      out <- paste0(two(p$d), month_abb[p$m], if (fy) four(p$y) else y2)
      ww <- if (fy) w - 2L else w
      if (ww >= 10) {
        out <- paste0(out, ":", two(h))
      }
      if (ww >= 13) {
        out <- paste0(out, ":", two(mi))
      }
      if (ww >= 16) {
        nd <- if (is.na(d)) 0L else d
        if (nd > 0 && nchar(out) + 4L + nd > w) {
          nd <- max(0L, w - nchar(out) - 4L)
        }
        out <- paste0(out, ":", prev_sec_text(s, nd))
      }
      out
    },
    monyy = ,
    dtmonyy = paste0(month_abb[p$m], if (w >= 7) four(p$y) else y2),
    monname = substr(month_full[p$m], 1L, w),
    downame = substr(day_full[p$wday], 1L, w),
    worddate = {
      full <- paste0(month_full[p$m], " ", p$d, ", ", p$y)
      if (w >= nchar(full)) {
        full
      } else if (w >= 12) {
        paste0(substr(month_full[p$m], 1L, 3L), " ", p$d, ", ", p$y)
      } else {
        substr(month_full[p$m], 1L, w)
      }
    },
    worddatx = {
      full <- paste0(p$d, " ", month_full[p$m], " ", p$y)
      if (w >= nchar(full)) full else paste0(p$d, " ", substr(month_full[p$m], 1L, 3L), " ", p$y)
    },
    weekdate = {
      full <- paste0(day_full[p$wday], ", ", month_full[p$m], " ", p$d, ", ", p$y)
      if (w >= nchar(full)) {
        full
      } else if (w >= 17) {
        paste0(
          substr(day_full[p$wday], 1L, 3L),
          ", ",
          substr(month_full[p$m], 1L, 3L),
          " ",
          p$d,
          ", ",
          p$y
        )
      } else {
        substr(day_full[p$wday], 1L, min(w, 3L))
      }
    },
    weekdatx = {
      full <- paste0(day_full[p$wday], ", ", p$d, " ", month_full[p$m], " ", p$y)
      if (w >= nchar(full)) {
        full
      } else {
        paste0(
          substr(day_full[p$wday], 1L, 3L),
          ", ",
          p$d,
          " ",
          substr(month_full[p$m], 1L, 3L),
          " ",
          p$y
        )
      }
    },
    year = ,
    dtyear = if (w >= 4) four(p$y) else y2,
    qtr = as.character(floor((p$m - 1) / 3) + 1),
    month = as.character(p$m),
    day = as.character(p$d),
    weekday = as.character(p$wday),
    yymm = paste0(
      if (w >= 7 || (!is.null(sep) && !nzchar(sep) && w >= 6)) four(p$y) else y2,
      sep %||% "M",
      two(p$m)
    ),
    yymmn = paste0(if (w >= 6) four(p$y) else y2, two(p$m)),
    mmyy = paste0(
      two(p$m),
      sep %||% "M",
      if (w >= 7 || (!is.null(sep) && !nzchar(sep) && w >= 6)) four(p$y) else y2
    ),
    yyq = paste0(if (w >= 6) four(p$y) else y2, "Q", floor((p$m - 1) / 3) + 1),
    julian = paste0(if (w >= 7) four(p$y) else y2, formatC(p$yday, width = 3, flag = "0")),
    NULL
  )
  if (nchar(body) > w) {
    return(stars(w))
  }
  just_right(body, w)
}

prev_sec_text <- function(s, nd) {
  if (nd <= 0) {
    return(two(floor(s + 1e-9)))
  }
  txt <- formatC(prev_round_half_away(s, nd), format = "f", digits = nd)
  if (floor(s) < 10) {
    txt <- paste0("0", txt)
  }
  txt
}

# round half away from zero at nd decimals (on the decimal value of the binary
# number) for the time and datetime formats.  The 1E-9 fuzz is checked against
# the one display engine (display_round_text): where the two disagree (a value
# just below a half point) the rounding is not supported, so it fails loud.
prev_round_half_away <- function(v, nd) {
  if (is.na(v)) {
    return(v)
  }
  m <- 10^nd
  r <- sign(v) * floor(abs(v) * m + 0.5 + 1e-9) / m
  if (abs(v) < 1e15) {
    e <- display_round_text(v, nd, edge = "up")
    if (!identical(e, NA_character_) && as.numeric(e) != abs(r)) {
      abort_unsupported(paste0(
        "time format rounding of ",
        format(v, digits = 17),
        " to ",
        nd,
        " decimals: the value lies just below a half point (not supported)"
      ))
    }
  }
  r
}

# YYMMDD / MMDDYY / DDMMYY width ladder.
prev_date3_text <- function(base, p, w, sep, explicit) {
  four_year <- if (explicit && !nzchar(sep)) w >= 8 else w >= 10
  yr <- if (four_year) four(p$y) else two(p$y %% 100)
  parts <- switch(
    base,
    yymmdd = c(yr, two(p$m), two(p$d)),
    mmddyy = c(two(p$m), two(p$d), yr),
    ddmmyy = c(two(p$d), two(p$m), yr)
  )
  if (explicit) {
    if (w >= 8 || (!nzchar(sep) && w >= 6)) return(paste(parts, collapse = sep))
  } else if (w >= 8) {
    return(paste(parts, collapse = sep))
  }
  if (w >= 6) {
    return(paste(parts, collapse = ""))
  }
  if (w == 5) {
    return(paste(parts[1:2], collapse = sep))
  }
  if (w == 4) {
    return(paste(parts[1:2], collapse = ""))
  }
  parts[1]
}

prev_fmt_time_value <- function(v, base, w, d) {
  nd <- if (is.na(d)) 0L else d
  if (base %in% c("e8601tm", "is8601tm") && (v < 0 || v >= 86400)) {
    return(stars(w))
  }
  if (base == "hour" && v < 0) {
    abort_unsupported("HOUR format of a negative time")
  }
  if (base %in% c("time", "tod", "e8601tm", "is8601tm")) {
    v <- prev_round_half_away(v, nd)
  }
  if (base %in% c("tod", "e8601tm", "is8601tm")) {
    v <- v - floor(v / 86400) * 86400
  }
  av <- abs(v)
  sg <- if (v < 0) "-" else ""
  if (base == "hhmm") {
    if (nd > 0) {
      # minutes with decimals: 10:30.25
      mins <- prev_round_half_away(av / 60, nd)
      hh <- floor(mins / 60)
      mm <- mins - hh * 60
      txt <- formatC(mm, format = "f", digits = nd)
      if (mm < 10) {
        txt <- paste0("0", txt)
      }
      body <- paste0(sg, hh, ":", txt)
      if (nchar(body) <= w) {
        return(just_right(body, w))
      }
      abort_unsupported(sprintf("HHMM%d.%d for this value", w, nd))
    }
    tot <- floor(av / 60 + 0.5)
    body <- paste0(sg, floor(tot / 60), ":", two(tot %% 60))
    if (nchar(body) > w) {
      # too narrow for the minutes: the hours only
      hb <- paste0(sg, floor(av / 3600))
      return(if (nchar(hb) > w) stars(w) else just_right(hb, w))
    }
    return(just_right(body, w))
  }
  if (base == "timeampm") {
    sec <- v - floor(v / 86400) * 86400
    h <- floor(sec / 3600)
    m <- floor((sec - h * 3600) / 60)
    s <- floor(sec - h * 3600 - m * 60)
    ap <- if (h < 12) "AM" else "PM"
    h12 <- h %% 12
    if (h12 == 0) {
      h12 <- 12
    }
    body <- if (w >= 11) {
      paste0(h12, ":", two(m), ":", two(s), " ", ap)
    } else if (w >= 8) {
      paste0(h12, ":", two(m), " ", ap)
    } else {
      paste0(h12, " ", ap)
    }
    if (w == 2) {
      return(ap)
    }
    if (nchar(body) > w) {
      abort_unsupported(sprintf("TIMEAMPM%d.", w))
    }
    return(just_right(body, w))
  }
  if (base == "hour") {
    # the hours with nd decimals: the one display engine
    body <- paste0(sg, display_fixed(av / 3600, nd))
    return(just_right(body, w))
  }
  if (base == "mmss") {
    sv <- prev_round_half_away(av, nd)
    mm <- floor(sv / 60)
    ss <- sv - mm * 60
    stxt <- if (nd > 0) formatC(ss, format = "f", digits = nd) else formatC(ss, format = "d")
    if (ss < 10) {
      stxt <- paste0("0", stxt)
    }
    body <- paste0(sg, mm, ":", stxt)
    if (nchar(body) > w) {
      # too narrow for the seconds: the minutes only (truncated)
      mb <- paste0(sg, floor(av / 60))
      return(if (nchar(mb) > w) stars(w) else just_right(mb, w))
    }
    return(just_right(body, w))
  }
  h <- floor(av / 3600)
  m <- floor((av - h * 3600) / 60)
  s <- av - h * 3600 - m * 60
  pad <- base %in% c("tod", "e8601tm", "is8601tm")
  hss <- unique(c(if (pad) two(h), as.character(h)))
  for (hs in hss) {
    base_txt <- paste0(sg, hs, ":", two(m), ":", two(floor(s)))
    if (nd > 0) {
      k <- min(nd, w - nchar(base_txt) - 1L)
      if (k >= 1) return(just_right(paste0(sg, hs, ":", two(m), ":", prev_sec_text(s, k)), w))
    }
    if (nchar(base_txt) <= w && (w >= 8 || !pad)) {
      return(just_right(base_txt, w))
    }
    if (nchar(base_txt) <= w && pad && hs == hss[length(hss)]) return(just_right(base_txt, w))
  }
  for (hs in hss) {
    short <- paste0(sg, hs, ":", two(m))
    if (nchar(short) <= w) return(just_right(short, w))
  }
  for (hs in hss) {
    if (nchar(paste0(sg, hs)) <= w) return(just_right(paste0(sg, hs), w))
  }
  stars(w)
}

# Main entry -----------------------------------------------------------------

#' Apply a SAS format to values
#'
#' Numeric formats return right-justified fields of width `w`; character
#' formats return left-justified fields (no width: the value unchanged).
#' @param fmt Format spec (see `parse_format()`); `NULL` means BEST12. / `$`.
#' @keywords internal
prev_sas_format <- function(x, fmt = NULL) {
  if (is.null(fmt)) {
    if (is.character(x)) {
      return(x)
    }
    return(sas_fmt_best(x, 12L))
  }
  fmt$char <- isTRUE(fmt$char)
  if (is.null(fmt$name)) {
    fmt$name <- ""
  }
  if (is.null(fmt$w)) {
    fmt$w <- NA_integer_
  }
  if (is.null(fmt$d)) {
    fmt$d <- NA_integer_
  }
  uf <- user_fmt(fmt$name, if (is.character(x)) TRUE else fmt$char)
  if (is.null(uf) && is.character(x) && !fmt$char) {
    uf <- user_fmt(fmt$name, TRUE)
  }
  if (!is.null(uf)) {
    return(apply_user_fmt(x, uf, fmt))
  }
  if (is.character(x)) {
    # the width of a format counts bytes: $w., $CHARw. and $QUOTEw. work on
    # byte text (a cut inside a multi-byte character fails loud), $HEXw. writes
    # the bytes; other formats with bytes outside ASCII are not supported
    if (fmt$name != "hex" && chr_any_wide(x)) {
      if (!fmt$name %in% c("", "char", "quote")) {
        chr_wide_gate("put")
      }
      return(chr_bytes_call("put", prev_sas_format, list(x, fmt), chr = TRUE))
    }
    w <- fmt$w
    if (fmt$name == "quote" && is.na(w)) {
      w <- max(nchar(x), 0L) + 2L
    }
    if (!fmt$name %in% char_fmt_names) {
      abort_unsupported(paste0("format ", fmt$text))
    }
    # PUT(x, $HEX.) without a width writes all bytes (result length 2 * length
    # of the argument), not the default width of the inventory; not implemented
    if (fmt$name == "hex" && is.na(w)) {
      abort_unsupported("format $HEX. without a width")
    }
    out <- switch(
      fmt$name,
      upcase = toupper(x),
      quote = {
        inner <- gsub("\"", "\"\"", chr_rtrim(x), fixed = TRUE)
        # too long for the width: the text is cut so that the closing quote
        # fits; a cut through a doubled quote drops its first half; $QUOTE1.
        # writes a blank
        if (!is.na(w)) {
          inner <- vapply(
            inner,
            function(s) {
              if (nchar(s) <= w - 2L) {
                return(s)
              }
              r <- substr(s, 1L, max(w - 2L, 0L))
              m <- regmatches(r, regexpr("\"+$", r))
              if (length(m) && nchar(m) %% 2L == 1L) {
                r <- substr(r, 1L, nchar(r) - 1L)
              }
              r
            },
            "",
            USE.NAMES = FALSE
          )
        }
        out_q <- paste0("\"", inner, "\"")
        if (!is.na(w) && w < 2L) {
          out_q <- rep(strrep(" ", w), length(out_q))
        }
        out_q
      },
      hex = fmt_hex_char(x, w),
      x
    )
    if (!is.na(w)) {
      out <- just_left(out, w)
    }
    return(out)
  }
  name <- if (fmt$name %in% c("", "f")) "w" else fmt$name
  bn <- fmt_base_name(name)
  if (is.null(bn)) {
    abort_unsupported(paste0("format ", fmt$text))
  }
  w <- fmt$w
  if (is.na(w)) {
    w <- registry_defw("format", fmt)
  }
  if (is.na(w)) {
    w <- vctrs::vec_cast(num_fmt_defaults[[bn$base]], integer())
  }
  if (bn$base == "pvalue" && is.na(fmt$d)) {
    fmt$d <- 4L
  }
  d <- if (is.na(fmt$d)) 0L else fmt$d
  if (bn$base == "best") {
    # BESTw. writes the whole vector at once (missing values included)
    return(sas_fmt_best(x, w))
  }
  code <- sas_miss_code(x)
  vapply(
    seq_along(x),
    function(i) {
      if (!is.na(code[i])) {
        if (bn$base %in% c("w", "z", "comma", "commax", "dollar", "dollarx") && d > 0 && d < w) {
          return(paste0(just_right(miss_label(code[i]), w - d), strrep(" ", d)))
        }
        # NEGPAREN keeps the column of the closing parenthesis; PVALUE puts the missing value in its units column
        if (bn$base == "negparen" && w > d + 1L) {
          return(paste0(just_right(miss_label(code[i]), w - d - 1L), strrep(" ", d + 1L)))
        }
        if (bn$base == "pvalue" && d < w) {
          return(paste0(just_right(miss_label(code[i]), w - d), strrep(" ", d)))
        }
        if (bn$base == "percent" && w - d - 2L > 0) {
          return(paste0(just_right(miss_label(code[i]), w - d - 2L), strrep(" ", d + 2L)))
        }
        return(just_right(miss_label(code[i]), w))
      }
      v <- x[i]
      switch(
        bn$base,
        best = sas_fmt_best(v, w),
        w = prev_fit_number(v, w, d, wd = TRUE),
        z = prev_fit_number(v, w, d, zero = TRUE),
        d = prev_fmt_d(v, w, fmt$d),
        comma = prev_fit_number(v, w, d, commas = TRUE),
        commax = prev_fit_number(v, w, d, commas = TRUE, swap = TRUE),
        dollar = prev_fit_number(v, w, d, commas = TRUE, dollar = TRUE),
        dollarx = prev_fit_number(v, w, d, commas = TRUE, dollar = TRUE, swap = TRUE),
        percent = prev_fmt_percent(v, w, d),
        negparen = prev_fmt_negparen(v, w, d),
        e = prev_fmt_e(v, w, fmt$d),
        pvalue = prev_fmt_pvalue(v, w, d),
        hex = prev_fmt_hex_num(v, w),
        prev_fmt_date_value(v, bn$base, w, bn$sep, fmt$d)
      )
    },
    character(1),
    USE.NAMES = FALSE
  )
}
prev_fmt_d <- function(v, w, p, best = sas_fmt_best) {
  if (is.na(p)) {
    p <- 3L
  }
  what <- paste0("format D", w, ".", p, " of ", format(v, digits = 17))
  if (v == 0) {
    if (1 / v < 0) {
      abort_unsupported(paste0(what, " (negative zero)"))
    }
    return(just_right("0", w))
  }
  a <- abs(v)
  k <- floor(log10(a))
  if (a < 10^k) {
    k <- k - 1
  }
  if (a >= 10^(k + 1)) {
    k <- k + 1
  }
  tab <- d_decimals()
  # beyond the table the E form goes on when the table ends in it
  kk <- if (k > 12 || k < -9) (if (k > 12) 12 else -9) else k
  hit <- tab$d[tab$w == w & tab$p == p & tab$sign == (if (v < 0) "-" else "+") & tab$k == kk]
  if (kk != k && length(hit) == 1L && !is.na(hit)) {
    hit <- integer()
  }
  if (length(hit) != 1L) {
    abort_unsupported(what)
  }
  if (is.na(hit)) {
    # the E form is the BESTw. text
    e <- best(v, w)
    if (!grepl("E", e, fixed = TRUE)) {
      abort_unsupported(paste0(what, " (E form)"))
    }
    return(e)
  }
  b <- prev_fixed_body(v, hit)
  if (identical(b, NA_character_) || as.numeric(b$s) >= 10^(k + 1)) {
    abort_unsupported(paste0(what, " (rounding to the next magnitude)"))
  }
  s <- paste0(if (b$neg) "-", b$s)
  if (nchar(s) > w) {
    abort_unsupported(what)
  }
  just_right(s, w)
}
# HEX16.: the IEEE 754 bytes of the value (big-endian); other widths write the
# integer part in two's complement, which is not implemented
prev_fmt_hex_num <- function(v, w) {
  if (w != 16L) {
    abort_unsupported(paste0("format HEX", w, ". for numeric values (only HEX16.)"))
  }
  toupper(paste(
    as.character(writeBin(as.double(v), raw(), size = 8L, endian = "big")),
    collapse = ""
  ))
}

#' Format width actually used (explicit or default) for a spec
