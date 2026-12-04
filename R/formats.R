# Formats and informats.
#
# A format spec is a list(name, w, d, char, text) as produced by
# parse_format() (or fmt_from_text() for format names held in strings).
# `name` is lower case without the `$` and the width; "" is the w.d format
# (and `$w.` for character formats).
#
# sas_format() writes values (right-justified numeric fields, left-justified
# character fields, always `w` characters wide); sas_informat_read() reads
# text. User-defined formats (PROC FORMAT) live in the user format catalog of
# the active session (`SasSession$formats`) and take precedence over built-in
# names.

# Format text --------------------------------------------------------------

fmt_spec <- function(name = "", w = NA_integer_, d = NA_integer_, char = FALSE) {
  text <- paste0(if (char) "$", name, if (!is.na(w)) w, ".", if (!is.na(d)) d)
  list(
    name = name,
    w = vctrs::vec_cast(w, integer()),
    d = vctrs::vec_cast(d, integer()),
    char = char,
    text = text
  )
}

#' Parse a format or informat name held in a string (`"date9."`, `"$char10."`)
#' @keywords internal
sas_fmt_text <- function(text) {
  s <- tolower(strip_both(text))
  char <- startsWith(s, "$")
  if (char) {
    s <- substring(s, 2L)
  }
  if (!grepl(".", s, fixed = TRUE)) {
    s <- paste0(s, ".")
  }
  k <- regexpr(".", s, fixed = TRUE)
  head <- substr(s, 1L, k - 1L)
  tail <- substring(s, k + 1L)
  sp <- split_trailing_digits(head)
  d <- if (nzchar(tail)) suppressWarnings(as.integer(tail)) else NA_integer_
  fmt_spec(sp$base, sp$width, d, char)
}

# Catalogue of built-in formats ---------------------------------------------

num_fmt_defaults <- c(
  best = 12,
  "f" = 12,
  "w" = 12,
  z = 1,
  d = 12,
  comma = 6,
  commax = 6,
  dollar = 6,
  dollarx = 6,
  percent = 6,
  negparen = 6,
  e = 12,
  pvalue = 6,
  date = 7,
  yymmdd = 8,
  mmddyy = 8,
  ddmmyy = 8,
  e8601da = 10,
  is8601da = 10,
  b8601da = 8,
  e8601dt = 19,
  is8601dt = 19,
  e8601tm = 8,
  is8601tm = 8,
  e8601dn = 10,
  datetime = 16,
  dtdate = 7,
  dtmonyy = 5,
  dtyear = 4,
  time = 8,
  tod = 8,
  hhmm = 5,
  hour = 2,
  mmss = 5,
  monyy = 5,
  monname = 9,
  downame = 9,
  worddate = 18,
  worddatx = 18,
  weekdate = 29,
  weekdatx = 29,
  year = 4,
  qtr = 1,
  month = 2,
  day = 2,
  weekday = 1,
  yymm = 7,
  mmyy = 7,
  yyq = 6,
  julian = 5,
  yymmn = 6,
  timeampm = 11,
  hex = 8
)
# date formats with separator variants: yymmddb/c/d/n/p/s, mmddyy..., ddmmyy..., yymm..., mmyy...
sep_variants <- c(b = " ", c = ":", d = "-", n = "", p = ".", s = "/")
sep_fmt_bases <- c("yymmdd", "mmddyy", "ddmmyy", "yymm", "mmyy")

fmt_base_name <- function(name) {
  if (name %in% names(num_fmt_defaults)) {
    return(list(base = name, sep = NULL))
  }
  n <- nchar(name)
  if (n > 1) {
    base <- substr(name, 1L, n - 1L)
    suf <- substr(name, n, n)
    if (base %in% sep_fmt_bases && suf %in% names(sep_variants)) {
      return(list(base = base, sep = sep_variants[[suf]]))
    }
  }
  NULL
}

char_fmt_names <- c("", "char", "upcase", "quote", "hex")

num_fmt_width_range <- list(
  best = c(1, 32),
  w = c(1, 32),
  f = c(1, 32),
  z = c(1, 32),
  d = c(1, 32),
  comma = c(1, 32),
  commax = c(1, 32),
  dollar = c(2, 32),
  dollarx = c(2, 32),
  percent = c(4, 32),
  negparen = c(1, 32),
  e = c(7, 32),
  date = c(5, 11),
  yymmdd = c(2, 10),
  mmddyy = c(2, 10),
  ddmmyy = c(2, 10),
  e8601da = c(10, 10),
  is8601da = c(10, 10),
  e8601dt = c(16, 26),
  is8601dt = c(16, 26),
  time = c(2, 20),
  datetime = c(7, 40),
  monyy = c(5, 7),
  worddate = c(3, 32),
  weekdate = c(3, 37),
  year = c(2, 32),
  tod = c(2, 20),
  hex = c(1, 16)
)

#' Is a (numeric or character) format known (built-in or user-defined)?
#' @noRd
fmt_known <- function(fmt) {
  if (!is.null(user_fmt(fmt$name, fmt$char))) {
    return(TRUE)
  }
  if (fmt$char) {
    return(fmt$name %in% char_fmt_names)
  }
  !is.null(fmt_base_name(if (fmt$name == "") "w" else fmt$name))
}

user_fmt <- function(name, char, kind = "value") {
  if (!nzchar(name)) {
    return(NULL)
  }
  cat <- fmt_catalog()
  key <- paste0(if (char) "$", name)
  f <- cat[[paste0(kind, ":", key)]]
  f
}

# The user format catalog the format engine reads.  A procedure installs the
# catalog of its settings for its computation (with_fmt_catalog(),
# proc_compute()): the format engine is shared with the DATA step and the
# function layer, so the catalog reaches it by dynamic scope, not by an
# argument of every formatting function.  Otherwise the catalog of the bound
# session; outside a submission there is none.
.fmt_scope <- new.env(parent = emptyenv())
.fmt_scope$set <- FALSE

fmt_catalog <- function() if (.fmt_scope$set) .fmt_scope$catalog else .active$session$formats

with_fmt_catalog <- function(catalog, code) {
  old_set <- .fmt_scope$set
  old <- .fmt_scope$catalog
  on.exit(
    {
      .fmt_scope$set <- old_set
      .fmt_scope$catalog <- old
    },
    add = TRUE
  )
  .fmt_scope$set <- TRUE
  .fmt_scope$catalog <- catalog
  code
}

# Small helpers --------------------------------------------------------------

just_right <- function(s, w) if (is.na(w)) s else formatC(s, width = w)
just_left <- function(s, w) {
  if (is.na(w)) {
    return(s)
  }
  # the width counts bytes: text with bytes outside ASCII (a user format
  # label, an aligned PUT result) is not supported
  if (!isTRUE(.active$chr_bytes) && any(chr_wide(s), na.rm = TRUE)) {
    chr_wide_gate("put")
  }
  s <- substr(s, 1L, w)
  paste0(s, strrep(" ", pmax(0L, w - nchar(s))))
}
stars <- function(w) strrep("*", w)

month_full <- c(
  "January",
  "February",
  "March",
  "April",
  "May",
  "June",
  "July",
  "August",
  "September",
  "October",
  "November",
  "December"
)
day_full <- c("Sunday", "Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday")

# Year, month and day only (the fields of civil() that need the calendar).
civil_ymd <- function(day) greg_civil(sas_day_to_greg(floor(as.numeric(day))))

civil <- function(day) {
  day <- floor(as.numeric(day))
  p <- civil_ymd(day)
  # weekday: 1 = Sunday (1960-01-01, day 0, was a Friday)
  p$wday <- (day + 5) %% 7 + 1
  p$yday <- day - from_ymd(p$y, 1, 1) + 1
  p
}

# Round |x| half away from zero to d decimals (display fuzz) and write it.
fixed_body <- function(v, d, commas = FALSE, edge = "abort", down_rel = 0) {
  s <- display_round_text(v, d, edge, down_rel = down_rel)
  if (is.na(s)) {
    return(NA_character_)
  }
  if (commas) {
    s <- add_commas(s)
  }
  # a negative value that rounds to zero keeps its minus sign ("-0.00")
  list(s = s, neg = v < 0)
}

add_commas <- function(s) {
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
int_zeros_listed <- function(v, w, d, commas, dollar, zero, swap) {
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
fit_number <- function(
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
  # 2^53) and at the points of int_zeros_listed(); elsewhere fail loud when a
  # fixed-point text could fit.
  if (
    d > 0 &&
      is.finite(v) &&
      v == trunc(v) &&
      abs(v) * 10^d >= 2^53 &&
      abs(v) < 1e21 &&
      !(abs(v) < 1e15 ||
        (d <= 3L && abs(v) < 2^53) ||
        int_zeros_listed(v, w, d, commas, dollar, zero, swap)) &&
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
        int_zeros_listed(v, w, d, commas, dollar, zero, swap))
  ) {
    ip <- sprintf("%.0f", abs(v))
    for (dd in seq(d, 1L)) {
      forms <- c(
        if (commas && dd == d) paste0(add_commas(ip), ".", strrep("0", dd)),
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
    b <- fixed_body(v, dd, cm, edge, down_rel)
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
fmt_e <- function(v, w, d) {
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

# 14 significant digits of an E form with 13 or more mantissa decimals
# (Ew. from E20., BESTw. above 16 columns, w.d written in E notation), from
# the exact binary value: list(keep = 14 digits, ex = decimal exponent).
# In E20.-E32. (values from 2^-61 to 2^60) sasonr decides the 14th digit from
# the rest r (the digits after the 14th, as a fraction of it): with 13
# mantissa decimals (E20.) r < 0.30 is truncated and r >= 0.55 rounded up;
# with 14 or more, r below the per-digit limit in `lim` is truncated; the
# bands in between fail loud.
e14_digits <- function(g, v, k = 14L) {
  r <- e14_digits_v(v, k)
  raise_first(r$err)
  r[c("keep", "ex")]
}

# e14_digits() of a whole vector: list(keep, ex, err)
e14_digits_v <- function(v, k = 14L) {
  n <- length(v)
  if (n == 0L) {
    return(list(keep = character(), ex = integer(), err = character()))
  }
  a <- abs(v)
  s <- sprintf("%.*e", 40L, a)
  ex <- as.integer(sub("^.*e", "", s))
  dg <- gsub(".", "", sub("e.*$", "", s), fixed = TRUE)
  keep <- substr(dg, 1L, 14L)
  r <- as.numeric(paste0("0.", substring(dg, 15L)))
  k <- rep_len(k, n)
  # the smallest rest that carries, per leading digit (less 0.001): every
  # rest below it is truncated
  lim <- c(0.965, 0.954, 0.927, 0.920, 0.895, 0.880, 0.849, 0.846, 0.838)
  d1 <- as.integer(substr(dg, 1L, 1L))
  lim <- lim[ifelse(d1 >= 1L, d1, NA_integer_)]
  up <- ifelse(
    k == 13L,
    ifelse(r < 0.30, FALSE, ifelse(r >= 0.55, TRUE, NA)),
    ifelse(r < lim, FALSE, NA)
  )
  err <- rep(NA_character_, n)
  bad <- which(is.na(up))
  err[bad] <- paste0(
    "E notation of ",
    fmt17(v[bad]),
    " with 14 significant digits: the carry ",
    "into the 14th digit (rest ",
    vapply(r[bad], format, "", digits = 3),
    ") is not supported"
  )
  u <- which(up %in% TRUE)
  keep[u] <- incr_decimal(keep[u])
  ov <- u[nchar(keep[u]) > 14L]
  keep[ov] <- substr(keep[ov], 1L, 14L)
  ex[ov] <- ex[ov] + 1L
  list(keep = keep, ex = ex, err = err)
}

# PERCENTw.d: the number (x * 100, written as w.d would write it in w - 3
# columns, E notation included) followed by "% ", or "(" number "%)" for a
# negative value.
fmt_percent <- function(v, w, d) {
  if (w < 4L) {
    return(stars(w))
  }
  # the w.d rule on fl(100 |x|) (PERCENTw.d with d = 0..4, values from 2^-31
  # to 2^29)
  num <- trimws(fit_number(abs(v) * 100, w - 3L, d))
  if (v < 0) {
    return(paste0("(", formatC(num, width = w - 3L), "%)"))
  }
  paste0(" ", formatC(num, width = w - 3L), "% ")
}

fmt_negparen <- function(v, w, d) {
  for (dd in seq(d, 0L)) {
    for (cm in c(TRUE, FALSE)) {
      b <- fixed_body(v, dd, cm)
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

fmt_pvalue <- function(v, w, d) {
  if (v < 10^-d) {
    return(just_right(paste0("<", substring(display_fixed(10^-d, d), 2L)), w))
  }
  fit_number(v, w, d)
}

# Date writers -----------------------------------------------------------------

two <- function(x) formatC(x, width = 2, flag = "0")
four <- function(x) formatC(x, width = 4, flag = "0")

fmt_date_value <- function(v, base, w, sep = NULL, d = NA_integer_) {
  dt <- base %in% c("datetime", "e8601dt", "is8601dt", "e8601dn", "dtdate", "dtmonyy", "dtyear")
  # datetime values are rounded to the decimals shown (86399.5 is 02JAN60:00:00:00 with DATETIME16.)
  if (base %in% c("datetime", "e8601dt", "is8601dt")) {
    v <- round_half_away(v, if (is.na(d)) 0L else d)
  }
  dd <- if (dt) floor(v / 86400) else floor(v)
  if (base %in% c("time", "tod", "hhmm", "hour", "mmss", "e8601tm", "is8601tm", "timeampm")) {
    return(fmt_time_value(v, base, w, d))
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
      date3_text(base, p, w, s, explicit = !is.null(sep))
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
        out <- paste0(out, ":", sec_text(s, nd))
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
        out <- paste0(out, ":", sec_text(s, nd))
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

sec_text <- function(s, nd) {
  if (nd <= 0) {
    return(two(floor(s + 1e-9)))
  }
  txt <- formatC(round_half_away(s, nd), format = "f", digits = nd)
  if (floor(s) < 10) {
    txt <- paste0("0", txt)
  }
  txt
}

# round half away from zero at nd decimals (on the decimal value of the binary
# number) for the time and datetime formats.  The 1E-9 fuzz is checked against
# the one display engine (display_round_text): where the two disagree (a value
# just below a half point) the rounding is not supported, so it fails loud.
round_half_away <- function(v, nd) {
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
date3_text <- function(base, p, w, sep, explicit) {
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

fmt_time_value <- function(v, base, w, d) {
  nd <- if (is.na(d)) 0L else d
  if (base %in% c("e8601tm", "is8601tm") && (v < 0 || v >= 86400)) {
    return(stars(w))
  }
  if (base == "hour" && v < 0) {
    abort_unsupported("HOUR format of a negative time")
  }
  if (base %in% c("time", "tod", "e8601tm", "is8601tm")) {
    v <- round_half_away(v, nd)
  }
  if (base %in% c("tod", "e8601tm", "is8601tm")) {
    v <- v - floor(v / 86400) * 86400
  }
  av <- abs(v)
  sg <- if (v < 0) "-" else ""
  if (base == "hhmm") {
    if (nd > 0) {
      # minutes with decimals: 10:30.25
      mins <- round_half_away(av / 60, nd)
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
    sv <- round_half_away(av, nd)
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
      if (k >= 1) return(just_right(paste0(sg, hs, ":", two(m), ":", sec_text(s, k)), w))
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
sas_format <- function(x, fmt = NULL) {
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
      return(chr_bytes_call("put", sas_format, list(x, fmt), chr = TRUE))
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
        inner <- gsub("\"", "\"\"", sas_rt_rtrim(x), fixed = TRUE)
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
        w = fit_number(v, w, d, wd = TRUE),
        z = fit_number(v, w, d, zero = TRUE),
        d = fmt_d(v, w, fmt$d),
        comma = fit_number(v, w, d, commas = TRUE),
        commax = fit_number(v, w, d, commas = TRUE, swap = TRUE),
        dollar = fit_number(v, w, d, commas = TRUE, dollar = TRUE),
        dollarx = fit_number(v, w, d, commas = TRUE, dollar = TRUE, swap = TRUE),
        percent = fmt_percent(v, w, d),
        negparen = fmt_negparen(v, w, d),
        e = fmt_e(v, w, fmt$d),
        pvalue = fmt_pvalue(v, w, d),
        hex = fmt_hex_num(v, w),
        fmt_date_value(v, bn$base, w, bn$sep, fmt$d)
      )
    },
    character(1),
    USE.NAMES = FALSE
  )
}

# Dw.p: the value rounded half away from zero to a number of decimals that
# depends on the width, p (3 when omitted), the sign and the magnitude
# 10^k <= |value| < 10^(k+1), right-aligned; values of one magnitude line up
# on the decimal point.  The decimals come from a table over w = 6..14,
# p = 1, 2, 3, 4, 6 and k = -9..12 (inst/formats/d_decimals.csv); where the
# table marks the E form the text is BESTw.  Other widths, p values and
# magnitudes, and a rounding that reaches the next magnitude fail loud.
# `best` gives the E form (a caller may narrow BESTw. where the kernel has no
# rule of its own).
d_decimals <- local({
  tab <- NULL
  function() {
    if (is.null(tab)) {
      f <- system.file("formats", "d_decimals.csv", package = "sasonr")
      tab <<- utils::read.csv(
        f,
        colClasses = c("integer", "integer", "character", "integer", "integer")
      )
    }
    tab
  }
})

fmt_d <- function(v, w, p, best = sas_fmt_best) {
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
  b <- fixed_body(v, hit)
  if (identical(b, NA_character_) || as.numeric(b$s) >= 10^(k + 1)) {
    abort_unsupported(paste0(what, " (rounding to the next magnitude)"))
  }
  s <- paste0(if (b$neg) "-", b$s)
  if (nchar(s) > w) {
    abort_unsupported(what)
  }
  just_right(s, w)
}

# $HEXw.: two hex digits per byte of the value padded with blanks to w/2 bytes
fmt_hex_char <- function(x, w) {
  n <- (w + 1L) %/% 2L
  vapply(
    x,
    function(s) {
      b <- charToRaw(enc2native(s))
      # a width beyond the value: only the bytes of the value are written (blank-padded text)
      substr(toupper(paste(as.character(b[seq_len(min(n, length(b)))]), collapse = "")), 1L, w)
    },
    "",
    USE.NAMES = FALSE
  )
}

# HEX16.: the IEEE 754 bytes of the value (big-endian); other widths write the
# integer part in two's complement, which is not implemented
fmt_hex_num <- function(v, w) {
  if (w != 16L) {
    abort_unsupported(paste0("format HEX", w, ". for numeric values (only HEX16.)"))
  }
  toupper(paste(
    as.character(writeBin(as.double(v), raw(), size = 8L, endian = "big")),
    collapse = ""
  ))
}

#' Format width actually used (explicit or default) for a spec
#' @noRd
fmt_width <- function(fmt, x_char = fmt$char) {
  if (!is.na(fmt$w)) {
    return(fmt$w)
  }
  uf <- user_fmt(fmt$name, x_char)
  if (!is.null(uf)) {
    return(uf$default_w)
  }
  if (fmt$char || x_char) {
    return(NA_integer_)
  }
  bn <- fmt_base_name(if (fmt$name %in% c("", "f")) "w" else fmt$name)
  if (is.null(bn)) {
    return(12L)
  }
  w <- registry_defw("format", fmt)
  if (!is.na(w)) {
    return(w)
  }
  vctrs::vec_cast(num_fmt_defaults[[bn$base]], integer())
}

# User-defined formats (PROC FORMAT) ------------------------------------------

#' Register a user-defined format or informat in the run-time catalogue
#' @param def list(kind = "value"/"invalue", name, char, entries, default_w,
#'   upcase, just); each entry: list(other, lo, hi, lo_excl, hi_excl, label,
#'   nested (format spec or NULL)).
#' @export
#' @keywords internal
sas_rt_define_format <- function(def) {
  key <- paste0(def$kind, ":", if (def$char) "$", def$name)
  s <- sas_rt_active()
  if (is.null(s)) {
    rlang::abort(
      "sas_rt_define_format() registers a format in a session: call it inside sas_run().",
      class = "sasonr_error"
    )
  }
  s$formats[[key]] <- def
  invisible(NULL)
}

match_user_entry <- function(v, uf) {
  ents <- uf$entries
  if (is.character(v)) {
    s <- sas_rt_rtrim(v)
    if (isTRUE(uf$upcase)) {
      s <- toupper(s)
    }
    for (e in ents) {
      if (isTRUE(e$other)) {
        next
      }
      if (is.null(e[["hi"]])) {
        if (identical(sas_rt_rtrim(e[["lo"]]), s)) return(e)
      } else {
        lo <- sas_rt_rtrim(e[["lo"]])
        hi <- sas_rt_rtrim(e[["hi"]])
        lo_ok <- isTRUE(e$lo_low) || (if (e$lo_excl) chr_cmp(s, lo) > 0 else chr_cmp(s, lo) >= 0)
        hi_ok <- isTRUE(e$hi_high) || (if (e$hi_excl) chr_cmp(s, hi) < 0 else chr_cmp(s, hi) <= 0)
        if (lo_ok && hi_ok) return(e)
      }
    }
  } else {
    code <- sas_miss_code(v)
    for (e in ents) {
      if (isTRUE(e$other)) {
        next
      }
      if (!is.na(code)) {
        if (!is.null(e$miss) && code >= e$miss && code <= (e$miss_hi %||% e$miss)) {
          return(e)
        }
        next
      }
      if (!is.null(e$miss)) {
        next
      }
      fz <- 1e-12 * max(1, abs(v))
      lo_ok <- isTRUE(e$lo_low) || (if (e$lo_excl) v > e[["lo"]] + fz else v >= e[["lo"]] - fz)
      hi_ok <- isTRUE(e$hi_high) || (if (e$hi_excl) v < e[["hi"]] - fz else v <= e[["hi"]] + fz)
      if (lo_ok && hi_ok) return(e)
    }
  }
  for (e in ents) {
    if (isTRUE(e$other)) return(e)
  }
  NULL
}

# A value through a PICTURE template: |x| times the multiplier (by
# default 10 to the number of digit selectors after the decimal point),
# truncated; its last n digits fill the n digit selectors from the right;
# everything before the first significant position (a nonzero digit or a
# selector 1-9) is dropped; message characters stay in place; the sign is not
# written (a range of negative values carries it in its PREFIX=). Missing
# values are written as their code. NOEDIT writes the template as it is.
picture_text <- function(v, tpl, po) {
  code <- sas_miss_code(v)
  if (!is.na(code)) {
    return(miss_label(code))
  }
  if (isTRUE(po$noedit)) {
    return(tpl)
  }
  ch <- strsplit(tpl, "", fixed = TRUE)[[1]]
  sel <- ch %in% as.character(0:9)
  if (!any(sel)) {
    abort_unsupported(paste0("a PICTURE template without digit selectors ('", tpl, "')"))
  }
  dot <- which(ch == ".")
  ndec <- if (length(dot) == 1L) sum(sel[seq_along(ch) > dot]) else 0L
  if (length(dot) > 1L) {
    abort_unsupported(paste0("a PICTURE template with several decimal points ('", tpl, "')"))
  }
  mult <- po$mult %||% 10^ndec
  y <- abs(v) * mult
  k <- floor(y)
  # (a product just below an integer: the truncation depends on fuzz rules not supported)
  if (y - k > 1 - 1e-9) {
    abort_unsupported(paste0(
      "a PICTURE value whose scaled product ",
      format(y, digits = 17),
      " is just below an integer"
    ))
  }
  n <- sum(sel)
  if (n > 15L) {
    abort_unsupported("a PICTURE template with more than 15 digit selectors")
  }
  digits <- strsplit(
    formatC(k %% 10^n, width = n, format = "f", digits = 0, flag = "0"),
    "",
    fixed = TRUE
  )[[1]]
  out <- ch
  out[sel] <- digits
  sig <- which(sel & (ch %in% as.character(1:9) | out != "0"))
  s <- if (length(sig)) paste(out[sig[1]:length(out)], collapse = "") else ""
  if (!is.null(po$prefix)) {
    s <- paste0(po$prefix, s)
    if (nchar(s) > length(ch)) {
      abort_unsupported("a PICTURE prefix and value longer than the template")
    }
  }
  s
}

apply_user_fmt <- function(x, uf, fmt) {
  w <- if (is.na(fmt$w)) uf$default_w else fmt$w
  vapply(
    seq_along(x),
    function(i) {
      v <- x[i]
      e <- match_user_entry(v, uf)
      if (is.null(e)) {
        if (is.character(v)) {
          return(just_left(sas_rt_rtrim(v), w))
        }
        code <- sas_miss_code(v)
        if (!is.na(code)) {
          return(just_right(miss_label(code), w))
        }
        return(sas_fmt_best(v, w))
      }
      if (!is.null(e$nested)) {
        out <- sas_format(v, e$nested)
        # a nested user format writes its label on the left
        if (!is.character(v) && !is.null(user_fmt(e$nested$name, FALSE))) {
          return(just_left(trimws(out), w))
        }
        return(if (is.character(v)) just_left(out, w) else just_right(trimws(out), w))
      }
      if (!is.null(e$picture)) {
        return(just_right(picture_text(v, e$label, e$picture), w))
      }
      just_left(e$label, w)
    },
    character(1),
    USE.NAMES = FALSE
  )
}

# Informats ----------------------------------------------------------------------

# fmt: skip
num_informats <- c(
  "w", "f", "best", "bestd", "comma", "commax", "dollar", "dollarx", "percent", "e", "date",
  "yymmdd", "mmddyy", "ddmmyy", "e8601da", "is8601da", "b8601da", "e8601dt", "is8601dt", "datetime",
  "time", "monyy", "anydtdte", "anydtdtm", "anydttme", "julian", "yymmn", "nlnum", "trailsgn",
  "e8601tm", "is8601tm", "hhmmss", "yyq", "bz", "hex"
)
char_informats <- c("", "char", "upcase", "quote", "hex")

infmt_known <- function(fmt) {
  if (!is.null(user_fmt(fmt$name, fmt$char, "invalue"))) {
    return(TRUE)
  }
  if (fmt$char) {
    return(fmt$name %in% char_informats)
  }
  nm <- if (fmt$name == "") "w" else fmt$name
  nm %in%
    num_informats ||
    (substr(nm, 1L, nchar(nm) - 1L) %in%
      c("yymmdd", "mmddyy", "ddmmyy") &&
      substring(nm, nchar(nm)) %in% names(sep_variants))
}

infmt_is_char <- function(fmt) {
  if (fmt$char) {
    return(TRUE)
  }
  FALSE
}

std_num_re <- "^[+-]?([0-9]+\\.?[0-9]*|\\.[0-9]+)([eEdD][+-]?[0-9]+)?$"

# Standard numeric read; returns list(v, ok)
read_std_num <- function(s, d) {
  t <- strip_both(s)
  if (!nzchar(t) || t == ".") {
    return(list(v = NA_real_, ok = TRUE))
  }
  if (nchar(t) == 2 && substr(t, 1, 1) == "." && grepl("^[A-Za-z_]$", substr(t, 2, 2))) {
    return(list(v = sas_missing(t), ok = TRUE))
  }
  if (!grepl(std_num_re, t)) {
    return(list(v = NA_real_, ok = FALSE))
  }
  t2 <- chartr("dD", "ee", t)
  v <- as.numeric(t2)
  # implied decimals also apply to E notation without a decimal point ('1e3' with 8.2 is 10)
  if (!is.na(d) && d > 0 && !grepl(".", t, fixed = TRUE)) {
    v <- v / 10^d
  }
  if (!is.finite(v)) {
    return(list(v = NA_real_, ok = FALSE))
  }
  list(v = v, ok = TRUE)
}

read_comma_num <- function(s, d, swap = FALSE, pct_div = FALSE) {
  t <- strip_both(s)
  if (!nzchar(t) || t == ".") {
    return(list(v = NA_real_, ok = TRUE))
  }
  if (swap) {
    t <- chartr(",.", ".,", t)
  }
  neg <- startsWith(t, "(") && endsWith(t, ")")
  if (neg) {
    t <- substr(t, 2L, nchar(t) - 1L)
  }
  # COMMA/DOLLAR ignore a percent sign (PERCENT divides by 100)
  pct <- pct_div && grepl("%", t, fixed = TRUE)
  t <- gsub("[,$% ]", "", t)
  if (endsWith(t, "-") && !startsWith(t, "-")) {
    t <- paste0("-", substr(t, 1L, nchar(t) - 1L))
  }
  r <- read_std_num(t, d)
  if (r$ok && !is.na(r$v)) {
    if (neg) {
      r$v <- -r$v
    }
    if (pct) r$v <- r$v / 100
  }
  r
}

month_num <- function(s) match(toupper(s), month_abb)

valid_ymd <- function(y, m, d) {
  if (any(is.na(c(y, m, d)))) {
    return(NA_real_)
  }
  if (m < 1 || m > 12 || d < 1 || d > 31 || y < 1582 || y > 20000) {
    return(NA_real_)
  }
  out <- from_ymd(y, m, d)
  if (is.na(out) || fn_layer_impl[["day"]](out) != d) {
    return(NA_real_)
  }
  out
}

expand_year <- function(y, digits) if (digits <= 2) (if (y < 40) 2000 + y else 1900 + y) else y

read_date9 <- function(t) {
  m <- regmatches(t, regexec("^([0-9]{1,2})[-/ .]?([A-Za-z]{3})[-/ .]?([0-9]{2}|[0-9]{4})$", t))[[
    1
  ]]
  if (length(m) == 0) {
    return(NA_real_)
  }
  valid_ymd(expand_year(as.numeric(m[4]), nchar(m[4])), month_num(m[3]), as.numeric(m[2]))
}

# Three numeric date parts in a given order ("ymd", "mdy", "dmy").
read_date3 <- function(t, order) {
  if (grepl("^[0-9]+$", t)) {
    n <- nchar(t)
    pos <- switch(
      order,
      ymd = if (n == 8) {
        list(c(1, 4), c(5, 6), c(7, 8))
      } else if (n == 6) {
        list(c(1, 2), c(3, 4), c(5, 6))
      } else {
        NULL
      },
      mdy = ,
      dmy = if (n == 8) {
        list(c(1, 2), c(3, 4), c(5, 8))
      } else if (n == 6) {
        list(c(1, 2), c(3, 4), c(5, 6))
      } else {
        NULL
      }
    )
    if (is.null(pos)) {
      return(NA_real_)
    }
    parts <- vapply(pos, function(p) substr(t, p[1], p[2]), "")
  } else {
    m <- regmatches(
      t,
      regexec("^([0-9]{1,4})[^0-9A-Za-z]+([0-9]{1,2}|[A-Za-z]{3})[^0-9A-Za-z]+([0-9]{1,4})$", t)
    )[[1]]
    if (length(m) == 0) {
      return(NA_real_)
    }
    parts <- m[2:4]
  }
  num <- function(s) if (grepl("^[A-Za-z]{3}$", s)) month_num(s) else as.numeric(s)
  yi <- switch(order, ymd = 1L, 3L)
  mi <- switch(order, ymd = 2L, mdy = 1L, dmy = 2L)
  di <- switch(order, ymd = 3L, mdy = 2L, dmy = 1L)
  # one- and two-digit years use the YEARCUTOFF window ('3/15/2' read with MMDDYY6. is 2002)
  if (!nchar(parts[yi]) %in% c(1L, 2L, 4L)) {
    return(NA_real_)
  }
  valid_ymd(expand_year(as.numeric(parts[yi]), nchar(parts[yi])), num(parts[mi]), num(parts[di]))
}

read_time <- function(t) {
  t <- toupper(t)
  ampm <- ""
  if (grepl("(AM|PM)$", t)) {
    ampm <- substring(t, nchar(t) - 1L)
    t <- trimws(substr(t, 1L, nchar(t) - 2L))
  }
  m <- regmatches(t, regexec("^([0-9]{1,2})[:.]([0-9]{1,2})([:.]([0-9]{1,2}(\\.[0-9]*)?))?$", t))[[
    1
  ]]
  if (length(m) == 0) {
    if (grepl("^[0-9]{1,2}$", t)) {
      m <- c(t, t, "0", "", "")
    } else {
      return(NA_real_)
    }
  }
  h <- as.numeric(m[2])
  mi <- as.numeric(m[3])
  s <- if (nzchar(m[5])) as.numeric(m[5]) else 0
  if (mi > 59 || s >= 60) {
    return(NA_real_)
  }
  if (ampm == "PM" && h < 12) {
    h <- h + 12
  }
  if (ampm == "AM" && h == 12) {
    h <- 0
  }
  h * 3600 + mi * 60 + s
}

read_iso_dt <- function(t) {
  m <- regmatches(
    t,
    regexec(
      "^([0-9]{4})-([0-9]{2})-([0-9]{2})[T ]([0-9]{2}):([0-9]{2})(:([0-9]{2}(\\.[0-9]*)?))?$",
      t
    )
  )[[1]]
  if (length(m) == 0) {
    return(NA_real_)
  }
  dd <- valid_ymd(as.numeric(m[2]), as.numeric(m[3]), as.numeric(m[4]))
  s <- if (nzchar(m[8])) as.numeric(m[8]) else 0
  h <- as.numeric(m[5])
  mi <- as.numeric(m[6])
  if (h > 24 || mi > 59 || s >= 60) {
    return(NA_real_)
  }
  dd * 86400 + h * 3600 + mi * 60 + s
}

read_datetime <- function(t) {
  m <- regmatches(
    t,
    regexec("^([0-9]{1,2}[-/ ]?[A-Za-z]{3}[-/ ]?([0-9]{4}|[0-9]{2}))(([: ]|:[ ]*)(.*))?$", t)
  )[[1]]
  if (length(m) == 0) {
    return(NA_real_)
  }
  dd <- read_date9(gsub("[-/ ]", "", m[2]))
  tm <- if (nzchar(m[6])) read_time(trimws(m[6])) else 0
  dd * 86400 + tm
}

read_anydate <- function(t) {
  for (f in list(
    function(s) read_date9(s),
    function(s) {
      if (grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", s)) read_date3(s, "ymd") else NA_real_
    },
    function(s) {
      v <- read_iso_dt(s)
      if (is.na(v)) NA_real_ else floor(v / 86400)
    },
    function(s) {
      v <- read_datetime(s)
      if (is.na(v) || !grepl(":", s, fixed = TRUE)) NA_real_ else floor(v / 86400)
    },
    function(s) {
      if (grepl("^[0-9]{8}$", s) && as.numeric(substr(s, 1, 4)) > 1581) {
        read_date3(s, "ymd")
      } else {
        NA_real_
      }
    },
    function(s) {
      # Julian yyyyddd (2012024 is 24 January 2012)
      if (!grepl("^[0-9]{7}$", s)) {
        return(NA_real_)
      }
      y <- as.numeric(substr(s, 1, 4))
      dd <- as.numeric(substr(s, 5, 7))
      if (
        y < 1582 ||
          dd < 1 ||
          dd > (if (y %% 4 == 0 && (y %% 100 != 0 || y %% 400 == 0)) 366 else 365)
      ) {
        return(NA_real_)
      }
      valid_ymd(y, 1, 1) + dd - 1
    },
    function(s) {
      if (grepl("^[0-9]{4}[^0-9][0-9]{1,2}[^0-9][0-9]{1,2}$", s)) read_date3(s, "ymd") else NA_real_
    },
    function(s) read_date3(s, "mdy"),
    function(s) read_date3(s, "dmy"),
    function(s) {
      m <- regmatches(s, regexec("^([A-Za-z]{3})[-/ ]?([0-9]{4}|[0-9]{2})$", s))[[1]]
      if (length(m) == 0) {
        NA_real_
      } else {
        valid_ymd(expand_year(as.numeric(m[3]), nchar(m[3])), month_num(m[2]), 1)
      }
    },
    function(s) {
      m <- regmatches(s, regexec("^([0-9]{4})-([0-9]{2})$", s))[[1]]
      if (length(m) == 0) NA_real_ else valid_ymd(as.numeric(m[2]), as.numeric(m[3]), 1)
    }
  )) {
    v <- f(t)
    if (!is.na(v)) return(v)
  }
  NA_real_
}

# Read one field with a numeric informat; returns list(v, ok).
# HEXw. informat: w = 16 reads the IEEE 754 bit pattern of a double (real
# binary); w < 16 reads a positive integer (fixed-point binary).  Invalid
# digits are invalid data (NOTE + _ERROR_), never a silent missing value.
read_hex_num <- function(t, w) {
  if (!grepl("^[0-9A-Fa-f]+$", t)) {
    return(list(v = NA_real_, ok = FALSE))
  }
  if (identical(as.integer(w), 16L)) {
    if (nchar(t) != 16L) {
      abort_unsupported("HEX16. informat with fewer than 16 hexadecimal digits")
    }
    b <- as.raw(strtoi(substring(t, seq(1L, 15L, 2L), seq(2L, 16L, 2L)), 16L))
    v <- readBin(b, "double", size = 8L, endian = "big")
    # NaN / infinity bit patterns are not SAS values
    if (!is.finite(v)) {
      return(list(v = NA_real_, ok = FALSE))
    }
    return(list(v = v, ok = TRUE))
  }
  if (nchar(t) > 13L) {
    abort_unsupported(paste0("HEX", w, ". informat with more than 13 hexadecimal digits"))
  }
  digits <- strtoi(strsplit(t, "")[[1]], 16L)
  list(v = Reduce(function(a, b) a * 16 + b, digits, 0), ok = TRUE)
}

read_num_field <- function(s, fmt) {
  nm <- if (fmt$name %in% c("", "f", "best", "bestd")) "w" else fmt$name
  # NLNUM in the English locale: thousands separators are ignored
  if (nm == "nlnum") {
    nm <- "w"
    s <- gsub(",", "", s, fixed = TRUE)
  }
  d <- fmt$d
  t <- strip_both(s)
  if (nm == "bz" && nzchar(s) && !nzchar(t)) {
    return(list(v = 0, ok = TRUE))
  }
  if (!nzchar(t) || t == ".") {
    return(list(v = NA_real_, ok = TRUE))
  }
  if (nm == "w") {
    return(read_std_num(s, d))
  }
  if (nm == "bz") {
    return(read_std_num(gsub(" ", "0", s), d))
  }
  if (nm == "hex") {
    return(read_hex_num(t, fmt$w))
  }
  if (nm == "trailsgn" && grepl("\\+$", t)) {
    return(read_comma_num(sub("\\+\\s*$", "", s), d))
  }
  if (nm %in% c("comma", "dollar", "trailsgn")) {
    return(read_comma_num(s, d))
  }
  if (nm %in% c("commax", "dollarx")) {
    return(read_comma_num(s, d, swap = TRUE))
  }
  if (nm == "percent") {
    r <- read_comma_num(s, d, pct_div = TRUE)
    if (r$ok && !is.na(r$v) && !grepl("%", t, fixed = TRUE)) {
      r$v <- r$v
    }
    return(r)
  }
  if (nm == "e") {
    return(read_std_num(s, d))
  }
  base <- nm
  if (substr(nm, 1L, nchar(nm) - 1L) %in% c("yymmdd", "mmddyy", "ddmmyy")) {
    base <- substr(nm, 1L, nchar(nm) - 1L)
  }
  v <- switch(
    base,
    date = read_date9(t),
    yymmdd = read_date3(t, "ymd"),
    mmddyy = read_date3(t, "mdy"),
    ddmmyy = read_date3(t, "dmy"),
    e8601da = ,
    is8601da = if (grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", t)) read_date3(t, "ymd") else NA_real_,
    b8601da = if (grepl("^[0-9]{8}$|^[0-9]{4}-[0-9]{2}-[0-9]{2}$", t)) {
      read_date3(t, "ymd")
    } else {
      NA_real_
    },
    e8601dt = ,
    is8601dt = read_iso_dt(t),
    datetime = read_datetime(t),
    time = {
      # a leading minus sign is allowed; digits alone (no separator) are invalid
      neg <- startsWith(t, "-")
      tt <- if (neg) substring(t, 2L) else t
      if (grepl("^[0-9]+$", tt)) {
        NA_real_
      } else {
        v <- read_time(tt)
        if (neg) -v else v
      }
    },
    e8601tm = ,
    is8601tm = {
      v <- read_time(t)
      if (!is.na(v) && v >= 86400) {
        abort_unsupported("E8601TM informat with hours above 23")
      }
      v
    },
    hhmmss = {
      if (grepl("^[0-9]+$", t)) {
        if (nchar(t) %% 2 == 1) {
          t <- paste0("0", t)
        }
        parts <- as.numeric(substring(t, seq(1, nchar(t), 2), seq(2, nchar(t), 2)))
        parts <- c(parts, 0, 0)[1:3]
        if (nchar(t) > 6 || parts[2] > 59 || parts[3] > 59) {
          NA_real_
        } else {
          sum(parts * c(3600, 60, 1))
        }
      } else {
        v <- read_time(t)
        if (is.na(v)) NA_real_ else floor(v)
      }
    },
    monyy = {
      m <- regmatches(t, regexec("^([A-Za-z]{3})[-/ ]?([0-9]{4}|[0-9]{2})$", t))[[1]]
      if (length(m) == 0) {
        NA_real_
      } else {
        valid_ymd(expand_year(as.numeric(m[3]), nchar(m[3])), month_num(m[2]), 1)
      }
    },
    yymmn = {
      if (grepl("^[0-9]{6}$", t)) {
        valid_ymd(as.numeric(substr(t, 1, 4)), as.numeric(substr(t, 5, 6)), 1)
      } else if (grepl("^[0-9]{4}$", t)) {
        valid_ymd(expand_year(as.numeric(substr(t, 1, 2)), 2), as.numeric(substr(t, 3, 4)), 1)
      } else {
        NA_real_
      }
    },
    yyq = {
      m <- regmatches(t, regexec("^([0-9]{2}|[0-9]{4})[Qq]([1-4])$", t))[[1]]
      if (length(m) == 0) {
        NA_real_
      } else {
        valid_ymd(expand_year(as.numeric(m[2]), nchar(m[2])), (as.numeric(m[3]) - 1) * 3 + 1, 1)
      }
    },
    julian = {
      if (grepl("^[0-9]{5}$|^[0-9]{7}$", t)) {
        yd <- nchar(t) - 3L
        y <- expand_year(as.numeric(substr(t, 1, yd)), yd)
        dd <- as.numeric(substring(t, yd + 1L))
        st <- valid_ymd(y, 1, 1)
        if (dd < 1 || dd > 366 || fn_layer_impl[["year"]](st + dd - 1) != y) {
          NA_real_
        } else {
          st + dd - 1
        }
      } else {
        NA_real_
      }
    },
    anydtdte = read_anydate(t),
    anydtdtm = {
      # a time alone is a datetime on 1 January 1960
      if (grepl("^[0-9]{1,2}:[0-9]{2}(:[0-9]{2}(\\.[0-9]*)?)?$", t)) {
        return(list(v = read_time(t), ok = TRUE))
      }
      v <- read_iso_dt(t)
      if (is.na(v)) {
        v <- read_datetime(t)
      }
      if (is.na(v)) {
        dd <- read_anydate(t)
        v <- if (is.na(dd)) NA_real_ else dd * 86400
      }
      v
    },
    anydttme = {
      v <- read_time(t)
      if (is.na(v)) {
        # a datetime: its time part
        dtv <- read_datetime(t)
        if (!is.na(dtv)) v <- dtv - floor(dtv / 86400) * 86400
      }
      v
    },
    abort_unsupported(paste0("informat ", fmt$text))
  )
  list(v = v, ok = !is.na(v))
}

read_char_field <- function(s, fmt, keep_lead = FALSE) {
  out <- switch(
    fmt$name,
    char = s,
    upcase = toupper(s),
    hex = read_hex_field(s, fmt),
    quote = {
      t <- strip_both(s)
      if (
        nchar(t) >= 2 &&
          substr(t, 1, 1) %in% c("'", "\"") &&
          substring(t, nchar(t)) == substr(t, 1, 1)
      ) {
        q <- substr(t, 1, 1)
        # doubled quotation marks inside become single ones
        t <- gsub(paste0(q, q), q, substr(t, 2L, nchar(t) - 1L), fixed = TRUE)
      }
      t
    },
    {
      t <- if (keep_lead) s else sub("^ +", "", s)
      if (strip_both(t) == ".") "" else t
    }
  )
  out
}

# $HEXw.: two hex digits per byte, so w gives w/2 bytes of output; an odd
# number of digits is completed with 0.  A non-hex field is invalid data: the
# INPUT function gives a blank, _ERROR_ and "Invalid argument to function
# INPUT" without the mathematical-operations NOTE.  list(v, ok).
hex_field <- function(s, fmt) {
  w <- fmt$w
  if (is.na(w)) {
    w <- nchar(strip_both(s))
  }
  t <- substr(sub("^ +", "", s), 1L, w)
  if (nchar(t) %% 2L == 1L) {
    t <- paste0(t, "0")
  }
  if (!grepl("^[0-9A-Fa-f]*$", t)) {
    return(list(v = "", ok = FALSE))
  }
  if (!nzchar(t)) {
    return(list(v = "", ok = TRUE))
  }
  hi <- strtoi(substring(t, seq(1L, nchar(t), by = 2L), seq(2L, nchar(t), by = 2L)), 16L)
  list(v = rawToChar(as.raw(hi)), ok = TRUE)
}

# the INPUT statement: invalid $HEX data is not supported there (only in the
# INPUT function), so it fails loud
read_hex_field <- function(s, fmt) {
  r <- hex_field(s, fmt)
  if (!r$ok) {
    abort_unsupported("invalid data for the $HEX informat in an INPUT statement (not supported)")
  }
  r$v
}

apply_user_invalue <- function(s, uf) {
  t <- strip_both(s)
  if (isTRUE(uf$upcase)) {
    t <- toupper(t)
  }
  e <- NULL
  for (en in uf$entries) {
    if (isTRUE(en$other)) {
      next
    }
    if (en$num_key) {
      r <- read_std_num(t, NA_integer_)
      if (!r$ok || is.na(r$v)) {
        next
      }
      v <- r$v
      lo_ok <- isTRUE(en$lo_low) || (if (en$lo_excl) v > en[["lo"]] else v >= en[["lo"]])
      hi_ok <- isTRUE(en$hi_high) || (if (en$hi_excl) v < en[["hi"]] else v <= en[["hi"]])
      if (lo_ok && hi_ok) {
        e <- en
        break
      }
    } else if (is.null(en[["hi"]])) {
      if (identical(sas_rt_rtrim(en[["lo"]]), t)) {
        e <- en
        break
      }
    } else if (
      chr_cmp(t, sas_rt_rtrim(en[["lo"]])) >= 0 && chr_cmp(t, sas_rt_rtrim(en[["hi"]])) <= 0
    ) {
      e <- en
      break
    }
  }
  if (is.null(e)) {
    for (en in uf$entries) {
      if (isTRUE(en$other)) e <- en
    }
  }
  if (is.null(e) || identical(e$action, "_same_")) {
    if (uf$char) {
      return(list(v = t, ok = TRUE))
    }
    return(read_std_num(t, NA_integer_))
  }
  if (identical(e$action, "_error_")) {
    return(list(v = if (uf$char) "" else NA_real_, ok = FALSE))
  }
  if (!is.null(e$value_miss)) {
    return(list(v = sas_missing(e$value_miss), ok = TRUE))
  }
  list(v = e$value, ok = TRUE)
}

#' Read text with an informat (one value)
#' @return list(v, ok): the value and FALSE when the data are invalid.
#' @keywords internal
sas_informat_read <- function(s, fmt, keep_lead = FALSE) {
  uf <- user_fmt(fmt$name, fmt$char, "invalue")
  if (!is.null(uf)) {
    return(apply_user_invalue(s, uf))
  }
  if (fmt$char && fmt$name == "hex") {
    return(hex_field(s, fmt))
  }
  if (fmt$char) {
    return(list(v = read_char_field(s, fmt, keep_lead), ok = TRUE))
  }
  read_num_field(s, fmt)
}

# read_std_num() for many fields (none missing): list(v, ok) of vectors.
read_std_num_vec <- function(s, d) {
  t <- strip_both(s)
  n <- length(t)
  v <- rep(NA_real_, n)
  ok <- rep(TRUE, n)
  blank <- !nzchar(t) | t == "."
  sm <- which(
    !blank &
      nchar(t) == 2L &
      substr(t, 1L, 1L) == "." &
      grepl("^[A-Za-z_]$", substr(t, 2L, 2L))
  )
  v[sm] <- sas_missing_vec(t[sm])
  rest <- which(!blank)
  rest <- rest[!rest %in% sm]
  num <- grepl(std_num_re, t[rest])
  ok[rest[!num]] <- FALSE
  j <- rest[num]
  x <- as.numeric(chartr("dD", "ee", t[j]))
  # implied decimals also apply to E notation without a decimal point
  if (!is.na(d) && d > 0) {
    nodot <- !grepl(".", t[j], fixed = TRUE)
    x[nodot] <- x[nodot] / 10^d
  }
  fin <- is.finite(x)
  v[j[fin]] <- x[fin]
  ok[j[!fin]] <- FALSE
  list(v = v, ok = ok)
}
# INPUT() reading all fields at once --------------------------------------------
#
# The vectorised counterpart of sas_informat_read() for the INPUT function
# (the INPUT statement keeps the field-by-field readers): every reader takes a
# character vector and returns list(v, ok, cond) with `cond` a list holding,
# per field, NULL or the condition the field-by-field reader signalled (fail
# loud, or an R error for a missing value given in R); the caller signals the
# condition of the first such field.

# Captured groups of a regular expression for all values: a character matrix
# (one column per group, "" for a group that did not take part, NA rows for
# values that do not match).  `pat` is a POSIX pattern of the field-by-field
# readers anchored with ^ and $; PCRE needs \z for its end and (?s) for '.'.
re_caps <- function(x, pat) {
  pcre <- paste0("(?s)", sub("\\$$", "\\\\z", pat))
  m <- regexpr(pcre, x, perl = TRUE)
  st <- attr(m, "capture.start")
  ln <- attr(m, "capture.length")
  out <- matrix(NA_character_, length(x), ncol(st))
  hit <- which(m > 0L)
  if (length(hit)) {
    for (j in seq_len(ncol(st))) {
      out[hit, j] <- ifelse(
        st[hit, j] > 0L,
        substring(x[hit], st[hit, j], st[hit, j] + ln[hit, j] - 1L),
        ""
      )
    }
  }
  out
}

# expand_year() for vectors: one- and two-digit years use the YEARCUTOFF
# window (1940-2039); `digits` is recycled to the years (one number of digits
# for all of them is allowed).
expand_year_vec <- function(y, digits) {
  digits <- rep_len(digits, length(y))
  ifelse(digits <= 2, ifelse(y < 40, 2000 + y, 1900 + y), y)
}

valid_ymd_vec <- function(y, m, d) {
  out <- rep(NA_real_, max(length(y), length(m), length(d)))
  y <- rep_len(y, length(out))
  m <- rep_len(m, length(out))
  d <- rep_len(d, length(out))
  ok <- !is.na(y) & !is.na(m) & !is.na(d)
  ok[ok] <- !(m[ok] < 1 | m[ok] > 12 | d[ok] < 1 | d[ok] > 31 | y[ok] < 1582 | y[ok] > 20000)
  i <- which(ok)
  v <- from_ymd(y[i], m[i], d[i])
  good <- !is.na(v) & fn_layer_impl[["day"]](v) == d[i]
  good[is.na(good)] <- FALSE
  out[i[good]] <- v[good]
  out
}

read_date9_vec <- function(t) {
  m <- re_caps(t, "^([0-9]{1,2})[-/ .]?([A-Za-z]{3})[-/ .]?([0-9]{2}|[0-9]{4})$")
  valid_ymd_vec(
    expand_year_vec(as.numeric(m[, 3]), nchar(m[, 3])),
    month_num(m[, 2]),
    as.numeric(m[, 1])
  )
}

read_date3_vec <- function(t, order) {
  n <- length(t)
  parts <- matrix(NA_character_, n, 3L)
  dig <- grepl("^[0-9]+$", t)
  len <- nchar(t)
  p8 <- dig & len == 8L
  p6 <- dig & len == 6L
  if (order == "ymd") {
    parts[p8, ] <- cbind(substr(t[p8], 1, 4), substr(t[p8], 5, 6), substr(t[p8], 7, 8))
  } else {
    parts[p8, ] <- cbind(substr(t[p8], 1, 2), substr(t[p8], 3, 4), substr(t[p8], 5, 8))
  }
  parts[p6, ] <- cbind(substr(t[p6], 1, 2), substr(t[p6], 3, 4), substr(t[p6], 5, 6))
  oth <- which(!dig)
  if (length(oth)) {
    parts[oth, ] <- re_caps(
      t[oth],
      "^([0-9]{1,4})[^0-9A-Za-z]+([0-9]{1,2}|[A-Za-z]{3})[^0-9A-Za-z]+([0-9]{1,4})$"
    )
  }
  num <- function(s) {
    out <- suppressWarnings(as.numeric(s))
    mon <- grepl("^[A-Za-z]{3}$", s)
    out[mon] <- month_num(s[mon])
    out
  }
  yi <- switch(order, ymd = 1L, 3L)
  mi <- switch(order, ymd = 2L, mdy = 1L, dmy = 2L)
  di <- switch(order, ymd = 3L, mdy = 2L, dmy = 1L)
  py <- parts[, yi]
  out <- valid_ymd_vec(
    expand_year_vec(as.numeric(py), nchar(py)),
    num(parts[, mi]),
    num(parts[, di])
  )
  out[!nchar(py) %in% c(1L, 2L, 4L)] <- NA_real_
  out
}

read_time_vec <- function(t) {
  t <- toupper(t)
  ampm <- ifelse(grepl("(AM|PM)$", t), substring(t, nchar(t) - 1L), "")
  ap <- nzchar(ampm)
  t[ap] <- trimws(substr(t[ap], 1L, nchar(t[ap]) - 2L))
  m <- re_caps(t, "^([0-9]{1,2})[:.]([0-9]{1,2})([:.]([0-9]{1,2}(\\.[0-9]*)?))?$")
  hh <- is.na(m[, 1]) & grepl("^[0-9]{1,2}$", t)
  m[hh, ] <- cbind(t[hh], "0", "", "", "")
  h <- as.numeric(m[, 1])
  mi <- as.numeric(m[, 2])
  s <- ifelse(!is.na(m[, 4]) & nzchar(m[, 4]), suppressWarnings(as.numeric(m[, 4])), 0)
  out <- h * 3600 + mi * 60 + s
  h <- ifelse(ampm == "PM" & h < 12, h + 12, ifelse(ampm == "AM" & h == 12, 0, h))
  out <- h * 3600 + mi * 60 + s
  out[is.na(m[, 1]) | mi > 59 | s >= 60] <- NA_real_
  out
}

read_iso_dt_vec <- function(t) {
  m <- re_caps(
    t,
    "^([0-9]{4})-([0-9]{2})-([0-9]{2})[T ]([0-9]{2}):([0-9]{2})(:([0-9]{2}(\\.[0-9]*)?))?$"
  )
  dd <- valid_ymd_vec(as.numeric(m[, 1]), as.numeric(m[, 2]), as.numeric(m[, 3]))
  s <- ifelse(!is.na(m[, 7]) & nzchar(m[, 7]), suppressWarnings(as.numeric(m[, 7])), 0)
  h <- as.numeric(m[, 4])
  mi <- as.numeric(m[, 5])
  out <- dd * 86400 + h * 3600 + mi * 60 + s
  out[is.na(m[, 1]) | h > 24 | mi > 59 | s >= 60] <- NA_real_
  out
}

read_datetime_vec <- function(t) {
  m <- re_caps(t, "^([0-9]{1,2}[-/ ]?[A-Za-z]{3}[-/ ]?([0-9]{4}|[0-9]{2}))(([: ]|:[ ]*)(.*))?$")
  dd <- read_date9_vec(gsub("[-/ ]", "", m[, 1]))
  tm <- rep(0, length(t))
  has <- !is.na(m[, 5]) & nzchar(m[, 5])
  tm[has] <- read_time_vec(trimws(m[has, 5]))
  out <- dd * 86400 + tm
  out[is.na(m[, 1])] <- NA_real_
  out
}

read_anydate_vec <- function(t) {
  out <- read_date9_vec(t)
  try_next <- function(f) {
    i <- which(is.na(out))
    if (length(i)) out[i] <<- f(t[i])
  }
  try_next(function(s) {
    v <- rep(NA_real_, length(s))
    k <- grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", s)
    v[k] <- read_date3_vec(s[k], "ymd")
    v
  })
  try_next(function(s) floor(read_iso_dt_vec(s) / 86400))
  try_next(function(s) {
    v <- read_datetime_vec(s)
    ifelse(is.na(v) | !grepl(":", s, fixed = TRUE), NA_real_, floor(v / 86400))
  })
  try_next(function(s) {
    v <- rep(NA_real_, length(s))
    k <- grepl("^[0-9]{8}$", s)
    k[k] <- as.numeric(substr(s[k], 1, 4)) > 1581
    v[k] <- read_date3_vec(s[k], "ymd")
    v
  })
  try_next(function(s) {
    # Julian yyyyddd (2012024 is 24 January 2012)
    v <- rep(NA_real_, length(s))
    k <- which(grepl("^[0-9]{7}$", s))
    y <- as.numeric(substr(s[k], 1, 4))
    dd <- as.numeric(substr(s[k], 5, 7))
    leap <- y %% 4 == 0 & (y %% 100 != 0 | y %% 400 == 0)
    ok <- !(y < 1582 | dd < 1 | dd > ifelse(leap, 366, 365))
    v[k[ok]] <- valid_ymd_vec(y[ok], 1, 1) + dd[ok] - 1
    v
  })
  try_next(function(s) {
    v <- rep(NA_real_, length(s))
    k <- grepl("^[0-9]{4}[^0-9][0-9]{1,2}[^0-9][0-9]{1,2}$", s)
    v[k] <- read_date3_vec(s[k], "ymd")
    v
  })
  try_next(function(s) read_date3_vec(s, "mdy"))
  try_next(function(s) read_date3_vec(s, "dmy"))
  try_next(function(s) {
    m <- re_caps(s, "^([A-Za-z]{3})[-/ ]?([0-9]{4}|[0-9]{2})$")
    valid_ymd_vec(expand_year_vec(as.numeric(m[, 2]), nchar(m[, 2])), month_num(m[, 1]), 1)
  })
  try_next(function(s) {
    m <- re_caps(s, "^([0-9]{4})-([0-9]{2})$")
    valid_ymd_vec(as.numeric(m[, 1]), as.numeric(m[, 2]), 1)
  })
  out
}

read_comma_num_vec <- function(s, d, swap = FALSE, pct_div = FALSE) {
  t <- strip_both(s)
  n <- length(t)
  v <- rep(NA_real_, n)
  ok <- rep(TRUE, n)
  live <- which(!(!nzchar(t) | t == "."))
  t <- t[live]
  if (swap) {
    t <- chartr(",.", ".,", t)
  }
  neg <- startsWith(t, "(") & endsWith(t, ")")
  t[neg] <- substr(t[neg], 2L, nchar(t[neg]) - 1L)
  # COMMA/DOLLAR ignore a percent sign (PERCENT divides by 100)
  pct <- pct_div & grepl("%", t, fixed = TRUE)
  t <- gsub("[,$% ]", "", t)
  tm <- endsWith(t, "-") & !startsWith(t, "-")
  t[tm] <- paste0("-", substr(t[tm], 1L, nchar(t[tm]) - 1L))
  r <- read_std_num_vec(t, d)
  x <- r$v
  adj <- r$ok & !is.na(x)
  x[adj & neg] <- -x[adj & neg]
  x[adj & pct] <- x[adj & pct] / 100
  v[live] <- x
  ok[live] <- r$ok
  list(v = v, ok = ok)
}

read_hex_num_vec <- function(t, w) {
  n <- length(t)
  v <- rep(NA_real_, n)
  ok <- rep(FALSE, n)
  cond <- vector("list", n)
  hex <- grepl("^[0-9A-Fa-f]+$", t)
  if (identical(as.integer(w), 16L)) {
    short <- which(hex & nchar(t) != 16L)
    cond[short] <- list(unsupported_cond("HEX16. informat with fewer than 16 hexadecimal digits"))
    i <- which(hex & nchar(t) == 16L)
    if (length(i)) {
      st <- rep(seq(1L, 15L, 2L), length(i))
      b <- as.raw(strtoi(substring(rep(t[i], each = 8L), st, st + 1L), 16L))
      x <- readBin(b, "double", n = length(i), size = 8L, endian = "big")
      # NaN / infinity bit patterns are not SAS values
      fin <- is.finite(x)
      v[i[fin]] <- x[fin]
      ok[i[fin]] <- TRUE
    }
    return(list(v = v, ok = ok, cond = cond))
  }
  long <- which(hex & nchar(t) > 13L)
  cond[long] <- list(unsupported_cond(paste0(
    "HEX",
    w,
    ". informat with more than 13 hexadecimal digits"
  )))
  i <- which(hex & nchar(t) <= 13L)
  x <- numeric(length(i))
  len <- nchar(t[i])
  for (j in seq_len(13L)) {
    k <- len >= j
    x[k] <- x[k] * 16 + strtoi(substr(t[i][k], j, j), 16L)
  }
  v[i] <- x
  ok[i] <- TRUE
  list(v = v, ok = ok, cond = cond)
}

read_num_field_vec <- function(s, fmt) {
  n <- length(s)
  cond <- vector("list", n)
  nm <- if (fmt$name %in% c("", "f", "best", "bestd")) "w" else fmt$name
  # NLNUM in the English locale: thousands separators are ignored
  if (nm == "nlnum") {
    nm <- "w"
    s <- gsub(",", "", s, fixed = TRUE)
  }
  d <- fmt$d
  t <- strip_both(s)
  v <- rep(NA_real_, n)
  ok <- rep(TRUE, n)
  # a missing value (from R code): the field-by-field reader stopped on it
  cond[is.na(t)] <- list(simpleError("missing value where TRUE/FALSE needed"))
  bz0 <- nm == "bz" & !is.na(t) & nzchar(s) & !nzchar(t)
  v[bz0] <- 0
  live <- which(!is.na(t) & !bz0 & !(!nzchar(t) | t == "."))
  if (!length(live)) {
    return(list(v = v, ok = ok, cond = cond))
  }
  sl <- s[live]
  tl <- t[live]
  put <- function(r) {
    v[live] <<- r$v
    ok[live] <<- r$ok
    if (!is.null(r$cond)) cond[live] <<- r$cond
  }
  if (nm %in% c("w", "e")) {
    put(read_std_num_vec(sl, d))
  } else if (nm == "bz") {
    put(read_std_num_vec(gsub(" ", "0", sl), d))
  } else if (nm == "hex") {
    put(read_hex_num_vec(tl, fmt$w))
  } else if (nm %in% c("comma", "dollar", "trailsgn", "commax", "dollarx", "percent")) {
    if (nm == "trailsgn") {
      plus <- grepl("\\+$", tl)
      sl[plus] <- sub("\\+\\s*$", "", sl[plus])
    }
    put(read_comma_num_vec(
      sl,
      d,
      swap = nm %in% c("commax", "dollarx"),
      pct_div = nm == "percent"
    ))
  } else {
    base <- nm
    if (substr(nm, 1L, nchar(nm) - 1L) %in% c("yymmdd", "mmddyy", "ddmmyy")) {
      base <- substr(nm, 1L, nchar(nm) - 1L)
    }
    x <- rep(NA_real_, length(tl))
    xok <- NULL
    xcond <- vector("list", length(tl))
    switch(
      base,
      date = {
        x <- read_date9_vec(tl)
      },
      yymmdd = {
        x <- read_date3_vec(tl, "ymd")
      },
      mmddyy = {
        x <- read_date3_vec(tl, "mdy")
      },
      ddmmyy = {
        x <- read_date3_vec(tl, "dmy")
      },
      e8601da = ,
      is8601da = {
        k <- grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", tl)
        x[k] <- read_date3_vec(tl[k], "ymd")
      },
      b8601da = {
        k <- grepl("^[0-9]{8}$|^[0-9]{4}-[0-9]{2}-[0-9]{2}$", tl)
        x[k] <- read_date3_vec(tl[k], "ymd")
      },
      e8601dt = ,
      is8601dt = {
        x <- read_iso_dt_vec(tl)
      },
      datetime = {
        x <- read_datetime_vec(tl)
      },
      time = {
        # a leading minus sign is allowed; digits alone (no separator) are invalid
        neg <- startsWith(tl, "-")
        tt <- ifelse(neg, substring(tl, 2L), tl)
        x <- read_time_vec(tt)
        x[neg] <- -x[neg]
        x[grepl("^[0-9]+$", tt)] <- NA_real_
      },
      e8601tm = ,
      is8601tm = {
        x <- read_time_vec(tl)
        hi <- which(!is.na(x) & x >= 86400)
        xcond[hi] <- list(unsupported_cond("E8601TM informat with hours above 23"))
      },
      hhmmss = {
        dg <- grepl("^[0-9]+$", tl)
        t2 <- tl[dg]
        t2 <- ifelse(nchar(t2) %% 2 == 1, paste0("0", t2), t2)
        len <- nchar(t2)
        p1 <- as.numeric(substr(t2, 1, 2))
        p2 <- ifelse(len >= 4L, as.numeric(substr(t2, 3, 4)), 0)
        p3 <- ifelse(len >= 6L, as.numeric(substr(t2, 5, 6)), 0)
        x[dg] <- ifelse(len > 6L | p2 > 59 | p3 > 59, NA_real_, p1 * 3600 + p2 * 60 + p3)
        x[!dg] <- floor(read_time_vec(tl[!dg]))
      },
      monyy = {
        m <- re_caps(tl, "^([A-Za-z]{3})[-/ ]?([0-9]{4}|[0-9]{2})$")
        x <- valid_ymd_vec(expand_year_vec(as.numeric(m[, 2]), nchar(m[, 2])), month_num(m[, 1]), 1)
      },
      yymmn = {
        k6 <- grepl("^[0-9]{6}$", tl)
        k4 <- grepl("^[0-9]{4}$", tl)
        x[k6] <- valid_ymd_vec(
          as.numeric(substr(tl[k6], 1, 4)),
          as.numeric(substr(tl[k6], 5, 6)),
          1
        )
        x[k4] <- valid_ymd_vec(
          expand_year_vec(as.numeric(substr(tl[k4], 1, 2)), 2),
          as.numeric(substr(tl[k4], 3, 4)),
          1
        )
      },
      yyq = {
        m <- re_caps(tl, "^([0-9]{2}|[0-9]{4})[Qq]([1-4])$")
        x <- valid_ymd_vec(
          expand_year_vec(as.numeric(m[, 1]), nchar(m[, 1])),
          (as.numeric(m[, 2]) - 1) * 3 + 1,
          1
        )
      },
      julian = {
        k <- which(grepl("^[0-9]{5}$|^[0-9]{7}$", tl))
        yd <- nchar(tl[k]) - 3L
        y <- expand_year_vec(as.numeric(substr(tl[k], 1, yd)), yd)
        dd <- as.numeric(substring(tl[k], yd + 1L))
        st <- valid_ymd_vec(y, 1, 1)
        good <- !(dd < 1 | dd > 366 | fn_layer_impl[["year"]](st + dd - 1) != y)
        x[k[good %in% TRUE]] <- st[good %in% TRUE] + dd[good %in% TRUE] - 1
        # a missing start year: the field-by-field reader stopped on it
        xcond[k[is.na(good)]] <- list(simpleError("missing value where TRUE/FALSE needed"))
      },
      anydtdte = {
        x <- read_anydate_vec(tl)
      },
      anydtdtm = {
        # a time alone is a datetime on 1 January 1960
        tonly <- grepl("^[0-9]{1,2}:[0-9]{2}(:[0-9]{2}(\\.[0-9]*)?)?$", tl)
        x[tonly] <- read_time_vec(tl[tonly])
        r <- which(!tonly)
        y <- read_iso_dt_vec(tl[r])
        k <- is.na(y)
        y[k] <- read_datetime_vec(tl[r][k])
        k <- is.na(y)
        dd <- read_anydate_vec(tl[r][k])
        y[k] <- ifelse(is.na(dd), NA_real_, dd * 86400)
        x[r] <- y
        xok <- !is.na(x) | tonly
      },
      anydttme = {
        x <- read_time_vec(tl)
        k <- which(is.na(x))
        dtv <- read_datetime_vec(tl[k])
        x[k] <- ifelse(is.na(dtv), NA_real_, dtv - floor(dtv / 86400) * 86400)
      },
      {
        xcond[] <- list(unsupported_cond(paste0("informat ", fmt$text)))
      }
    )
    put(list(v = x, ok = xok %||% !is.na(x), cond = xcond))
  }
  list(v = v, ok = ok, cond = cond)
}

read_char_field_vec <- function(s, fmt, keep_lead = FALSE) {
  n <- length(s)
  cond <- vector("list", n)
  out <- switch(
    fmt$name,
    char = s,
    upcase = toupper(s),
    quote = {
      t <- strip_both(s)
      q1 <- substr(t, 1L, 1L)
      lit <- nchar(t) >= 2 & q1 %in% c("'", "\"") & substring(t, nchar(t)) == q1
      lit <- lit %in% TRUE
      body <- substr(t, 2L, nchar(t) - 1L)
      sq <- lit & q1 == "'"
      dq <- lit & q1 == "\""
      # doubled quotation marks inside become single ones
      t[sq] <- gsub("''", "'", body[sq], fixed = TRUE)
      t[dq] <- gsub("\"\"", "\"", body[dq], fixed = TRUE)
      t
    },
    {
      t <- if (keep_lead) s else sub("^ +", "", s)
      dot <- strip_both(t) == "."
      cond[is.na(dot)] <- list(simpleError("missing value where TRUE/FALSE needed"))
      t[dot %in% TRUE] <- ""
      t
    }
  )
  list(v = out, ok = rep(TRUE, n), cond = cond)
}

# $HEXw.: two hex digits per byte (hex_field()), for all fields at once.
hex_field_vec <- function(s, fmt) {
  n <- length(s)
  cond <- vector("list", n)
  w <- fmt$w
  w <- if (is.na(w)) nchar(strip_both(s)) else rep(w, n)
  t <- substr(sub("^ +", "", s), 1L, w)
  odd <- nchar(t) %% 2L == 1L
  cond[is.na(odd)] <- list(simpleError("missing value where TRUE/FALSE needed"))
  odd <- odd %in% TRUE
  t[odd] <- paste0(t[odd], "0")
  v <- character(n)
  ok <- grepl("^[0-9A-Fa-f]*$", t) & !is.na(t)
  i <- which(ok & nzchar(t))
  if (length(i)) {
    np <- nchar(t[i]) %/% 2L
    st <- sequence(np, from = 1L, by = 2L)
    row <- rep.int(seq_along(i), np)
    b <- as.raw(strtoi(substring(t[i][row], st, st + 1L), 16L))
    nul <- unique(row[b == as.raw(0L)])
    # rawToChar() accepts NUL bytes at the end only (dropped); elsewhere the
    # field-by-field reader stopped with its error
    nul_txt <- character(length(nul))
    for (q in seq_along(nul)) {
      x <- tryCatch(rawToChar(b[row == nul[q]]), error = function(e) e)
      if (is.character(x)) nul_txt[q] <- x else cond[[i[nul[q]]]] <- x
    }
    v[i[nul]] <- nul_txt
    all <- rawToChar(b[!row %in% nul])
    Encoding(all) <- "bytes"
    keep <- !seq_along(i) %in% nul
    ends <- cumsum(np[keep])
    txt <- substring(all, ends - np[keep] + 1L, ends)
    Encoding(txt) <- "unknown"
    v[i[keep]] <- txt
  }
  list(v = v, ok = ok, cond = cond)
}

# A user informat (apply_user_invalue()) for all fields: the entries in
# order, each matching the fields that no earlier entry matched.
apply_user_invalue_vec <- function(s, uf) {
  t <- strip_both(s)
  if (isTRUE(uf$upcase)) {
    t <- toupper(t)
  }
  n <- length(t)
  cond <- vector("list", n)
  hit <- rep(NA_integer_, n)
  open <- rep(TRUE, n)
  for (k in seq_along(uf$entries)) {
    en <- uf$entries[[k]]
    if (isTRUE(en$other) || !any(open)) {
      next
    }
    i <- which(open)
    if (en$num_key) {
      bad <- is.na(t[i])
      cond[i[bad]] <- list(simpleError("missing value where TRUE/FALSE needed"))
      open[i[bad]] <- FALSE
      i <- i[!bad]
      r <- read_std_num_vec(t[i], NA_integer_)
      v <- r$v
      use <- r$ok & !is.na(v)
      lo_ok <- if (isTRUE(en$lo_low)) {
        TRUE
      } else if (en$lo_excl) {
        v > en[["lo"]]
      } else {
        v >= en[["lo"]]
      }
      hi_ok <- if (isTRUE(en$hi_high)) {
        TRUE
      } else if (en$hi_excl) {
        v < en[["hi"]]
      } else {
        v <= en[["hi"]]
      }
      m <- use & (lo_ok %in% TRUE) & (hi_ok %in% TRUE)
    } else if (is.null(en[["hi"]])) {
      m <- sas_rt_rtrim(en[["lo"]]) == t[i]
      m <- m %in% TRUE
    } else {
      m <- chr_cmp(t[i], sas_rt_rtrim(en[["lo"]])) >= 0 &
        chr_cmp(t[i], sas_rt_rtrim(en[["hi"]])) <= 0
    }
    hit[i[m]] <- k
    open[i[m]] <- FALSE
  }
  other <- NULL
  for (en in uf$entries) {
    if (isTRUE(en$other)) other <- en
  }
  n_other <- which(is.na(hit))
  v <- if (uf$char) t else rep(NA_real_, n)
  ok <- rep(TRUE, n)
  apply_entry <- function(rows, e) {
    if (is.null(e) || identical(e$action, "_same_")) {
      if (!uf$char) {
        r <- read_std_num_vec(t[rows], NA_integer_)
        v[rows] <<- r$v
        ok[rows] <<- r$ok
        na <- rows[is.na(t[rows])]
        cond[na] <<- list(simpleError("missing value where TRUE/FALSE needed"))
      }
      return()
    }
    if (identical(e$action, "_error_")) {
      v[rows] <<- if (uf$char) "" else NA_real_
      ok[rows] <<- FALSE
      return()
    }
    v[rows] <<- if (!is.null(e$value_miss)) sas_missing(e$value_miss) else e$value
  }
  for (k in unique(hit[!is.na(hit)])) {
    apply_entry(which(hit %in% k), uf$entries[[k]])
  }
  if (length(n_other)) {
    apply_entry(n_other, other)
  }
  list(v = v, ok = ok, cond = cond)
}

informat_read_vec <- function(s, fmt, keep_lead = FALSE) {
  uf <- user_fmt(fmt$name, fmt$char, "invalue")
  if (!is.null(uf)) {
    return(apply_user_invalue_vec(s, uf))
  }
  if (fmt$char && fmt$name == "hex") {
    return(hex_field_vec(s, fmt))
  }
  if (fmt$char) {
    return(read_char_field_vec(s, fmt, keep_lead))
  }
  read_num_field_vec(s, fmt)
}

infmt_default_w <- function(fmt) {
  if (!is.na(fmt$w)) {
    return(fmt$w)
  }
  uf <- user_fmt(fmt$name, fmt$char, "invalue")
  if (!is.null(uf)) {
    return(uf$default_w)
  }
  nm <- if (fmt$name %in% c("", "f")) "w" else fmt$name
  if (fmt$char) {
    return(NA_integer_)
  }
  switch(
    nm,
    date = 7L,
    yymmdd = 6L,
    mmddyy = 6L,
    ddmmyy = 6L,
    datetime = 18L,
    time = 8L,
    monyy = 5L,
    e8601da = 10L,
    is8601da = 10L,
    e8601dt = 19L,
    is8601dt = 19L,
    anydtdte = 9L,
    anydtdtm = 19L,
    julian = 5L,
    comma = 1L,
    dollar = 1L,
    percent = 6L,
    12L
  )
}

# PUT() / INPUT() functions ----------------------------------------------------

#' @export
sas_f_put <- function(x, fmt, align = NULL) {
  out <- sas_format(x, fmt)
  if (is.character(x) && !fmt$char && is.null(user_fmt(fmt$name, TRUE))) {
    abort_runtime(paste0("numeric format ", fmt$text, " applied to a character value in PUT()"))
  }
  if (!is.null(align)) {
    w <- nchar(out)
    s <- strip_both(out)
    out <- switch(
      align,
      l = just_left(s, w[1]),
      r = formatC(s, width = w[1]),
      c = vapply(
        seq_along(s),
        function(i) {
          lp <- (w[i] - nchar(s[i])) %/% 2
          just_left(paste0(strrep(" ", lp), s[i]), w[i])
        },
        ""
      )
    )
  }
  out
}

#' @export
sas_f_input <- function(s, fmt, qq = "", .at = NULL) {
  # the informat as text ("date9."): its spec, as the translation writes it
  if (rlang::is_string(fmt)) {
    fmt <- sas_fmt_text(fmt)
  }
  # a numeric source is converted with BEST12. (right-aligned, leading blanks kept)
  if (is.numeric(s)) {
    s <- sas_fmt_best(s, 12L)
  }
  # the width of an informat counts bytes: values with bytes outside ASCII are not supported
  if (any(chr_wide(s), na.rm = TRUE)) {
    chr_wide_gate("input", .at[1] %||% NULL)
  }
  w <- fmt$w
  is_char <- fmt$char || isTRUE(user_fmt(fmt$name, TRUE, "invalue")$char)
  # an informat without a width reads its default width (YYMMDD. reads 6 columns)
  if (is.na(w) && is.null(user_fmt(fmt$name, fmt$char, "invalue"))) {
    w <- registry_defw("informat", fmt)
  }
  vals <- vector(if (is_char) "character" else "numeric", length(s))
  bad <- FALSE
  if (length(s)) {
    # every field cut to the informat width, then every distinct field read
    # once (reading has no side effects), all at once (informat_read_vec())
    t <- s
    cut_err <- logical(length(t))
    if (!is.na(w)) {
      nc <- nchar(t)
      cut_err <- is.na(nc)
      long <- which(nc > w)
      t[long] <- substr(t[long], 1L, w)
    }
    t <- as.character(t)
    uf <- user_fmt(fmt$name, fmt$char, "invalue")
    u <- if (is.null(uf)) unique(t) else t
    r <- informat_read_vec(u, fmt)
    idx <- match(t, u)
    # the first field that failed loud (or, given in R, was missing) stops
    # the call, as the field-by-field loop did
    stop_at <- which(cut_err | lengths(r$cond)[idx] > 0L)
    if (length(stop_at)) {
      i <- stop_at[1L]
      if (cut_err[i]) {
        stop("missing value where TRUE/FALSE needed", call. = FALSE)
      }
      stop(r$cond[[idx[i]]])
    }
    vals <- if (is_char) as.character(r$v[idx]) else as.numeric(r$v[idx])
    bad <- !all(r$ok[idx])
  }
  if (bad && qq != "??") {
    rt_error(
      if (qq == "?") NULL else paste0("NOTE: Invalid argument to function INPUT", at_text(.at), ".")
    )
    # the call is also listed in the "Mathematical operations could not be performed" NOTE
    # (not for a character informat such as $HEX)
    if (qq == "" && !is.null(.at) && !is_char) log_place("math.failed", at = .at)
  }
  if (is_char && !is.na(w)) {
    vals <- sas_rt_char(vals, w)
  }
  vals
}

# PUTN/PUTC/INPUTN/INPUTC name their format at run time: the analyzer cannot
# check it, so every distinct format is checked against the feature registry
# here (strict mode: an unsupported format fails loud; registry.R).
putn_check <- function(f, kind) {
  if (is.null(user_fmt(f$name, f$char, if (kind == "informat") "invalue" else "value"))) {
    feature_check(kind, fmt_registry_name(f), context = "runtime")
  }
  invisible(f)
}

#' @export
sas_f_putn <- function(x, fmt, w = NULL, d = NULL) {
  specs <- unique(fmt)
  for (sp in specs[!is.na(specs) & nzchar(trimws(specs))]) {
    putn_check(putn_spec(sp, w, d), "format")
  }
  if (length(specs) == 1) {
    return(sas_format(x, putn_spec(specs, w, d)))
  }
  vapply(
    seq_along(x),
    function(i) sas_format(x[i], putn_spec(rep_len(fmt, length(x))[i], w, d)),
    ""
  )
}
#' @export
sas_f_putc <- function(x, fmt, w = NULL) sas_f_putn(x, fmt, w)

putn_spec <- function(text, w, d) {
  f <- sas_fmt_text(text)
  # the optional width/decimals override the format's only when valid (else see fn_policy)
  if (!is.null(w) && !is.na(w) && w >= 1 && w < 1e300) {
    f$w <- as.integer(w)
  }
  if (!is.null(d) && !is.na(d) && d >= 0 && d < 1e300) {
    f$d <- as.integer(d)
  }
  # $ without a width is $1.
  if (f$char && !nzchar(f$name) && is.na(f$w)) {
    f$w <- 1L
  }
  f
}

#' @export
sas_f_inputn <- function(s, fmt, w = NULL, d = NULL, .at = NULL) {
  for (sp in Filter(function(t) !is.na(t) && nzchar(trimws(t)), unique(fmt))) {
    putn_check(putn_spec(sp, w, d), "informat")
  }
  # invalid data: missing result, only the mathematical-operations NOTE and _ERROR_
  out <- vapply(
    seq_along(s),
    function(i) {
      f <- putn_spec(rep_len(fmt, length(s))[i], w, d)
      v <- as.numeric(sas_f_input(s[i], f, qq = "??"))
      t <- if (is.numeric(s[i])) sas_fmt_best(s[i], 12L) else s[i]
      if (!is.na(f$w) && nchar(t) > f$w) {
        t <- substr(t, 1L, f$w)
      }
      if (!sas_informat_read(t, f)$ok) {
        note_math(.at)
      }
      v
    },
    0
  )
  out
}
#' @export
sas_f_inputc <- function(s, fmt, w = NULL) {
  for (sp in Filter(function(t) !is.na(t) && nzchar(trimws(t)), unique(fmt))) {
    f <- putn_spec(sp, w, NULL)
    f$char <- TRUE
    putn_check(f, "informat")
  }
  vapply(
    seq_along(s),
    function(i) {
      f <- putn_spec(rep_len(fmt, length(s))[i], w, NULL)
      f$char <- TRUE
      sas_rt_rtrim(sas_f_input(s[i], f))
    },
    ""
  )
}

# Dw.p over a table column: the values that are not written in the E form
# share the fewest decimals any of them takes on its own (per value: fmt_d);
# zero takes those decimals ("0" in a column of zeros); a missing value is
# "." in the column of the decimal point (PROC UNIVARIATE Basic Statistical
# Measures).
fmt_d_column <- function(v, w, p) {
  out <- rep(just_right(".", w), length(v))
  ok <- !is.na(v)
  if (!any(ok)) {
    return(out)
  }
  each <- vapply(which(ok), function(i) fmt_d(v[i], w, p), "")
  e_form <- grepl("E", each, fixed = TRUE)
  nz <- v[ok] != 0 & !e_form
  dec <- function(s) {
    s <- trimws(s)
    if (grepl(".", s, fixed = TRUE)) nchar(sub("^[^.]*\\.", "", s)) else 0L
  }
  d <- if (any(nz)) min(vapply(each[nz], dec, 1L)) else 0L
  txt <- each
  fix <- !e_form & (v[ok] != 0 | any(nz))
  txt[fix] <- vapply(
    v[ok][fix],
    function(x) {
      b <- fixed_body(x, d)
      if (identical(b, NA_character_)) {
        abort_unsupported(paste0(
          "format D",
          w,
          ".",
          p,
          " of ",
          format(x, digits = 17),
          " in a column"
        ))
      }
      just_right(paste0(if (b$neg) "-", b$s), w)
    },
    ""
  )
  out[ok] <- txt
  if (d > 0L) {
    out[!ok] <- just_right(paste0(".", strrep(" ", d)), w)
  }
  out
}
