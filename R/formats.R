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
# just_right() of each value on its own (formatC() of a vector pads every
# value to the longest one when that is wider than w)
just_right_each <- function(s, w) {
  if (is.na(w)) {
    return(s)
  }
  k <- w - nchar(s)
  k[is.na(s)] <- w - 2L
  paste0(strrep(" ", pmax(0L, k)), s)
}
# just_left() with a width per value (NA: the value as it is)
just_left_each <- function(s, w) {
  ok <- !is.na(w)
  if (any(ok)) {
    if (!isTRUE(.active$chr_bytes) && any(chr_wide(s[ok]), na.rm = TRUE)) {
      chr_wide_gate("put")
    }
    t <- substr(s[ok], 1L, w[ok])
    s[ok] <- paste0(t, strrep(" ", pmax(0L, w[ok] - nchar(t))))
  }
  s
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

# Thousands separators in the integer part of unsigned decimal texts.
add_commas <- function(s) {
  ip <- sub("\\..*$", "", s)
  rest <- substring(s, nchar(ip) + 1L)
  paste0(gsub("([0-9])(?=([0-9]{3})+$)", "\\1,", ip, perl = TRUE), rest)
}

# ASCII texts right-aligned in w columns (longer texts unchanged).
pad_left <- function(s, w) {
  k <- w - nchar(s)
  k[k < 0L] <- 0L
  paste0(strrep(" ", k), s)
}

# Listing texts padded to w columns of display width, as formatC() pads them,
# but with a control character U+0080-U+009F one column wide (formatC() and
# nchar(type = "width") give it none, and formatC() then pads nothing).
text_width <- function(s) {
  nchar(s, type = "width") + nchar(gsub("[^\u0080-\u009f]", "", s, perl = TRUE))
}
text_pad_left <- function(s, w) {
  k <- w - text_width(s)
  k[is.na(k) | k < 0L] <- 0L
  paste0(strrep(" ", k), s)
}
text_pad_right <- function(s, w) {
  k <- w - text_width(s)
  k[is.na(k) | k < 0L] <- 0L
  paste0(s, strrep(" ", k))
}

# Integers with decimal zeros beyond the supported domain whose text is
# supported (exact value, width, decimals, form): the points listed below (as
# many zeros as fit); elsewhere fail loud.
int_zeros_listed <- function(v, w, d, commas, dollar, zero, swap) {
  if (zero || swap || w != 32L) {
    return(rep(FALSE, length(v)))
  }
  v > 0 &
    ((v == 1e15 & d == 4L & commas) |
      (v %in%
        c(939586291501115008, 26745296926266265600) &
        d %in% c(15:18, 20L, 25L, 30L) &
        !commas &
        !dollar))
}

# Exact decimal digits of integer-valued finite doubles a >= 1 (m * 2^p with
# an integer m below 2^53): base-1e7 limbs multiplied by 2^p in steps of at
# most 2^20, every step exact in double precision (sprintf beyond 17
# significant digits is exact only with glibc).
exact_int_text_v <- function(a) {
  n <- length(a)
  if (n == 0L) {
    return(character())
  }
  p <- pmax(0, floor(log2(a)) - 52)
  m <- a / 2^p
  off <- m != floor(m)
  p[off] <- p[off] - 1
  m[off] <- a[off] / 2^p[off]
  nl <- max(3L, as.integer(ceiling((max(log10(a)) + 2) / 7)) + 1L)
  limbs <- c(limbs7(m, 3L), rep(list(numeric(n)), nl - 3L))
  rem <- p
  while (any(rem > 0)) {
    f <- 2^pmin(rem, 20)
    carry <- numeric(n)
    for (j in seq_len(nl)) {
      t <- limbs[[j]] * f + carry
      carry <- floor(t / 1e7)
      limbs[[j]] <- t - carry * 1e7
    }
    rem <- pmax(rem - 20, 0)
  }
  txt <- character(n)
  for (j in seq_len(nl)) {
    txt <- paste0(sprintf("%07.0f", limbs[[j]]), txt)
  }
  sub("^0+", "", txt)
}

# Fit ladder shared by w.d / Z / COMMA / DOLLAR, for a whole vector of values
# that are not missing (w and d are single numbers): for each number of
# decimals from d down to 0 try the full form, then without the leading zero,
# then without thousands separators, then without the dollar sign; then the E
# form (sci_fit_v); then asterisks.  Each step works on the values without a
# text so far; list(text, err), err the first unsupported case of each value
# (the caller fails loud with the first one in order).
fit_number_v <- function(
  v,
  w,
  d,
  commas = FALSE,
  dollar = FALSE,
  zero = FALSE,
  swap = FALSE,
  wd = FALSE
) {
  n <- length(v)
  text <- rep(NA_character_, n)
  err <- rep(NA_character_, n)
  open <- rep(TRUE, n)
  done <- function(i, s) {
    text[i] <<- s
    open[i] <<- FALSE
  }
  fail <- function(i, msg) {
    err[i] <<- msg
    open[i] <<- FALSE
  }
  pad <- function(s) {
    if (!zero) {
      return(pad_left(s, w))
    }
    neg <- startsWith(s, "-")
    body <- s
    body[neg] <- substring(s[neg], 2L)
    k <- w - nchar(s)
    k[k < 0L] <- 0L
    paste0(c("", "-")[neg + 1L], strrep("0", k), body)
  }
  fin <- is.finite(v)
  sub_ <- which(fin & v != 0 & abs(v) < sas_tiny)
  if (length(sub_)) {
    # w.d: a subnormal value is written as an unsigned zero; the other
    # formats sharing this ladder are not supported for a negative one
    if (wd) {
      v[sub_] <- 0
    } else {
      fail(
        sub_[v[sub_] < 0],
        paste0("format ", w, ".", d, " of a negative subnormal value is not supported")
      )
    }
  }
  av <- abs(v)
  neg <- v < 0
  sgn <- c("", "-")[neg + 1L]
  int <- fin & v == trunc(v)
  if (wd) {
    # w.d of an integer from 1E18 with at most 23 digits: the exact digits of
    # the double, with min(d, w - length - 1) decimal zeros; the E form when
    # the sign and the digits do not fit in w
    i <- which(open & int & av >= 1e18)
    if (length(i)) {
      ip <- exact_int_text_v(av[i])
      len <- nchar(ip) + neg[i]
      big <- nchar(ip) > 23L
      fail(
        i[big & len <= w],
        paste0("format ", w, ".", d, " of an integer of more than 23 digits is not supported")
      )
      j <- which(!big & len <= w)
      if (length(j)) {
        dd <- pmin(d, w - len[j] - 1L)
        zz <- ifelse(dd > 0L, paste0(".", strrep("0", pmax(dd, 0L))), "")
        done(i[j], pad_left(paste0(sgn[i[j]], ip[j], zz), w))
      }
      j <- which(!big & len > w)
      if (length(j)) {
        # the double nearest a power of ten is written 1E<p> (1E23 is
        # 99999999999999991611392); other values take the general E form
        ij <- i[j]
        pw <- nchar(ip[j]) - 1L + (substr(ip[j], 1L, 1L) == "9")
        one <- av[ij] == as.numeric(paste0("1e", pw))
        s <- rep(NA_character_, length(j))
        s[one] <- paste0(sgn[ij[one]], "1E", pw[one])
        k <- which(!one)
        if (length(k)) {
          r <- sci_fit_v(v[ij[k]], w)
          e <- !is.na(r$err)
          fail(ij[k[e]], r$err[e])
          s[k] <- r$text
        }
        ok <- open[ij]
        s <- s[ok]
        s[!is.na(s) & nchar(s) > w] <- NA_character_
        done(ij[ok], ifelse(is.na(s), stars(w), pad_left(s, w)))
      }
    }
  }
  # an integer beyond 2^53 / 10^d: the decimals are zeros (fewer zeros when
  # they do not fit)
  # Supported only where display_round_text is (below 1E15; 3 decimals below
  # 2^53) and at the points of int_zeros_listed(); elsewhere fail loud when a
  # fixed-point text could fit.
  if (d > 0L) {
    i <- which(open & int & av * 10^d >= 2^53 & av < 1e21)
    if (length(i)) {
      supp <- av[i] < 1e15 |
        (d <= 3L & av[i] < 2^53) |
        int_zeros_listed(v[i], w, d, commas, dollar, zero, swap)
      ip <- sprintf("%.0f", av[i])
      bad <- !supp & nchar(ip) + neg[i] <= w
      if (any(bad)) {
        fail(
          i[bad],
          paste0(
            "format ",
            w,
            ".",
            d,
            " of the integer ",
            sprintf("%.0f", v[i[bad]]),
            ": an integer of 16 or more digits with more than 3 decimals is not supported"
          )
        )
      }
      j <- which(supp)
      if (length(j)) {
        ij <- i[j]
        ip <- ip[j]
        for (dd in seq(d, 1L)) {
          for (f in c(if (commas && dd == d) "comma", "plain")) {
            s <- paste0(if (f == "comma") add_commas(ip) else ip, ".", strrep("0", dd))
            if (swap) {
              s <- chartr(",.", ".,", s)
            }
            s <- paste0(if (dollar && dd == d) "$", sgn[ij], s)
            ok <- which(open[ij] & nchar(s) <= w)
            done(ij[ok], pad_left(s[ok], w))
          }
        }
      }
    }
  }
  # the forms of one number of decimals: unsigned display texts `t` (NA: no
  # fixed-point text) of the values `i`
  form <- function(t, i, cm, dl, lead0) {
    s <- t
    ok <- !is.na(s)
    if (cm) {
      s[ok] <- add_commas(s[ok])
    }
    if (!lead0) {
      z <- ok & startsWith(s, "0.")
      s[z] <- substring(s[z], 2L)
    }
    if (swap) {
      s[ok] <- chartr(",.", ".,", s[ok])
    }
    s[ok] <- paste0(if (dl) "$", sgn[i[ok]], s[ok])
    s
  }
  forms <- list(c(commas, dollar))
  if (commas) {
    forms <- c(forms, list(c(FALSE, dollar)))
  }
  if (dollar) {
    forms <- c(forms, list(c(FALSE, FALSE)))
  }
  for (dd in seq(d, 0L)) {
    i <- which(open)
    if (!length(i)) {
      break
    }
    # the display text of each value (its rounding error, if any, is raised
    # only when the text would fit)
    r <- display_round_v(v[i], dd)
    # with fewer decimals than d the separators and the dollar sign are dropped
    for (f in if (dd == d) forms else list(c(FALSE, FALSE))) {
      for (lead0 in c(TRUE, FALSE)) {
        s <- form(r$text, i, f[1L], f[2L], lead0)
        k <- which(open[i] & !is.na(s) & nchar(s) <= w)
        if (!length(k)) {
          next
        }
        e <- !is.na(r$err[k])
        fail(i[k[e]], r$err[k[e]])
        k <- k[!e]
        done(i[k], pad(s[k]))
      }
    }
  }
  i <- which(open & fin & v != 0)
  if (length(i)) {
    # a negative value that rounds to zero and has no room for its sign is "0"
    if (w >= 1L) {
      z <- i[neg[i]]
      if (length(z)) {
        t0 <- display_round_v(v[z], 0L, edge = "up")$text
        z <- z[!is.na(t0) & t0 == "0"]
        done(z, pad(rep("0", length(z))))
      }
    }
    i <- which(open & fin & v != 0)
    if (length(i)) {
      r <- sci_fit_v(v[i], w)
      e <- !is.na(r$err)
      fail(i[e], r$err[e])
      s <- r$text
      # COMMAX/DOLLARX write the E form with a decimal comma (1,23E6)
      if (swap) {
        s <- chartr(".", ",", s)
      }
      ok <- !e & !is.na(s)
      done(i[ok], pad(s[ok]))
    }
  }
  text[open] <- stars(w)
  list(text = text, err = err)
}

# One value (callers outside the format engine).
fit_number <- function(
  v,
  w,
  d,
  commas = FALSE,
  dollar = FALSE,
  zero = FALSE,
  swap = FALSE,
  wd = FALSE
) {
  r <- fit_number_v(v, w, d, commas, dollar, zero, swap, wd)
  raise_first(r$err)
  r$text
}

# Ew.d: [-]m.ddddE+nn.  Without d the mantissa gets w - 7 decimals (sign,
# digit, point and a two-digit exponent take 7 columns); a positive value
# with no room for decimals uses the sign column for one ("5.0E-01" in E7.,
# "-5.E-01" for the negative).  More than 14 decimals are padded with zeros.
# Values that are not missing, all at once: list(text, err); one round per
# number of mantissa decimals, over the values not yet written.
fmt_e_v <- function(v, w, d) {
  n <- length(v)
  text <- rep(NA_character_, n)
  err <- rep(NA_character_, n)
  inf <- is.infinite(v)
  err[inf] <- paste0("format E", w, ". of an infinite value (not supported)")
  neg <- v < 0
  k <- rep(if (is.na(d)) w - 7L else d, n)
  if (is.na(d) && w - 7L == 0L) {
    k[!neg] <- 1L
  }
  open <- !inf
  while (any(open)) {
    for (kv in unique(k[open])) {
      i <- which(open & k == kv)
      vi <- v[i]
      # the mantissa comes from 15 significant digits (sig15); at 14 or more
      # decimals 14 significant digits are shown, padded with zeros
      kk <- max(min(kv, 13L), 0L)
      m <- rep(if (kk > 0) paste0("0.", strrep("0", kk)) else "0", length(i))
      ex <- integer(length(i))
      e <- rep(NA_character_, length(i))
      nz <- which(vi != 0)
      if (length(nz)) {
        if (kv >= 13L) {
          g <- e14_digits_v(vi[nz], kv)
          keep <- g$keep
        } else {
          g <- sci_dec_v(vi[nz], kk)
          keep <- gsub(".", "", g$mant, fixed = TRUE)
        }
        e[nz] <- g$err
        ex[nz] <- g$ex
        m[nz] <- ifelse(
          nchar(keep) > 1L,
          paste0(substr(keep, 1L, 1L), ".", substring(keep, 2L)),
          keep
        )
      }
      if (kv > 13L) {
        m <- paste0(m, strrep("0", kv - 13L))
      }
      if (kv == 0L) {
        m <- paste0(m, ".")
      }
      body <- paste0(
        c("", "-")[neg[i] + 1L],
        m,
        "E",
        c("+", "-")[(ex < 0) + 1L],
        sprintf("%02d", abs(ex))
      )
      bad <- !is.na(e)
      err[i[bad]] <- e[bad]
      fit <- !bad & nchar(body) <= w
      text[i[fit]] <- pad_left(body[fit], w)
      last <- !bad & !fit & kv <= 0L
      # a negative value with a three-digit exponent in E7.: "-1E308"
      # without the point and the exponent sign (E7. of -1E308); other
      # values fail loud
      e3 <- last & vi == -1e308
      text[i[e3]] <- pad_left(paste0("-1E", ex[e3]), w)
      e4 <- last & !e3
      err[i[e4]] <- sprintf(
        "format E%d. of %s (not supported)",
        w,
        format(vi[e4], digits = 17L)
      )
      open[i[bad | fit | last]] <- FALSE
      k[i] <- kv - 1L
    }
  }
  list(text = text, err = err)
}

fmt_e <- function(v, w, d) {
  r <- fmt_e_v(v, w, d)
  raise_first(r$err)
  r$text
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
# negative value.  Values that are not missing: list(text, err).
fmt_percent_v <- function(v, w, d) {
  if (w < 4L) {
    return(list(text = rep(stars(w), length(v)), err = rep(NA_character_, length(v))))
  }
  # the w.d rule on fl(100 |x|) (PERCENTw.d with d = 0..4, values from 2^-31
  # to 2^29)
  r <- fit_number_v(abs(v) * 100, w - 3L, d)
  num <- pad_left(trimws(r$text), w - 3L)
  text <- ifelse(v < 0, paste0("(", num, "%)"), paste0(" ", num, "% "))
  text[!is.na(r$err)] <- NA_character_
  list(text = text, err = r$err)
}

# NEGPARENw.d: a negative value in parentheses, a positive one followed by a
# blank column; with thousands separators when they fit.
fmt_negparen_v <- function(v, w, d) {
  n <- length(v)
  text <- rep(NA_character_, n)
  err <- rep(NA_character_, n)
  open <- rep(TRUE, n)
  best <- rep(FALSE, n)
  neg <- v < 0
  # all the decimals of the format or BESTw. (NEGPAREN6.2 of 1234.5 is
  # 1234.5): the decimals are never reduced
  i <- seq_len(n)
  r <- display_round_v(v, d)
  e <- !is.na(r$err)
  err[i[e]] <- r$err[e]
  na <- !e & is.na(r$text)
  # no fixed text (huge values): BESTw. below
  best[i[na]] <- TRUE
  open[i[e | na]] <- FALSE
  for (cm in c(TRUE, FALSE)) {
    k <- which(open[i])
    if (!length(k)) {
      break
    }
    b <- if (cm) add_commas(r$text[k]) else r$text[k]
    ng <- neg[i[k]]
    # a positive value keeps a column for ")" only when the negative form would fit
    s <- ifelse(ng, paste0("(", b, ")"), paste0(b, " "))
    ok <- nchar(b) + 2L <= w
    text[i[k[ok]]] <- pad_left(s[ok], w)
    # no room for the parentheses (or the trailing column): a minus sign
    # (NEGPAREN6. of -1234 is -1,234); a negative value that rounds to 0
    # has no sign in one column (NEGPAREN1. of -0.004 is 0); wider columns
    # without room for the parentheses fail loud
    z <- ng & !grepl("[1-9]", b)
    s2 <- ifelse(ng & !z, paste0("-", b), b)
    ok2 <- !ok & nchar(s2) <= w
    zl <- ok2 & z & w > 1L
    err[i[k[zl]]] <- sprintf(
      "format NEGPAREN%d.%d of a negative value that rounds to 0 (not supported)",
      w,
      d
    )
    ok2 <- ok2 & !zl
    open[i[k[zl]]] <- FALSE
    text[i[k[ok2]]] <- pad_left(s2[ok2], w)
    open[i[k[ok | ok2]]] <- FALSE
  }
  # a value that does not fit: BESTw. (a minus sign, no parentheses)
  i <- which(open | best)
  if (length(i)) {
    text[i] <- sas_fmt_best(v[i], w)
  }
  list(text = text, err = err)
}

# PVALUEw.d: "<" and the smallest value shown below 10^-d, else w.d.
fmt_pvalue_v <- function(v, w, d) {
  text <- rep(NA_character_, length(v))
  err <- rep(NA_character_, length(v))
  lt <- v < 10^-d
  if (any(lt)) {
    text[lt] <- pad_left(paste0("<", substring(display_fixed(10^-d, d), 2L)), w)
  }
  i <- which(!lt)
  if (length(i)) {
    r <- fit_number_v(v[i], w, d)
    text[i] <- r$text
    err[i] <- r$err
  }
  list(text = text, err = err)
}

fmt_pvalue <- function(v, w, d) {
  r <- fmt_pvalue_v(v, w, d)
  raise_first(r$err)
  r$text
}

# Date writers -----------------------------------------------------------------

# formatC(x, width = w, flag = "0") (four significant digits: 12345 is
# "1.234e+04"): sprintf() for the whole numbers below 1E4 in magnitude, where
# the two agree, formatC() for the others
zero_pad <- function(x, w) {
  if (is.integer(x)) {
    return(formatC(x, width = w, flag = "0"))
  }
  out <- sprintf(paste0("%0", w, ".0f"), x)
  odd <- which(is.na(x) | !(abs(x) < 1e4) | x != trunc(x))
  if (length(odd)) {
    out[odd] <- formatC(x[odd], width = w, flag = "0")
  }
  out
}
two <- function(x) zero_pad(x, 2L)
four <- function(x) zero_pad(x, 4L)

# Bases written by the time writer (fmt_time_v()); bases whose value counts
# seconds (datetime) rather than days; bases that fail loud beyond 9999.
time_fmt_bases <- c("time", "tod", "hhmm", "hour", "mmss", "e8601tm", "is8601tm", "timeampm")
dt_fmt_bases <- c("datetime", "e8601dt", "is8601dt", "e8601dn", "dtdate", "dtmonyy", "dtyear")
y9999_fmt_bases <- c(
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

# Date, datetime and time formats of values that are not missing, all at
# once: list(text, err).
fmt_date_v <- function(v, base, w, sep = NULL, d = NA_integer_) {
  if (base %in% time_fmt_bases) {
    return(fmt_time_v(v, base, w, d))
  }
  n <- length(v)
  text <- rep(NA_character_, n)
  err <- rep(NA_character_, n)
  # datetime values are rounded to the decimals shown (86399.5 is 02JAN60:00:00:00 with DATETIME16.)
  if (base %in% c("datetime", "e8601dt", "is8601dt")) {
    nd <- if (is.na(d)) 0L else d
    r <- round_half_away_v(v, nd)
    # a negative value half way between two shown values goes up
    # (-0.5 is 01JAN60:00:00:00)
    m <- 10^nd
    nh <- which(!is.na(v) & v < 0 & abs(v) * m - floor(abs(v) * m) == 0.5)
    r$r[nh] <- -floor(abs(v[nh]) * m) / m
    # a fraction just below a half at the decimals shown (86399.95 with one
    # decimal): not supported
    amb <- which(near_half_below(v, nd) & is.na(r$err))
    r$err[amb] <- sprintf("format %s of a value just below a half (not supported)", toupper(base))
    v <- r$r
    err <- r$err
  }
  dd <- if (base %in% dt_fmt_bases) floor(v / 86400) else floor(v)
  open <- is.na(err)
  # before 1 January 1582 and from day 6999999 on: asterisks; the days after
  # 31 December 9999 up to there are not supported
  st <- open & (dd < -138061 | dd >= 6999999)
  text[st] <- stars(w)
  open[st] <- FALSE
  # YYMM, MMYY and YYMMN: a year after 9999 is written (date_body_v()) up to
  # day 3652059 (a year 11968); YYMM and MMYY write asterisks from day 6999998
  # on; the days between are not supported
  ym <- base %in% c("yymm", "mmyy", "yymmn")
  if (base %in% c("yymm", "mmyy")) {
    st <- open & dd >= 6999998
    text[st] <- stars(w)
    open[st] <- FALSE
  }
  far <- open & dd > (if (ym) 3652059 else 2936548)
  err[far] <- sprintf("format %s of a date after the year 9999 (not supported)", toupper(base))
  open[far] <- FALSE
  i <- which(open)
  if (!length(i)) {
    return(list(text = text, err = err))
  }
  p <- civil(dd[i])
  bad <- rep(NA_character_, length(i))
  if (base %in% y9999_fmt_bases) {
    bad[p$y > 9999] <- sprintf("format %s for a year beyond 9999 (not supported)", toupper(base))
  }
  # the day of the week of the dates in 1582
  if (base %in% c("downame", "weekdate", "weekdatx", "weekday")) {
    bad[is.na(bad) & dd[i] < -137696] <- sprintf(
      "format %s of a date in 1582 (not supported)",
      toupper(base)
    )
  }
  if (base == "month" && w < 2) {
    bad[is.na(bad) & p$m >= 10] <- "MONTH1. for October to December"
  }
  if (
    (base %in% c("weekdate", "weekdatx") && w < 29) || (base == "worddatx" && w < 12 && w != 3L)
  ) {
    bad[is.na(bad)] <- sprintf("%s%d. (narrow widths not supported)", toupper(base), w)
  }
  # WORDDATE and WORDDATX: the month names in 3 (both), 5 and 10
  # (WORDDATE) columns; the abbreviated date in 12 and 14 columns even
  # when the full one fits (WORDDATX14. of 0 is 1 Jan 1960); the other
  # widths below 18 fail loud
  if (base == "worddate" && w %in% c(1:2, 4L, 6:9, 11L, 13L, 15:17)) {
    bad[is.na(bad)] <- sprintf("WORDDATE%d. (this width is not supported)", w)
  }
  if (base == "worddatx" && w %in% c(13L, 15:17)) {
    bad[is.na(bad)] <- sprintf("WORDDATX%d. (this width is not supported)", w)
  }
  e <- !is.na(bad)
  err[i[e]] <- bad[e]
  i <- i[!e]
  if (!length(i)) {
    return(list(text = text, err = err))
  }
  p <- lapply(p, `[`, !e)
  b <- date_body_v(base, p, v[i], w, sep, d)
  err[i] <- b$err
  ok <- is.na(b$err)
  s <- b$text[ok]
  text[i[ok]] <- ifelse(nchar(s) > w, stars(w), pad_left(s, w))
  list(text = text, err = err)
}

# The text of each date (fields p = civil()) before the width check:
# list(text, err).
date_body_v <- function(base, p, v, w, sep, d) {
  n <- length(v)
  err <- rep(NA_character_, n)
  y2 <- two(p$y %% 100)
  mon <- month_abb[p$m]
  fy <- function(cond) if (cond) four(p$y) else y2
  # a four-digit year after 9999 as asterisks (YYMMD7. of 1 January 10000 is
  # ****-01); a two-digit year is the last two digits (YYMMD5. of 1 January
  # 10000 is 00-01)
  fy_stars <- function(cond) if (cond) ifelse(p$y > 9999, "****", four(p$y)) else y2
  hms <- function() {
    sec <- v - floor(v / 86400) * 86400
    h <- floor(sec / 3600)
    mi <- floor((sec - h * 3600) / 60)
    list(h = h, mi = mi, s = sec - h * 3600 - mi * 60)
  }
  text <- switch(
    base,
    date = ,
    dtdate = {
      if (w < 5) {
        rep(stars(w), n)
      } else if (w >= 11) {
        paste0(two(p$d), "-", mon, "-", four(p$y))
      } else if (w >= 9) {
        paste0(two(p$d), mon, four(p$y))
      } else if (w >= 7) {
        paste0(two(p$d), mon, y2)
      } else {
        paste0(two(p$d), mon)
      }
    },
    yymmdd = ,
    mmddyy = ,
    ddmmyy = {
      s <- if (is.null(sep)) (if (base == "yymmdd") "-" else "/") else sep
      date3_text(base, p, w, s, explicit = !is.null(sep))
    },
    e8601da = ,
    is8601da = ,
    e8601dn = paste0(four(p$y), "-", two(p$m), "-", two(p$d)),
    b8601da = paste0(four(p$y), two(p$m), two(p$d)),
    e8601dt = ,
    is8601dt = {
      t <- hms()
      out <- paste0(four(p$y), "-", two(p$m), "-", two(p$d), "T", two(t$h), ":", two(t$mi))
      if (w >= 19) {
        nd <- if (is.na(d)) 0L else min(d, max(0L, w - 20L))
        st <- sec_text_v(t$s, nd)
        err <- st$err
        out <- paste0(out, ":", st$text)
      }
      out
    },
    datetime = {
      if (w < 16 && w > 7 && w != 10 && w != 13) {
        err[] <- sprintf("DATETIME%d.", w)
        return(list(text = rep(NA_character_, n), err = err))
      }
      t <- hms()
      # four-digit year only when the full value with a 4-digit year fits with one column to spare
      nd0 <- if (is.na(d)) 0L else d
      f4 <- w >= 19L + if (nd0 > 0) nd0 + 1L else 0L
      out <- paste0(two(p$d), mon, fy(f4))
      ww <- if (f4) w - 2L else w
      if (ww >= 10) {
        out <- paste0(out, ":", two(t$h))
      }
      if (ww >= 13) {
        out <- paste0(out, ":", two(t$mi))
      }
      if (ww >= 16) {
        nd <- rep(nd0, n)
        if (nd0 > 0) {
          over <- nchar(out) + 4L + nd0 > w
          nd[over] <- pmax(0L, w - nchar(out[over]) - 4L)
        }
        st <- sec_text_v(t$s, nd)
        err <- st$err
        out <- paste0(out, ":", st$text)
      }
      out
    },
    monyy = ,
    dtmonyy = paste0(mon, fy(w >= 7)),
    monname = substr(month_full[p$m], 1L, w),
    downame = substr(day_full[p$wday], 1L, w),
    worddate = {
      full <- paste0(month_full[p$m], " ", p$d, ", ", p$y)
      alt <- if (w >= 12) {
        paste0(substr(month_full[p$m], 1L, 3L), " ", p$d, ", ", p$y)
      } else if (w >= 10) {
        month_full[p$m]
      } else {
        substr(month_full[p$m], 1L, 3L)
      }
      ifelse(w >= nchar(full) & w >= 18L, full, alt)
    },
    worddatx = {
      full <- paste0(p$d, " ", month_full[p$m], " ", p$y)
      alt <- if (w >= 12) {
        paste0(p$d, " ", substr(month_full[p$m], 1L, 3L), " ", p$y)
      } else {
        substr(month_full[p$m], 1L, 3L)
      }
      ifelse(w >= nchar(full) & w >= 18L, full, alt)
    },
    weekdate = {
      full <- paste0(day_full[p$wday], ", ", month_full[p$m], " ", p$d, ", ", p$y)
      alt <- if (w >= 17) {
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
      ifelse(w >= nchar(full), full, alt)
    },
    weekdatx = {
      full <- paste0(day_full[p$wday], ", ", p$d, " ", month_full[p$m], " ", p$y)
      alt <- paste0(
        substr(day_full[p$wday], 1L, 3L),
        ", ",
        p$d,
        " ",
        substr(month_full[p$m], 1L, 3L),
        " ",
        p$y
      )
      ifelse(w >= nchar(full), full, alt)
    },
    year = ,
    dtyear = fy(w >= 4),
    qtr = as.character(floor((p$m - 1) / 3) + 1),
    month = as.character(p$m),
    day = as.character(p$d),
    weekday = as.character(p$wday),
    yymm = {
      four <- w >= 7 || (!is.null(sep) && !nzchar(sep) && w >= 6)
      err[ym_beyond(p$y, v, four, four && w == 7L)] <- sprintf(
        "YYMM%d. of a year after 9999 (not supported)",
        w
      )
      paste0(fy_stars(four), sep %||% "M", two(p$m))
    },
    yymmn = {
      # a year after 9999: asterisks in 6 columns, all its digits in 8
      big <- p$y > 9999
      err[big & !w %in% c(6L, 8L)] <- sprintf("YYMMN%d. of a year after 9999 (not supported)", w)
      ifelse(big & w == 8L, paste0(p$y, two(p$m)), paste0(fy_stars(w >= 6), two(p$m)))
    },
    mmyy = {
      four <- w >= 7 || (!is.null(sep) && !nzchar(sep) && w >= 6)
      err[ym_beyond(p$y, v, four, four && w %in% c(7L, 10L))] <- sprintf(
        "MMYY%d. of a year after 9999 (not supported)",
        w
      )
      paste0(two(p$m), sep %||% "M", fy_stars(four))
    },
    yyq = paste0(fy(w >= 6), "Q", floor((p$m - 1) / 3) + 1),
    julian = paste0(fy(w >= 7), zero_pad(p$yday, 3L)),
    abort_unsupported(paste0("format ", toupper(base)))
  )
  list(text = text, err = err)
}

# The YYMM and MMYY values of a year after 9999 that are not supported: a
# four-digit year at widths other than the supported ones (`four_ok`), a
# two-digit year after 1 January 10000.
ym_beyond <- function(y, v, four, four_ok) {
  big <- y > 9999
  if (four) big & !four_ok else big & floor(v) > 2936548
}

# Seconds with nd decimals (nd one number or one per value): list(text, err).
sec_text_v <- function(s, nd) {
  n <- length(s)
  nd <- rep_len(nd, n)
  text <- character(n)
  err <- rep(NA_character_, n)
  z <- nd <= 0
  text[z] <- two(floor(s[z] + 1e-9))
  for (k in unique(nd[!z])) {
    i <- which(!z & nd == k)
    r <- round_half_away_v(s[i], k)
    err[i] <- r$err
    t <- sprintf("%.*f", k, r$r)
    lo <- floor(s[i]) < 10
    t[lo] <- paste0("0", t[lo])
    text[i] <- t
  }
  list(text = text, err = err)
}

# round half away from zero at nd decimals (on the decimal value of the binary
# number) for the time and datetime formats: list(r, err).  The 1E-9 fuzz is
# checked against the one display engine (display_round_v): where the two
# disagree (a value just below a half point) the rounding is not supported, so
# it fails loud.
# Values whose decimal expansion lies just below a half at `nd` decimals
# (86399.95 is 86399.94999...): their rounding is not supported.
near_half_below <- function(v, nd) {
  out <- rep(FALSE, length(v))
  k <- which(!is.na(v) & is.finite(v) & abs(v) < 1e15)
  if (length(k)) {
    t <- sprintf("%.30f", abs(v[k]))
    dec <- sub("^[0-9]*\\.", "", t)
    out[k] <- startsWith(substring(dec, nd + 1L), "4999999")
  }
  out
}

round_half_away_v <- function(v, nd) {
  m <- 10^nd
  r <- sign(v) * floor(abs(v) * m + 0.5 + 1e-9) / m
  na <- is.na(v)
  r[na] <- v[na]
  err <- rep(NA_character_, length(v))
  i <- which(!na & abs(v) < 1e15)
  if (length(i)) {
    e <- display_round_v(v[i], nd, edge = "up")$text
    bad <- which(!is.na(e) & as.numeric(e) != abs(r[i]))
    if (length(bad)) {
      err[i[bad]] <- paste0(
        "time format rounding of ",
        fmt17(v[i[bad]]),
        " to ",
        nd,
        " decimals: the value lies just below a half point (not supported)"
      )
    }
  }
  list(r = r, err = err)
}

# YYMMDD / MMDDYY / DDMMYY width ladder.
date3_text <- function(base, p, w, sep, explicit) {
  four_year <- if (explicit && !nzchar(sep)) w >= 8 else w >= 10
  yr <- if (four_year) four(p$y) else two(p$y %% 100)
  parts <- switch(
    base,
    yymmdd = list(yr, two(p$m), two(p$d)),
    mmddyy = list(two(p$m), two(p$d), yr),
    ddmmyy = list(two(p$d), two(p$m), yr)
  )
  full <- if (explicit) w >= 8 || (!nzchar(sep) && w >= 6) else w >= 8
  if (full) {
    return(paste(parts[[1L]], parts[[2L]], parts[[3L]], sep = sep))
  }
  if (w >= 6) {
    return(paste0(parts[[1L]], parts[[2L]], parts[[3L]]))
  }
  if (w == 5) {
    return(paste(parts[[1L]], parts[[2L]], sep = sep))
  }
  if (w == 4) {
    return(paste0(parts[[1L]], parts[[2L]]))
  }
  parts[[1L]]
}

# Time formats of values that are not missing, all at once: list(text, err).
fmt_time_v <- function(v, base, w, d) {
  nd <- if (is.na(d)) 0L else d
  n <- length(v)
  text <- rep(NA_character_, n)
  err <- rep(NA_character_, n)
  open <- rep(TRUE, n)
  done <- function(i, s) {
    text[i] <<- s
    open[i] <<- FALSE
  }
  fail <- function(i, msg) {
    err[i] <<- msg
    open[i] <<- FALSE
  }
  if (base %in% c("e8601tm", "is8601tm")) {
    done(which(v < 0 | v >= 86400), stars(w))
  }
  if (base == "hour") {
    fail(which(v < 0), "HOUR format of a negative time")
  }
  # values of 1E15 seconds or more: asterisks; above 1E10: not supported
  if (base %in% c("time", "tod", "hhmm", "hour", "mmss", "timeampm")) {
    big <- open & is.finite(v) & abs(v) >= 1e15
    done(which(big), stars(w))
    fail(
      which(open & is.finite(v) & abs(v) > 1e10),
      sprintf("format %s of a value above 1E10 (not supported)", toupper(base))
    )
  }
  # HHMM, MMSS and HOUR without room for the number: "**" in two columns,
  # asterisks from 1E15 on; other widths are not supported
  no_room <- function(k, vk) {
    st <- w == 2L | abs(vk) >= 1e15
    done(k[st], stars(w))
    fail(
      k[!st],
      sprintf("format %s%d. of a value too wide for it (not supported)", toupper(base), w)
    )
  }
  if (base %in% c("time", "tod", "hhmm", "mmss", "timeampm")) {
    fail(
      which(open & is.infinite(v)),
      sprintf("format %s of an infinite value (not supported)", toupper(base))
    )
  }
  if (base %in% c("time", "tod", "e8601tm", "is8601tm")) {
    i <- which(open)
    r <- round_half_away_v(v[i], nd)
    # TOD of a value that the rounding moves to the next day: not supported
    if (base == "tod") {
      nx <- which(is.na(r$err) & floor(r$r / 86400) != floor(v[i] / 86400))
      r$err[nx] <- "format TOD of a value rounded to the next day (not supported)"
    }
    v[i] <- r$r
    e <- !is.na(r$err)
    fail(i[e], r$err[e])
  }
  if (base %in% c("tod", "e8601tm", "is8601tm")) {
    v <- v - floor(v / 86400) * 86400
  }
  i <- which(open)
  if (!length(i)) {
    return(list(text = text, err = err))
  }
  vi <- v[i]
  av <- abs(vi)
  sg <- c("", "-")[(vi < 0) + 1L]
  if (base == "hhmm") {
    if (nd > 0) {
      # minutes with decimals: 10:30.25
      r <- round_half_away_v(av / 60, nd)
      mins <- r$r
      hh <- floor(mins / 60)
      mm <- mins - hh * 60
      txt <- sprintf("%.*f", nd, mm)
      lo <- mm < 10
      txt[lo] <- paste0("0", txt[lo])
      body <- paste0(sg, hh, ":", txt)
      e <- !is.na(r$err)
      fail(i[e], r$err[e])
      ok <- !e & nchar(body) <= w
      done(i[ok], pad_left(body[ok], w))
      fail(i[!e & !ok], sprintf("HHMM%d.%d for this value", w, nd))
      return(list(text = text, err = err))
    }
    tot <- floor(av / 60 + 0.5)
    body <- paste0(sg, floor(tot / 60), ":", two(tot %% 60))
    # too narrow for the minutes: the hours of the rounded minutes
    hb <- paste0(sg, floor(tot / 60))
    s <- ifelse(nchar(body) <= w, body, ifelse(nchar(hb) > w, NA_character_, hb))
    k <- !is.na(s)
    done(i[k], pad_left(s[k], w))
    no_room(i[!k], vi[!k])
    return(list(text = text, err = err))
  }
  if (base == "timeampm") {
    # -0.5 is noon (TIMEAMPM. of -0.5 is 12:00:00 PM); other negative values
    # above -0.5 and other negative halves are not supported
    noon <- vi == -0.5
    nh <- vi < 0 & !noon & (vi > -0.5 | abs(vi) - floor(abs(vi)) == 0.5)
    fail(
      i[nh],
      "format TIMEAMPM of a negative value half way between two seconds or above -0.5 (not supported)"
    )
    # whole seconds (half up, values just below a half fail loud), then the
    # fields that fit
    r <- round_half_away_v(vi, 0L)
    neg <- vi < 0 & !noon
    r$r[neg] <- floor(vi[neg] + 0.5)
    e <- !is.na(r$err) & !noon
    fail(i[e], r$err[e])
    vi <- r$r
    vi[noon] <- 43200
    sec <- vi - floor(vi / 86400) * 86400
    h <- floor(sec / 3600)
    m <- floor((sec - h * 3600) / 60)
    s <- floor(sec - h * 3600 - m * 60)
    ap <- ifelse(h < 12, "AM", "PM")
    h12 <- h %% 12
    h12[h12 == 0] <- 12
    if (w == 2) {
      k <- open[i]
      done(i[k], ap[k])
      return(list(text = text, err = err))
    }
    hms <- paste0(h12, ":", two(m), ":", two(s), " ", ap)
    hm <- paste0(h12, ":", two(m), " ", ap)
    body <- ifelse(
      nchar(hms) <= w & w >= 11,
      hms,
      ifelse(nchar(hm) <= w, hm, paste0(h12, " ", ap))
    )
    ok <- nchar(body) <= w & open[i]
    done(i[ok], pad_left(body[ok], w))
    fail(i[!ok & open[i]], sprintf("TIMEAMPM%d.", w))
    return(list(text = text, err = err))
  }
  if (base == "hour") {
    # the hours with nd decimals: the one display engine
    r <- display_fixed_v(av / 3600, nd)
    e <- !is.na(r$err)
    fail(i[e], r$err[e])
    txt <- paste0(sg, r$text)
    # too wide: the whole hours when one decimal does not fit either
    # (HOUR4.1 of 360000 is " 100"); fewer decimals are not supported
    long <- which(!e & nchar(txt) > w)
    if (nd > 0 && length(long)) {
      r1 <- display_fixed_v(av[long] / 3600, 1L)
      r0 <- display_fixed_v(av[long] / 3600, 0L)
      t0 <- paste0(sg[long], r0$text)
      ok0 <- is.na(r0$err) & is.na(r1$err) & nchar(paste0(sg[long], r1$text)) > w & nchar(t0) <= w
      txt[long[ok0]] <- t0[ok0]
    }
    fit <- !e & nchar(txt) <= w
    done(i[fit], pad_left(txt[fit], w))
    k <- !e & !fit
    no_room(i[k], vi[k])
    return(list(text = text, err = err))
  }
  if (base == "mmss") {
    r <- round_half_away_v(av, nd)
    # the seconds at nd decimals close to a half but not exactly a half in
    # binary (86399.95 in MMSS7.1) are not supported; exact halves round up
    # (MMSS8.2 of 0.045 is 0:00.05)
    p <- (av - floor(av / 60) * 60) * 10^nd
    fr <- p - floor(p)
    amb <- which(is.na(r$err) & abs(fr - 0.5) < 1e-6 & fr != 0.5)
    r$err[amb] <- "format MMSS of a value just below a half (not supported)"
    sv <- r$r
    mm <- floor(sv / 60)
    ss <- sv - mm * 60
    stxt <- if (nd > 0) sprintf("%.*f", nd, ss) else formatC(ss, format = "d")
    lo <- ss < 10
    stxt[lo] <- paste0("0", stxt[lo])
    body <- paste0(sg, mm, ":", stxt)
    # too narrow for the decimals: the text cut to the width; too narrow for
    # the seconds: the minutes of the rounded value
    whole <- paste0(sg, mm, ":", two(floor(ss)))
    cut <- nd > 0 & nchar(body) > w & nchar(whole) <= w
    body[cut] <- substr(body[cut], 1L, w)
    mb <- paste0(sg, mm)
    s <- ifelse(nchar(body) <= w, body, ifelse(nchar(mb) > w, NA_character_, mb))
    e <- !is.na(r$err)
    fail(i[e], r$err[e])
    nr <- !e & is.na(s)
    no_room(i[nr], vi[nr])
    k <- !e & !is.na(s)
    done(i[k], pad_left(s[k], w))
    return(list(text = text, err = err))
  }
  # TIME, TOD, E8601TM, IS8601TM: hours (two digits where padded), minutes,
  # seconds with as many decimals as fit; then fewer fields
  h <- floor(av / 3600)
  m <- floor((av - h * 3600) / 60)
  s <- av - h * 3600 - m * 60
  pad <- base %in% c("tod", "e8601tm", "is8601tm")
  hc <- as.character(h)
  h1 <- if (pad) two(h) else hc
  has2 <- pad & hc != h1
  m2 <- two(m)
  hs_at <- function(j) if (j == 1L) h1 else hc
  in_j <- function(j) if (j == 1L) rep(TRUE, length(i)) else has2
  for (j in 1:2) {
    hs <- hs_at(j)
    last <- if (j == 1L) !has2 else rep(TRUE, length(i))
    base_txt <- paste0(sg, hs, ":", m2, ":", two(floor(s)))
    if (nd > 0) {
      k <- pmin(nd, w - nchar(base_txt) - 1L)
      a <- which(open[i] & in_j(j) & k >= 1)
      if (length(a)) {
        st <- sec_text_v(s[a], k[a])
        e <- !is.na(st$err)
        fail(i[a[e]], st$err[e])
        a2 <- a[!e]
        done(i[a2], pad_left(paste0(sg[a2], hs[a2], ":", m2[a2], ":", st$text[!e]), w))
      }
    }
    fit <- nchar(base_txt) <= w
    a <- which(open[i] & in_j(j) & fit & ((w >= 8 || !pad) | last))
    done(i[a], pad_left(base_txt[a], w))
  }
  for (j in 1:2) {
    short <- paste0(sg, hs_at(j), ":", m2)
    a <- which(open[i] & in_j(j) & nchar(short) <= w)
    done(i[a], pad_left(short[a], w))
  }
  for (j in 1:2) {
    short <- paste0(sg, hs_at(j))
    a <- which(open[i] & in_j(j) & nchar(short) <= w)
    done(i[a], pad_left(short[a], w))
  }
  done(i[open[i]], stars(w))
  list(text = text, err = err)
}

# Numeric formats of values that are not missing, all at once: list(text,
# err).  `d` is the number of decimals (0 when not given), `fd` the decimals
# as given (NA when not given).
fmt_num_v <- function(v, bn, w, d, fd) {
  switch(
    bn$base,
    w = fit_number_v(v, w, d, wd = TRUE),
    z = fit_number_v(v, w, d, zero = TRUE),
    d = fmt_d_v(v, w, fd),
    comma = fit_number_v(v, w, d, commas = TRUE),
    commax = fit_number_v(v, w, d, commas = TRUE, swap = TRUE),
    dollar = fit_number_v(v, w, d, commas = TRUE, dollar = TRUE),
    dollarx = fit_number_v(v, w, d, commas = TRUE, dollar = TRUE, swap = TRUE),
    percent = fmt_percent_v(v, w, d),
    negparen = fmt_negparen_v(v, w, d),
    # Ew.d ignores d: E12.0 and E24.15 write w - 7 decimals as E12. and E24.
    e = fmt_e_v(v, w, NA_integer_),
    pvalue = fmt_pvalue_v(v, w, d),
    hex = fmt_hex_num_v(v, w),
    fmt_date_v(v, bn$base, w, bn$sep, fd)
  )
}

# Values of the numeric formats whose text is not supported: their error (the
# value fails loud) is added to `r$err`.
fmt_num_domain <- function(v, base, w, d, r) {
  err <- r$err
  bad <- function(cond, msg) {
    k <- which(is.na(err) & cond)
    err[k] <<- sprintf("format %s%d. %s (not supported)", toupper(base), w, msg)
  }
  # whole numbers of 20 or more digits whose digits (and decimals) fit the
  # width (COMMA32.4 of 1E21) are not supported; E notation where the
  # digits do not fit (COMMA10. of 1E308 is 1E308)
  if (base %in% c("comma", "commax", "dollar", "dollarx", "z", "percent")) {
    a <- abs(v) * (if (base == "percent") 100 else 1)
    big <- is.finite(a) & a >= 1e19
    nd <- rep(NA_integer_, length(v))
    nd[big] <- floor(log10(a[big])) + 1L
    need <- nd + (v < 0) + (if (d > 0) d + 1L else 0L)
    bad(
      big & need <= w & grepl("E", r$text, fixed = TRUE),
      "of a number of 20 or more digits"
    )
  }
  if (base == "percent") {
    bad(abs(v) > 1e306, "of a value whose percentage overflows")
  }
  # a negative value that rounds to 0: $-0 where it fits, $0 in DOLLAR2.
  # (DOLLAR2. of -0.004); other widths without room for $-0 are not supported
  if (base %in% c("dollar", "dollarx")) {
    z <- v < 0 & is.na(err) & !is.na(r$text) & !grepl("[1-9*]", r$text)
    neg0 <- nchar(paste0("$-0", if (d > 0) paste0(".", strrep("0", d)) else "")) > w
    if (neg0 && any(z)) {
      if (w == 2L && d == 0L) {
        r$text[z] <- "$0"
      } else {
        bad(z, "of a negative value that rounds to 0")
      }
    }
  }
  list(text = r$text, err = err)
}

# The text of missing values (labels "." "A" ... "_") in a numeric format.
fmt_missing_v <- function(lab, base, w, d) {
  if (base %in% c("w", "z", "comma", "commax", "dollar", "dollarx") && d > 0 && d < w) {
    return(paste0(pad_left(lab, w - d), strrep(" ", d)))
  }
  # NEGPAREN keeps the column of the closing parenthesis; PVALUE puts the missing value in its units column
  if (base == "negparen" && w > d + 1L) {
    return(paste0(pad_left(lab, w - d - 1L), strrep(" ", d + 1L)))
  }
  if (base == "pvalue" && d < w) {
    return(paste0(pad_left(lab, w - d), strrep(" ", d)))
  }
  if (base == "percent" && w - d - 2L > 0) {
    return(paste0(pad_left(lab, w - d - 2L), strrep(" ", d + 2L)))
  }
  pad_left(lab, w)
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
        inner <- gsub("\"", "\"\"", chr_rtrim(x), fixed = TRUE)
        # too long for the width: the text is cut so that the closing quote
        # fits; a cut through a doubled quote drops its first half; $QUOTE1.
        # writes a blank
        if (!is.na(w)) {
          long <- which((nchar(inner) > w - 2L) %in% TRUE)
          if (length(long)) {
            r <- substr(inner[long], 1L, max(w - 2L, 0L))
            m <- regexpr("\"+$", r)
            odd <- m > 0L & attr(m, "match.length") %% 2L == 1L
            r[odd] <- substr(r[odd], 1L, nchar(r[odd]) - 1L)
            inner[long] <- r
          }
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
  out <- fmt_date_fast(x, fmt)
  if (!is.null(out)) {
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
  # PVALUEw. has 4 decimals, 3 in PVALUE5. (<.001 and 0.500); below 5
  # columns the format is rejected (ERROR 156-185) in every call;
  # more decimals than w - 2 given explicitly fail loud
  if (bn$base == "pvalue") {
    if (is.na(fmt$d) && w < 5L) {
      abort_unsupported(sprintf(
        "format PVALUE%d.: the decimal specification of 4 must be less than the width specification of %d (ERROR 156-185)",
        w,
        w
      ))
    }
    if (is.na(fmt$d)) {
      fmt$d <- as.integer(min(4L, w - 2L))
    } else if (fmt$d > w - 2L) {
      abort_unsupported(sprintf(
        "format PVALUE%d.%d with more than %d decimals (not supported)",
        w,
        fmt$d,
        w - 2L
      ))
    }
  }
  d <- if (is.na(fmt$d)) 0L else fmt$d
  # a number below the smallest normal number (only an informat such as
  # HEX16. stores one): BESTw. and w.d write 0, HEX16. its bits; the other
  # formats are not known
  if (
    !(bn$base %in% c("best", "w") || (bn$base == "hex" && w == 16L)) &&
      has_subnormal(x)
  ) {
    abort_unsupported(paste0("format ", fmt$text, " of a number below the smallest normal number"))
  }
  if (bn$base == "best") {
    # BESTw. writes the whole vector at once (missing values included)
    return(sas_fmt_best(x, w))
  }
  # all values at once; the first value (in order) whose text is not supported
  # fails loud
  code <- sas_miss_code(x)
  out <- character(length(x))
  miss <- which(!is.na(code))
  if (length(miss)) {
    # E8601DN writes a special missing value as an ordinary one
    if (bn$base == "e8601dn") {
      code[miss] <- 1L
    }
    out[miss] <- fmt_missing_v(miss_text(code[miss]), bn$base, w, d)
  }
  i <- which(is.na(code))
  if (length(i)) {
    r <- fmt_num_v(x[i], bn, w, d, fmt$d)
    r[c("text", "err")] <- fmt_num_domain(x[i], bn$base, w, d, r)
    raise_first(r$err)
    out[i] <- r$text
  }
  out
}
# DATE7., DATE9., YYMMDD10. and MMDDYY10. of dates from 1 January 1582 to
# 31 December 3999 (the days of the IDate calendar and tables of the texts of
# the fields); the other values (missing values, other days, a subnormal
# number) go to the general writer.  NULL for other formats and widths, and
# when no value is such a date.
fmt_date_fast <- function(x, fmt) {
  w <- fmt$w
  name <- fmt$name
  if (
    !is.double(x) ||
      !length(x) ||
      is.object(x) ||
      isTRUE(fmt$char) ||
      !isTRUE(is.na(fmt$d)) ||
      !isTRUE(!is.na(w))
  ) {
    return(NULL)
  }
  kind <- if (name == "date") {
    if (w == 9L) {
      "date9"
    } else if (w == 7L) {
      "date7"
    }
  } else if (w == 10L) {
    if (name == "yymmdd") {
      "yymmdd10"
    } else if (name == "mmddyy") {
      "mmddyy10"
    }
  }
  if (is.null(kind) || has_subnormal(x)) {
    return(NULL)
  }
  ok <- x >= -138061 & x < 745095
  if (!anyNA(ok) && all(ok)) {
    return(fmt_date_fast_text(x, kind))
  }
  i <- which(ok)
  if (!length(i)) {
    return(NULL)
  }
  out <- character(length(x))
  out[i] <- fmt_date_fast_text(x[i], kind)
  out[-i] <- sas_format(x[-i], fmt)
  out
}

fmt_date_fast_two <- sprintf("%02d", 0:99)
fmt_date_fast_year <- sprintf("%04d", 1582:3999)
fmt_date_fast_mon <- c(
  "JAN",
  "FEB",
  "MAR",
  "APR",
  "MAY",
  "JUN",
  "JUL",
  "AUG",
  "SEP",
  "OCT",
  "NOV",
  "DEC"
)

fmt_date_fast_text <- function(x, kind) {
  p <- structure(as.integer(floor(x) - 3653), class = c("IDate", "Date"))
  y <- data.table::year(p)
  m <- data.table::month(p)
  dd <- fmt_date_fast_two[data.table::mday(p) + 1L]
  switch(
    kind,
    date9 = paste0(dd, fmt_date_fast_mon[m], fmt_date_fast_year[y - 1581L]),
    date7 = paste0(dd, fmt_date_fast_mon[m], fmt_date_fast_two[y %% 100L + 1L]),
    yymmdd10 = paste0(fmt_date_fast_year[y - 1581L], "-", fmt_date_fast_two[m + 1L], "-", dd),
    mmddyy10 = paste0(fmt_date_fast_two[m + 1L], "/", dd, "/", fmt_date_fast_year[y - 1581L])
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
  r <- fmt_d_v(v, w, p, if (identical(best, sas_fmt_best)) NULL else best)
  raise_first(r$err)
  r$text
}

# Dw.p of values that are not missing, all at once: list(text, err).  `best`:
# NULL for BESTw., or a function(v, w) that writes a vector of values.
fmt_d_v <- function(v, w, p, best = NULL) {
  if (is.na(p)) {
    p <- 3L
  }
  n <- length(v)
  text <- rep(NA_character_, n)
  err <- rep(NA_character_, n)
  what <- function(j) paste0("format D", w, ".", p, " of ", fmt17(v[j]))
  z <- v == 0
  nzero <- z & 1 / v < 0
  err[nzero] <- paste0(what(nzero), " (negative zero)")
  text[z & !nzero] <- pad_left("0", w)
  i <- which(!z)
  if (!length(i)) {
    return(list(text = text, err = err))
  }
  vi <- v[i]
  a <- abs(vi)
  k <- floor(log10(a))
  lo <- a < 10^k
  k[lo] <- k[lo] - 1
  hi <- a >= 10^(k + 1)
  k[hi] <- k[hi] + 1
  tab <- d_decimals()
  tab <- tab[tab$w == w & tab$p == p, , drop = FALSE]
  # beyond the table the E form goes on when the table ends in it
  kk <- ifelse(k > 12, 12, ifelse(k < -9, -9, k))
  key <- paste(tab$sign, tab$k)
  dup <- key[duplicated(key)]
  want <- paste(c("+", "-")[(vi < 0) + 1L], kk)
  at <- match(want, key)
  at[want %in% dup] <- NA_integer_
  hit <- tab$d[at]
  none <- is.na(at) | (kk != k & !is.na(hit))
  err[i[none]] <- what(i[none])
  # the E form is the BESTw. text
  ef <- which(!none & is.na(hit))
  if (length(ef)) {
    if (is.null(best)) {
      r <- best_values(vi[ef], as.integer(w))
      e <- r$text
      bad <- !is.na(r$err)
      err[i[ef[bad]]] <- r$err[bad]
      e[!bad] <- pad_left(e[!bad], w)
    } else {
      e <- best(vi[ef], w)
      bad <- rep(FALSE, length(ef))
    }
    noe <- !bad & !grepl("E", e, fixed = TRUE)
    err[i[ef[noe]]] <- paste0(what(i[ef[noe]]), " (E form)")
    ok <- !bad & !noe
    text[i[ef[ok]]] <- e[ok]
  }
  for (hd in unique(hit[!none & !is.na(hit)])) {
    g <- which(!none & !is.na(hit) & hit == hd)
    r <- display_round_v(vi[g], hd)
    bad <- !is.na(r$err)
    err[i[g[bad]]] <- r$err[bad]
    nx <- !bad & (is.na(r$text) | suppressWarnings(as.numeric(r$text)) >= 10^(k[g] + 1))
    err[i[g[nx]]] <- paste0(what(i[g[nx]]), " (rounding to the next magnitude)")
    s <- paste0(c("", "-")[(vi[g] < 0) + 1L], r$text)
    wide <- !bad & !nx & nchar(s) > w
    err[i[g[wide]]] <- what(i[g[wide]])
    ok <- !bad & !nx & !wide
    text[i[g[ok]]] <- pad_left(s[ok], w)
  }
  list(text = text, err = err)
}

# $HEXw.: two hex digits per byte of the value padded with blanks to w/2 bytes
fmt_hex_char <- function(x, w) {
  if (!length(x)) {
    return(character())
  }
  n <- (w + 1L) %/% 2L
  # the bytes of all values at once (writeBin() ends each value with a nul
  # byte); a width beyond the value: only the bytes of the value are written
  # (blank-padded text)
  b <- writeBin(enc2native(x), raw())
  z <- which(b == as.raw(0L))
  len <- diff(c(0L, z)) - 1L
  keep <- sequence(len) <= n
  hex <- toupper(as.character(b[-z][keep]))
  nk <- 2L * pmin(len, n)
  end <- cumsum(nk)
  substr(substring(paste(hex, collapse = ""), end - nk + 1L, end), 1L, w)
}

# HEX16.: the IEEE 754 bytes of the value (big-endian); other widths write the
# integer part in two's complement, which is not implemented
fmt_hex_num_v <- function(v, w) {
  n <- length(v)
  if (w != 16L) {
    msg <- paste0("format HEX", w, ". for numeric values (only HEX16.)")
    return(list(text = rep(NA_character_, n), err = rep(msg, n)))
  }
  b <- matrix(
    toupper(as.character(writeBin(as.double(v), raw(), size = 8L, endian = "big"))),
    nrow = 8L
  )
  list(text = do.call(paste0, lapply(1:8, function(r) b[r, ])), err = rep(NA_character_, n))
}

fmt_hex_num <- function(v, w) {
  r <- fmt_hex_num_v(v, w)
  raise_first(r$err)
  r$text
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

# The entries of a user format with the bounds of character ranges without
# their trailing blanks (`lo_t`, `hi_t`), trimmed once per call of
# apply_user_fmt() instead of once per value.
user_fmt_trimmed <- function(ents) {
  lapply(ents, function(e) {
    if (!is.null(e[["lo"]])) {
      e$lo_t <- chr_rtrim(e[["lo"]])
    }
    if (!is.null(e[["hi"]])) {
      e$hi_t <- chr_rtrim(e[["hi"]])
    }
    e
  })
}

# The entry of `uf` each value matches (its position in `ents`, NA when none
# does), for all values at once: the entries in order, each taking the values
# that no earlier entry took (the first matching entry wins), then OTHER.
# `ents`: the entries of `uf`, through user_fmt_trimmed() for character values.
user_fmt_match <- function(x, uf, ents) {
  n <- length(x)
  hit <- rep(NA_integer_, n)
  chr <- is.character(x)
  if (chr) {
    s <- chr_rtrim(x)
    if (isTRUE(uf$upcase)) {
      s <- toupper(s)
    }
  } else {
    code <- sas_miss_code(x)
    miss <- !is.na(code)
    fz <- 1e-12 * pmax(1, abs(x))
  }
  open <- rep(TRUE, n)
  for (k in seq_along(ents)) {
    e <- ents[[k]]
    if (isTRUE(e$other) || !any(open)) {
      next
    }
    i <- which(open)
    if (chr) {
      si <- s[i]
      if (is.null(e[["hi"]])) {
        lo <- e[["lo_t"]]
        m <- if (is.null(lo)) rep(FALSE, length(i)) else (si == lo) %in% TRUE
      } else {
        lo_ok <- if (isTRUE(e$lo_low)) {
          TRUE
        } else if (e$lo_excl) {
          chr_cmp(si, e[["lo_t"]]) > 0
        } else {
          chr_cmp(si, e[["lo_t"]]) >= 0
        }
        hi_ok <- if (isTRUE(e$hi_high)) {
          TRUE
        } else if (e$hi_excl) {
          chr_cmp(si, e[["hi_t"]]) < 0
        } else {
          chr_cmp(si, e[["hi_t"]]) <= 0
        }
        m <- (lo_ok & hi_ok) %in% TRUE
      }
    } else if (!is.null(e$miss)) {
      ci <- code[i]
      m <- (ci >= e$miss & ci <= (e$miss_hi %||% e$miss)) %in% TRUE
    } else {
      v <- x[i]
      f <- fz[i]
      lo_ok <- if (isTRUE(e$lo_low)) {
        TRUE
      } else if (e$lo_excl) {
        v > e[["lo"]] + f
      } else {
        v >= e[["lo"]] - f
      }
      hi_ok <- if (isTRUE(e$hi_high)) {
        TRUE
      } else if (e$hi_excl) {
        v < e[["hi"]] - f
      } else {
        v <= e[["hi"]] + f
      }
      m <- !miss[i] & (lo_ok & hi_ok) %in% TRUE
    }
    hit[i[m]] <- k
    open[i[m]] <- FALSE
  }
  other <- which(vapply(ents, function(e) isTRUE(e$other), NA))
  if (length(other)) {
    hit[open] <- other[1L]
  }
  hit
}

# Values through a PICTURE template: |x| times the multiplier (by default 10
# to the number of digit selectors after the decimal point), truncated; its
# last n digits fill the n digit selectors from the right; everything before
# the first significant position (a nonzero digit or a selector 1-9) is
# dropped; message characters stay in place; the sign is not written (a range
# of negative values carries it in its PREFIX=). Missing values are written as
# their code. NOEDIT writes the template as it is.  A value that cannot be
# written fails loud, the first such value in order.
picture_text <- function(v, tpl, po) {
  n <- length(v)
  out <- character(n)
  code <- sas_miss_code(v)
  mi <- !is.na(code)
  out[mi] <- miss_text(code[mi])
  i <- which(!mi)
  if (!length(i)) {
    return(out)
  }
  if (isTRUE(po$noedit)) {
    out[i] <- tpl
    return(out)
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
  y <- abs(v[i]) * mult
  k <- floor(y)
  ns <- sum(sel)
  # one message per value, the checks in the order a value meets them: a
  # product just below an integer (its truncation depends on fuzz rules not
  # supported), too many digit selectors, a prefix that does not fit
  err <- rep(NA_character_, length(i))
  near <- !((y - k > 1 - 1e-9) %in% FALSE)
  ok <- !near & ns <= 15L
  s <- character(length(i))
  if (any(ok)) {
    dg <- formatC(k[ok] %% 10^ns, width = ns, format = "f", digits = 0, flag = "0")
    tm <- matrix(ch, nrow = length(ch), ncol = sum(ok))
    tm[sel, ] <- matrix(unlist(strsplit(dg, "", fixed = TRUE)), nrow = ns)
    # the first significant position of each value
    sig <- which(sel & (ch %in% as.character(1:9) | tm != "0"), arr.ind = TRUE)
    sig <- sig[!duplicated(sig[, 2L]), , drop = FALSE]
    first <- rep(NA_integer_, sum(ok))
    first[sig[, 2L]] <- sig[, 1L]
    full <- do.call(paste0, lapply(seq_along(ch), function(r) tm[r, ]))
    so <- ifelse(is.na(first), "", substring(full, first))
    if (!is.null(po$prefix)) {
      so <- paste0(po$prefix, so)
      err[ok][nchar(so) > length(ch)] <- "a PICTURE prefix and value longer than the template"
    }
    s[ok] <- so
  }
  err[!near & ns > 15L] <- "a PICTURE template with more than 15 digit selectors"
  err[near] <- paste0(
    "a PICTURE value whose scaled product ",
    fmt17(y[near]),
    " is just below an integer"
  )
  raise_first(err)
  out[i] <- s
  out
}

# The text of a value depends on the value alone, so each distinct value is
# written once and the texts are spread back to all values: the work grows with
# the number of values plus distinct values times entries, not values times
# entries.
apply_user_fmt <- function(x, uf, fmt) {
  if (length(x) < 2L) {
    return(apply_user_fmt_each(x, uf, fmt))
  }
  id <- value_group_id(x)
  if (is.null(id)) {
    return(apply_user_fmt_each(x, uf, fmt))
  }
  first <- which(!duplicated(id))
  if (length(first) == length(x)) {
    return(apply_user_fmt_each(x, uf, fmt))
  }
  apply_user_fmt_each(x[first], uf, fmt)[id]
}

# Group ids (1, 2, ... in order of first appearance) of values that are the
# same, keyed as fn_dd_key() keys them: numeric values by their bits (so
# special missing values .A-.Z and ._ and negative zero stay apart),
# character values by their text and their declared encoding (a latin1 and a
# UTF-8 value of the same text stay apart, each written with its own bytes).
# NULL for character values marked "bytes": they are written one by one.
value_group_id <- function(x) {
  if (!is.character(x)) {
    x <- as.double(x)
  }
  attributes(x) <- NULL
  key <- fn_dd_key(x)
  if (is.null(key)) {
    return(NULL)
  }
  names(key) <- paste0("k", seq_along(key))
  id <- vctrs::vec_group_id(vctrs::new_data_frame(key, n = length(x)))
  attributes(id) <- NULL
  id
}

apply_user_fmt_each <- function(x, uf, fmt) {
  w <- if (is.na(fmt$w)) uf$default_w else fmt$w
  ents <- if (is.character(x)) user_fmt_trimmed(uf$entries) else uf$entries
  hit <- user_fmt_match(x, uf, ents)
  out <- character(length(x))
  # the values of each entry (and those of no entry) written together; when
  # one fails, the first failing value in order is the one reported
  rows_group_apply(vctrs::vec_group_loc(hit)$loc, function(i) {
    k <- hit[i[1L]]
    out[i] <<- if (is.na(k)) {
      user_fmt_none_text(x[i], w)
    } else {
      user_fmt_entry_text(x[i], ents[[k]], w)
    }
  })
  out
}

# The text of values that no entry matches: character values as they are,
# missing values as their code, numbers in BESTw.
user_fmt_none_text <- function(v, w) {
  if (is.character(v)) {
    return(just_left(chr_rtrim(v), w))
  }
  out <- character(length(v))
  code <- sas_miss_code(v)
  mi <- !is.na(code)
  if (any(mi)) {
    out[mi] <- just_right_each(miss_text(code[mi]), w)
  }
  if (!all(mi)) {
    out[!mi] <- sas_fmt_best(v[!mi], w)
  }
  out
}

# The text of values that entry `e` matches.
user_fmt_entry_text <- function(v, e, w) {
  if (!is.null(e$nested)) {
    nf <- e$nested
    if (is.character(v) && isTRUE(nf$char) && identical(nf$name, "quote") && is.na(nf$w)) {
      # $QUOTE. without a width takes its width from the value
      out <- character(length(v))
      nb <- nchar(v, type = "bytes")
      for (b in unique(nb)) {
        j <- nb == b
        nf$w <- b + 2L
        out[j] <- sas_format(v[j], nf)
      }
    } else {
      out <- sas_format(v, nf)
    }
    # a nested user format writes its label on the left
    if (!is.character(v) && !is.null(user_fmt(nf$name, FALSE))) {
      return(just_left(trimws(out), w))
    }
    if (is.character(v)) {
      return(just_left(out, w))
    }
    # a numeric text as wide as the width or narrower keeps its place in the
    # nested format's own width (8 columns of BEST8. on the left of 10); a
    # wider one is right-aligned in the width
    wide <- nchar(out) > w
    if (any(wide)) {
      out[wide] <- just_right_each(trimws(out[wide]), w)
    }
    if (!all(wide)) {
      out[!wide] <- just_left(out[!wide], w)
    }
    return(out)
  }
  if (!is.null(e$picture)) {
    return(just_right_each(picture_text(v, e$label, e$picture), w))
  }
  rep(just_left(e$label, w), length(v))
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

# grepl(std_num_re, t) for one string `t` (not missing), by its characters:
# a sign, digits with at most one decimal point (at least one digit), an
# exponent of E or D, an optional sign and digits.
std_num_is1 <- function(t) {
  k <- utf8ToInt(t)
  n <- length(k)
  if (anyNA(k)) {
    return(grepl(std_num_re, t))
  }
  i <- 1L
  if (n && (k[1L] == 43L || k[1L] == 45L)) {
    i <- 2L
  }
  nd <- 0L
  while (i <= n && k[i] >= 48L && k[i] <= 57L) {
    i <- i + 1L
    nd <- nd + 1L
  }
  if (i <= n && k[i] == 46L) {
    i <- i + 1L
    while (i <= n && k[i] >= 48L && k[i] <= 57L) {
      i <- i + 1L
      nd <- nd + 1L
    }
  }
  if (nd == 0L) {
    return(FALSE)
  }
  if (i > n) {
    return(TRUE)
  }
  if (!k[i] %in% c(69L, 101L, 68L, 100L)) {
    return(FALSE)
  }
  i <- i + 1L
  if (i <= n && (k[i] == 43L || k[i] == 45L)) {
    i <- i + 1L
  }
  ne <- 0L
  while (i <= n && k[i] >= 48L && k[i] <= 57L) {
    i <- i + 1L
    ne <- ne + 1L
  }
  ne > 0L && i > n
}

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

# The number in the fields of the COMMA family (`mode` "comma": COMMA,
# DOLLAR, COMMAX, DOLLARX, PERCENT), of NLNUM and of TRAILSGN.  COMMA and
# NLNUM: a left parenthesis first makes the value negative; commas, blanks,
# dollar and percent signs, dashes after the first character and right
# parentheses are removed; NLNUM reads a trailing minus sign as the sign.
# TRAILSGN: a value in parentheses is negative, commas and blanks are
# removed, a trailing minus sign is the sign.  PERCENT divides by 100 when
# the field has a percent sign.
comma_clean <- function(t, pct_div, mode) {
  if (mode == "trailsgn") {
    # parentheses are not a sign: (12) is invalid
    neg <- rep(FALSE, length(t))
    t <- gsub("[, ]", "", t)
    trail <- endsWith(t, "-") & !startsWith(t, "-")
    t[trail] <- paste0("-", substr(t[trail], 1L, nchar(t[trail]) - 1L))
    return(list(t = t, neg = neg, pct = rep(FALSE, length(t))))
  }
  neg <- startsWith(t, "(")
  t[neg] <- substr(t[neg], 2L, nchar(t[neg]))
  pct <- pct_div & grepl("%", t, fixed = TRUE)
  lead <- startsWith(t, "-")
  trail <- mode == "nlnum" & !lead & grepl("-[,$%) ]*$", t)
  body <- ifelse(lead, substr(t, 2L, nchar(t)), t)
  # (a minus sign of an exponent stays: 1E-2 is 0.01)
  body <- gsub("(?<![EeDd])-", "", body, perl = TRUE)
  t <- paste0(ifelse(lead | trail, "-", ""), gsub("[,$%) ]", "", body))
  list(t = t, neg = neg, pct = pct)
}

month_num <- function(s) match(toupper(s), month_abb)

read_num_field <- function(s, fmt) {
  # the common fields of the INPUT statement first, as read_num_field_vec()
  # reads them: a plain decimal number (w.d, BESTw.) and a DATE9. date
  if (length(s) == 1L && !is.na(s)) {
    nm <- fmt$name
    if (nm %in% c("", "f", "best", "bestd")) {
      t <- strip_both(s)
      if (grepl("^-?[0-9]{1,15}(\\.[0-9]{0,15})?$", t)) {
        x <- as.numeric(t)
        d <- fmt$d
        if (!is.na(d) && d > 0 && !grepl(".", t, fixed = TRUE)) {
          x <- x / 10^d
        }
        return(list(v = x, ok = TRUE))
      }
    } else if (nm == "date") {
      t <- strip_both(s)
      if (grepl("^[0-9]{2}[A-Za-z]{3}[0-9]{4}$", t)) {
        x <- read_date9_vec(t)
        return(list(v = x, ok = !is.na(x)))
      }
    }
  }
  # any other field: the reading of all fields at once (read_num_field_vec());
  # a condition of the field is signalled
  r <- read_num_field_vec(s, fmt)
  if (!is.null(r$cond[[1L]])) {
    stop(r$cond[[1L]])
  }
  list(v = r$v, ok = r$ok)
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
      } else {
        # a value that is not quoted keeps its leading blanks
        t <- s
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
  # an R string cannot hold the byte 00
  if (any(hi == 0L)) {
    abort_unsupported("$HEX informat of the byte 00")
  }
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
      if (identical(chr_rtrim(en[["lo"]]), t)) {
        e <- en
        break
      }
    } else if (chr_cmp(t, chr_rtrim(en[["lo"]])) >= 0 && chr_cmp(t, chr_rtrim(en[["hi"]])) <= 0) {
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
  # one field that is a number (row-wise code): the steps below for it
  if (length(t) == 1L && !is.na(t) && std_num_is1(t)) {
    x <- as.numeric(chartr("dD", "ee", t))
    if (!is.na(d) && d > 0 && !grepl(".", t, fixed = TRUE)) {
      x <- x / 10^d
    }
    if (is.finite(x) && (x == 0 || abs(x) >= sas_double_min)) {
      return(list(v = x, ok = TRUE))
    }
    return(list(v = NA_real_, ok = FALSE))
  }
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
  if (length(sm)) {
    v[sm] <- sas_missing_vec(t[sm])
  }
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
  # a number below the smallest normal number is invalid data (1e-310)
  fin <- is.finite(x) & (x == 0 | abs(x) >= sas_double_min)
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

# Dates of three numeric fields in the order `order` ("ymd", "mdy", "dmy"):
# the fixed forms (yyyy-mm-dd for ymd, mm-dd-yyyy for the others, any
# separator that is not a letter or digit; eight and six digits) are read
# from their bytes at once (read_date3_fixed()); other texts go to
# read_date3_general().
read_date3_vec <- function(t, order) {
  if (!length(t)) {
    return(numeric())
  }
  out <- rep(NA_real_, length(t))
  done <- rep(FALSE, length(t))
  nb <- nchar(t, "bytes")
  for (len in c(10L, 8L, 6L)) {
    i <- which(nb == len)
    if (length(i)) {
      r <- read_date3_fixed(t[i], order, len)
      if (!is.null(r)) {
        out[i[r$ok]] <- r$v[r$ok]
        done[i[r$ok]] <- TRUE
      }
    }
  }
  if (!all(done)) {
    j <- which(!done)
    out[j] <- read_date3_general(t[j], order)
  }
  out
}

# Texts of `len` bytes (all of them): list(ok, v) with `ok` the texts of the
# fixed form, `v` their values; NULL when the bytes do not line up (texts
# whose encoding paste() changes).
read_date3_fixed <- function(t, order, len) {
  b <- charToRaw(paste(t, collapse = ""))
  if (length(b) != len * length(t)) {
    return(NULL)
  }
  b <- matrix(as.integer(b), nrow = len) - 48L
  # field positions (rows of b) and separator positions
  if (len == 10L) {
    if (order == "ymd") {
      f <- list(1:4, 6:7, 9:10)
      sep <- c(5L, 8L)
    } else {
      f <- list(1:2, 4:5, 7:10)
      sep <- c(3L, 6L)
    }
  } else if (len == 8L) {
    f <- if (order == "ymd") list(1:4, 5:6, 7:8) else list(1:2, 3:4, 5:8)
    sep <- integer()
  } else {
    f <- list(1:2, 3:4, 5:6)
    sep <- integer()
  }
  dig <- unlist(f)
  ok <- colSums(b[dig, , drop = FALSE] < 0L | b[dig, , drop = FALSE] > 9L) == 0L
  if (length(sep)) {
    # an ASCII byte that is not a letter or digit (bytes are minus 48 here)
    for (k in sep) {
      v <- b[k, ] + 48L
      ok <- ok &
        v >= 1L &
        v <= 127L &
        !(v >= 48L & v <= 57L) &
        !(v >= 65L & v <= 90L) &
        !(v >= 97L & v <= 122L)
    }
  }
  val <- function(rows) {
    out <- b[rows[1L], ]
    for (r in rows[-1L]) {
      out <- out * 10L + b[r, ]
    }
    out
  }
  yi <- switch(order, ymd = 1L, 3L)
  mi <- switch(order, ymd = 2L, mdy = 1L, dmy = 2L)
  di <- switch(order, ymd = 3L, mdy = 2L, dmy = 1L)
  y <- val(f[[yi]])
  m <- val(f[[mi]])
  d <- val(f[[di]])
  if (length(f[[yi]]) == 2L) {
    y <- y + 1900L + 100L * (y < 40L)
  }
  v <- rep(NA_real_, length(t))
  # years 1582-3999 by make_date(); other years, months and days by
  # valid_ymd_vec()
  inr <- ok & y >= 1582L & y <= 3999L & m >= 1L & m <= 12L & d >= 1L & d <= 31L
  i <- which(inr)
  if (length(i)) {
    v[i] <- as.numeric(lubridate::make_date(y[i], m[i], d[i])) + 3653
  }
  j <- which(ok & !inr)
  if (length(j)) {
    v[j] <- valid_ymd_vec(as.numeric(y[j]), as.numeric(m[j]), as.numeric(d[j]))
  }
  list(ok = ok, v = v)
}

read_date3_general <- function(t, order) {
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

# `overflow = TRUE`: minutes above 59 and seconds of 60 or more add up
# (10:61 is 11:01, as ANYDTTME and ANYDTDTM read them); otherwise invalid.
# Attribute "carry": the values with AM or PM whose parts would add up (not
# supported).
read_time_vec <- function(t, overflow = FALSE) {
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
  out[is.na(m[, 1]) | (!overflow & (mi > 59 | s >= 60))] <- NA_real_
  carry <- overflow & ap & !is.na(out) & (mi > 59 | s >= 60)
  carry[is.na(carry)] <- FALSE
  out[carry] <- NA_real_
  attr(out, "carry") <- carry
  out
}

# An ISO 8601 date and time.  Attribute "range": the values written in the
# form but with an hour above 23, minutes above 59 or seconds of 60 or more
# (their value here is the sum of the parts, hour 24 the next day, or missing).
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
  range <- !is.na(dd) & (h > 23 | mi > 59 | s >= 60)
  range[is.na(range)] <- FALSE
  out[is.na(m[, 1]) | h > 24 | mi > 59 | s >= 60] <- NA_real_
  attr(out, "range") <- range
  out
}

read_datetime_vec <- function(t, overflow = FALSE) {
  m <- re_caps(t, "^([0-9]{1,2}[-/ ]?[A-Za-z]{3}[-/ ]?([0-9]{4}|[0-9]{2}))(([: ]|:[ ]*)(.*))?$")
  dd <- read_date9_vec(gsub("[-/ ]", "", m[, 1]))
  tm <- rep(0, length(t))
  has <- !is.na(m[, 5]) & nzchar(m[, 5])
  tv <- read_time_vec(trimws(m[has, 5]), overflow)
  tm[has] <- tv
  carry <- rep(FALSE, length(t))
  carry[has] <- attr(tv, "carry")
  out <- dd * 86400 + tm
  out[is.na(m[, 1])] <- NA_real_
  # values whose time would add up with AM or PM (read_time_vec())
  attr(out, "carry") <- carry & !is.na(m[, 1])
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
  # a year and a quarter (20Q3 is 1 July 2020)
  try_next(function(s) {
    m <- re_caps(s, "^([0-9]{2}|[0-9]{4})[Qq]([1-4])$")
    valid_ymd_vec(
      expand_year_vec(as.numeric(m[, 1]), nchar(m[, 1])),
      (as.numeric(m[, 2]) - 1) * 3 + 1,
      1
    )
  })
  out
}

read_comma_num_vec <- function(s, d, swap = FALSE, pct_div = FALSE, mode = "comma") {
  t <- strip_both(s)
  n <- length(t)
  v <- rep(NA_real_, n)
  ok <- rep(TRUE, n)
  live <- which(!(!nzchar(t) | t == "."))
  t <- t[live]
  if (swap) {
    t <- chartr(",.", ".,", t)
  }
  cl <- comma_clean(t, pct_div, mode)
  t <- cl$t
  neg <- cl$neg
  pct <- cl$pct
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
    if (length(short)) {
      cond[short] <- list(unsupported_cond(
        "HEX16. informat with fewer than 16 hexadecimal digits"
      ))
    }
    i <- which(hex & nchar(t) == 16L)
    if (length(i)) {
      st <- rep(seq(1L, 15L, 2L), length(i))
      b <- as.raw(strtoi(substring(rep(t[i], each = 8L), st, st + 1L), 16L))
      x <- readBin(b, "double", n = length(i), size = 8L, endian = "big")
      # NaN / infinity bit patterns are not supported
      fin <- is.finite(x)
      v[i[fin]] <- x[fin]
      ok[i[fin]] <- TRUE
      if (!all(fin)) {
        cond[i[!fin]] <- list(unsupported_cond("HEX16. informat of an infinity or NaN bit pattern"))
      }
    }
    return(list(v = v, ok = ok, cond = cond))
  }
  long <- which(hex & nchar(t) > 13L)
  if (length(long)) {
    cond[long] <- list(unsupported_cond(paste0(
      "HEX",
      w,
      ". informat with more than 13 hexadecimal digits"
    )))
  }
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
  d <- fmt$d
  t <- strip_both(s)
  v <- rep(NA_real_, n)
  ok <- rep(TRUE, n)
  # a missing value (from R code): the field-by-field reader stopped on it
  if (anyNA(t)) {
    cond[is.na(t)] <- list(simpleError("missing value where TRUE/FALSE needed"))
  }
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
  } else if (nm %in% c("comma", "dollar", "trailsgn", "commax", "dollarx", "percent", "nlnum")) {
    if (nm == "trailsgn") {
      plus <- grepl("\\+$", tl)
      sl[plus] <- sub("\\+\\s*$", "", sl[plus])
    }
    put(read_comma_num_vec(
      sl,
      d,
      swap = nm %in% c("commax", "dollarx"),
      pct_div = nm == "percent",
      mode = if (nm %in% c("trailsgn", "nlnum")) nm else "comma"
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
        # a date followed by a colon (a datetime cut by the width): not known
        dc <- which(grepl("^[0-9]{1,2}[A-Za-z]{3}[0-9]{2,4}:", tl))
        if (length(dc)) {
          xcond[dc] <- list(unsupported_cond(paste0(
            "informat ",
            fmt$text,
            " of a date and a time"
          )))
        }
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
        # a year and a month (202403, 2024-03): the first day of the month
        ym <- re_caps(tl, "^([0-9]{4})-?([0-9]{2})$")
        k <- which(!is.na(ym[, 1]))
        x[k] <- valid_ymd_vec(as.numeric(ym[k, 1]), as.numeric(ym[k, 2]), 1)
      },
      e8601dt = ,
      is8601dt = {
        x <- read_iso_dt_vec(tl)
        # an hour above 23, minutes above 59, seconds of 60 or more: missing
        # without an error
        rg <- attr(x, "range")
        x <- as.vector(x)
        x[rg] <- NA_real_
        xok <- !is.na(x) | rg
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
        # a value that ends with a period (1:02:03.) is invalid
        x[endsWith(tt, ".")] <- NA_real_
      },
      e8601tm = ,
      is8601tm = {
        # only hh:mm and hh:mm:ss[.fff] with two-digit parts; an hour above
        # 23, minutes above 59 or seconds of 60 or more: missing without an
        # error
        m <- re_caps(tl, "^([0-9]{2}):([0-9]{2})(:([0-9]{2})(\\.[0-9]*)?)?$")
        form <- !is.na(m[, 1])
        x <- read_time_vec(tl, overflow = TRUE)
        x[!form] <- NA_real_
        sec <- ifelse(!is.na(m[, 4]) & nzchar(m[, 4]), suppressWarnings(as.numeric(m[, 4])), 0)
        rg <- form & (as.numeric(m[, 1]) > 23 | as.numeric(m[, 2]) > 59 | sec >= 60)
        rg[is.na(rg)] <- FALSE
        x[rg] <- NA_real_
        xok <- !is.na(x) | rg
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
        # other values: a leading minus sign, parts separated by colons, a
        # fraction of the last part; AM/PM and periods as separators are
        # invalid
        nd <- which(!dg)
        neg <- startsWith(tl[nd], "-")
        tt <- ifelse(neg, substring(tl[nd], 2L), tl[nd])
        y <- floor(read_time_vec(tt))
        y[neg] <- -y[neg]
        y[!grepl("^[0-9]+(:[0-9]+){1,2}(\\.[0-9]*)?$", tt)] <- NA_real_
        x[nd] <- y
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
        x[tonly] <- read_time_vec(tl[tonly], overflow = TRUE)
        # other times (a minus sign, AM/PM, one-digit minutes)
        ot <- anydt_time_vec(tl)
        carry <- attr(ot, "carry")
        tonly <- tonly | !is.na(ot)
        x[tonly & is.na(x)] <- ot[tonly & is.na(x)]
        r <- which(!tonly)
        y <- read_iso_dt_vec(tl[r])
        # an ISO 8601 value with a part out of range: missing without an error
        rg <- attr(y, "range")
        y <- as.vector(y)
        y[rg] <- NA_real_
        k <- is.na(y) & !rg
        dtv <- read_datetime_vec(tl[r][k], overflow = TRUE)
        carry[r[k]] <- carry[r[k]] | attr(dtv, "carry")
        y[k] <- dtv
        k <- is.na(y) & !rg
        dd <- anydt_date_alone(tl[r][k], xcond, r[k], fmt)
        xcond <- attr(dd, "cond")
        y[k] <- ifelse(is.na(dd), NA_real_, dd * 86400)
        x[r] <- y
        # a value that ends with a period (a fraction cut by the width) is invalid
        x[endsWith(tl, ".")] <- NA_real_
        xok <- (!is.na(x) | tonly | seq_along(tl) %in% r[rg]) & !endsWith(tl, ".")
        xcond[which(carry)] <- list(anydt_carry_cond(fmt))
      },
      anydttme = {
        x <- anydt_time_vec(tl)
        carry <- attr(x, "carry")
        x <- as.vector(x)
        k <- which(is.na(x))
        dtv <- read_iso_dt_vec(tl[k])
        rg <- which(attr(dtv, "range"))
        if (length(rg)) {
          xcond[k[rg]] <- list(unsupported_cond(paste0(
            "informat ",
            fmt$text,
            " of an ISO 8601 datetime with a part out of range"
          )))
        }
        dtv <- as.vector(dtv)
        j <- is.na(dtv)
        dtv[j] <- read_datetime_vec(tl[k][j])
        x[k] <- ifelse(is.na(dtv), NA_real_, dtv - floor(dtv / 86400) * 86400)
        # a date alone is the time 0
        k <- which(is.na(x))
        dd <- anydt_date_alone(tl[k], xcond, k, fmt)
        xcond <- attr(dd, "cond")
        x[k] <- ifelse(is.na(dd), NA_real_, 0)
        xcond[which(carry)] <- list(anydt_carry_cond(fmt))
      },
      {
        xcond[] <- list(unsupported_cond(paste0("informat ", fmt$text)))
      }
    )
    put(list(v = x, ok = xok %||% !is.na(x), cond = xcond))
  }
  list(v = v, ok = ok, cond = cond)
}

# A date alone read by ANYDTDTM or ANYDTTME (read_anydate_vec()): three
# one-digit numbers separated by commas (1,2,3, the measured form) are
# invalid; other values with a comma are not known (their condition in `cond`
# at rows `rows`, returned as attribute "cond").
anydt_date_alone <- function(t, cond, rows, fmt) {
  dd <- read_anydate_vec(t)
  comma <- grepl(",", t, fixed = TRUE)
  dd[comma] <- NA_real_
  odd <- which(comma & !grepl("^[0-9],[0-9],[0-9]$", t))
  if (length(odd)) {
    cond[rows[odd]] <- list(unsupported_cond(paste0(
      "informat ",
      fmt$text,
      " of a value with a comma"
    )))
  }
  attr(dd, "cond") <- cond
  dd
}

# A time of the ANYDT informats: TIME's reading (a minus sign, AM/PM) of the
# values with a colon; periods as separators (23.59.59) are invalid.
anydt_time_vec <- function(t) {
  neg <- startsWith(t, "-")
  tt <- ifelse(neg, substring(t, 2L), t)
  x <- read_time_vec(tt, overflow = TRUE)
  # parts that add up: only without a sign and without AM or PM (attribute
  # "carry": the other values whose parts would add up, not supported)
  carry <- attr(x, "carry") | (neg & !is.na(x) & is.na(read_time_vec(tt)))
  x <- as.vector(x)
  x[neg] <- -x[neg]
  x[carry] <- NA_real_
  bad <- !grepl(":", tt, fixed = TRUE) | grepl("^[0-9]+\\.[0-9]+\\.", tt)
  x[bad] <- NA_real_
  attr(x, "carry") <- carry & !bad
  x
}

# The condition of the ANYDTTME / ANYDTDTM values whose parts would add up
# with a sign or AM/PM (anydt_time_vec(), read_datetime_vec()).
anydt_carry_cond <- function(fmt) {
  unsupported_cond(paste0(
    "informat ",
    fmt$text,
    " of a time with AM, PM or a sign whose minutes or seconds are out of range"
  ))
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
      # a value that is not quoted keeps its leading blanks
      t[!lit] <- s[!lit]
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
    # an R string cannot hold the byte 00
    if (length(nul)) {
      cond[i[nul]] <- list(unsupported_cond("$HEX informat of the byte 00"))
    }
    keep <- !seq_along(i) %in% nul
    if (any(keep)) {
      all <- rawToChar(b[!row %in% nul])
      Encoding(all) <- "bytes"
      ends <- cumsum(np[keep])
      txt <- substring(all, ends - np[keep] + 1L, ends)
      Encoding(txt) <- "unknown"
      v[i[keep]] <- txt
    }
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
      m <- chr_rtrim(en[["lo"]]) == t[i]
      m <- m %in% TRUE
    } else {
      m <- chr_cmp(t[i], chr_rtrim(en[["lo"]])) >= 0 &
        chr_cmp(t[i], chr_rtrim(en[["hi"]])) <= 0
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
  # one value (row-wise code): put_value1() where it applies
  if (is.null(align)) {
    one <- put_value1(x, fmt)
    if (!is.null(one)) {
      return(one)
    }
  }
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
      c = {
        lp <- (w - nchar(s)) %/% 2
        just_left_each(paste0(strrep(" ", lp), s), w)
      }
    )
  }
  out
}

# PUT() of one value with a parsed format of a given width: the text
# sas_format() writes, by the same steps without the vector bookkeeping, for
#   - a character value of ASCII bytes with $w. or $CHARw.;
#   - a number (not missing, finite, 0 or normal) with
#       BESTw. (sas_fmt_best()),
#       w.d, Fw.d, Zw.d and COMMAw.d when the full text with d decimals
#       (at most 14) of a value below 1E15 fits (the first step of the fit
#       ladder, fit_number_v()),
#       the date formats DATE, YYMMDD, MMDDYY, DDMMYY (with separator
#       variants), E8601DA, IS8601DA and the datetime formats DATETIME,
#       E8601DT, IS8601DT for dates from 1582 to 9999 (fmt_date_v()).
# NULL for every other call (sas_format() then gives the text or the error);
# user formats of the session are left to sas_format().
put_value1 <- function(x, fmt) {
  if (length(x) != 1L || !is.list(fmt) || !(is.character(x) || is.double(x)) || is.na(x)) {
    return(NULL)
  }
  name <- fmt$name
  w <- fmt$w
  if (!is.character(name) || length(name) != 1L || is.na(name) || length(w) != 1L || is.na(w)) {
    return(NULL)
  }
  if (!is.numeric(w) || w < 1 || w > 32767 || w != trunc(w)) {
    return(NULL)
  }
  w <- as.integer(w)
  char <- isTRUE(fmt$char)
  if (is.character(x)) {
    if (!char || !name %in% c("", "char") || !is.null(user_fmt(name, TRUE)) || chr_any_wide(x)) {
      return(NULL)
    }
    n <- nchar(x)
    return(if (n >= w) substr(x, 1L, w) else paste0(x, strrep(" ", w - n)))
  }
  if (
    char || !is.finite(x) || (x != 0 && abs(x) < sas_double_min) || !is.null(user_fmt(name, FALSE))
  ) {
    return(NULL)
  }
  if (name == "best") {
    return(sas_fmt_best(x, w))
  }
  fd <- fmt$d
  if (length(fd) != 1L) {
    return(NULL)
  }
  if (!is.na(fd) && (!is.numeric(fd) || fd != trunc(fd))) {
    return(NULL)
  }
  d <- if (is.na(fd)) 0L else as.integer(fd)
  if (name %in% c("", "f", "z", "comma")) {
    a <- abs(x)
    if (d < 0L || d > 14L || a >= 1e15 || (d > 0L && x == trunc(x) && a * 10^d >= 2^53)) {
      return(NULL)
    }
    t <- display_round_1(x, d)
    if (is.null(t)) {
      return(NULL)
    }
    if (name == "comma") {
      t <- add_commas(t)
    }
    neg <- x < 0
    k <- w - nchar(t) - neg
    if (k < 0L) {
      return(NULL)
    }
    if (name == "z") {
      return(paste0(if (neg) "-", strrep("0", k), t))
    }
    return(paste0(strrep(" ", k), if (neg) "-", t))
  }
  bn <- fmt_base_name(name)
  if (is.null(bn) || !bn$base %in% put1_date_bases) {
    return(NULL)
  }
  put_date1(x, bn$base, w, bn$sep, fd)
}

put1_date_bases <- c(
  "date",
  "yymmdd",
  "mmddyy",
  "ddmmyy",
  "e8601da",
  "is8601da",
  "datetime",
  "e8601dt",
  "is8601dt"
)

# fmt_date_v() of one value `v` (finite) for the bases of put1_date_bases:
# the text, or NULL where fmt_date_v() writes asterisks for the range or
# fails loud.
put_date1 <- function(v, base, w, sep, d) {
  if (base %in% c("datetime", "e8601dt", "is8601dt")) {
    nd <- if (is.na(d)) 0L else d
    r <- round_half_away_v(v, nd)
    m <- 10^nd
    if (v < 0 && abs(v) * m - floor(abs(v) * m) == 0.5) {
      r$r <- -floor(abs(v) * m) / m
    }
    if (!is.na(r$err) || near_half_below(v, nd)) {
      return(NULL)
    }
    v <- r$r
  }
  dd <- if (base %in% dt_fmt_bases) floor(v / 86400) else floor(v)
  if (dd < -138061 || dd > 2936548) {
    return(NULL)
  }
  p <- civil(dd)
  if (base %in% y9999_fmt_bases && p$y > 9999) {
    return(NULL)
  }
  b <- date_body_v(base, p, v, w, sep, d)
  if (!is.na(b$err)) {
    return(NULL)
  }
  s <- b$text
  if (nchar(s) > w) stars(w) else pad_left(s, w)
}

#' @export
sas_f_input <- function(s, fmt, qq = "", .at = NULL) {
  r <- input_read(s, fmt, .at)
  if (r$nbad > 0L && qq != "??") {
    rt_error(
      if (qq == "?") NULL else paste0("NOTE: Invalid argument to function INPUT", at_text(.at), ".")
    )
    # the call is also listed in the "Mathematical operations could not be performed" NOTE
    # (not for a character informat such as $HEX)
    if (qq == "" && !is.null(.at) && !r$is_char) log_place("math.failed", at = .at)
  }
  input_pad(r)
}

# The values of INPUT without its NOTEs: list(v = the values, nbad = the
# number of invalid fields, is_char).
input_read <- function(s, fmt, .at = NULL) {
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
  nbad <- 0L
  # one field that is not missing, no user informat (row-wise code): the
  # steps below for it
  if (
    length(s) == 1L &&
      is.character(s) &&
      !is.na(s) &&
      is.null(user_fmt(fmt$name, fmt$char, "invalue"))
  ) {
    t <- s
    if (!is.na(w) && nchar(t) > w) {
      t <- substr(t, 1L, w)
    }
    # the standard numeric informats: read_num_field_vec() reads the field
    # with read_std_num_vec() (a blank field or a period is missing)
    r <- if (!fmt$char && fmt$name %in% c("", "f", "best", "bestd", "e")) {
      read_std_num_vec(t, fmt$d)
    } else {
      informat_read_vec(t, fmt)
    }
    if (length(r$cond[[1L]])) {
      stop(r$cond[[1L]])
    }
    vals <- if (is_char) as.character(r$v) else as.numeric(r$v)
    return(list(v = vals, nbad = sum(!r$ok), is_char = is_char, w = w))
  }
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
    nbad <- sum(!r$ok[idx])
  }
  list(v = vals, nbad = nbad, is_char = is_char, w = w)
}

# The values of input_read() at the width of a character informat.
input_pad <- function(r) {
  if (r$is_char && !is.na(r$w)) sas_as_char(r$v, r$w) else r$v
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
  fmt_arg_check(w, d)
  for (sp in Filter(function(t) !is.na(t) && nzchar(trimws(t)), unique(fmt))) {
    putn_check(putn_spec(sp, NULL, NULL), "format")
  }
  n <- length(x)
  loc <- fmt_arg_groups(n, fmt, w, d)
  # one format, width and decimals for all values (the usual call)
  if (length(loc) == 1L) {
    return(sas_format(x, putn_spec(fmt[1L], w[1L], d[1L])))
  }
  # a format, width or decimals per row: the values of each distinct
  # combination written together
  fmt <- rep_len(fmt, n)
  w <- fmt_arg_rep(w, n)
  d <- fmt_arg_rep(d, n)
  out <- character(n)
  rows_group_apply(loc, function(i) {
    out[i] <<- sas_format(x[i], putn_spec(fmt[i[1L]], w[i[1L]], d[i[1L]]))
  })
  out
}
#' @export
sas_f_putc <- function(x, fmt, w = NULL) sas_f_putn(x, fmt, w)

putn_spec <- function(text, w, d) {
  f <- sas_fmt_text(text)
  # the optional width/decimals override the format's only when valid (else
  # see fn_policy: a width that is not a whole number is invalid, the row's
  # result is replaced there)
  if (!is.null(w) && !is.na(w) && w >= 1 && w < 1e300 && w == trunc(w)) {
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

# The width and decimals arguments of PUTN, PUTC, INPUTN and INPUTC: numbers
# (one per row or one for all rows), or omitted.
fmt_arg_check <- function(w, d) {
  for (a in list(w, d)) {
    if (!is.null(a) && !is.numeric(a) && !all(is.na(a))) {
      abort_unsupported(
        "PUTN, PUTC, INPUTN or INPUTC with a width or decimals that is not a number"
      )
    }
  }
  invisible()
}
fmt_arg_rep <- function(a, n) if (is.null(a)) NULL else rep_len(as.numeric(a), n)

# The rows of each distinct combination of the per-row arguments (format,
# width, decimals; NULL ones left out) of PUTN, PUTC, INPUTN and INPUTC, in
# the order of their first rows: one group when every argument is a single
# value.
fmt_arg_groups <- function(n, ...) {
  if (n == 0L) {
    return(list())
  }
  a <- Filter(Negate(is.null), list(...))
  if (all(lengths(a) == 1L)) {
    return(list(seq_len(n)))
  }
  a <- lapply(a, rep_len, n)
  names(a) <- paste0("a", seq_along(a))
  vctrs::vec_group_loc(vctrs::new_data_frame(a, n = n))$loc
}

# Calls f(i) for each group of rows i (groups in the order of their first
# rows).  When groups fail, the error of the earliest failing row is
# signalled, as a loop over the rows would: a failing group is run again on
# its leading rows to find its first failing row, and groups that start after
# the earliest failure found so far are not run.
rows_group_apply <- function(loc, f) {
  fail <- NULL
  fail_row <- Inf
  for (i in loc) {
    if (i[1L] >= fail_row) {
      break
    }
    e <- rows_group_try(f, i)
    if (is.null(e)) {
      next
    }
    lo <- 1L
    hi <- length(i)
    while (lo < hi) {
      mid <- (lo + hi) %/% 2L
      e2 <- rows_group_try(f, i[seq_len(mid)])
      if (is.null(e2)) {
        lo <- mid + 1L
      } else {
        hi <- mid
        e <- e2
      }
    }
    if (i[hi] < fail_row) {
      fail_row <- i[hi]
      fail <- e
    }
  }
  if (!is.null(fail)) {
    stop(fail)
  }
  invisible()
}
rows_group_try <- function(f, i) {
  tryCatch(
    {
      f(i)
      NULL
    },
    error = function(e) e
  )
}

#' @export
sas_f_inputn <- function(s, fmt, w = NULL, d = NULL, .at = NULL) {
  fmt_arg_check(w, d)
  for (sp in Filter(function(t) !is.na(t) && nzchar(trimws(t)), unique(fmt))) {
    putn_check(putn_spec(sp, NULL, NULL), "informat")
  }
  # invalid data: missing result, only the mathematical-operations NOTE and
  # _ERROR_ (once per invalid value); the values of each distinct informat,
  # width and decimals are read together
  n <- length(s)
  loc <- fmt_arg_groups(n, fmt, w, d)
  fmt <- rep_len(fmt, n)
  w <- fmt_arg_rep(w, n)
  d <- fmt_arg_rep(d, n)
  out <- numeric(n)
  nbad <- 0L
  rows_group_apply(loc, function(i) {
    f <- putn_spec(fmt[i[1L]], w[i[1L]], d[i[1L]])
    out[i] <<- as.numeric(sas_f_input(s[i], f, qq = "??"))
    t <- if (is.numeric(s)) sas_fmt_best(s[i], 12L) else s[i]
    if (!is.na(f$w)) {
      long <- which(nchar(t) > f$w)
      t[long] <- substr(t[long], 1L, f$w)
    }
    u <- unique(t)
    nbad <<- nbad + sum(!informat_read_vec(u, f)$ok[match(t, u)])
  })
  if (nbad > 0L) {
    note_math(.at, nbad)
  }
  out
}
#' @export
sas_f_inputc <- function(s, fmt, w = NULL) {
  fmt_arg_check(w, NULL)
  for (sp in Filter(function(t) !is.na(t) && nzchar(trimws(t)), unique(fmt))) {
    f <- putn_spec(sp, NULL, NULL)
    f$char <- TRUE
    putn_check(f, "informat")
  }
  # the values of each distinct informat and width read together; the
  # invalid-argument NOTE once per invalid value
  n <- length(s)
  loc <- fmt_arg_groups(n, fmt, w)
  fmt <- rep_len(fmt, n)
  w <- fmt_arg_rep(w, n)
  out <- character(n)
  rows_group_apply(loc, function(i) {
    f <- putn_spec(fmt[i[1L]], w[i[1L]], NULL)
    f$char <- TRUE
    r <- input_read(s[i], f)
    input_notes(r$nbad)
    out[i] <<- chr_rtrim(input_pad(r))
  })
  out
}

# The invalid-argument NOTE of INPUTC once per invalid value (rt_error()
# keeps at most 1000 NOTEs).
input_notes <- function(nbad) {
  if (nbad < 1L) {
    return(invisible())
  }
  note <- "NOTE: Invalid argument to function INPUT."
  rt_error(note)
  rt <- rt_diag()
  k <- min(nbad - 1L, max(0L, 1000L - length(rt$notes)))
  if (k > 0L) {
    rt$notes <- c(rt$notes, rep(note, k))
  }
  invisible()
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
  vo <- v[ok]
  each <- fmt_d(vo, w, p)
  e_form <- grepl("E", each, fixed = TRUE)
  nz <- vo != 0 & !e_form
  d <- 0L
  if (any(nz)) {
    s <- trimws(each[nz])
    dot <- grepl(".", s, fixed = TRUE)
    d <- min(ifelse(dot, nchar(sub("^[^.]*\\.", "", s)), 0L))
  }
  txt <- each
  fix <- which(!e_form & (vo != 0 | any(nz)))
  if (length(fix)) {
    x <- vo[fix]
    r <- display_round_v(x, d)
    # the first value in order that cannot be written fails loud
    bad <- which(!is.na(r$err) | is.na(r$text))
    if (length(bad)) {
      b <- bad[1L]
      if (!is.na(r$err[b])) {
        abort_unsupported(r$err[b])
      }
      abort_unsupported(paste0(
        "format D",
        w,
        ".",
        p,
        " of ",
        format(x[b], digits = 17),
        " in a column"
      ))
    }
    txt[fix] <- just_right_each(paste0(ifelse(x < 0, "-", ""), r$text), w)
  }
  out[ok] <- txt
  if (d > 0L) {
    out[!ok] <- just_right(paste0(".", strrep(" ", d)), w)
  }
  out
}
