# Differential tests of the vectorised character and date functions: the
# row-wise implementations they replaced are kept here as references.  Each
# vectorised function must give identical() values and the same conditions
# (class and message) as its previous implementation on random and edge inputs.

# The value of `expr` with every condition it signals (class and message, in
# order); an error ends the evaluation.
fn_capture <- function(expr) {
  conds <- list()
  value <- withCallingHandlers(
    tryCatch(expr, error = function(e) {
      conds[[length(conds) + 1L]] <<- list(class = class(e), msg = conditionMessage(e))
      structure(list(), class = "fn_capture_error")
    }),
    warning = function(w) {
      conds[[length(conds) + 1L]] <<- list(class = class(w), msg = conditionMessage(w))
      invokeRestart("muffleWarning")
    },
    message = function(m) {
      conds[[length(conds) + 1L]] <<- list(class = class(m), msg = conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  list(value = value, conds = conds)
}

# new and the previous implementation give identical values, conditions and run-time diagnostics
# (each runs with a fresh run-time state: NOTEs, _ERROR_, log places)
expect_same_as_prev <- function(new, prev, info = NULL) {
  old_rt <- .active$rt
  on.exit(.active$rt <- old_rt, add = TRUE)
  .active$rt <- new_rt_state()
  a <- fn_capture(new)
  rt_a <- as.list(.active$rt, sorted = TRUE)
  .active$rt <- new_rt_state()
  b <- fn_capture(prev)
  rt_b <- as.list(.active$rt, sorted = TRUE)
  testthat::expect_identical(a$value, b$value, info = info)
  testthat::expect_identical(a$conds, b$conds, info = info)
  testthat::expect_identical(rt_a, rt_b, info = info)
}

# Random ASCII strings: letters, digits, punctuation, blanks, control
# characters, empty strings and long values.
fn_rand_ascii <- function(n, maxlen = 12L, pool = NULL) {
  pool <- pool %||%
    c(
      letters[1:6],
      LETTERS[1:6],
      as.character(0:9),
      " ",
      " ",
      " ",
      strsplit("!\"#$%&'()*+,-./:;<=>?@[\\]^_`{|}~", "")[[1]],
      "\t",
      "\n",
      "\r",
      "\001",
      "\177"
    )
  len <- sample(c(0L, seq_len(maxlen)), n, replace = TRUE)
  out <- vapply(len, function(k) paste(sample(pool, k, replace = TRUE), collapse = ""), "")
  out[sample(n, max(1L, n %/% 50))] <- strrep("ab, c.", 40)
  out
}

# Random strings that mix ASCII with characters outside ASCII (Latin-1
# letters and symbols, whose classes are documented, and a few others).
fn_rand_mixed <- function(n, maxlen = 10L) {
  pool <- c(
    letters[1:4],
    LETTERS[1:3],
    as.character(0:3),
    " ",
    " ",
    ",",
    ".",
    "-",
    intToUtf8(c(0xA0, 0xA9, 0xB5, 0xC0, 0xC9, 0xD7, 0xDF, 0xE9, 0xF6, 0xFF), multiple = TRUE)
  )
  fn_rand_ascii(n, maxlen, pool)
}

# Numbers of every magnitude: whole numbers (small, 1E11-1E16, 2^53, 1E31-1E33),
# values with decimals (1E-7 to 1E15), halves and other display-rounding edges.
fn_num_mix <- function(n) {
  k <- n %/% 8L
  s <- sample(c(-1, 1), n, replace = TRUE)
  c(
    round(runif(k, -1e4, 1e4)),
    round(runif(k, 1e11, 1e16)) * s[1:k],
    runif(k, -1e3, 1e3),
    runif(k, 0, 1) * 10^sample(-8:0, k, replace = TRUE),
    runif(k, 1e9, 1e15) * s[1:k] + 0.5,
    c(
      1e31,
      -1e31,
      1e32,
      -1e32,
      1e33,
      2^53,
      2^53 + 2,
      1e-5,
      9.99999e-6,
      1e-300,
      0.1 + 0.2,
      2.675,
      1.005
    ),
    sample(c(0.5, 1.5, 2.5, 123456789012.5, 12345678901.25, 99999999999.95), k, replace = TRUE) *
      s[1:k],
    signif(runif(n - 6L * k - 13L, -1e6, 1e6), sample(1:15, n - 6L * k - 13L, replace = TRUE))
  )
}

# Evaluate `expr` as code inside a byte-text call does (chr_bytes_call()).
fn_in_bytes <- function(expr) {
  old <- .active$chr_bytes
  .active$chr_bytes <- TRUE
  on.exit(.active$chr_bytes <- old, add = TRUE)
  expr
}

# Edge numeric values: missing kinds, -0, infinities, 2^31 and 2^53
# boundaries, fractions.
fn_edge_num <- c(
  NA_real_,
  NaN,
  -0,
  0,
  0.5,
  -0.5,
  0.999,
  1,
  -1,
  2,
  -2,
  3.7,
  -3.7,
  7,
  -7,
  40,
  -40,
  250,
  -250,
  2^31 - 1,
  -(2^31 - 1),
  2^31,
  -2^31,
  2^53,
  2^53 + 2,
  1e300,
  -1e300,
  Inf,
  -Inf
)

# Previous implementations ---------------------------------------------------

# ANY* / NOT* (class_pos())
prev_class_pos <- function(x, mods, negate, start) {
  if (chr_any_wide(x)) {
    return(prev_class_pos_wide(as_sas_chr(x), mods, negate, start))
  }
  set <- any_class_chars(mods)
  prev_rowwise(
    function(s, st) {
      if (!is.na(st) && abs(st) >= 2^31) {
        return(NA_real_)
      }
      ch <- chars_of(s)
      hit <- ch %in% set
      if (negate) {
        hit <- !hit
      }
      n <- length(ch)
      if (is.na(st)) {
        st <- 1
      }
      # a start position that truncates to 0 finds nothing
      st <- trunc(st)
      if (st == 0) {
        return(0)
      }
      if (st >= 0) {
        w <- which(hit & seq_len(n) >= max(st, 1))
        if (length(w) == 0) 0 else as.numeric(w[1])
      } else {
        w <- which(hit & seq_len(n) <= -st)
        if (length(w) == 0) 0 else as.numeric(max(w))
      }
    },
    as_sas_chr(x),
    start,
    type = numeric(1)
  )
}

prev_class_pos_wide <- function(x, mods, negate, start) {
  set <- any_class_chars(mods)
  prev_rowwise(
    function(s, st) {
      if (!is.na(st) && abs(st) >= 2^31) {
        return(NA_real_)
      }
      ch <- chars_of(chr_utf8(s))
      if (length(ch) == 0) {
        return(0)
      }
      nb <- nchar(ch, type = "bytes")
      lead <- cumsum(c(1L, nb[-length(nb)]))
      cp <- vapply(ch, utf8ToInt, 0L, USE.NAMES = FALSE)
      wide <- cp >= 0x80
      hit <- ch %in% set
      if (any(wide)) {
        cls <- class_of_wide(cp[wide], mods)
        if (anyNA(cls)) {
          abort_unsupported(
            "a character class function with a character outside ASCII whose class is not documented"
          )
        }
        hit[wide] <- cls
      }
      if (negate) {
        hit <- !hit
      }
      if (is.na(st)) {
        st <- 1
      }
      st <- trunc(st)
      if (st == 0) {
        return(0)
      }
      if (st > 0) {
        w <- which(hit & lead >= st)
        if (length(w) == 0) 0 else as.numeric(lead[w[1]])
      } else {
        w <- which(hit & lead <= -st)
        if (length(w) == 0) 0 else as.numeric(lead[max(w)])
      }
    },
    x,
    start,
    type = numeric(1)
  )
}

# CATX
prev_cat_num_text <- function(a) {
  a[!is.na(a) & a == 0] <- 0
  whole <- !is.na(a) & a == trunc(a)
  strip_both(ifelse(whole, prev_sas_fmt_best(a, 32L), prev_sas_fmt_best(a, 12L)))
}

prev_cat_item <- function(a, trim) if (is.numeric(a)) prev_cat_num_text(a) else trim(a)

prev_catx <- function(sep, ..., .at = NULL, .len = 200L, .self = FALSE) {
  if (chr_any_wide(sep, ...)) {
    return(chr_bytes_call(
      "catx",
      sys.function(),
      c(list(sep), list(...), list(.at = .at, .len = .len, .self = .self)),
      chr = TRUE
    ))
  }
  args <- list(...)
  # numeric items: BEST32. without blanks (missing values are written, not
  # skipped: '.', 'A'); only blank character items are skipped
  parts <- lapply(args, prev_cat_item, trim = strip_both)
  n <- max(lengths(parts), length(sep))
  parts <- lapply(parts, rep_len, n)
  sep <- rep_len(sep, n)
  vapply(
    seq_len(n),
    function(i) {
      v <- vapply(parts, `[`, character(1), i)
      keep <- nzchar(v)
      out <- paste(v[keep], collapse = sep[i])
      if (nchar(out) > .len) {
        if (isTRUE(.self)) {
          abort_unsupported(
            "CATX result longer than its target variable when the target is also an argument"
          )
        }
        # the buffer is too short: blank result, WARNING, NOTE and _ERROR_
        cum <- cumsum(
          ifelse(keep, nchar(v), 0L) + ifelse(keep & cumsum(keep) > 1, nchar(sep[i]), 0L)
        )
        argn <- which(cum > .len)[1] + 1L
        cat_overflow_log("catx", nchar(out), .len, .at)
        note_invalid_arg(
          "catx",
          argn,
          .at,
          lapply(
            c(list(sep[i]), lapply(args, function(a) a[min(i, length(a))])),
            chr_from_bytes,
            "catx"
          ),
          NULL,
          numbered = TRUE,
          math = FALSE,
          trim = FALSE
        )
        return("")
      }
      out
    },
    character(1)
  )
}

# COUNTW and SCAN
prev_scan_words <- function(s, dlm, mods = "") {
  md <- ascii_lower(mods)
  ch <- chars_of(if (grepl("m", md, fixed = TRUE)) sas_rt_rtrim(s) else s)
  if (length(ch) == 0) {
    return(if (grepl("m", md, fixed = TRUE)) "" else character())
  }
  set <- c(chars_of(dlm), class_chars(gsub("[kmbqrot]", "", md)))
  if (grepl("i", md, fixed = TRUE)) {
    set <- unique(c(ascii_upper(set), ascii_lower(set)))
  }
  is_d <- ch %in% set
  if (grepl("k", md, fixed = TRUE)) {
    is_d <- !is_d
  }
  if (grepl("q", md, fixed = TRUE)) {
    # delimiters inside quoted substrings do not separate words
    q <- ""
    for (i in seq_along(ch)) {
      if (nzchar(q)) {
        is_d[i] <- FALSE
        if (ch[i] == q) q <- ""
      } else if (ch[i] %in% c("'", "\"")) {
        is_d[i] <- FALSE
        q <- ch[i]
      }
    }
  }
  if (grepl("m", md, fixed = TRUE)) {
    # every delimiter separates words: consecutive delimiters give empty words
    grp <- cumsum(is_d)
    return(vapply(0:sum(is_d), function(g) paste(ch[!is_d & grp == g], collapse = ""), ""))
  }
  r <- rle(is_d)
  ends <- cumsum(r$lengths)
  starts <- ends - r$lengths + 1
  vapply(which(!r$values), function(k) paste(ch[starts[k]:ends[k]], collapse = ""), "")
}

prev_scan_rows <- function(x, n, dlm, mods) {
  prev_rowwise(
    function(s, k, d, md) {
      if (is.na(k) || k == 0 || k != trunc(k)) {
        return("")
      }
      w <- prev_scan_words(s, d, md)
      # B: count words from the end for a positive n (from the start for a negative n)
      if (grepl("b", tolower(md), fixed = TRUE)) {
        k <- -k
      }
      if (k < 0) {
        k <- length(w) + k + 1
      }
      if (k < 1 || k > length(w)) "" else w[k]
    },
    as_sas_chr(x),
    n,
    dlm,
    mods
  )
}

prev_countw <- function(x, dlm = scan_default_dlm, mods = "") {
  dlm <- dlm %||% scan_default_dlm
  # modifiers with values outside ASCII: not supported
  if (chr_any_wide(x, dlm) && any(nzchar(gsub(" ", "", mods)))) {
    chr_wide_gate("countw")
  }
  if (chr_any_wide(x, dlm)) {
    return(chr_bytes_call("countw", sys.function(), list(x, dlm, mods)))
  }
  prev_rowwise(
    function(s, d, md) as.numeric(length(prev_scan_words(s, d, md))),
    as_sas_chr(x),
    dlm,
    mods,
    type = numeric(1)
  )
}
prev_scan <- function(x, n, dlm = scan_default_dlm, mods = "", .at = NULL) {
  dlm <- dlm %||% scan_default_dlm
  if (any(grepl("[^abcdfghiklmnpqsuwx ]", tolower(mods)))) {
    abort_unsupported("SCAN modifiers O, R, T")
  }
  # n = 0, missing or not an integer: invalid argument (blank result, _ERROR_)
  bad <- is.na(n) | n == 0 | n != trunc(n)
  if (any(bad)) {
    note_invalid_arg(
      "scan",
      2L,
      .at,
      list(as_sas_chr(x), n),
      rep_len(bad, max(length(x), length(n))),
      numbered = TRUE,
      math = FALSE
    )
  }
  # modifiers with values outside ASCII: not supported
  if (chr_any_wide(x, dlm) && any(nzchar(gsub(" ", "", mods)))) {
    chr_wide_gate("scan")
  }
  if (chr_any_wide(x, dlm)) {
    return(chr_bytes_call(
      "scan",
      function(x, n, dlm, mods) prev_scan_rows(x, n, dlm, mods),
      list(x, n, dlm, mods),
      chr = TRUE
    ))
  }
  prev_scan_rows(x, n, dlm, mods)
}

# FIND
prev_find_pos <- function(s, sub, mods, start) {
  mods <- ascii_lower(mods)
  if (grepl("t", mods, fixed = TRUE)) {
    s <- sas_rt_rtrim(s)
    sub <- sas_rt_rtrim(sub)
  }
  if (grepl("i", mods, fixed = TRUE)) {
    s <- ascii_lower(s)
    sub <- ascii_lower(sub)
  }
  if (!nzchar(sub)) {
    return(0)
  }
  n <- nchar(s)
  if (is.na(start)) {
    start <- 1
  }
  start <- trunc(start)
  if (start == 0) {
    return(0)
  }
  if (start > 0) {
    if (start > n) {
      return(0)
    }
    k <- regexpr(sub, substring(s, start), fixed = TRUE)
    return(if (k > 0) as.numeric(k + start - 1) else 0)
  }
  # negative start: search backward from position |start|
  st <- min(-start, n)
  pos <- gregexpr(sub, s, fixed = TRUE)[[1]]
  pos <- pos[pos > 0 & pos <= st]
  if (length(pos) == 0) 0 else as.numeric(max(pos))
}

prev_find <- function(x, sub, a3 = NULL, a4 = NULL) {
  if (chr_any_wide(x, sub, a3, a4)) {
    return(chr_bytes_call("find", sys.function(), list(x, sub, a3, a4)))
  }
  mods <- if (is.character(a3)) {
    a3
  } else if (is.character(a4)) {
    a4
  } else {
    ""
  }
  start <- if (is.numeric(a3)) {
    a3
  } else if (is.numeric(a4)) {
    a4
  } else {
    1
  }
  prev_rowwise(prev_find_pos, as_sas_chr(x), as_sas_chr(sub), mods, start, type = numeric(1))
}

# INTCK and INTNX
prev_weekdays_inclusive <- function(from, to) {
  n <- to - from + 1
  cnt <- (n %/% 7) * 5
  rem <- n %% 7
  if (rem > 0) {
    wd <- date_dow(from + seq_len(rem) - 1L)
    cnt <- cnt + sum(wd >= 1 & wd <= 5)
  }
  cnt
}

prev_weekday_intck <- function(a, b) {
  if (a == b) {
    return(0)
  }
  if (a < b) prev_weekdays_inclusive(a + 1, b) else -prev_weekdays_inclusive(b + 1, a)
}

prev_weekday_shift <- function(d, n) {
  wd <- date_dow(d) # 0 Sun ... 6 Sat
  if (n > 0) {
    first <- if (wd == 5L) {
      d + 3
    } else if (wd == 6L) {
      d + 2
    } else if (wd == 0L) {
      d + 1
    } else {
      d + 1
    }
    r <- n - 1
    if (r == 0) {
      return(first)
    }
    dow <- date_dow(first) # 1..5
    return(first + r + 2 * ((r + dow - 1) %/% 5))
  }
  if (n == 0) {
    if (wd >= 1L && wd <= 5L) {
      return(d)
    }
    abort_unsupported(
      "INTNX with the WEEKDAY interval and an increment of 0 on a weekend (not supported)"
    )
  }
  first <- if (wd == 1L) {
    d - 3
  } else if (wd == 0L) {
    d - 2
  } else if (wd == 6L) {
    d - 1
  } else {
    d - 1
  }
  r <- -n - 1
  if (r == 0) {
    return(first)
  }
  dow <- date_dow(first)
  first - (r + 2 * ((r + (5 - dow)) %/% 5))
}

prev_intck <- function(interval, from, to, method = "d", .at = NULL) {
  has_m <- !missing(method)
  prev_rowwise(
    function(ivt, a, b, m) {
      iv <- interval_or_fail(ivt, "intck", .at)
      mm <- tolower(strip_both(m))
      ok_m <- nzchar(mm) && (startsWith("continuous", mm) || startsWith("discrete", mm))
      if (
        is.null(iv) ||
          !ok_m ||
          (!is.na(a) && !date_in_range(a, iv)) ||
          (!is.na(b) && !date_in_range(b, iv))
      ) {
        note_invalid_arg("intck", NULL, .at, c(list(ivt, a, b), if (has_m) list(m)))
        return(NA_real_)
      }
      if (iv$base %in% interval_narrow && has_m) {
        abort_unsupported(paste0(
          "INTCK with the ",
          toupper(iv$base),
          " interval and an explicit method (only the default is supported)"
        ))
      }
      if (is.na(a) || is.na(b)) {
        return(NA_real_)
      }
      if (iv$base == "weekday") {
        return(prev_weekday_intck(a, b))
      }
      if (substr(mm, 1L, 1L) == "c") {
        if (iv$base %in% c("day", "hour", "minute", "second", "week")) {
          unit <- switch(
            iv$base,
            day = if (iv$dt) 86400 else 1,
            week = if (iv$dt) 7 * 86400 else 7,
            hour = 3600,
            minute = 60,
            second = 1
          )
          return(trunc((b - a) / (unit * iv$mult)))
        }
        # continuous: whole intervals from a's position, rounded toward minus infinity
        n <- 0
        if (b >= a) {
          repeat {
            nxt <- prev_intnx(ivt, a, n + 1, "s")
            if (nxt > b || n > 1e6) {
              break
            }
            n <- n + 1
          }
        } else {
          repeat {
            n <- n - 1
            nxt <- prev_intnx(ivt, a, n, "s")
            if (nxt <= b || n < -1e6) break
          }
        }
        return(n)
      }
      ka <- block_index(interval_index(a, iv), iv)
      kb <- block_index(interval_index(b, iv), iv)
      kb - ka
    },
    interval,
    from,
    to,
    method,
    type = numeric(1)
  )
}
prev_intnx <- function(interval, start, n, align = "b", .at = NULL) {
  has_al <- !missing(align)
  prev_rowwise(
    function(ivt, s, k, al) {
      iv <- interval_or_fail(ivt, "intnx", .at)
      args <- c(list(ivt, s, k), if (has_al) list(al))
      if (is.null(iv)) {
        note_invalid_arg("intnx", 1L, .at, args, numbered = TRUE)
        return(NA_real_)
      }
      # an explicit 'B' is the default
      if (
        iv$base %in% interval_narrow && has_al && !tolower(strip_both(al)) %in% c("b", "beginning")
      ) {
        abort_unsupported(paste0(
          "INTNX with the ",
          toupper(iv$base),
          " interval and an alignment other than the default (not supported)"
        ))
      }
      al <- tolower(strip_both(al))
      al <- c(
        b = "b",
        beginning = "b",
        m = "m",
        middle = "m",
        e = "e",
        end = "e",
        s = "s",
        same = "s",
        sameday = "s"
      )[al]
      if (is.na(al)) {
        note_invalid_arg("intnx", 4L, .at, args, numbered = TRUE)
        return(NA_real_)
      }
      if (is.na(s) || is.na(k)) {
        return(NA_real_)
      }
      # a non-integer increment is rounded toward minus infinity
      k <- floor(k)
      if (!date_in_range(s, iv)) {
        note_invalid_arg("intnx", NULL, .at, args)
        return(NA_real_)
      }
      if (iv$base == "weekday") {
        return(prev_weekday_shift(s, k))
      }
      if (
        abs(k) > 1e7 ||
          !date_in_range(
            interval_start(block_first(block_index(interval_index(s, iv), iv) + k, iv), iv),
            iv
          )
      ) {
        note_invalid_arg("intnx", NULL, .at, args)
        return(NA_real_)
      }
      blk <- block_index(interval_index(s, iv), iv) + k
      first <- interval_start(block_first(blk, iv), iv)
      nxt <- interval_start(block_first(blk + 1, iv), iv)
      unit <- if (iv$dt || iv$base %in% c("hour", "minute", "second")) 1 else 1
      last <- nxt - unit
      switch(al, b = first, e = last, m = floor((first + last) / 2), s = {
        if (iv$base %in% c("day", "hour", "minute", "second")) {
          return(first + (s - interval_start(interval_index(s, iv), iv)))
        }
        if (iv$base == "week") {
          return(
            first +
              (floor(if (iv$dt) s / 86400 else s) -
                floor(
                  if (iv$dt) {
                    interval_start(interval_index(s, iv), iv) / 86400
                  } else {
                    interval_start(interval_index(s, iv), iv)
                  }
                )) *
                (if (iv$dt) 86400 else 1)
          )
        }
        d0 <- if (iv$dt) floor(s / 86400) else floor(s)
        p0 <- civil(d0)
        f0 <- if (iv$dt) floor(first / 86400) else first
        pf <- civil(f0)
        startblk <- interval_start(block_first(block_index(interval_index(s, iv), iv), iv), iv)
        ps <- civil(if (iv$dt) floor(startblk / 86400) else startblk)
        mon_off <- (p0$y - ps$y) * 12 + (p0$m - ps$m)
        ty <- pf$y + (pf$m - 1 + mon_off) %/% 12
        tm <- (pf$m - 1 + mon_off) %% 12 + 1
        dim <- days_in_month(ty, tm)
        out <- from_ymd(ty, tm, min(p0$d, dim))
        if (iv$dt) out * 86400 + (s - floor(s / 86400) * 86400) else out
      })
    },
    interval,
    start,
    n,
    align,
    type = numeric(1)
  )
}

# INPUT
prev_input <- function(s, fmt, qq = "", .at = NULL) {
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
  for (i in seq_along(s)) {
    t <- s[i]
    if (!is.na(w) && nchar(t) > w) {
      t <- substr(t, 1L, w)
    }
    r <- sas_informat_read(t, fmt)
    if (!r$ok) {
      bad <- TRUE
    }
    vals[i] <- if (is_char) as.character(r$v) else as.numeric(r$v)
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

# FINDC
prev_findc <- function(x, chars = "", a3 = NULL, a4 = NULL) {
  if (chr_any_wide(x, chars, a3, a4)) {
    return(chr_bytes_call("findc", sys.function(), list(x, chars, a3, a4)))
  }
  mods <- if (is.character(a3)) {
    a3
  } else if (is.character(a4)) {
    a4
  } else {
    ""
  }
  start <- if (is.numeric(a3)) {
    a3
  } else if (is.numeric(a4)) {
    a4
  } else {
    NA_real_
  }
  prev_rowwise(
    function(s, cs, md, st) {
      md <- ascii_lower(md)
      if (grepl("t", md, fixed = TRUE)) {
        s <- sas_rt_rtrim(s)
        cs <- sas_rt_rtrim(cs)
      }
      set <- c(chars_of(cs), class_chars(md))
      if (grepl("i", md, fixed = TRUE)) {
        set <- unique(c(ascii_upper(set), ascii_lower(set)))
      }
      ch <- chars_of(s)
      hit <- ch %in% set
      if (grepl("[kv]", md)) {
        hit <- !hit
      }
      n <- length(ch)
      if (is.na(st)) {
        st <- if (grepl("b", md, fixed = TRUE)) -n else 1
      }
      if (st > 0) {
        w <- which(hit & seq_len(n) >= st)
        if (length(w) == 0) 0 else as.numeric(w[1])
      } else {
        w <- which(hit & seq_len(n) <= -st)
        if (length(w) == 0) 0 else as.numeric(max(w))
      }
    },
    as_sas_chr(x),
    chars,
    mods,
    start,
    type = numeric(1)
  )
}

# COMPARE
prev_compare <- function(a, b, mods = "") {
  prev_rowwise(
    function(x, y, md) {
      md <- tolower(md)
      if (grepl("n", md, fixed = TRUE)) {
        unname_lit <- function(z) {
          t <- strip_both(z)
          if (grepl("^([\"']).*\\1[nN]$", t)) substr(t, 2L, nchar(t) - 2L) else z
        }
        x <- unname_lit(x)
        y <- unname_lit(y)
        md <- paste0(md, "i")
      }
      if (grepl("i", md, fixed = TRUE)) {
        x <- tolower(x)
        y <- tolower(y)
      }
      if (grepl("l", md, fixed = TRUE)) {
        x <- sub("^ +", "", x)
        y <- sub("^ +", "", y)
      }
      if (grepl(":", md, fixed = TRUE)) {
        m <- min(nchar(sas_rt_rtrim(x)), nchar(sas_rt_rtrim(y)))
        x <- substr(x, 1L, m)
        y <- substr(y, 1L, m)
      }
      n <- max(nchar(x), nchar(y))
      x <- formatC(x, width = -n)
      y <- formatC(y, width = -n)
      if (x == y) {
        return(0)
      }
      xc <- chars_of(x)
      yc <- chars_of(y)
      k <- which(xc != yc)[1]
      if (chr_cmp(xc[k], yc[k]) < 0) -k else k
    },
    as_sas_chr(a),
    as_sas_chr(b),
    mods,
    type = numeric(1)
  )
}

# Byte text
prev_chr_to_bytes <- function(x) {
  if (!is.character(x)) {
    return(x)
  }
  w <- chr_wide(x) & !is.na(x)
  if (!any(w)) {
    return(x)
  }
  y <- chr_utf8(x[w])
  # one code point per byte (raw values: no code page mapping of 0x80-0x9F)
  x[w] <- vapply(y, function(v) intToUtf8(as.integer(charToRaw(v))), "", USE.NAMES = FALSE)
  x
}

prev_chr_from_bytes <- function(x, name) {
  if (!is.character(x)) {
    return(x)
  }
  w <- chr_wide(x) & !is.na(x)
  if (!any(w)) {
    return(x)
  }
  y <- vapply(
    x[w],
    function(v) {
      cp <- utf8ToInt(v)
      if (anyNA(cp) || any(cp > 255L)) {
        return(NA_character_)
      }
      r <- rawToChar(as.raw(cp))
      Encoding(r) <- "UTF-8"
      r
    },
    "",
    USE.NAMES = FALSE
  )
  if (anyNA(y) || !all(validUTF8(y))) {
    abort_unsupported(sprintf("%s with a result that cuts a multi-byte character", toupper(name)))
  }
  x[w] <- y
  x
}

# The BESTw. engine before it worked on whole vectors (one value at a time),
# with the scalar display helpers it called.

prev_sas_fmt_best <- function(x, w = 12L) {
  w <- vctrs::vec_cast(w %||% 12L, integer())
  code <- sas_miss_code(x)
  out <- character(length(x))
  sig <- function(s) {
    d <- gsub("[^0-9]", "", sub("E.*$", "", s))
    nchar(sub("0+$", "", sub("^0+", "", d)))
  }
  for (i in seq_along(x)) {
    if (!is.na(code[i])) {
      out[i] <- miss_label(code[i])
      next
    }
    v <- x[i]
    if (v == 0) {
      # -0 is written as 0
      out[i] <- "0"
      next
    }
    if ((w <= 5L && abs(v) < 1) || (w <= 7L && abs(v) < 1e-3)) {
      abort_unsupported(paste0(
        "BEST",
        w,
        ". for a value below 1 in magnitude (",
        format(v, digits = 17),
        "): the narrow-width rules are not supported"
      ))
    }
    # the one intended change: an infinite value fails loud here (the
    # previous engine stopped with an R error a few lines below)
    if (is.infinite(v)) {
      abort_unsupported(paste0("BEST", w, ". of an infinite value: not supported"))
    }
    if (w > 16 && v != trunc(v) && abs(v) >= 1e-5) {
      # at most 15 digits are written (a leading 0 counts), truncating unless
      # the value lies within the display fuzz below the next digit
      v <- prev_best_digits15(v, w)
    }
    s <- NA_character_
    if (v == trunc(v) && abs(v) < 10^w) {
      s <- sprintf("%.0f", v)
      if (nchar(s) > w) s <- NA_character_
    }
    # at most 15 significant digits are shown
    dmax <- if (v == 0) w - 1L else max(0L, 15L - as.integer(floor(log10(abs(v)))) - 1L)
    if (is.na(s)) {
      for (d in seq(min(w - 1L, dmax), 0L)) {
        # skip widths that cannot fit before rounding (rounding adds at most one digit)
        if (nchar(sprintf("%.0f", trunc(abs(v)))) + (d > 0) + d + (v < 0) > w) {
          next
        }
        # above 15 columns a value below 1E-5 is written in E notation (below)
        if (w > 15L && abs(v) < 1e-5) {
          break
        }
        if (w > 16L) {
          # above 16 columns v already holds the 15 digits (prev_best_digits15):
          # written as they are; dropping some of them is not supported
          cand <- prev_display_fixed(v, d, exact = TRUE)
          if (as.numeric(cand) != v) {
            abort_unsupported(paste0(
              "BEST",
              w,
              ". of ",
              format(v, digits = 17),
              ": fewer than its 15 digits in fixed ",
              "notation is not supported"
            ))
          }
          cand <- strip_zeros(cand)
        } else {
          # the one display engine (half away from zero on the display value)
          cand <- strip_zeros(prev_display_fixed(v, d))
        }
        if (nchar(cand) <= w) {
          if (cand %in% c("0", "-0") && v != 0) {
            break
          }
          s <- cand
          break
        }
      }
    }
    sci <- NA_character_
    if (is.na(s) && abs(v) >= 1 && w <= 15L) {
      # too large for fixed notation: the E form of w.d (integer mantissa allowed)
      sci <- prev_sci_fit(v, w)
      # w.d writes an integer mantissa ("25E5"); for BEST6. of 2500000 the
      # choice between that and "2.5E6" is not supported
      if (!is.na(sci) && grepl("^-?[0-9]{2,}E", sci)) {
        abort_unsupported(paste0(
          "BEST",
          w,
          ". of ",
          format(v, digits = 17),
          " in E notation with an integer mantissa (",
          sci,
          "): not supported"
        ))
      }
    } else if ((is.na(s) || abs(v) < 1e-5) && w > 15L) {
      # wide widths: as many mantissa decimals k as fit in w (at most 14
      # significant digits): k >= 13 the 14-digit rule (prev_e14_digits, k passed
      # on), k <= 12 prev_sci_dec_text; a text that still does not fit fails loud
      ex0 <- as.integer(sub("^.*e", "", sprintf("%.13e", abs(v))))
      k <- w - (v < 0) - 3L - (ex0 < 0) - nchar(as.character(abs(ex0)))
      # BEST16.-BEST19. and k = 13: the choice of k and the 14th-digit carry
      # are not supported (fail loud), except for mantissas of at most 4
      # significant digits (BEST16. of -1E15, 1E20, 1.234E-7, 1E-10), where
      # every k >= 3 and every carry rule give the same text
      if (
        (w <= 19L || k == 13L) &&
          nchar(sub("0+$", "", gsub("[^0-9]", "", sub("e.*$", "", sprintf("%.14e", abs(v)))))) > 4L
      ) {
        abort_unsupported(paste0(
          "BEST",
          w,
          ". of ",
          format(v, digits = 17),
          " in E notation",
          if (w <= 19L) " at widths 16-19" else " with 13 mantissa decimals",
          ": not supported"
        ))
      }
      if (k >= 13L) {
        g <- prev_e14_digits(NULL, v, k)
        m <- g$keep
        m <- sub("0+$", "", m)
        m <- if (nchar(m) > 1L) paste0(substr(m, 1L, 1L), ".", substring(m, 2L)) else m
        sci <- paste0(if (v < 0) "-", m, "E", if (g$ex < 0) "-", abs(g$ex))
      } else {
        sci <- prev_sci_dec_text(v, k)$text
      }
      if (nchar(sci) > w) {
        abort_unsupported(paste0(
          "BEST",
          w,
          ". of ",
          format(v, digits = 17),
          ": the E form ",
          sci,
          " does not fit (not supported)"
        ))
      }
    } else if (is.na(s) || (v != 0 && abs(v) < 1e-5)) {
      # the E form of w.d (prev_sci_fit): as many mantissa decimals as fit, or an
      # integer mantissa when fewer than three digits fit and it shows more
      sci <- prev_sci_fit(v, w)
      if (!is.na(sci) && abs(v) < 1) {
        # below 1: when the decimal mantissa has room for fewer than three
        # digits (trailing zeros counted), an integer mantissa with a negative
        # exponent that shows more digits, or as many in fewer columns, is
        # written instead (-102E-14, -16E-13); the rule holds for
        # BEST8.-BEST12. and is applied at every width that reaches here
        kfit <- -1L
        for (k in seq(min(w - 2L, 12L), 0L)) {
          e <- prev_sci_dec_text(v, k)
          if ((v < 0) + (k + 1L) + (k > 0) + 1L + nchar(as.character(e$ex)) <= w) {
            kfit <- k
            break
          }
        }
        alt <- NA_character_
        if (kfit >= 0L && kfit + 1L < 3L) {
          for (nd in 2:min(13L, w)) {
            e <- prev_sci_dec_text(v, nd - 1L)
            digits <- gsub(".", "", e$mant, fixed = TRUE)
            d2 <- sub("0+$", "", digits)
            t <- paste0(if (v < 0) "-", d2, "E", e$ex - (nchar(d2) - 1L))
            if (nchar(t) > w || nchar(d2) < sig(sci)) {
              next
            }
            if (nchar(d2) > sig(sci) || nchar(t) < nchar(sci)) {
              if (
                is.na(alt) || sig(t) > sig(alt) || (sig(t) == sig(alt) && nchar(t) < nchar(alt))
              ) {
                alt <- t
              }
            }
          }
        }
        if (!is.na(alt)) sci <- alt
      }
    }
    # tiny values: E notation when it shows at least as many significant digits
    # (BEST12. of 1E-6 is 1E-6; below 1E-5 the E form wins a tie at every
    # width; at widths above 15 a value below 1E-5 is written in E notation)
    if (
      !is.na(sci) &&
        (is.na(s) ||
          sig(sci) > sig(s) ||
          (abs(v) < 1e-5 && sig(sci) >= sig(s)) ||
          (w > 15L && abs(v) < 1e-5))
    ) {
      s <- sci
    }
    out[i] <- if (is.na(s)) strrep("*", w) else s
  }
  formatC(out, width = w)
}

prev_best_digits15 <- function(v, w) {
  a <- abs(v)
  intd <- if (a < 1) 1L else nchar(sprintf("%.0f", floor(a)))
  dd <- max(15L - intd, 0L)
  s <- sprintf("%.*f", dd + 25L, display_value(a))
  dot <- regexpr(".", s, fixed = TRUE)
  keep <- paste0(substr(s, 1L, dot - 1L), substr(s, dot + 1L, dot + dd))
  r <- as.numeric(paste0(
    substr(keep, 1L, nchar(keep) - dd),
    ".",
    substring(keep, nchar(keep) - dd + 1L)
  ))
  if (v < 0) -r else r
}

prev_display_round_text <- function(v, d, edge = "abort", exact = FALSE, down_rel = 0) {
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
    return(fmt_d(if (f >= 0.5) prev_incr_decimal(keep) else keep))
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

prev_incr_decimal <- function(s) {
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

prev_exact_significant_digits <- function(a) {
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

prev_display_fixed <- function(v, d, edge = "abort", exact = FALSE) {
  t <- prev_display_round_text(v, d, edge = edge, exact = exact)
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

prev_sci_dec_text <- function(v, k, edge = "abort") {
  a <- abs(v)
  if (k >= 13L) {
    # at most 14 significant digits
    g <- prev_e14_digits(NULL, v, k)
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
      keep <- prev_incr_decimal(keep)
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
    sig <- prev_exact_significant_digits(a)
    if (nchar(sig$digits) == 15L && substr(sig$digits, 15L, 15L) == "5") {
      ex30 <- sig$ex
      lo <- substr(sig$digits, 1L, 14L)
      hi <- prev_incr_decimal(lo)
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

prev_sci_fit <- function(v, w) {
  for (k in seq(max(w - 3L, 0L), 0L)) {
    if (nchar(prev_sci_dec_text(v, k, edge = "up")$text) > w) {
      next
    }
    dec <- prev_sci_dec_text(v, k)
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
      alt <- prev_sci_dec_text(v, nd - 1L, edge = "up")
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
      alt <- prev_sci_dec_text(v, nd - 1L, edge = "up")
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
        prev_sci_dec_text(v, nd - 1L) # fail loud at the fuzz edge
        return(t)
      }
    }
    return(dec$text)
  }
  NA_character_
}

prev_e14_digits <- function(g, v, k = 14L) {
  a <- abs(v)
  s <- sprintf("%.*e", 40L, a)
  ex <- as.integer(sub("^.*e", "", s))
  dg <- gsub(".", "", sub("e.*$", "", s), fixed = TRUE)
  keep <- substr(dg, 1L, 14L)
  r <- as.numeric(paste0("0.", substring(dg, 15L)))
  up <- if (k == 13L) {
    if (r < 0.30) {
      FALSE
    } else if (r >= 0.55) {
      TRUE
    } else {
      NA
    }
  } else {
    # the smallest rest that carries, per leading digit (less 0.001): every
    # rest below it is truncated
    lim <- c(0.965, 0.954, 0.927, 0.920, 0.895, 0.880, 0.849, 0.846, 0.838)[as.integer(substr(
      dg,
      1L,
      1L
    ))]
    if (r < lim) FALSE else NA
  }
  if (is.na(up)) {
    abort_unsupported(paste0(
      "E notation of ",
      format(v, digits = 17),
      " with 14 significant digits: the carry ",
      "into the 14th digit (rest ",
      format(r, digits = 3),
      ") is not supported"
    ))
  }
  if (up) {
    keep <- prev_incr_decimal(keep)
    if (nchar(keep) > 14L) {
      keep <- substr(keep, 1L, 14L)
      ex <- ex + 1L
    }
  }
  list(keep = keep, ex = ex)
}

# The generic row-wise helper the functions below used (removed from the
# package once no function needed it).

prev_rowwise <- function(f, ..., type = character(1)) {
  a <- recycle_n(...)
  want <- typeof(type)
  if (!want %in% c("integer", "double", "logical", "character")) {
    rlang::abort(
      paste0("prev_rowwise(): result type `", want, "` is not supported."),
      .internal = TRUE
    )
  }
  n <- length(a[[1]])
  ptype <- vector(want, 0L)
  if (n == 0L) {
    return(ptype)
  }
  # one row (every call of row-wise code): call f directly
  if (n == 1L) {
    return(prev_rowwise_value(f(...), ptype))
  }
  # more rows: one call of f per row; a condition f raises reaches the caller
  # unchanged
  out <- .mapply(f, a, NULL)
  vctrs::list_unchop(lapply(out, prev_rowwise_value, ptype = ptype), ptype = ptype)
}

prev_rowwise_value <- function(v, ptype) {
  contract <- function(msg) {
    rlang::abort(
      paste0("prev_rowwise(): ", msg),
      class = "sasonr_rowwise_contract",
      .internal = TRUE
    )
  }
  if (length(v) != 1L) {
    contract(paste0("the result must have length 1, not ", length(v), "."))
  }
  attributes(v) <- NULL
  tryCatch(vctrs::vec_cast(v, ptype), vctrs_error = function(e) contract(conditionMessage(e)))
}

# Character, date and distribution functions before they worked on whole
# vectors (one value at a time).

prev_substrn <- function(x, pos, len = NULL) {
  if (chr_any_wide(x)) {
    return(chr_bytes_call("substrn", sys.function(), list(x, pos, len), chr = TRUE))
  }
  x <- if (is.numeric(x)) strip_both(sas_fmt_best(x, 12L)) else x
  prev_rowwise(
    function(s, p, l) {
      n <- nchar(s)
      if (is.na(p)) {
        return("")
      }
      if (!is.null(len) && is.na(l)) {
        return("")
      }
      p <- trunc(p)
      e <- if (is.null(len) || is.na(l)) n else p + trunc(l) - 1
      if (!is.null(len) && !is.na(l) && l <= 0) {
        return("")
      }
      a <- max(1, p)
      e <- min(e, n)
      if (e < a) "" else substr(s, a, e)
    },
    x,
    pos,
    if (is.null(len)) NA_real_ else len
  )
}

prev_char <- function(x, pos) {
  x <- as_sas_chr(x)
  prev_rowwise(
    function(s, p) {
      if (is.na(p) || p < 1 || p > nchar(s)) " " else substr(s, p, p)
    },
    x,
    trunc(pos)
  )
}

prev_compress <- function(x, chars = NULL, mods = NULL) {
  if (chr_any_wide(x, chars, mods)) {
    return(chr_bytes_call("compress", sys.function(), list(x, chars, mods), chr = TRUE))
  }
  x <- as_sas_chr(x)
  if (is.null(chars) && is.null(mods)) {
    return(gsub(" ", "", x, fixed = TRUE))
  }
  one <- function(a) is.null(a) || (is.character(a) && length(a) == 1L && !is.na(a))
  if (
    length(x) > 1L &&
      is.character(x) &&
      one(chars) &&
      one(mods) &&
      all(validUTF8(c(x, chars, mods)))
  ) {
    return(prev_compress_vec(x, chars %||% "", mods %||% ""))
  }
  prev_compress_rowwise(x, chars, mods)
}

prev_compress_vec <- function(x, cs, md) {
  md <- ascii_lower(md)
  set <- c(chars_of(cs), class_chars(md))
  if (grepl("i", md, fixed = TRUE)) {
    set <- unique(c(set, ascii_upper(set), ascii_lower(set)))
  }
  set <- unique(set)
  keep <- grepl("k", md, fixed = TRUE)
  s <- x
  na <- is.na(s)
  if (grepl("t", md, fixed = TRUE)) {
    s[!na] <- sas_rt_rtrim(s[!na])
  }
  out <- s
  if (length(set) > 0L) {
    cls <- paste0(
      "[",
      if (keep) "^",
      paste0("\\x{", sprintf("%X", utf8ToInt(paste(set, collapse = ""))), "}", collapse = ""),
      "]"
    )
    out[!na] <- stringr::str_remove_all(s[!na], cls)
  } else if (keep) {
    out[!na] <- ""
  }
  if (any(na)) {
    out[na] <- prev_compress_rowwise(x[na], cs, md)
  }
  attributes(out) <- NULL
  out
}

prev_compress_rowwise <- function(x, chars, mods) {
  prev_rowwise(
    function(s, cs, md) {
      md <- ascii_lower(md)
      set <- c(chars_of(cs), class_chars(md))
      if (grepl("i", md, fixed = TRUE)) {
        set <- unique(c(set, ascii_upper(set), ascii_lower(set)))
      }
      if (grepl("t", md, fixed = TRUE)) {
        s <- sas_rt_rtrim(s)
      }
      ch <- chars_of(s)
      keep <- if (grepl("k", md, fixed = TRUE)) ch %in% set else !ch %in% set
      paste(ch[keep], collapse = "")
    },
    x,
    chars %||% "",
    mods %||% ""
  )
}

prev_word_starts <- function(s, word, dlm) {
  ch <- chars_of(s)
  wd <- chars_of(word)
  n <- length(ch)
  k <- length(wd)
  if (k == 0) {
    return(0)
  }
  for (i in seq_len(max(0, n - k + 1))) {
    if (all(ch[i:(i + k - 1)] == wd)) {
      before <- i == 1 || ch[i - 1] %in% dlm
      after <- i + k - 1 == n || ch[i + k] %in% dlm
      if (before && after) return(i)
    }
  }
  0
}

prev_indexw <- function(x, word, dlm = " ") {
  # delimiters with bytes outside ASCII: not supported
  if (chr_any_wide(dlm)) {
    chr_wide_gate("indexw")
  }
  if (chr_any_wide(x, word)) {
    return(chr_bytes_call("indexw", sys.function(), list(x, word, dlm)))
  }
  prev_rowwise(
    function(s, w, d) as.numeric(prev_word_starts(s, strip_both(w), chars_of(d))),
    as_sas_chr(x),
    word,
    dlm,
    type = numeric(1)
  )
}

prev_findw <- function(x, word, dlm = " !$%&()*+,-./;<^|", a4 = "", a5 = 1) {
  # delimiters with bytes outside ASCII: not supported
  if (chr_any_wide(dlm)) {
    chr_wide_gate("findw")
  }
  # modifiers other than E with values outside ASCII: not supported
  if (chr_any_wide(x, word) && is.character(a4) && any(grepl("[^eE ]", a4))) {
    chr_wide_gate("findw")
  }
  if (chr_any_wide(x, word)) {
    return(chr_bytes_call("findw", sys.function(), list(x, word, dlm, a4, a5)))
  }
  mods <- if (is.character(a4)) a4 else ""
  start <- if (is.numeric(a4)) a4 else a5
  prev_rowwise(
    function(s, w, d, md, st) {
      md <- ascii_lower(md)
      if (grepl("i", md, fixed = TRUE)) {
        s <- ascii_lower(s)
        w <- ascii_lower(w)
      }
      w <- strip_both(w)
      dl <- c(chars_of(d), class_chars(gsub("[eiktrb]", "", md)))
      ch <- chars_of(s)
      n <- length(ch)
      k <- nchar(w)
      if (k == 0) {
        return(0)
      }
      wd <- chars_of(w)
      st <- if (is.na(st)) 1 else trunc(st)
      idx <- seq_len(max(0, n - k + 1))
      if (st < 0) {
        idx <- rev(idx[idx + k - 1 <= -st])
      } else {
        idx <- idx[idx >= max(1, st)]
      }
      for (i in idx) {
        if (
          all(ch[i:(i + k - 1)] == wd) &&
            (i == 1 || ch[i - 1] %in% dl) &&
            (i + k - 1 == n || ch[i + k] %in% dl)
        ) {
          if (grepl("e", md, fixed = TRUE)) {
            before <- if (i > 1) ch[seq_len(i - 1)] else character()
            isd <- before %in% dl
            return(as.numeric(sum(!isd & c(TRUE, isd[-length(isd)])) + 1))
          }
          return(as.numeric(i))
        }
      }
      0
    },
    as_sas_chr(x),
    word,
    dlm,
    mods,
    start,
    type = numeric(1)
  )
}

prev_verify <- function(x, ...) {
  if (chr_any_wide(x, ...)) {
    return(chr_bytes_call("verify", sys.function(), list(x, ...)))
  }
  set <- unique(unlist(lapply(list(...), function(a) chars_of(paste(a, collapse = "")))))
  prev_rowwise(
    function(s) {
      w <- which(!chars_of(s) %in% set)
      if (length(w) == 0) 0 else as.numeric(w[1])
    },
    as_sas_chr(x),
    type = numeric(1)
  )
}

prev_count <- function(x, sub, mods = "") {
  if (chr_any_wide(x, sub)) {
    return(chr_bytes_call("count", sys.function(), list(x, sub, mods)))
  }
  a <- recycle_n(as_sas_chr(x), sub, mods)
  s <- a[[1]]
  b <- a[[2]]
  if (anyNA(b)) {
    abort_unsupported("COUNT with a missing substring")
  }
  if (
    !is.character(s) ||
      !is.character(b) ||
      !is.character(a[[3]]) ||
      !all(validUTF8(s)) ||
      !all(validUTF8(b))
  ) {
    return(prev_count_rowwise(s, b, a[[3]]))
  }
  md <- ascii_lower(a[[3]])
  tm <- grepl("t", md, fixed = TRUE)
  if (any(tm)) {
    s[tm] <- sas_rt_rtrim(s[tm])
    b[tm] <- sas_rt_rtrim(b[tm])
  }
  im <- grepl("i", md, fixed = TRUE)
  if (any(im)) {
    s[im] <- ascii_lower(s[im])
    b[im] <- ascii_lower(b[im])
  }
  # an empty substring counts 0, also for a missing value
  out <- numeric(length(s))
  hit <- nzchar(b)
  out[hit] <- as.numeric(stringr::str_count(s[hit], stringr::fixed(b[hit])))
  out
}

prev_count_rowwise <- function(x, sub, mods) {
  prev_rowwise(
    function(s, b, md) {
      md <- ascii_lower(md)
      if (grepl("t", md, fixed = TRUE)) {
        s <- sas_rt_rtrim(s)
        b <- sas_rt_rtrim(b)
      }
      if (grepl("i", md, fixed = TRUE)) {
        s <- ascii_lower(s)
        b <- ascii_lower(b)
      }
      if (!nzchar(b)) {
        return(0)
      }
      m <- gregexpr(b, s, fixed = TRUE)[[1]]
      as.numeric(sum(m > 0))
    },
    as_sas_chr(x),
    sub,
    mods,
    type = numeric(1)
  )
}

prev_countc <- function(x, chars = "", mods = "") {
  if (chr_any_wide(x, chars)) {
    return(chr_bytes_call("countc", sys.function(), list(x, chars, mods)))
  }
  prev_rowwise(
    function(s, cs, md) {
      md <- ascii_lower(md)
      if (grepl("t", md, fixed = TRUE)) {
        s <- sas_rt_rtrim(s)
        cs <- sas_rt_rtrim(cs)
      }
      set <- c(chars_of(cs), class_chars(md))
      if (grepl("i", md, fixed = TRUE)) {
        set <- unique(c(ascii_upper(set), ascii_lower(set)))
      }
      hit <- chars_of(s) %in% set
      # K and V count the characters that are not in the list
      if (grepl("[kv]", md)) {
        hit <- !hit
      }
      as.numeric(sum(hit))
    },
    as_sas_chr(x),
    chars %||% "",
    mods,
    type = numeric(1)
  )
}

prev_transtrn <- function(x, from, to) {
  if (chr_any_wide(x, from, to)) {
    return(chr_bytes_call("transtrn", sys.function(), list(x, from, to), chr = TRUE))
  }
  prev_rowwise(
    function(s, f, t) if (!nzchar(f)) s else gsub(f, t, s, fixed = TRUE),
    as_sas_chr(x),
    as_sas_chr(from),
    as_sas_chr(to)
  )
}

prev_translate <- function(x, ...) {
  if (chr_any_wide(x, ...)) {
    return(chr_bytes_call("translate", sys.function(), list(x, ...), chr = TRUE))
  }
  pairs <- list(...)
  x <- as_sas_chr(x)
  # an unpaired last to-argument is ignored
  for (k in seq(1, length(pairs) - 1L, by = 2)) {
    to <- pairs[[k]]
    from <- pairs[[k + 1]]
    x <- prev_rowwise(
      function(s, t, f) {
        fch <- chars_of(f)
        tch <- chars_of(t)
        if (length(tch) < length(fch)) {
          tch <- c(tch, rep(" ", length(fch) - length(tch)))
        }
        ch <- chars_of(s)
        idx <- match(ch, fch)
        ch[!is.na(idx)] <- tch[idx[!is.na(idx)]]
        paste(ch, collapse = "")
      },
      x,
      to,
      from
    )
  }
  x
}

prev_propcase <- function(x, dlm = " /-(.\t") {
  prev_rowwise(
    function(s, d) {
      ch <- chars_of(tolower(s))
      if (length(ch) == 0) {
        return(s)
      }
      dl <- chars_of(d)
      up <- c(TRUE, ch[-length(ch)] %in% dl)
      ch[up] <- toupper(ch[up])
      paste(ch, collapse = "")
    },
    as_sas_chr(x),
    dlm
  )
}

prev_repeat <- function(x, n) {
  if (chr_any_wide(x)) {
    return(chr_bytes_call("repeat", sys.function(), list(x, n), chr = TRUE))
  }
  prev_rowwise(
    function(s, k) {
      if (is.na(k) || k < 0) {
        return("")
      }
      if (!nzchar(s)) {
        return("")
      }
      times <- min(trunc(k), ceiling(32767 / nchar(s))) + 1
      substr(strrep(s, times), 1L, 32767L)
    },
    as_sas_chr(x),
    n
  )
}

prev_quote <- function(x, q = "\"") {
  prev_rowwise(
    function(s, qq) {
      qq <- substr(qq, 1L, 1L)
      if (!qq %in% c("'", "\"")) {
        qq <- "\""
      }
      paste0(qq, gsub(qq, strrep(qq, 2), s, fixed = TRUE), qq)
    },
    as_sas_chr(x),
    q
  )
}

prev_dequote <- function(x) {
  prev_rowwise(
    function(s) {
      t <- s
      if (!nzchar(t)) {
        return(s)
      }
      q <- substr(t, 1L, 1L)
      if (!q %in% c("'", "\"")) {
        return(s)
      }
      ch <- chars_of(t)
      out <- character()
      i <- 2L
      while (i <= length(ch)) {
        if (ch[i] == q) {
          if (i < length(ch) && ch[i + 1L] == q) {
            out <- c(out, q)
            i <- i + 2L
            next
          }
          break
        }
        out <- c(out, ch[i])
        i <- i + 1L
      }
      paste(out, collapse = "")
    },
    as_sas_chr(x)
  )
}

prev_probt <- function(x, df, nc = 0, .at = NULL) {
  prev_rowwise(pnt_cdf, x, df, nc, type = numeric(1))
}

prev_probf <- function(x, n, d, nc = 0) {
  prev_rowwise(
    function(x, n, d, nc) {
      if (!is.na(nc) && nc > 0) pnf_series(x, n, d, nc) else stats::pf(x, n, d, nc)
    },
    x,
    n,
    d,
    nc,
    type = numeric(1)
  )
}

prev_finv <- function(p, n, d, nc = 0) {
  prev_rowwise(
    function(p, n, d, nc) {
      if (anyNA(c(p, n, d, nc)) || n <= 0 || d <= 0 || nc < 0) {
        return(NaN)
      }
      if (nc > 0) qnf_series(p, n, d, nc) else suppressWarnings(stats::qf(p, n, d, nc))
    },
    p,
    n,
    d,
    nc,
    type = numeric(1)
  )
}

prev_week <- function(x, desc = "u") {
  d <- tolower(substr(strip_both(desc), 1L, 1L))
  prev_rowwise(
    function(v, dd) {
      if (is.na(v) || abs(v) > 7e6) {
        return(NA_real_)
      }
      p <- civil(v)
      jan1 <- from_ymd(p$y, 1, 1)
      wd1 <- civil(jan1)$wday # 1 = Sunday
      if (dd == "u") {
        first_sun <- jan1 + (8 - wd1) %% 7
        return(if (v < first_sun) 0 else floor((v - first_sun) / 7) + 1)
      }
      if (dd == "w") {
        first_mon <- jan1 + (9 - wd1) %% 7
        return(if (v < first_mon) 0 else floor((v - first_mon) / 7) + 1)
      }
      # ISO 8601 week number
      wd <- (civil(v)$wday + 5) %% 7 + 1 # Monday = 1
      thu <- v - wd + 4
      y <- civil(thu)$y
      floor((thu - from_ymd(y, 1, 1)) / 7) + 1
    },
    x,
    d,
    type = numeric(1)
  )
}

prev_datdif <- function(start, end, basis = "ACT/ACT") {
  prev_rowwise(
    function(a, b, bs) {
      if (is.na(a) || is.na(b)) {
        return(NA_real_)
      }
      day_count(floor(a), floor(b), toupper(strip_both(bs)))
    },
    start,
    end,
    basis,
    type = numeric(1)
  )
}

prev_yrdif <- function(start, end, basis = "AGE") {
  prev_rowwise(
    function(a, b, bs) {
      if (is.na(a) || is.na(b)) {
        return(NA_real_)
      }
      a <- floor(a)
      b <- floor(b)
      bs <- toupper(strip_both(bs))
      if (bs == "AGE") {
        # whole years plus the remaining days in a 365-day year; the last bits
        # of a fractional age are not exact, so only whole years are in the
        # supported domain
        sgn <- 1
        if (b < a) {
          t <- a
          a <- b
          b <- t
          sgn <- -1
        }
        pa <- civil(a)
        pb <- civil(b)
        da <- doy365(pa)
        db <- doy365(pb)
        yrs <- pb$y - pa$y - as.numeric(db < da)
        if ((db - da) %% 365 != 0) {
          abort_unsupported(
            "YRDIF with basis 'AGE' for dates that are not a whole number of years apart (the last bits of the fraction are not exact)"
          )
        }
        return(sgn * (yrs + ((db - da) %% 365) / 365))
      }
      if (bs == "30/360" || bs == "360") {
        return(day_count(a, b, "30/360") / 360)
      }
      if (bs == "ACT/360") {
        return((b - a) / 360)
      }
      if (bs == "ACT/365") {
        return((b - a) / 365)
      }
      if (bs != "ACT/ACT" && bs != "ACTUAL") {
        return(NA_real_)
      }
      sgn <- 1
      if (b < a) {
        t <- a
        a <- b
        b <- t
        sgn <- -1
      }
      ya <- civil(a)$y
      yb <- civil(b)$y
      ylen <- function(y) from_ymd(y + 1, 1, 1) - from_ymd(y, 1, 1)
      if (ya == yb) {
        return(sgn * (b - a) / ylen(ya))
      }
      if (a != from_ymd(ya, 1, 1) || b != from_ymd(yb, 1, 1)) {
        abort_unsupported(
          "YRDIF with basis 'ACT/ACT' for dates in different years that are not both 1 January (the last bits of the sum of the year fractions are not exact)"
        )
      }
      sgn * (yb - ya)
    },
    start,
    end,
    basis,
    type = numeric(1)
  )
}

prev_collate <- function(start, end = NULL, len = NULL) {
  has_end <- !is.null(end)
  prev_rowwise(
    function(s, e, l) {
      # missing or invalid arguments: blank (and _ERROR_, see fn_policy)
      if (is.na(s) || s < 0) {
        return("")
      }
      if (has_end) {
        if (is.na(e) || e < s) {
          return("")
        }
        last <- e
      } else if (!is.na(l)) {
        if (l <= 0) {
          return("")
        }
        last <- s + l - 1
      } else {
        last <- 255
      }
      codes <- seq(trunc(s), min(255, trunc(last)))
      codes <- codes[codes > 0]
      paste(
        vapply(codes, function(k) iconv(rawToChar(as.raw(k)), "latin1", "UTF-8"), ""),
        collapse = ""
      )
    },
    start,
    if (is.null(end)) NA_real_ else end,
    if (is.null(len)) NA_real_ else len
  )
}

prev_nvalid <- function(x, opt = "v7") {
  prev_rowwise(
    function(s, o) {
      s <- sas_rt_rtrim(s)
      o <- tolower(strip_both(o))
      if (!nzchar(o)) {
        o <- "v7"
      }
      if (o == "any") {
        return(as.numeric(nchar(s) >= 1 && nchar(s) <= 32))
      }
      if (o == "nliteral" && grepl("^(['\"]).*\\1[nN]$", s)) {
        return(1)
      }
      # UPCASE: a V7 name in upper case; other option values are invalid (fn_policy)
      if (o == "upcase") {
        return(as.numeric(grepl("^[A-Z_][A-Z0-9_]{0,31}$", s)))
      }
      if (!o %in% c("v7", "nliteral")) {
        return(NA_real_)
      }
      as.numeric(grepl("^[A-Za-z_][A-Za-z0-9_]{0,31}$", s))
    },
    as_sas_chr(x),
    opt,
    type = numeric(1)
  )
}
