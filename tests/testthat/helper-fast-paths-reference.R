# Reference implementations for test-fast-paths.R: the run-time functions as
# they were before their vectorised and single-value code (the value-by-value
# ROUND, SUBSTR of bytes and character store, SUM, N, NMISS, MEAN, MIN and
# MAX on a matrix, ...).  The functions live in an environment below the
# namespace, so that their calls of each other reach these copies and every
# other call the package.
fp_ref <- new.env(parent = asNamespace("sasonr"))
local(envir = fp_ref, {
  rowwise <- function(f, ..., type = character(1)) {
    a <- recycle_n(...)
    want <- typeof(type)
    if (!want %in% c("integer", "double", "logical", "character")) {
      rlang::abort(
        paste0("rowwise(): result type `", want, "` is not supported."),
        .internal = TRUE
      )
    }
    n <- length(a[[1]])
    ptype <- vector(want, 0L)
    if (n == 0L) {
      return(ptype)
    }
    # one row (every call of row-wise code): call f directly, without purrr's
    # fixed cost per call
    if (n == 1L) {
      return(rowwise_value(f(...), ptype))
    }
    out <- tryCatch(purrr::pmap(a, f), purrr_error_indexed = function(e) {
      rlang::cnd_signal(e$parent)
    })
    vctrs::list_unchop(lapply(out, rowwise_value, ptype = ptype), ptype = ptype)
  }

  sas_rt_mv_args <- function(.at, ..., .exact = TRUE) {
    args <- list(...)
    num <- Filter(function(a) is.numeric(a) && length(a) > 0, args)
    if (length(num)) {
      rlang::exec(sas_mv_count, .at, !!!unname(num), .exact = .exact)
    }
    args
  }

  sas_rt_arith <- function(a, b, op, .at = NULL, .exact = TRUE, .gen_a = FALSE, .gen_b = FALSE) {
    r <- switch(op, "+" = a + b, "-" = a - b, "*" = a * b)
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

  unit_decimal <- function(u) {
    for (p in 1:15) {
      s <- sprintf("%.*e", p - 1L, u)
      if (as.numeric(s) == u) {
        m <- sub("e.*$", "", s)
        e <- as.integer(sub("^.*e", "", s))
        digits <- gsub(".", "", m, fixed = TRUE)
        digits <- sub("0+$", "", digits)
        if (!nzchar(digits)) {
          digits <- "0"
        }
        return(list(mant = digits, exp = e - (nchar(digits) - 1L)))
      }
    }
    NULL
  }

  int_digits <- function(k) sprintf("%.0f", k)

  mul_decimal <- function(a, b) {
    x <- rev(as.integer(strsplit(a, "")[[1]]))
    y <- rev(as.integer(strsplit(b, "")[[1]]))
    out <- integer(length(x) + length(y))
    for (i in seq_along(x)) {
      carry <- 0L
      for (j in seq_along(y)) {
        t <- out[i + j - 1L] + x[i] * y[j] + carry
        out[i + j - 1L] <- t %% 10L
        carry <- t %/% 10L
      }
      k <- i + length(y)
      while (carry > 0L) {
        t <- out[k] + carry
        out[k] <- t %% 10L
        carry <- t %/% 10L
        k <- k + 1L
      }
    }
    s <- paste(rev(out), collapse = "")
    s <- sub("^0+", "", s)
    if (nzchar(s)) s else "0"
  }

  unit_multiple <- function(k, unit, dec) {
    if (k == 0) {
      return(0)
    }
    if (!is.null(dec)) {
      digits <- if (dec$mant == "1") int_digits(k) else mul_decimal(int_digits(k), dec$mant)
      return(as.numeric(paste0(digits, "e", dec$exp)))
    }
    r <- 1 / unit
    n <- round(r)
    if (n >= 2 && abs(r - n) <= 1e-9 * n) {
      # 1/n only when 1/unit (in double) is close enough to n: within 14
      # ulp(n) and 8 eps relative; from 15 ulp(n) and 60/7 eps relative on the
      # result is the double nearest to k * unit.  The two measures coincide
      # for n = 7; where they disagree, or in the band between, fail loud.
      dist <- abs(r - n)
      ulp_n <- 2^(floor(log2(n)) - 52)
      rel <- dist / (n * .Machine$double.eps)
      if (dist <= 14 * ulp_n && rel <= 8) {
        return(k / n)
      }
      if (dist >= 15 * ulp_n && rel >= 60 / 7) {
        return(k * unit)
      }
      abort_unsupported(paste0(
        "ROUND with rounding unit ",
        format(unit, digits = 17),
        ": 1/unit is ",
        format(dist / ulp_n, digits = 3),
        " ulp from ",
        format(n),
        " (whether the unit counts as 1/",
        format(n),
        " is not supported)"
      ))
    }
    abort_unsupported(paste0(
      "ROUND with rounding unit ",
      format(unit, digits = 17),
      " (neither a short decimal nor 1/n): not supported"
    ))
  }

  round_one <- function(x, unit, mode, fname) {
    x <- daz(x)
    dec <- unit_decimal(unit)
    p10 <- !is.null(dec) && dec$mant == "1"
    if (unit != floor(unit) && !p10 && abs(x) >= 1e15 && abs(x) < 2^53 && x != floor(x)) {
      abort_unsupported(paste0(
        toupper(fname),
        "(",
        format(x, digits = 17),
        ", ",
        format(unit, digits = 17),
        "): a non-integer value of 1E15 or more with a fractional unit is not supported"
      ))
    }
    q <- x / unit
    if (!is.finite(q) || abs(q) >= 2^52) {
      return(x)
    }
    a <- abs(q)
    k <- floor(a)
    # From |q| = 2^49 on, a fractional unit is not supported: fail loud for
    # ROUND, ROUNDE and ROUNDZ, as for |x| >= 1E15 above, unless x/unit is an
    # integer (x is a multiple: ROUND(123456789012.5, 1E-4)).
    if (unit != floor(unit) && a >= 2^49 && a != k) {
      abort_unsupported(paste0(
        toupper(fname),
        "(",
        format(x, digits = 17),
        ", ",
        format(unit, digits = 17),
        "): x/unit of 2^49 or more with a fractional unit is not supported"
      ))
    }
    if (mode == "round") {
      # ROUND rounds up exactly when floor(fl(fl(|q| + 0.5) + W)) > floor(|q|),
      # W = min(1E-12 |q|, 1E-6) - the fuzz is added to |q| + 0.5 in double
      # precision.
      if (floor((a + 0.5) + min(1e-12 * a, 1e-6)) > k) k <- k + 1
    } else {
      d <- (a - k) - 0.5
      w <- if (mode == "zero") 0 else min(1.1e-12 * a, 2e-6)
      # ROUNDE: the window W = min(1.1E-12 |q|, 2E-6); its edges fail loud.  The
      # fuzz of ROUND is capped at 1E-6 (above); a cap for ROUNDE is not
      # implemented, so every value up to 2E-6 below a half point fails loud
      # once 1.1E-12 |q| > 1E-6
      if (
        w > 0 && ((d <= -0.8 * w && d >= -1.25 * w) || (1.1e-12 * a > 1e-6 && d >= -2e-6 && d < 0))
      ) {
        abort_unsupported(paste0(
          toupper(fname),
          "(",
          format(x, digits = 17),
          ", ",
          format(unit, digits = 17),
          "): the value lies at the edge of the SAS fuzz window (not supported)"
        ))
      }
      if (abs(d) <= w) {
        if (k %% 2 != 0) k <- k + 1
      } else if (d > 0) {
        k <- k + 1
      }
    }
    v <- unit_multiple(k, unit, dec)
    if (x < 0) -v else v
  }

  round_family <- function(x, unit, mode, fname, .at = NULL, note = TRUE) {
    n <- max(length(x), length(unit))
    if (n == 0) {
      return(numeric())
    }
    x <- rep_len(as.numeric(x), n)
    unit <- rep_len(as.numeric(unit), n)
    # missing arguments (special missing values included) give an ordinary missing
    out <- rep(NA_real_, n)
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
    for (i in which(ok)) {
      out[i] <- round_one(x[i], unit[i], mode, fname)
    }
    out
  }

  sas_f_round <- function(x, unit = 1, .at = NULL) round_family(x, unit, "round", "round", .at)

  sas_f_rounde <- function(x, unit = 1, .at = NULL) round_family(x, unit, "even", "rounde", .at)

  sas_f_roundz <- function(x, unit = 1, .at = NULL) round_family(x, unit, "zero", "roundz", .at)

  sas_rt_char <- function(x, len) {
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

  chr_wide <- function(x) grepl("[^\\x01-\\x7f]", x, perl = TRUE, useBytes = TRUE)

  chr_bytes <- function(x) {
    wide <- chr_wide(x) & !is.na(x)
    if (!any(wide)) {
      return(nchar(x))
    }
    n <- nchar(x, type = "bytes")
    n[is.na(x)] <- NA_integer_
    n[wide] <- nchar(chr_utf8(x[wide]), type = "bytes")
    n
  }

  sas_char_bytes <- function(x, len, wide) {
    len <- rep_len(len, length(x))
    out <- character(length(x))
    if (any(!wide)) {
      out[!wide] <- sas_rt_char(x[!wide], len[!wide])
    }
    w <- which(wide)
    s <- chr_utf8(x[w])
    for (k in seq_along(w)) {
      r <- charToRaw(s[k])
      n <- len[w[k]]
      if (length(r) > n) {
        r <- r[seq_len(n)]
        t <- rawToChar(r)
        if (!validUTF8(t)) {
          abort_unsupported(sprintf(
            "a character value cut to %d bytes inside a multi-byte character",
            as.integer(n)
          ))
        }
      }
      v <- rawToChar(c(r, rep(as.raw(0x20), max(0L, n - length(r)))))
      Encoding(v) <- "UTF-8"
      out[w[k]] <- v
    }
    out
  }

  sas_cmp <- function(a, b) {
    if (is.character(a) || is.character(b)) {
      if (!(is.character(a) && is.character(b))) {
        abort_unsupported_construct("comparison between character and numeric values")
      }
      return(chr_cmp(a, b))
    }
    ab <- recycle2(as.numeric(a), as.numeric(b))
    a <- ab[[1]]
    b <- ab[[2]]
    out <- as.integer(sign(a - b))
    ma <- is.na(a)
    mb <- is.na(b)
    if (any(ma | mb)) {
      ca <- sas_miss_code(a)
      cb <- sas_miss_code(b)
      out[ma & !mb] <- -1L
      out[!ma & mb] <- 1L
      both <- ma & mb
      out[both] <- as.integer(sign(ca[both] - cb[both]))
    }
    out
  }

  sas_rt_eq <- function(a, b) as.numeric(sas_cmp(a, b) == 0L)

  sas_rt_ne <- function(a, b) as.numeric(sas_cmp(a, b) != 0L)

  sas_rt_lt <- function(a, b) as.numeric(sas_cmp(a, b) < 0L)

  sas_rt_le <- function(a, b) as.numeric(sas_cmp(a, b) <= 0L)

  sas_rt_gt <- function(a, b) as.numeric(sas_cmp(a, b) > 0L)

  sas_rt_ge <- function(a, b) as.numeric(sas_cmp(a, b) >= 0L)

  sas_f_sum <- function(...) {
    m <- args_matrix(list(...))
    # sequential double sum in argument order; a missing argument counts as +0
    # for the sign of a zero result (SUM(., -0) is +0)
    out <- as.numeric(apply(m, 1, function(r) {
      if (all(is.na(r))) {
        return(0)
      }
      r[is.na(r)] <- 0
      Reduce(`+`, r)
    }))
    # an addition that overflows is a data error in a SAS program (its NOTE,
    # _ERROR_, a missing result): not supported
    if (any(is.infinite(out) & rowSums(is.infinite(m)) == 0)) {
      abort_unsupported("SUM or a sum statement whose addition overflows")
    }
    none <- rowSums(!is.na(m)) == 0
    out[none] <- NA_real_
    # all arguments missing: SUM(.A) is .A; mixed missing kinds are not supported
    for (i in which(none)) {
      codes <- unique(sas_miss_code(m[i, ]))
      if (length(codes) == 1L && codes != 1L) {
        out[i] <- m[i, 1]
      }
      if (length(codes) > 1L) abort_unsupported("SUM of different special missing values")
    }
    out
  }

  sas_f_n <- function(...) as.numeric(rowSums(!is.na(args_matrix(list(...)))))

  sas_f_nmiss <- function(...) as.numeric(rowSums(is.na(args_matrix(list(...)))))

  sas_f_mean <- function(...) {
    m <- args_matrix(list(...))
    # sequential double sum (rowMeans accumulates in long double; MEAN(-0) is -0)
    out <- apply(m, 1, function(r) {
      v <- r[!is.na(r)]
      if (length(v) == 0) {
        return(NA_real_)
      }
      # all values are zero: the result has the first non-missing argument's sign
      # (MEAN(-0, 0) is -0, MEAN(0, -0) is +0)
      if (all(v == 0)) {
        return(v[1])
      }
      Reduce(`+`, v) / length(v)
    })
    as.numeric(out)
  }

  sas_f_min <- function(...) {
    m <- args_matrix(list(...))
    # ties keep the first non-missing argument (its zero sign)
    out <- apply(m, 1, function(r) {
      v <- r[!is.na(r)]
      if (length(v) == 0) {
        return(NA_real_)
      }
      k <- min(v)
      v[which(v == k)[1L]]
    })
    as.numeric(out)
  }

  sas_f_max <- function(...) {
    m <- args_matrix(list(...))
    out <- apply(m, 1, function(r) {
      v <- r[!is.na(r)]
      if (length(v) == 0) {
        return(NA_real_)
      }
      k <- max(v)
      v[which(v == k)[1L]]
    })
    as.numeric(out)
  }

  sas_f_substr <- function(x, pos, len = NULL, .at = NULL) substr_impl(x, pos, len, .at, "substr")

  substr_impl <- function(x, pos, len, .at, fname) {
    x <- as_sas_chr(x)
    m <- max(length(x), length(pos), length(len))
    x <- rep_len(x, m)
    wide <- chr_wide(x) & !is.na(x)
    if (any(wide)) {
      x[wide] <- chr_utf8(x[wide])
    }
    n <- nchar(x, type = if (fname == "substr") "bytes" else "chars")
    pos <- rep_len(trunc(pos), m)
    bad_pos <- is.na(pos) | pos < 1 | pos > n
    bad_len <- rep(FALSE, m)
    if (is.null(len)) {
      end <- n
    } else {
      len <- rep_len(trunc(len), m)
      # a nonpositive or missing length returns the remainder (a NOTE: invalid argument)
      bad_len <- !bad_pos & (is.na(len) | len <= 0 | pos + len - 1 > n)
      end <- ifelse(is.na(len) | len <= 0, n, pmin(pos + len - 1, n))
    }
    if (any(bad_len)) {
      note_invalid_arg(fname, 3L, .at)
    }
    if (any(bad_pos)) {
      note_invalid_arg(fname, 2L, .at)
    }
    out <- character(m)
    byte_cut <- fname == "substr" & wide & !bad_pos
    chr_cut <- !bad_pos & !byte_cut
    out[chr_cut] <- substr(x[chr_cut], pos[chr_cut], end[chr_cut])
    for (i in which(byte_cut)) {
      v <- rawToChar(charToRaw(x[i])[pos[i]:end[i]])
      # a start or end inside a multi-byte character leaves bytes that are not a
      # character: not supported
      if (!validUTF8(v)) {
        abort_unsupported(sprintf(
          "SUBSTR from byte %d to byte %d inside a multi-byte character",
          as.integer(pos[i]),
          as.integer(end[i])
        ))
      }
      Encoding(v) <- "UTF-8"
      out[i] <- v
    }
    # an invalid position returns blank (a NOTE: invalid argument)
    out
  }

  sas_f_length <- function(x) {
    n <- chr_bytes(sas_rt_rtrim(as_sas_chr(x)))
    as.numeric(pmax(n, 1L))
  }

  sas_rt_idx <- function(i, lo, dim) {
    k <- i - lo + 1
    if (length(k) != 1 || is.na(k) || k != trunc(k) || k < 1 || k > dim) {
      abort_runtime("array subscript out of range")
    }
    vctrs::vec_cast(k, integer())
  }

  sas_rt_num <- function(x, .at = NULL) {
    inf <- is.infinite(x)
    if (any(inf)) {
      note_math(.at, sum(inf))
    }
    x[is.na(x) | inf] <- NA_real_
    x
  }
})
