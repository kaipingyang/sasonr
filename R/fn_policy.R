# Run-time behaviour (as SAS documents it) of function calls with missing or invalid arguments.
#
# For a function listed in `fn_policy`, translated code calls
# fn_call(name, f, args, .at): the implementation computes the values; the
# wrapper writes the log NOTEs and sets _ERROR_:
#   miss   a missing value (any kind) in one of the positions `pos` (default:
#          every numeric argument):
#            "mv"    result missing, "Missing values were generated" NOTE
#            "math"  result missing, "Mathematical operations could not be
#                    performed" NOTE and _ERROR_ = 1
#            "inv"   result missing, "Invalid argument to function F(args)"
#                    NOTE, the mathematical-operations NOTE and _ERROR_ = 1
#            "err"   _ERROR_ = 1 only (character results: blank)
#            "none"  nothing (the implementation decides)
#   dom    function(args) giving, per row, "ok", "inv" (invalid argument),
#          "math" (mathematical operations NOTE only), "mv" (result missing,
#          missing-values NOTE) or "?" (not supported: the program stops
#          with sasonr_unsupported)
#   nan    what a non-finite or missing result for non-missing, valid
#          arguments means ("inv", "math", "mv", "none")
#   math   FALSE: an invalid argument is not counted in the mathematical-
#          operations NOTE (functions with character results)

fpol <- function(miss = "none", pos = NULL, dom = NULL, nan = "inv", math = TRUE) {
  list(miss = miss, pos = pos, dom = dom, nan = nan, math = math)
}

# ---- domain helpers --------------------------------------------------------------

dom_n <- function(args, k) {
  n <- max(lengths(args))
  if (k > length(args)) {
    return(rep(NA_real_, n))
  }
  a <- args[[k]]
  # one plain number: itself (what rep_len() below returns for it)
  if (n == 1L && is.double(a) && length(a) == 1L && is.null(attributes(a))) {
    return(a)
  }
  if (!is.numeric(a)) {
    return(rep(NA_real_, n))
  }
  rep_len(as.numeric(a), n)
}
# combine row codes: the first non-"ok" code wins
dom_or <- function(...) {
  cs <- list(...)
  # one plain code each (row-wise code): the first one that is not "ok"
  if (dom_or_scalar(cs)) {
    for (c in cs) {
      if (!identical(c, "ok")) {
        return(c)
      }
    }
    return("ok")
  }
  keep <- !vapply(cs, function(c) length(c) == 1L && identical(c, "ok"), logical(1))
  cs <- cs[keep]
  if (!length(cs)) {
    return("ok")
  }
  out <- cs[[1]]
  attributes(out) <- NULL
  if (length(cs) == 1L) {
    return(out)
  }
  n <- max(lengths(cs))
  if (length(out) != n) {
    out <- rep_len(out, n)
  }
  for (c in cs[-1]) {
    i <- which(out == "ok")
    if (!length(i)) {
      break
    }
    out[i] <- if (length(c) == 1L) c else rep_len(c, n)[i]
  }
  out
}
dom_or_scalar <- function(cs) {
  for (c in cs) {
    if (!is.character(c) || length(c) != 1L || !is.null(attributes(c))) {
      return(FALSE)
    }
  }
  TRUE
}
code_if <- function(cond, code) {
  if (is.logical(cond) && length(cond) == 1L && is.character(code) && length(code) == 1L) {
    return(if (!is.na(cond) && cond) code[[1L]] else "ok")
  }
  if (!length(cond)) {
    return(character())
  }
  if (!any(cond, na.rm = TRUE)) {
    return("ok")
  }
  out <- rep("ok", length(cond))
  out[which(cond)] <- code
  out
}
# |x| <= ok: valid; |x| >= bad: `code`; in between: undetermined ("?")
dom_huge <- function(x, ok, bad = 1e300, code = "inv") {
  ax <- abs(x)
  if (
    is.double(x) &&
      length(x) == 1L &&
      length(ok) == 1L &&
      length(bad) == 1L &&
      is.character(code) &&
      length(code) == 1L
  ) {
    return(
      if (is.na(x) || ax <= ok) {
        "ok"
      } else if (ax >= bad) {
        code[[1L]]
      } else {
        "?"
      }
    )
  }
  if (!length(x)) {
    return(character())
  }
  if (length(ok) == 1L && !any(ax > ok, na.rm = TRUE)) {
    return("ok")
  }
  out <- rep("ok", length(x))
  far <- which(!(is.na(x) | ax <= ok))
  out[far] <- "?"
  out[far[ax[far] >= bad]] <- code
  out
}
dom_all_huge <- function(args, ok, bad = 1e300, code = "inv") {
  if (length(args) && max(lengths(args)) == 0L) {
    return(character())
  }
  out <- "ok"
  for (k in seq_along(args)) {
    ak <- args[[k]]
    if (is.numeric(ak)) {
      if (length(ok) == 1L && !any(abs(ak) > ok, na.rm = TRUE)) {
        next
      }
      d <- dom_huge(dom_n(args, k), ok, bad, code)
      if (identical(out, "ok")) {
        out <- d
      } else {
        out <- dom_or(out, d)
      }
    }
  }
  out
}
is_int <- function(x) !is.na(x) & is.finite(x) & x == trunc(x)
sas_date_ok <- function(d) !is.na(d) & floor(d) >= -138061 & floor(d) <= 6589335

# date and time parts: valid SAS dates (else invalid), huge values invalid
dom_date <- function(args) {
  x <- dom_n(args, 1)
  if (!length(x)) {
    return(character())
  }
  fx <- floor(x)
  if (!any(fx < -138061 | fx > 6589335, na.rm = TRUE)) {
    return("ok")
  }
  out <- rep("ok", length(x))
  far <- which(!is.na(fx) & (fx < -138061 | fx > 6589335))
  y <- x[far]
  out[far] <- "?"
  out[far[abs(y) >= 1e300 | fx[far] == -138062 | fx[far] == 6589336]] <- "inv"
  out
}
dom_date_huge <- function(args) {
  x <- dom_n(args, 1)
  if (!length(x)) {
    return(character())
  }
  fx <- floor(x)
  if (!any(fx < -138061 | fx > 6589335, na.rm = TRUE)) {
    return("ok")
  }
  out <- rep("ok", length(x))
  far <- which(!is.na(fx) & (fx < -138061 | fx > 6589335))
  out[far] <- "?"
  out[far[abs(x[far]) >= 1e300]] <- "inv"
  out
}
dom_time <- function(args) dom_huge(dom_n(args, 1), 1e10)
dom_datetime <- function(args) {
  x <- dom_n(args, 1)
  if (!length(x)) {
    return(character())
  }
  fx <- floor(x / 86400)
  if (!any(fx < -138061 | fx > 6589335, na.rm = TRUE)) {
    return("ok")
  }
  out <- rep("ok", length(x))
  far <- which(!is.na(fx) & (fx < -138061 | fx > 6589335))
  out[far] <- ifelse(abs(x[far]) >= 1e15, "inv", "?")
  out
}

# descriptive statistics: an argument of magnitude 1E300 is an invalid argument;
# arguments between 1E150 and 1E300 are not supported and fail loud ("?";
# below 1E150 the squares of CSS/USS/VAR cannot overflow); fewer than `need`
# non-missing values give a missing result with the missing-values NOTE
dom_stat <- function(need, zero_var = FALSE, zero_mean = FALSE) {
  force(need)
  function(args) {
    m <- args_matrix(lapply(args, as.numeric))
    nr <- nrow(m)
    if (!nr) {
      return(character())
    }
    am <- abs(m)
    n <- rowSums(!is.na(m))
    out <- rep("ok", nr)
    if (zero_mean) {
      # the mean as R's mean() computes it (long double sum) is 0
      out[n >= need & rowMeans(m, na.rm = TRUE) == 0] <- "inv"
    }
    if (zero_var) {
      # one distinct value (0 and -0 are equal)
      cols <- lapply(seq_len(ncol(m)), function(j) m[, j])
      same <- rlang::exec(kit::fpmax, !!!cols, na.rm = TRUE) ==
        rlang::exec(kit::fpmin, !!!cols, na.rm = TRUE)
      out[n >= need & n >= 1 & same %in% TRUE] <- "inv"
    }
    out[n < need] <- "mv"
    out[rowSums(am > 1e150, na.rm = TRUE) > 0] <- "?"
    out[rowSums(am >= 1e300, na.rm = TRUE) > 0] <- "inv"
    out
  }
}

# probability functions: parameters outside their domain give the
# mathematical-operations NOTE (non-finite R results); huge or tiny arguments
# are not supported
dom_prob <- function(args) {
  out <- rep("ok", max(lengths(args)))
  for (k in seq_along(args)) {
    x <- dom_n(args, k)
    if (all(is.na(x))) {
      next
    }
    out <- dom_or(out, ifelse(!is.na(x) & (abs(x) > 1e15 | (x != 0 & abs(x) < 1e-200)), "?", "ok"))
  }
  out
}
dom_dist <- function(args) {
  n <- max(lengths(args))
  out <- rep_len(dom_prob(args[-1]), n)
  d <- tolower(strip_both(as_sas_chr(args[[1]])))
  # an unknown distribution name: the implementation writes the ERROR, the place is counted
  out[rep_len(!vapply(d, sas_dist_known, TRUE, USE.NAMES = FALSE), n)] <- "ok"
  out
}

int_ok <- function(x) is.na(x) | is_int(x)

# ---- the table -----------------------------------------------------------------------

fn_policy <- list(
  # trigonometric, hyperbolic, exponential, logarithms
  arcos = fpol("mv", dom = function(a) code_if(abs(dom_n(a, 1)) > 1, "inv")),
  arsin = fpol("mv", dom = function(a) code_if(abs(dom_n(a, 1)) > 1, "inv")),
  atan = fpol("mv"),
  atan2 = fpol("mv", dom = function(a) code_if(dom_n(a, 1) == 0 & dom_n(a, 2) == 0, "inv")),
  cos = fpol("mv", dom = function(a) dom_huge(dom_n(a, 1), 1e10)),
  sin = fpol("mv", dom = function(a) dom_huge(dom_n(a, 1), 1e10)),
  tan = fpol("mv", dom = function(a) {
    # TAN at the double nearest pi/2 returns missing with the
    # invalid-argument NOTE; other x with |cos(x)| < 1E-15 fail loud.
    x <- dom_n(a, 1)
    dom_or(
      dom_huge(x, 1e10),
      code_if(abs(x) == 1.5707963267948966, "inv"),
      code_if(abs(cos(x)) < 1e-15, "?")
    )
  }),
  cosh = fpol("mv", dom = function(a) dom_huge(dom_n(a, 1), log(.Machine$double.xmax), 710)),
  sinh = fpol("mv", dom = function(a) dom_huge(dom_n(a, 1), log(.Machine$double.xmax), 710)),
  tanh = fpol("mv"),
  exp = fpol("mv", dom = function(a) code_if(dom_n(a, 1) > log(.Machine$double.xmax), "inv")),
  log = fpol("mv", dom = function(a) code_if(dom_n(a, 1) <= 0, "inv")),
  log10 = fpol("mv", dom = function(a) code_if(dom_n(a, 1) <= 0, "inv")),
  log2 = fpol("mv", dom = function(a) code_if(dom_n(a, 1) <= 0, "inv")),
  sqrt = fpol("mv", dom = function(a) code_if(dom_n(a, 1) < 0, "inv")),
  gamma = fpol("mv", dom = function(a) {
    x <- dom_n(a, 1)
    # GAMMA(171) is a number and GAMMA(172) an invalid argument;
    # arguments in between are not supported (fail loud)
    dom_or(
      code_if(x <= 0 & is_int(x), "inv"),
      code_if(x >= 172, "inv"),
      code_if(x > 171 & x < 172, "?"),
      code_if(x > 0 & x <= 1e-300, "inv"),
      code_if(x > 1e-300 & x < 1e-15, "?"),
      code_if(x < -170, "?")
    )
  }),
  lgamma = fpol("mv", dom = function(a) code_if(dom_n(a, 1) <= 0, "inv")),
  probit = fpol("mv", dom = function(a) {
    p <- dom_n(a, 1)
    code_if(p <= 0 | p >= 1, "inv")
  }),
  probnorm = fpol("mv"),
  # dates and times
  datejul = fpol("mv", dom = function(a) {
    j <- dom_n(a, 1)
    y <- floor(j / 1000)
    dd <- j - y * 1000
    yy <- ifelse(y < 100, ifelse(y < 40, 2000 + y, 1900 + y), y)
    leap <- (yy %% 4 == 0 & yy %% 100 != 0) | yy %% 400 == 0
    dom_or(
      code_if(abs(j) >= 1e300, "inv"),
      code_if(abs(j) > 1e9, "?"),
      code_if(j < 1 | dd < 1 | dd >= ifelse(leap, 367, 366), "inv"),
      code_if(dd != floor(dd), "?"),
      code_if(yy < 1582 | yy > 20000, "?")
    )
  }),
  datepart = fpol("mv", dom = dom_datetime),
  timepart = fpol("mv", dom = dom_datetime),
  day = fpol("mv", dom = dom_date),
  month = fpol("mv", dom = dom_date),
  year = fpol("mv", dom = dom_date),
  qtr = fpol("mv", dom = dom_date_huge),
  juldate = fpol("mv", dom = dom_date_huge),
  juldate7 = fpol("mv", dom = dom_date_huge),
  hour = fpol("mv", dom = dom_time),
  minute = fpol("mv", dom = dom_time),
  second = fpol("mv", dom = dom_time),
  hms = fpol("mv", dom = function(a) {
    dom_or(
      dom_all_huge(a, 1e15, 1e300, "?"),
      code_if(dom_n(a, 1) * 3600 + dom_n(a, 2) * 60 + dom_n(a, 3) < 0, "inv")
    )
  }),
  dhms = fpol("mv", dom = function(a) {
    dom_or(
      dom_huge(dom_n(a, 1), 6589335 * 1.0, 1e300, "inv"),
      dom_all_huge(a[-1], 1e15, 1e300, "?")
    )
  }),
  # combinatorics
  fact = fpol("inv", dom = function(a) {
    n <- dom_n(a, 1)
    code_if(n < 0 | !int_ok(n) | n > 170, "inv")
  }),
  comb = fpol(
    "math",
    dom = function(a) {
      n <- dom_n(a, 1)
      r <- dom_n(a, 2)
      dom_or(
        code_if(n >= 1e300 | r >= 1e300, "inv"),
        code_if(abs(n) > 1e15 & n > -1e300 | abs(r) > 1e15, "?"),
        code_if(!int_ok(n) | !int_ok(r) | n < 0 | r < 0 | r > n, "math")
      )
    },
    nan = "math"
  ),
  perm = fpol(
    "mv",
    dom = function(a) {
      n <- dom_n(a, 1)
      r <- dom_n(a, 2)
      dom_or(
        code_if(abs(n) > 1e15 | (!is.na(r) & abs(r) > 1e15), "?"),
        code_if(!int_ok(n) | !int_ok(r) | n < 0 | (!is.na(r) & (r < 0 | r > n)), "math"),
        code_if(is.na(r) & n > 170, "inv")
      )
    },
    nan = "math"
  ),
  beta = fpol(
    "math",
    dom = function(a) code_if(dom_n(a, 1) <= 0 | dom_n(a, 2) <= 0, "math"),
    nan = "math"
  ),
  logbeta = fpol(
    "math",
    dom = function(a) code_if(dom_n(a, 1) <= 0 | dom_n(a, 2) <= 0, "math"),
    nan = "math"
  ),
  gcd = fpol(
    "math",
    dom = function(a) {
      out <- rep("ok", max(lengths(a)))
      for (k in seq_along(a)) {
        x <- dom_n(a, k)
        out <- dom_or(
          out,
          code_if(abs(x) >= 1e15, "?"),
          code_if(!int_ok(x), "math"),
          code_if(abs(x) >= 2^40, "math"),
          code_if(abs(x) >= 2^31, "?")
        )
      }
      out
    },
    nan = "math"
  ),
  lcm = fpol(
    "math",
    dom = function(a) {
      out <- rep("ok", max(lengths(a)))
      for (k in seq_along(a)) {
        x <- dom_n(a, k)
        out <- dom_or(out, code_if(abs(x) >= 1e15, "?"), code_if(!int_ok(x) | x == 0, "math"))
      }
      out
    },
    nan = "none"
  ),
  # order statistics: the index must be an integer from 1 to the number of (non-missing) values
  largest = fpol(
    "math",
    pos = 1L,
    dom = function(a) kth_dom(a, FALSE, decreasing = TRUE),
    nan = "none"
  ),
  smallest = fpol("math", pos = 1L, dom = function(a) kth_dom(a, FALSE), nan = "none"),
  # dates: mdy, datdif, yrdif
  mdy = fpol("mv", dom = function(a) dom_all_huge(a, 1e15, 1e300, "inv"), nan = "inv"),
  datdif = fpol(
    "inv",
    pos = 1:2,
    dom = function(a) dom_or(dom_all_huge(a[1:2], 7e6, 1e300, "inv")),
    nan = "inv"
  ),
  yrdif = fpol(
    "inv",
    pos = 1:2,
    dom = function(a) dom_or(dom_all_huge(a[1:2], 7e6, 1e300, "inv")),
    nan = "inv"
  ),
  # remainders
  mod = fpol(
    "mv",
    dom = function(a) {
      dom_or(dom_huge(dom_n(a, 1), 2^53, 1e300, "inv"), code_if(dom_n(a, 2) == 0, "math"))
    },
    nan = "none"
  ),
  modz = fpol(
    "mv",
    dom = function(a) {
      dom_or(dom_huge(dom_n(a, 1), 2^53, 1e300, "inv"), code_if(dom_n(a, 2) == 0, "inv"))
    },
    nan = "none"
  ),
  constant = fpol(
    dom = function(a) {
      nm <- tolower(strip_both(as_sas_chr(a[[1]])))
      p <- dom_n(a, 2)
      # CONSTANT('EXACTINT', n) with |n| >= 1E300 is handled as a step
      # exception (step_exception.R): "exc"; 1E15 <= |n| < 1E300 fails loud
      dom_or(
        code_if(length(a) > 1 & nm == "exactint" & abs(p) >= 1e300, "exc"),
        code_if(length(a) > 1 & nm == "exactint" & abs(p) >= 1e15, "?"),
        code_if(
          length(a) > 1 &
            !is.na(p) &
            nm != "exactint" &
            nm %in%
              c(
                "big",
                "e",
                "euler",
                "logbig",
                "logmaceps",
                "logsmall",
                "maceps",
                "pi",
                "small",
                "sqrtbig",
                "sqrtmaceps",
                "sqrtsmall"
              ),
          "math"
        ),
        code_if(length(a) > 1 & nm == "exactint" & p == 2, "?")
      )
    },
    nan = "math"
  ),
  # character results with numeric arguments: a missing count or position only sets _ERROR_
  char = fpol("err", pos = 2L, nan = "none", math = FALSE),
  `repeat` = fpol(
    "err",
    pos = 2L,
    dom = function(a) {
      n <- dom_n(a, 2)
      dom_or(code_if(n < 0, "err"), code_if(n > 1e15 & n < 1e300, "?"))
    },
    nan = "none",
    math = FALSE
  ),
  substrn = fpol(
    "err",
    pos = 2:3,
    dom = function(a) {
      # an infinite position or length (only R values can be infinite): not
      # supported
      if (any(is.infinite(dom_n(a, 2))) || any(is.infinite(dom_n(a, 3)))) {
        abort_unsupported("SUBSTRN with an infinite position or length (not supported)")
      }
      dom_or(
        code_if(dom_n(a, 2) <= -1e300, "inv"),
        dom_huge(dom_n(a, 2), 2^31, 1e300, "ok"),
        dom_huge(dom_n(a, 3), 2^31, 1e300, "ok")
      )
    },
    nan = "none",
    math = FALSE
  ),
  collate = fpol(
    "err",
    dom = function(a) {
      s <- dom_n(a, 1)
      e <- if (length(a) >= 2 && !is.null(a[[2]])) dom_n(a, 2) else rep(NA_real_, length(s))
      has_e <- length(a) >= 2 && !is.null(a[[2]])
      l <- if (length(a) >= 3 && !is.null(a[[3]])) dom_n(a, 3) else rep(NA_real_, length(s))
      last <- if (has_e) e else ifelse(is.na(l), 255, s + l - 1)
      dom_or(
        code_if(s < 0 | (has_e & e < s) | (has_e & e != trunc(e)), "err"),
        code_if(abs(e) >= 1e300 | abs(l) >= 1e300, "inv"),
        code_if(s < 32 | s != trunc(s) | (last > 126 & last >= s), "?")
      )
    },
    nan = "none",
    math = FALSE
  ),
  quote = fpol(
    dom = function(a) {
      x <- as_sas_chr(a[[1]])
      x <- chr_rtrim(x)
      code_if(nchar(x) + 2 + nchar(gsub("[^\"]", "", x)) > 200, "inv")
    },
    nan = "none",
    math = FALSE
  ),
  week = fpol(
    "mv",
    pos = 1L,
    dom = function(a) {
      n <- max(lengths(a))
      if (is.character(a[[1]])) {
        return(rep("math", n))
      }
      d <- if (length(a) >= 2) tolower(strip_both(as_sas_chr(a[[2]]))) else "u"
      x <- dom_n(a, 1)
      dom_or(
        # before the first date and huge values: a missing result as of a
        # missing argument; the weeks of the dates in 1582: not known
        code_if(x < -138061 | abs(x) >= 1e300, "mv"),
        code_if(x < -137696, "?"),
        dom_date_huge(a[1]),
        code_if(rep_len(!substr(d, 1L, 1L) %in% c("u", "v", "w") | nchar(d) != 1L, n), "math")
      )
    },
    nan = "none"
  ),
  nvalid = fpol(
    dom = function(a) {
      o <- if (length(a) >= 2) tolower(strip_both(as_sas_chr(a[[2]]))) else "v7"
      code_if(!o %in% c("", "v7", "any", "nliteral", "upcase"), "math")
    },
    nan = "none"
  ),
  prxchange = fpol(
    "err",
    pos = 2L,
    dom = function(a) code_if(dom_n(a, 2) <= -1e300, "inv"),
    nan = "none",
    math = FALSE
  ),
  putc = fpol(dom = function(a) width_dom(a, TRUE), nan = "none", math = FALSE),
  putn = fpol(dom = function(a) width_dom(a, FALSE), nan = "none", math = FALSE),
  inputc = fpol(
    dom = function(a) {
      # each distinct informat read once
      fv <- as_sas_chr(a[[2]])
      fu <- unique(fv)
      f <- lapply(fu, sas_fmt_text)
      unknown <- !vapply(
        f,
        function(x) {
          x$char <- TRUE
          infmt_known(x)
        },
        TRUE
      )
      unknown <- unknown[match(fv, fu)]
      w <- dom_n(a, 3)
      dom_or(
        code_if(rep_len(unknown, max(lengths(a))), "err"),
        code_if(w < 0 & w != -1 & w > -1e300, "err"),
        width_dom(a, TRUE)
      )
    },
    nan = "none",
    math = FALSE
  ),
  inputn = fpol(dom = function(a) width_dom(a, FALSE, "math"), nan = "none"),
  ordinal = fpol("math", pos = 1L, dom = function(a) kth_dom(a, TRUE), nan = "none"),
  pctl = fpol(
    "math",
    pos = 1L,
    dom = function(a) {
      p <- dom_n(a, 1)
      out <- code_if(p < 0 | p > 100, "math")
      # the sum of the two values of a mean overflows, a zero picked among
      # zeros of both signs (os_dom())
      m <- args_matrix(lapply(a[-1], as.numeric))
      if (!nrow(m) || !length(p)) {
        return(out)
      }
      pos <- pctl_pos(rep_len(p, nrow(m)), rowSums(!is.na(m)))
      dom_or(out, rep_len(os_dom(m, pos), length(p)))
    },
    nan = "none"
  ),
  # MEDIAN: the sum of the two middle values overflows (an invalid argument);
  # a zero picked among zeros of both signs and subnormal values of a mean are
  # not supported (os_dom())
  median = fpol(
    dom = function(a) {
      m <- args_matrix(lapply(a, as.numeric))
      os_dom(m, median_pos(rowSums(!is.na(m))), median = TRUE)
    },
    nan = "none"
  ),
  # descriptive statistics
  css = fpol(dom = dom_stat(1), nan = "none"),
  uss = fpol(dom = dom_stat(1), nan = "none"),
  var = fpol(dom = dom_stat(2), nan = "none"),
  std = fpol(dom = dom_stat(2), nan = "none"),
  stderr = fpol(dom = dom_stat(2), nan = "none"),
  cv = fpol(dom = dom_stat(2, zero_mean = TRUE), nan = "none"),
  skewness = fpol(dom = dom_stat(3, zero_var = TRUE), nan = "none"),
  kurtosis = fpol(dom = dom_stat(4, zero_var = TRUE), nan = "none"),
  geomean = fpol(
    dom = function(a) dom_or(all_missing_mv(a), mean_neg(a), mean_extreme(a)),
    nan = "none"
  ),
  harmean = fpol(
    dom = function(a) dom_or(all_missing_mv(a), mean_neg(a), mean_extreme(a)),
    nan = "none"
  ),
  range = fpol(dom = function(a) all_missing_mv(a), nan = "none"),
  sign = fpol("mv", nan = "none"),
  # bitwise operations on unsigned 32-bit integers
  band = fpol("math", dom = function(a) bit_dom(a), nan = "math"),
  bor = fpol("math", dom = function(a) bit_dom(a), nan = "math"),
  bxor = fpol("math", dom = function(a) bit_dom(a), nan = "math"),
  bnot = fpol("inv", dom = function(a) code_if(dom_n(a, 1) < 0 | dom_n(a, 1) >= 2^32, "inv")),
  blshift = fpol(
    "math",
    dom = function(a) {
      dom_or(
        bit_dom(a[1]),
        code_if(dom_n(a, 2) < 0 | dom_n(a, 2) > 31, "math"),
        code_if(abs(dom_n(a, 2)) >= 2^32, "math")
      )
    },
    nan = "math"
  ),
  brshift = fpol(
    "math",
    dom = function(a) {
      dom_or(
        bit_dom(a[1]),
        code_if(dom_n(a, 2) < 0 | dom_n(a, 2) > 31, "math"),
        code_if(abs(dom_n(a, 2)) >= 2^32, "math")
      )
    },
    nan = "math"
  ),
  # probability functions
  probt = fpol(
    "mv",
    dom = function(a) {
      dom_or(dom_prob(a), code_if(dom_n(a, 2) > 1e7, "?"), code_if(dom_n(a, 2) <= 0, "math"))
    },
    nan = "math"
  ),
  probchi = fpol(
    "mv",
    dom = function(a) {
      dom_or(dom_prob(a), code_if(dom_n(a, 1) < 0 | dom_n(a, 2) <= 0 | dom_n(a, 3) < 0, "math"))
    },
    nan = "math"
  ),
  probf = fpol(
    "mv",
    dom = function(a) {
      dom_or(
        dom_prob(a),
        code_if(dom_n(a, 1) < 0 | dom_n(a, 2) <= 0 | dom_n(a, 3) <= 0 | dom_n(a, 4) < 0, "math")
      )
    },
    nan = "math"
  ),
  tinv = fpol(
    "mv",
    dom = function(a) {
      dom_or(dom_prob(a), code_if(dom_n(a, 1) <= 0 | dom_n(a, 1) >= 1 | dom_n(a, 2) <= 0, "math"))
    },
    nan = "math"
  ),
  cinv = fpol(
    "mv",
    dom = function(a) {
      dom_or(
        dom_prob(a),
        code_if(dom_n(a, 1) < 0 | dom_n(a, 1) >= 1 | dom_n(a, 2) <= 0 | dom_n(a, 3) < 0, "math")
      )
    },
    nan = "math"
  ),
  finv = fpol(
    "mv",
    dom = function(a) {
      p <- dom_n(a, 1)
      dom_or(
        dom_prob(a),
        code_if(
          p < 0 |
            p >= 1 |
            dom_n(a, 2) <= 0 |
            dom_n(a, 3) <= 0 |
            dom_n(a, 4) < 0,
          "math"
        ),
        # p from 0.999999 on: a missing value with "Invalid argument"
        code_if(p >= 0.999999, "inv"),
        # outside the arguments of finv_known(): not determined ("?")
        code_if(!finv_known(p, dom_n(a, 2), dom_n(a, 3), dom_n(a, 4)), "?")
      )
    },
    nan = "math"
  ),
  probbnml = fpol(
    "mv",
    dom = function(a) {
      p <- dom_n(a, 1)
      n <- dom_n(a, 2)
      m <- dom_n(a, 3)
      dom_or(
        dom_prob(a),
        code_if(p < 0 | p > 1 | !int_ok(n) | n < 1 | !int_ok(m) | m < 0 | m > n, "math")
      )
    },
    nan = "math"
  ),
  poisson = fpol(
    "mv",
    dom = function(a) {
      m <- dom_n(a, 1)
      n <- dom_n(a, 2)
      dom_or(dom_prob(a), code_if(m < 0 | n < 0 | !int_ok(n), "math"))
    },
    nan = "math"
  ),
  cdf = fpol("mv", pos = 2:6, dom = dom_dist, nan = "math"),
  sdf = fpol("mv", pos = 2:6, dom = dom_dist, nan = "math"),
  pdf = fpol("mv", pos = 2:6, dom = dom_dist, nan = "math"),
  logcdf = fpol("mv", pos = 2:6, dom = dom_dist, nan = "math"),
  logsdf = fpol("mv", pos = 2:6, dom = dom_dist, nan = "math"),
  logpdf = fpol("mv", pos = 2:6, dom = dom_dist, nan = "math"),
  quantile = fpol(
    "mv",
    pos = 2:6,
    dom = function(a) {
      d <- tolower(strip_both(as_sas_chr(a[[1]])))
      dom_or(
        dom_dist(a),
        code_if(dom_n(a, 2) < 0 | dom_n(a, 2) > 1, "math"),
        code_if(
          rep_len(d %in% c("binomial", "binom"), length(dom_n(a, 2))) & !int_ok(dom_n(a, 4)),
          "math"
        ),
        code_if(
          rep_len(d %in% c("binomial", "binom"), length(dom_n(a, 2))) & dom_n(a, 4) == 0,
          "inv"
        )
      )
    },
    nan = "math"
  ),
  # selection
  choosen = fpol("mv", pos = 1L, dom = function(a) choose_dom(a), nan = "none"),
  choosec = fpol("mv", pos = 1L, dom = function(a) choose_dom(a), nan = "none", math = FALSE)
)

# Letters outside ASCII follow the case mapping of a UTF-8 session. Not supported:
# an R session that is not UTF-8, and a mapping that changes the number of bytes
# (the stored length of a character value is counted in bytes).
case_dom <- function(a) {
  x <- as_sas_chr(a[[1]])
  wide <- chr_wide(x)
  if (!any(wide)) {
    return(rep("ok", length(x)))
  }
  if (!isTRUE(l10n_info()[["UTF-8"]])) {
    return(code_if(wide, "?"))
  }
  bad <- wide & !validUTF8(x)
  y <- ifelse(bad, "", x)
  n <- nchar(y, type = "bytes")
  out <- rep("ok", length(x))
  out[which(
    bad |
      (wide &
        (nchar(toupper(y), type = "bytes") != n |
          nchar(tolower(y), type = "bytes") != n))
  )] <- "?"
  out
}
for (nm in c("upcase", "lowcase", "propcase")) {
  fn_policy[[nm]] <- fpol(dom = case_dom, nan = "none", math = FALSE)
}

# Functions whose character arguments may have bytes outside ASCII: the case
# functions above, the lengths (counted in bytes; KLENGTH in characters),
# SUBSTR and the character functions with byte semantics (positions, lengths,
# counts and character lists in bytes; runtime.R chr_bytes_call(); a result
# that cuts a multi-byte character fails loud).  Every other function with
# such an argument is outside its exact domain.  KSUBSTR stays outside: the
# length of a variable that takes its length from KSUBSTR is not implemented.
chr_byte_fns <- c(
  "index",
  "indexw",
  "indexc",
  "find",
  "findw",
  "findc",
  "verify",
  "count",
  "countc",
  "countw",
  paste0("any", c("alnum", "alpha", "digit", "lower", "print", "punct", "space", "upper")),
  paste0("not", c("alnum", "alpha", "digit", "lower", "print", "punct", "space", "upper")),
  "tranwrd",
  "transtrn",
  "left",
  "right",
  "trim",
  "strip",
  "compbl",
  "cat",
  "cats",
  "catt",
  "catx",
  "scan",
  "substrn",
  "compress",
  "translate",
  "reverse",
  "repeat"
)
chr_wide_ok_fns <- c(
  "upcase",
  "lowcase",
  "propcase",
  "length",
  "lengthn",
  "lengthc",
  "klength",
  "substr",
  chr_byte_fns
)
# Of those, the functions available in a DATA step and in direct calls only
# (%SYSFUNC and PROC SQL: outside the exact domain).
chr_wide_data_fns <- c("substr", chr_byte_fns)

#' Check a character argument of a SAS function for bytes outside ASCII
#'
#' Used by translated code: a function other than the case and length
#' functions with an argument that has a byte outside ASCII goes through the
#' strict gate (?sasonr_strict). Other arguments are returned unchanged.
#' @param x Argument value.
#' @param .name Function name.
#' @param .line Line of the call.
#' @param .exact `FALSE` in vectorised code (the step is re-run row by row).
#' @keywords internal
sas_rt_chr_arg <- function(x, .name, .line = NULL, .exact = TRUE) {
  if (!is.character(x) || !any(chr_wide(x), na.rm = TRUE)) {
    return(x)
  }
  if (!length(.line) || is.na(.line[1])) {
    .line <- NULL
  }
  chr_wide_gate(.name, .line, .exact)
  x
}

chr_wide_gate <- function(name, line = NULL, exact = TRUE, context = "data") {
  if (!exact) {
    abort_unsupported(sprintf("%s with these arguments (not supported)", toupper(name)), line)
  }
  feature_check("domain", name, line, context = context)
}
fn_policy$indexw <- fpol(
  dom = function(a) {
    # delimiters that also occur in the word: not supported
    if (length(a) < 3) {
      return(rep("ok", max(lengths(a))))
    }
    w <- strip_both(as_sas_chr(a[[2]]))
    d <- as_sas_chr(a[[3]])
    code_if(
      mapply(
        function(w, d) any(strsplit(w, "")[[1]] %in% strsplit(d, "")[[1]]),
        rep_len(w, max(lengths(a))),
        rep_len(d, max(lengths(a)))
      ),
      "?"
    )
  },
  nan = "none"
)
# SCAN: a word number of 2^31 or more is an invalid argument
fn_policy$scan <- fpol(
  dom = function(a) {
    k <- dom_n(a, 2)
    dom_or(code_if(k >= 2^31, "inv"), code_if(k < -2^31, "?"))
  },
  nan = "none",
  math = FALSE
)
fn_policy$findw <- fpol(
  # a missing start position gives a missing result
  "mv",
  pos = 4:5,
  dom = function(a) {
    n <- max(lengths(a))
    if (length(a) >= 3 && is.numeric(a[[3]])) {
      return(rep("?", n))
    }
    rep("ok", n)
  },
  nan = "none"
)
fn_policy$weekday <- fpol("mv", dom = function(a) {
  x <- dom_n(a, 1)
  dom_or(dom_date_huge(a), code_if(floor(x) < -137774, "?"))
})
fn_policy$byte <- fpol(
  "mv",
  dom = function(a) {
    x <- dom_n(a, 1)
    dom_or(
      code_if(x < 0 | x >= 256, "inv"),
      code_if(x >= 0 & x < 1, "?"),
      code_if(x >= 128 & x < 256, "?")
    )
  },
  nan = "none",
  math = FALSE
)
for (nm in c("find", "findc")) {
  # a missing start position (the third or the fourth argument) gives a
  # missing result
  fn_policy[[nm]] <- fpol(
    "mv",
    pos = 3:4,
    dom = function(a) {
      n <- max(lengths(a))
      if (length(a) >= 4 && is.character(a[[4]])) {
        return(rep("math", n))
      }
      rep("ok", n)
    },
    nan = "none"
  )
}

for (nm in c(
  paste0("any", c("alnum", "alpha", "digit", "lower", "print", "punct", "space", "upper")),
  paste0("not", c("alnum", "alpha", "digit", "lower", "print", "punct", "space", "upper"))
)) {
  fn_policy[[nm]] <- fpol(
    dom = function(a) {
      start <- dom_n(a, 2)
      # In a WHERE expression a start of 1e300 or more crashes the source
      # system; the DATA step keeps the invalid-argument note and missing.
      if (
        isTRUE(.fn_state$where) &&
          any(!is.na(start) & abs(start) >= 1e300)
      ) {
        abort_unsupported(
          "a start position of magnitude 1e300 or more in a WHERE expression"
        )
      }
      dom_huge(start, 2^31 - 1)
    },
    nan = "none"
  )
}

kth_dom <- function(a, count_missing, decreasing = FALSE) {
  k <- dom_n(a, 1)
  m <- args_matrix(lapply(a[-1], as.numeric))
  n <- if (count_missing) rep(ncol(m), nrow(m)) else rowSums(!is.na(m))
  n <- rep_len(n, length(k))
  # no non-missing value at all: missing result with the missing-values NOTE
  out <- dom_or(
    code_if(!count_missing & n == 0 & int_ok(k) & k >= 1, "mv"),
    code_if(!int_ok(k) | k < 1 | k > n, "math")
  )
  if (count_missing || !length(k)) {
    return(out)
  }
  # LARGEST and SMALLEST: a zero picked among zeros of both signs (os_dom())
  dom_or(out, rep_len(os_dom(m, kth_pos(k, m), decreasing), length(k)))
}
# values above 1e100 or below 1e-100 (other than 0) are not supported
mean_extreme <- function(a) {
  m <- args_matrix(lapply(a, as.numeric))
  if (!nrow(m)) {
    return(character())
  }
  # two or more distinct values (0 and -0 are equal)
  cols <- lapply(seq_len(ncol(m)), function(j) m[, j])
  differ <- rlang::exec(kit::fpmax, !!!cols, na.rm = TRUE) !=
    rlang::exec(kit::fpmin, !!!cols, na.rm = TRUE)
  ext <- rowSums(abs(m) > 1e100 | (m != 0 & abs(m) < 1e-100), na.rm = TRUE) > 0
  code_if(differ %in% TRUE & ext, "?")
}
# the optional width and decimals of PUTC/PUTN/INPUTC/INPUTN: a missing or huge
# value is ignored, an integer >= 1 is used, 0 or a fraction gives a blank result
# and _ERROR_; negative widths are ignored by PUTC/INPUTC (-1 also by the others)
width_dom <- function(a, char, code = "err") {
  out <- rep("ok", max(lengths(a)))
  for (k in 3:4) {
    if (k > length(a) || is.null(a[[k]])) {
      next
    }
    w <- dom_n(a, k)
    if (k == 4) {
      # decimals: truncated; negative values not supported
      out <- dom_or(out, ifelse(is.na(w) | w >= 0, "ok", "?"))
      next
    }
    out <- dom_or(
      out,
      ifelse(
        is.na(w) | abs(w) >= 1e300 | (w >= 1 & w == trunc(w)),
        "ok",
        ifelse(w >= 0, code, ifelse(char | w == -1, "ok", "?"))
      )
    )
  }
  out
}
# no non-missing argument: missing result with the missing-values NOTE
all_missing_mv <- function(a) {
  m <- args_matrix(lapply(a, as.numeric))
  code_if(rowSums(!is.na(m)) == 0, "mv")
}
mean_neg <- function(a) {
  m <- args_matrix(lapply(a, as.numeric))
  if (!nrow(m)) {
    return(character())
  }
  code_if(rowSums(m < 0, na.rm = TRUE) > 0, "math")
}
bit_dom <- function(a) {
  out <- rep("ok", max(lengths(a)))
  for (k in seq_along(a)) {
    x <- dom_n(a, k)
    out <- dom_or(out, code_if(x < 0 | x >= 2^32, "math"))
  }
  out
}
choose_dom <- function(a) {
  k <- dom_n(a, 1)
  n <- length(a) - 1L
  k <- floor(k)
  code_if(k == 0 | abs(k) > n, "inv")
}

#' Call a SAS function with SAS's handling of missing and invalid arguments
#'
#' Used by translated code for the functions in the internal policy table:
#' counts the log NOTEs ("Missing values were generated", "Invalid argument
#' to function", "Mathematical operations could not be performed"), sets
#' `_ERROR_` and gives the missing results that the policy table defines.
#' @param name Function name.
#' @param f Implementation.
#' @param ... Arguments.
#' @param .at `c(line, column)` of the call.
#' @param .exact `FALSE` in vectorised code (counts are redone row by row).
#' @keywords internal
#' @export
fn_call <- function(name, f, ..., .at = NULL, .exact = TRUE) {
  fcall_args(
    name,
    f,
    list(...),
    .at,
    .exact,
    function(f, has_at) if (has_at) f(..., .at = .at) else f(...)
  )
}

# fn_call() with the arguments as a list `args`; `invoke(f, has_at)`
# calls the implementation `f` with the arguments (and `.at` when `has_at`).
# The function layer calls it without do.call() (fn_layer_call()).
fcall_args <- function(.name, .f, args, .at, .exact, invoke) {
  # one value per argument, none missing (row-wise code): no NA to rewrite,
  # no call long enough for its distinct rows, no missing argument to note
  # (fcall_scalar())
  one <- fcall_scalar(args)
  # `.f` the sas_fn_* wrapper: the checker of the function layer on these
  # values, then the implementation (zzz_fn_layer.R)
  # the wrapper of a sas_fn_* function: character NA is the blank value, a
  # logical NA is read by the type of its argument (fn_layer_na_blank()),
  # before the checks of the layer
  if (
    !one &&
      fn_layer_na_any(args) &&
      identical(attr(.f, "sasonr_fn", exact = TRUE), .name) &&
      !identical(.fn_state$fn_layer, TRUE)
  ) {
    return(do.call(
      fn_call,
      c(list(.name, .f), fn_layer_na_blank(args, .name), list(.at = .at, .exact = .exact))
    ))
  }
  # a pure function with a long call: first on its distinct rows (fn_dedupe.R)
  if (
    length(args) &&
      (if (one) 1L else max(lengths(args))) >= fn_dd_cfg$min_n &&
      isTRUE(fn_dd_set[[.name]]) &&
      identical(attr(.f, "sasonr_fn", exact = TRUE), .name) &&
      fn_dd_free()
  ) {
    r <- fn_dd_fcall(.name, .f, args, .at, .exact)
    if (!is.null(r)) {
      return(r[[1L]])
    }
  }
  impl <- fn_layer_unwrap(.name, .f, args)
  if (!is.null(impl)) {
    .f <- impl
  }
  pl <- fcall_plan[[.name]] %||% fcall_plan_make(.name)
  p <- pl$p
  if (one) {
    n <- 1L
    miss <- FALSE
  } else {
    n <- if (length(args)) max(lengths(args)) else 1L
    miss <- rep(FALSE, n)
    pos <- p$pos %||% seq_along(args)
    for (k in pos[pos <= length(args)]) {
      a <- args[[k]]
      if (is.numeric(a) && length(a)) miss <- miss | rep_len(is.na(a), n)
    }
  }
  miss_note <- pl$miss_note
  # the row codes of the domain; NULL when every row is "ok"
  dom <- NULL
  if (!is.null(p$dom)) {
    d0 <- p$dom(args)
    if (!(length(d0) == 1L && identical(d0, "ok"))) {
      d <- rep_len(d0, n)
      if (miss_note) {
        d[miss] <- "ok"
      }
      if (!all(d == "ok")) dom <- d
    }
  }
  approx <- NULL
  if (!is.null(dom)) {
    if (any(dom == "exc")) {
      fn_step_exception(.at)
    }
    ap <- dom == "?"
    if (any(ap)) {
      # arguments outside the exact domain: the strict gate (?sasonr_strict).
      # Guarded vectorised code fails loud as unsupported so that the step is
      # re-run row by row, where only the rows that reach the call count.
      if (!.exact) {
        abort_unsupported(
          sprintf("%s with these arguments (not supported)", toupper(.name)),
          .at[1] %||% NULL
        )
      }
      feature_check("domain", .name, .at[1] %||% NULL)
      dom[ap] <- "ok"
      approx <- ap
    }
  }
  num <- pl$num
  blank <- if (num) NA_real_ else ""
  # no valid row: the implementation is not called (arguments may be of the
  # wrong type)
  none <- if (is.null(dom)) {
    n == 0L || (miss_note && all(miss))
  } else {
    all(miss & miss_note | dom != "ok")
  }
  res <- if (none) {
    rep(blank, n)
  } else {
    # the implementation of a checked sas_fn_* call: the calls it makes to
    # other functions are not checked again (zzz_fn_layer.R)
    nested <- !is.null(impl) && !isTRUE(.fn_state$fn_layer)
    if (nested) {
      .fn_state$fn_layer <- TRUE
      on.exit(.fn_state$fn_layer <- NULL, add = TRUE)
    }
    has_at <- if (is.null(impl)) {
      ".at" %in% names(formals(.f))
    } else {
      !is.na(fn_layer_info[[.name]]$at_pos)
    }
    # R warnings of the implementation (NaNs produced ...) are not log
    # messages: the NOTEs come from the policy above (fcall_muffle()).
    r <- if (is.null(approx)) {
      withCallingHandlers(
        invoke(.f, has_at),
        warning = fcall_muffle
      )
    } else {
      withCallingHandlers(
        invoke(.f, has_at),
        warning = fcall_muffle,
        # outside the exact domain (sasonr.strict = FALSE) the implementation
        # may not handle the arguments at all: that is not implemented
        error = function(e) {
          if (!inherits(e, "sasonr_error")) unsupported_domain(.name, .at)
        }
      )
    }
    if (nested) {
      .fn_state$fn_layer <- NULL
    }
    r
  }
  # one plain value from one value per argument, nothing noted: the value
  # (what the steps below leave of it)
  if (one && is.null(dom) && fcall_plain1(res, num)) {
    return(res)
  }
  # an implementation that returns no value for these arguments (an omitted
  # argument it does not handle) is not implemented for them either
  if (!length(res) && n > 0L) {
    unsupported_domain(.name, .at)
  }
  # a missing or infinite result outside the exact domain would become a
  # data error (NOTE, _ERROR_) that the implementation made up
  if (!is.null(approx)) {
    ra <- rep_len(res, n)[approx]
    if (anyNA(ra) || (num && any(is.infinite(ra)))) unsupported_domain(.name, .at)
  }
  if (pl$nan_note) {
    bad_res <- is.infinite(res) | is.na(res)
    if (any(bad_res)) {
      if (is.null(dom)) {
        dom <- rep("ok", n)
      }
      dom[!miss & dom == "ok" & bad_res] <- p$nan
    }
  }
  # the NOTEs and missing results of the rows that have any
  if (miss_note && any(miss)) {
    fcall_note(p$miss, miss, .name, .at, .exact, args, p)
  }
  if (!is.null(dom)) {
    bad <- dom != "ok"
    for (kind in c("inv", "math", "mv", "err")) {
      fcall_note(kind, dom == kind, .name, .at, .exact, args, p)
    }
    set_blank <- (miss & miss_note) | bad
  } else {
    set_blank <- miss & miss_note
  }
  if (any(set_blank)) {
    res[set_blank] <- blank
  }
  # an infinite result that no NOTE accounts for would be stored as a value
  # SAS cannot hold: not supported
  if (num && any(is.infinite(res))) {
    unsupported_domain(.name, .at)
  }
  # a result below the smallest normal number: not known
  sub <- if (is.double(res) && length(res) == 1L) {
    !is.na(res) && res != 0 && abs(res) < sas_double_min
  } else {
    has_subnormal(res)
  }
  if (num && sub && !.name %in% c("input", "inputn")) {
    abort_subnormal(toupper(.name), .at)
  }
  if (num) {
    if (pl$plain) res[is.na(res)] <- NA_real_
  } else {
    res[is.na(res)] <- ""
  }
  res
}

# TRUE when every argument of a fn_call() call is one atomic value that
# is not missing (NA): the call is one row, with no missing argument and no
# character or logical NA.  At least one argument.
fcall_scalar <- function(args) {
  if (!length(args)) {
    return(FALSE)
  }
  for (a in args) {
    if (!is.atomic(a) || length(a) != 1L || is.na(a)) {
      return(FALSE)
    }
  }
  TRUE
}

# TRUE when `res` is one value that the end of fn_call() returns as it
# is: for a numeric function one finite double, 0 or normal; otherwise one
# character value that is not NA.
fcall_plain1 <- function(res, num) {
  if (num) {
    is.double(res) &&
      length(res) == 1L &&
      is.finite(res) &&
      (res == 0 || abs(res) >= sas_double_min)
  } else {
    is.character(res) && length(res) == 1L && !is.na(res)
  }
}

# The log NOTE of `kind` for the rows `rows` of a fn_call() call.
fcall_note <- function(kind, rows, name, .at, .exact, args, p) {
  k <- sum(rows)
  if (k == 0) {
    return()
  }
  # options of the implementation (named `.x`, such as YRDIF's `.whole`) are
  # not arguments of the SAS call the NOTE shows
  nm <- names(args)
  if (!is.null(nm)) {
    args <- args[!startsWith(nm, ".")]
  }
  switch(
    kind,
    mv = {
      if (!.exact) {
        .fn_sink$mv_rerun()
      }
      .fn_sink$place("mv.generated", at = .at, n = k)
    },
    math = note_math(.at, k),
    inv = note_invalid_arg(name, NULL, .at, args, rows, math = p$math),
    err = .fn_sink$error(),
    NULL
  )
}

# What fn_call() needs of a function's policy, per name (built on first
# use): the policy entry, whether a missing argument is noted, whether the
# result is numeric, whether a non-finite result is noted and whether its
# missing results are the ordinary missing value.
fcall_plan <- new.env(parent = emptyenv())
fcall_plan_make <- function(name) {
  p <- fn_policy[[name]]
  num <- !identical(fn_table[[name]]$type, "char")
  pl <- list(
    p = p,
    miss_note = p$miss != "none",
    num = num,
    nan_note = num && p$nan != "none",
    plain = name %in% plain_missing_fns
  )
  fcall_plan[[name]] <- pl
  pl
}

# The R warnings of an implementation that are not log messages: only these
# are muffled; any other warning reaches the caller.
fcall_muffle <- function(w) {
  if (grepl("NaNs produced|value out of range", conditionMessage(w))) {
    invokeRestart("muffleWarning")
  }
}

# Arguments outside the exact domain that the implementation cannot handle.
unsupported_domain <- function(name, .at) {
  abort_unsupported(
    sprintf("%s with these arguments (not implemented)", toupper(name)),
    .at[1] %||% NULL
  )
}

# functions whose missing results are always the ordinary missing value
plain_missing_fns <- setdiff(
  names(fn_policy),
  c("choosen", "largest", "smallest", "ordinal", "pctl")
)

# Character and logical NA (zzz_fn_layer.R) ------------------------------------

# TRUE when a value of `vals` (a list of argument values; a list element, the
# values of `...` or an OF list, is looked into) is a character or logical
# vector with NA.  `pos`: the positions of the SAS arguments (the wrapper: not
# the arguments whose names start with a dot).
fn_layer_na_any <- function(vals, pos = seq_along(vals)) {
  for (v in vals[pos]) {
    if (is.character(v) || is.logical(v)) {
      if (anyNA(v)) return(TRUE)
    } else if (is.list(v)) {
      for (w in v) {
        if ((is.character(w) || is.logical(w)) && anyNA(w)) return(TRUE)
      }
    }
  }
  FALSE
}

# The argument types of the functions whose R arguments the inventory does not
# describe (registry_arg_types()): LAG and DIF take the value and then n (the
# inventory lists the suffix n first), PUT and INPUT are not in it (the value
# of PUT is read by its format, fn_layer_na_call()), the date of WEEK is a
# number.  NA: either type.
fn_layer_arg_types <- list(
  lag = c(NA_character_, "num"),
  dif = c("num", "num"),
  put = c(NA_character_, "char"),
  input = c("char", "char"),
  week = c("num", "char")
)

# The values `vals` of the SAS arguments of `name` (one per SAS argument;
# a list element, an OF list, holds values of that one argument) with
# character NA replaced by the blank value " ", and a logical vector with NA
# (an R NA, an all-NA column) read by the type of its argument (the SAS 9.4
# inventory, registry_arg_types()): the blank value in a character argument
# (only when every value is NA), the numeric missing value in a numeric one.
# An argument of either type, or of no known type, fails loud (class
# `sasonr_na_either` when every value is NA): the value cannot be told apart,
# unless `either` ("char" or "num") says which reading to take
# (fn_layer_na_call() tries both).  `first`: the SAS position of the first
# value.
fn_layer_na_blank <- function(vals, name, first = 1L, either = NULL) {
  types <- NULL
  type_of <- function(k) {
    if (is.null(types)) {
      types <<- fn_layer_arg_types[[name]] %||%
        registry_arg_types(name, first + length(vals) - 1L) %||%
        NA_character_
    }
    types[min(k, length(types))]
  }
  one <- function(v, k) {
    if (is.character(v)) {
      if (anyNA(v)) {
        # a text in a numeric argument: no blank value to give
        if (identical(type_of(k), "num")) {
          rlang::abort(
            sprintf(
              "Argument %d of `sas_fn_%s()` is a number; a character NA is not one (give NA_real_).",
              k,
              name
            ),
            class = "sasonr_error"
          )
        }
        v[is.na(v)] <- " "
      }
      return(v)
    }
    if (!is.logical(v) || !anyNA(v)) {
      return(v)
    }
    ty <- type_of(k)
    if (identical(ty, "num")) {
      return(as.numeric(v))
    }
    if (identical(ty, "char") && all(is.na(v))) {
      return(rep_len(" ", length(v)))
    }
    # an argument of either type: the reading `either` asks for
    if (is.na(ty) && all(is.na(v)) && !is.null(either)) {
      return(if (either == "char") rep_len(" ", length(v)) else as.numeric(v))
    }
    sasonr_abort(
      sprintf(
        "Unsupported: %s with a logical NA in argument %d, which may be a number or a text (give NA_real_ or NA_character_)",
        toupper(name),
        k
      ),
      c(if (is.na(ty) && all(is.na(v))) "sasonr_na_either", "sasonr_unsupported")
    )
  }
  for (i in seq_along(vals)) {
    v <- vals[[i]]
    k <- first + i - 1L
    if (is.list(v)) {
      for (j in seq_along(v)) {
        if (!is.null(v[[j]])) v[[j]] <- one(v[[j]], k)
      }
      vals[i] <- list(v)
    } else if (!is.null(v)) {
      vals[i] <- list(one(v, k))
    }
  }
  vals
}


# The checks of the function layer (zzz_fn_layer.R) ------------------------------
#
# Every sas_fn_* call passes them: fn_layer_call() for a call of the wrapper,
# fn_call() (fn_layer_unwrap()) when translated code or %SYSFUNC passes
# the wrapper to it.

# Cached registry decisions: function names whose registry status needs no gate,
# per kind of check (`sub`: inside a submission, the status only; `direct`:
# status and DATA step context), format registry names (`fmt`) and the parsed
# formats given as text (`fmt_text`).
fn_layer_ok <- list2env(list(
  sub = new.env(parent = emptyenv()),
  direct = new.env(parent = emptyenv()),
  fmt = new.env(parent = emptyenv()),
  fmt_text = new.env(parent = emptyenv())
))

# Forget the cached registry decisions (tests that change the registry).
fn_layer_reset <- function() {
  for (k in c("sub", "direct", "fmt", "fmt_text")) {
    assign(k, new.env(parent = emptyenv()), envir = fn_layer_ok)
  }
  invisible()
}

# The checks that do not change the call: the registry and, when `chr`,
# character arguments with bytes outside ASCII (sas_rt_chr_arg(); PUT and
# INPUT check their values themselves).  `vals`: the argument values (`...`
# as a list).
fn_layer_check <- function(name, vals, in_sub, chr) {
  if (is.null((if (in_sub) fn_layer_ok$sub else fn_layer_ok$direct)[[name]])) {
    fn_layer_registry(name, in_sub)
  }
  # an argument below the smallest normal number (has_subnormal()): not
  # known; PUT and PUTN pass it on to the format, which decides
  if (!name %in% c("put", "putn")) {
    for (v in vals) {
      if (is.double(v) && length(v) == 1L) {
        # one number: has_subnormal() without the call
        if (!is.na(v) && v != 0 && abs(v) < sas_double_min) abort_subnormal(toupper(name))
      } else if (is.list(v)) {
        for (w in v) {
          if (has_subnormal(w)) abort_subnormal(toupper(name))
        }
      } else if (has_subnormal(v)) {
        abort_subnormal(toupper(name))
      }
    }
  }
  if (!chr) {
    return(invisible())
  }
  for (v in vals) {
    if (is.character(v)) {
      sas_rt_chr_arg(v, name)
    } else if (is.list(v)) {
      for (w in v) {
        if (is.character(w)) sas_rt_chr_arg(w, name)
      }
    }
  }
  invisible()
}

# fn_call() with the wrapper of `name` as its function (translated code,
# %SYSFUNC): the checks on the argument values it holds, and the implementation
# it calls instead (no second policy step).  NULL for any other function and
# for a call that an implementation makes.  The wrapper is recognised by its
# attribute `sasonr_fn` (fn_layer_wrap()), not as the object: the namespace
# and the tables hold separate copies once the package is loaded.
fn_layer_unwrap <- function(name, f, args) {
  if (!identical(attr(f, "sasonr_fn", exact = TRUE), name) || identical(.fn_state$fn_layer, TRUE)) {
    return(NULL)
  }
  fn_layer_check(name, args, fn_in_session(), fn_layer_info[[name]]$chr)
  fn_layer_impl[[name]]
}

# Functions whose character arguments are not checked for bytes outside ASCII.
# (LAG passes its values on unchanged.)
fn_layer_chr_skip <- c(chr_wide_ok_fns, "put", "input", "lag")

# LAG and DIF over a whole vector (sas_fn_lag(), sas_fn_dif()): not in the
# function registry (fn_layer_registry()).
fn_layer_queue_fns <- c("lag", "dif")

# The registry gate of a call (feature_check()).  Inside a submission only the
# status: the context of the call is the analyzer's check.  A name that passes
# is remembered.  With options(sasonr.strict = FALSE) a gated function is let
# through once per submission: once it is in the running submission's list of
# approximate features (strict_gate(), also when the analyzer put it there),
# later calls are not gated again.
fn_layer_registry <- function(name, in_sub) {
  ok <- if (in_sub) fn_layer_ok$sub else fn_layer_ok$direct
  if (isTRUE(ok[[name]])) {
    return(invisible())
  }
  # LAG and DIF keep a queue per call: the analyzer checks them as a construct
  # of the DATA step, not through the function registry
  if (name %in% fn_layer_queue_fns) {
    ok[[name]] <- TRUE
    return(invisible())
  }
  if (in_sub && isFALSE(getOption("sasonr.strict", TRUE))) {
    s <- fn_cfg()
    if (isTRUE(s$busy) && paste("function", toupper(name)) %in% s$rt$approx) {
      return(invisible())
    }
  }
  st <- feature_status("function", name)
  prec <- feature_precision("function", name)
  if (in_sub && !feature_gated(st, prec)) {
    pass <- TRUE
  } else {
    feature_check("function", name, context = "data")
    pass <- !feature_gated(st, prec) && "data" %in% feature_contexts(name)
  }
  # a decision that depends on options(sasonr.precision) is not remembered
  if (pass && !precision_varies(prec)) {
    ok[[name]] <- TRUE
  }
  invisible()
}
