# Differential tests of the third batch of vectorised functions: the
# implementations they replaced are kept here as references (see
# helper-fn-previous.R for expect_same_as_prev() and the generators).

prev_row_stat <- function(f, ...) {
  m <- num_args(...)
  apply(m, 1, function(r) {
    v <- r[!is.na(r)]
    f(v)
  })
}

prev_coalesce <- function(...) {
  m <- args_matrix(list(...))
  apply(m, 1, function(r) {
    v <- r[!is.na(r)]
    if (length(v) == 0) NA_real_ else v[1]
  })
}

prev_coalescec <- function(...) {
  parts <- lapply(list(...), as_sas_chr)
  n <- max(lengths(parts))
  parts <- lapply(parts, rep_len, n)
  vapply(
    seq_len(n),
    function(i) {
      v <- vapply(parts, `[`, character(1), i)
      v <- v[nzchar(chr_rtrim(v))]
      if (length(v) == 0) "" else v[1]
    },
    character(1)
  )
}

prev_min_max <- function(args, max) {
  if (args_plain1(args)) {
    out <- args[[1L]]
    for (a in args[-1L]) {
      if (if (max) a > out else a < out) out <- a
    }
    return(as.numeric(out))
  }
  cols <- args_cols(args)
  out <- rep(NA_real_, length(cols[[1L]]))
  for (v in cols) {
    ok <- !is.na(v)
    take <- ok & (is.na(out) | (if (max) v > out else v < out))
    out[take] <- v[take]
  }
  out
}

prev_n <- function(...) {
  args <- list(...)
  if (args_num1(args)) {
    out <- 0
    for (a in args) {
      out <- out + !is.na(a)
    }
    return(out)
  }
  cols <- args_cols(args)
  out <- numeric(length(cols[[1L]]))
  for (v in cols) {
    out <- out + !is.na(v)
  }
  out
}

prev_nmiss <- function(...) {
  args <- list(...)
  if (args_num1(args)) {
    out <- 0
    for (a in args) {
      out <- out + is.na(a)
    }
    return(out)
  }
  cols <- args_cols(args)
  out <- numeric(length(cols[[1L]]))
  for (v in cols) {
    out <- out + is.na(v)
  }
  out
}

prev_index <- function(x, s) {
  if (chr_any_wide(x, s)) {
    return(chr_bytes_call("index", prev_index, list(x, s)))
  }
  ab <- recycle2(as_sas_chr(x), s)
  out <- mapply(function(a, b) regexpr(b, a, fixed = TRUE)[1], ab[[1]], ab[[2]], USE.NAMES = FALSE)
  as.numeric(pmax(out, 0L))
}

prev_date_part <- function(x, what) {
  out <- if (what == "wday") {
    (floor(as.numeric(x)) + 5) %% 7 + 1
  } else {
    civil_ymd(x)[[switch(what, year = "y", month = "m", day = "d")]]
  }
  out <- as.numeric(out)
  out[is.na(x)] <- NA_real_
  out
}

prev_median <- function(...) {
  prev_row_stat(function(v) if (length(v) == 0) NA_real_ else stats::median(v), ...)
}

prev_range <- function(...) {
  prev_row_stat(function(v) if (length(v) == 0) NA_real_ else max(v) - min(v), ...)
}

prev_kth <- function(k, m, decreasing) {
  kk <- rep_len(k, nrow(m))
  vapply(
    seq_len(nrow(m)),
    function(i) {
      v <- sort(m[i, !is.na(m[i, ])], decreasing = decreasing)
      j <- trunc(kk[i])
      if (is.na(j) || j < 1 || j > length(v)) NA_real_ else v[j]
    },
    0
  )
}

prev_pctl <- function(p, ...) {
  m <- num_args(...)
  pp <- rep_len(p, nrow(m))
  vapply(
    seq_len(nrow(m)),
    function(i) {
      v <- sort(m[i, !is.na(m[i, ])])
      n <- length(v)
      q <- pp[i] / 100
      if (n == 0 || is.na(q) || q < 0 || q > 1) {
        return(NA_real_)
      }
      np <- n * q
      j <- floor(np)
      if (np - j > 1e-12) {
        return(v[min(n, j + 1)])
      }
      if (j == 0) {
        return(v[1])
      }
      if (j >= n) {
        return(v[n])
      }
      (v[j] + v[j + 1]) / 2
    },
    0
  )
}

# TRANSLATE before the one-pair path: every pair through the per-row code
prev_translate3 <- function(x, ...) {
  if (chr_any_wide(x, ...)) {
    return(chr_bytes_call("translate", prev_translate3, list(x, ...), chr = TRUE))
  }
  pairs <- list(...)
  x <- as_sas_chr(x)
  for (k in seq(1, length(pairs) - 1L, by = 2)) {
    x <- prev_translate_pair(x, pairs[[k]], pairs[[k + 1]])
  }
  x
}
prev_translate_pair <- function(x, to, from) {
  a <- recycle_n(x, to, from)
  n <- length(a[[1]])
  if (n == 0L) {
    return(character())
  }
  if (!is.character(a[[1]]) || !is.character(a[[2]]) || !is.character(a[[3]])) {
    stop("non-character argument", call. = FALSE)
  }
  ch <- chr_chars(a[[1]])
  tc <- chr_chars(a[[2]])
  fc <- chr_chars(a[[3]])
  key <- function(r, v) r * 2^22 + v + 1
  idx <- match(key(ch$row, ch$cp), key(fc$row, fc$cp))
  hit <- which(!is.na(idx))
  k <- fc$lead[idx[hit]]
  r <- ch$row[hit]
  tl <- tabulate(tc$row, n)
  tbase <- cumsum(tl) - tl
  cp <- ch$cp
  cp[hit] <- ifelse(k <= tl[r], tc$cp[tbase[r] + k], 32L)
  chr_join(chr_text(cp), ch$row, n)
}

# policy domains before vectorisation
prev_dom_stat <- function(need, zero_var = FALSE, zero_mean = FALSE) {
  force(need)
  function(args) {
    m <- args_matrix(lapply(args, as.numeric))
    vapply(
      seq_len(nrow(m)),
      function(i) {
        v <- m[i, !is.na(m[i, ])]
        if (any(abs(v) >= 1e300)) {
          return("inv")
        }
        if (any(abs(v) > 1e150)) {
          return("?")
        }
        if (length(v) < need) {
          return("mv")
        }
        if (zero_var && length(unique(v)) == 1L) {
          return("inv")
        }
        if (zero_mean && mean(v) == 0) {
          return("inv")
        }
        "ok"
      },
      ""
    )
  }
}
prev_mean_extreme <- function(a) {
  m <- args_matrix(lapply(a, as.numeric))
  code_if(
    apply(m, 1, function(r) {
      v <- r[!is.na(r)]
      length(unique(v)) > 1 && any(abs(v) > 1e100 | (v != 0 & abs(v) < 1e-100))
    }),
    "?"
  )
}
prev_mean_neg <- function(a) {
  m <- args_matrix(lapply(a, as.numeric))
  code_if(apply(m, 1, function(r) any(r < 0, na.rm = TRUE)), "math")
}

# A matrix of argument columns: values of every kind (zeros of both signs,
# special missing values, ties, large and tiny values) with missing values.
fn_stat_cols <- function(n, k, pool = NULL) {
  pool <- pool %||%
    c(
      -0,
      0,
      1,
      -1,
      2.5,
      -2.5,
      1e300,
      -1e300,
      1e-300,
      0.1,
      0.2,
      0.3,
      123456.789,
      -7
    )
  lapply(seq_len(k), function(j) {
    v <- ifelse(runif(n) < 0.5, sample(pool, n, replace = TRUE), round(rnorm(n, 0, 50), 2))
    v[sample(n, n %/% 8)] <- NA_real_
    v[sample(n, n %/% 20)] <- sas_missing(".A")
    v[sample(n, n %/% 40)] <- sas_missing(".Z")
    v
  })
}
