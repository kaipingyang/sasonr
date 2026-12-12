# PROC MEANS / SUMMARY statistics of all cells of one _TYPE_ at once.
#
# means_cell_stats() computes one analysis variable in one cell; a step with
# many cells (CLASS levels, BY groups) called it once per cell and variable.
# means_grouped_stats() gives the same values for every cell of a type in a
# few vectorised operations: the values are held cell after cell (each cell
# in observation order), and every statistic follows the arithmetic of
# stats_means_moments() step by step:
#   SUM, S1 = sum of d, S2 = sum of d * d   sequential double sums per cell in
#            observation order (collapse::fsum() with a grouping: one plain
#            double accumulator per group, added to in row order; a cell of
#            one value keeps it, -0 included, as stats_seq_sum());
#   MEAN = SUM / N, q = MEAN - c0 (c0 the first value of the cell),
#   CSS = fma(q, N q - 2 S1, S2), USS = fma(SUM, MEAN, CSS), VAR, STD,
#   STDERR, CV, T, PRT, LCLM, UCLM as in means_cell_stats();
#   MIN / MAX the first value of the cell equal to the extreme (sign of zero);
#   quantiles from one sort of all values by (cell, value), with the index
#   arithmetic of means_quantile() per cell.
# A cell is computed here only where the one-cell kernel takes its plain
# path: no WEIGHT, frequencies 1, values in the exact range, no nearly
# constant data (mean shift or the STD cut-off region), no intermediate
# overflow or underflow, no MODE / SKEWNESS / KURTOSIS, no 0 quantile of
# data with -0.  Every other cell is flagged (`bad`) and the caller computes
# it with means_cell_stats(), which gives its value or fails loud as before.

means_quantile_stats <- c(
  "median",
  "p50",
  "q1",
  "p25",
  "q3",
  "p75",
  "qrange",
  "p1",
  "p5",
  "p10",
  "p20",
  "p30",
  "p40",
  "p60",
  "p70",
  "p80",
  "p90",
  "p95",
  "p99"
)

# The statistics means_grouped_stats() computes itself.
means_grouped_plain <- c(
  "n",
  "nmiss",
  "sum",
  "sumwgt",
  "mean",
  "min",
  "max",
  "range",
  "css",
  "uss",
  "var",
  "std",
  "stderr",
  "cv",
  "t",
  "prt",
  "lclm",
  "uclm",
  means_quantile_stats
)

# The names of the vector means_cell_stats() returns for `stats`.
means_cell_stat_names <- function(stats) {
  if (any(c("lclm", "uclm") %in% stats)) c(stats, "lclm1", "uclm1", "lclm2", "uclm2") else stats
}

# Sequential sums of `x` within the groups `g` (a factor, every group
# non-empty): stats_seq_sum() of each group.
means_gsum <- function(x, g, one, first) {
  s <- collapse::fsum(x, g = g, na.rm = FALSE, use.g.names = FALSE, nthreads = 1L)
  s[one] <- first
  s
}

# `x` values of all cells, cell after cell (`gid` 1..G, non-decreasing), each
# cell in observation order; `f` frequencies (NULL without FREQ); `stats`
# the statistics the step needs.  Returns the matrix of values (one row per
# cell, columns means_cell_stat_names(stats)) and the cells to compute with
# means_cell_stats() (`bad`).
means_grouped_stats <- function(x, gid, G, f, stats, sp) {
  cols <- means_cell_stat_names(stats)
  out <- matrix(NA_real_, G, length(cols), dimnames = list(NULL, cols))
  bad <- rep(FALSE, G)
  if (G == 0L) {
    return(list(value = out, bad = bad))
  }
  if (!is.null(sp$weight) || !all(stats %in% means_grouped_plain)) {
    return(list(value = out, bad = rep(TRUE, G)))
  }
  if (!is.null(f)) {
    bad[gid[f != 1]] <- TRUE
  }
  miss <- is.na(x)
  nmiss <- tabulate(gid[miss], G)
  xv <- as.double(x[!miss])
  gv <- gid[!miss]
  n <- tabulate(gv, G)
  has <- n > 0L
  set <- function(s, v) {
    if (s %in% cols) out[, s] <<- v
  }
  set("n", as.numeric(n))
  set("nmiss", as.numeric(nmiss))
  if (!any(has)) {
    return(list(value = out, bad = bad))
  }
  # the cells with values, in order
  H <- sum(has)
  gh <- cumsum(has)[gv]
  nh <- as.double(n[has])
  st <- c(1L, cumsum(n[has])[-H] + 1L)
  g <- structure(gh, levels = as.character(seq_len(H)), class = "factor")
  one <- nh == 1
  bad_h <- rep(FALSE, H)
  css_family <- c("css", "uss", "var", "std", "stderr", "cv", "t", "prt", "lclm", "uclm")
  moments <- any(stats %in% c("sum", "mean", "sumwgt", css_family))
  # values outside 1E-140..1E140 (stats_fma_range_ok())
  if (moments) {
    ax <- abs(xv)
    bad_h[gh[!(ax == 0 | (ax >= 1e-140 & ax <= 1e140))]] <- TRUE
  }
  S <- means_gsum(xv, g, one, xv[st[one]])
  W <- nh
  mean <- S / W
  bad_h <- bad_h | !is.finite(S) | !is.finite(mean)
  v <- list(sumwgt = W, sum = S, mean = mean)
  if (any(stats %in% css_family)) {
    c0 <- xv[st]
    d <- xv - c0[gh]
    t2 <- d * d
    # stats_mul(): overflow or underflow of a product
    bad_h[gh[!is.finite(d) | !is.finite(t2) | (d != 0 & abs(t2) < 2^-1022)]] <- TRUE
    s1 <- means_gsum(d, g, one, d[st[one]])
    s2 <- means_gsum(t2, g, one, t2[st[one]])
    q <- mean - c0
    # nearly constant data: the rounding of the mean shift (one-cell kernel)
    near <- s2 != 0 & q != 0 & c0 != 0
    rq <- abs(q) / abs(c0)
    q[near & rq <= 9.9751031807342009e-15] <- 0
    bad_h <- bad_h | (near & rq > 9.9751031807342009e-15 & rq < 1.0005986172898007e-14)
    Wq <- W * q
    bad_h <- bad_h | !is.finite(Wq) | (W != 0 & q != 0 & abs(Wq) < 2^-1022)
    b <- Wq - 2 * s1
    css_raw <- fma_raw(q, b, s2)
    bad_h <- bad_h | (s2 != 0 & fma_bad(q, b, s2, css_raw))
    css <- ifelse(s2 == 0, 0, css_raw)
    css[!is.na(css) & css < 0] <- NA_real_
    uss <- fma_raw(S, mean, css)
    bad_h <- bad_h | (!is.na(css) & fma_bad(S, mean, css, uss))
    uss[is.na(css)] <- NA_real_
    div <- switch(sp$vardef, df = nh - 1, n = nh, wdf = W - 1, weight = W)
    var <- ifelse(div > 0 & !is.na(css), css / div, NA_real_)
    std <- sqrt(var)
    # the STD cut-off region and the squares of the mean (one-cell kernel)
    cut <- !is.na(var) & var > 0 & mean != 0
    mm <- mean * mean
    bad_h <- bad_h | (cut & (!is.finite(mm) | abs(mm) < 2^-1022))
    bad_h <- bad_h | (cut & var / mm < STD_CUT_KEEP)
    cv <- ifelse(!is.na(std) & mean != 0, 100 * std / mean, NA_real_)
    cv[!is.na(cv) & cv == 0] <- 0
    stderr <- if (sp$vardef == "df") {
      ifelse(nh > 1 & !is.na(var), sqrt(var / W), NA_real_)
    } else {
      rep(NA_real_, H)
    }
    v <- c(v, list(css = css, uss = uss, var = var, std = std, cv = cv, stderr = stderr))
    for (k in c("css", "uss", "var", "std", "cv", "stderr")) {
      bad_h <- bad_h | is.infinite(v[[k]]) | is.nan(v[[k]])
    }
    # T, PRT and the confidence limits (means_cell_stats())
    ok <- !is.na(stderr)
    if (any(ok)) {
      df <- nh - 1
      mz <- ifelse(mean == 0, 0, mean)
      tt <- rep(NA_real_, H)
      pos <- ok & stderr > 0
      tt[pos] <- pmax(pmin(mz[pos] / stderr[pos], 99999.99), -99999.99)
      prt <- rep(NA_real_, H)
      tk <- !is.na(tt)
      prt[tk] <- 2 * stats::pt(-abs(tt[tk]), df[tk])
      a <- sp$alpha
      q2 <- q1 <- rep(NA_real_, H)
      q2[ok] <- stats::qt(1 - a / 2, df[ok])
      q1[ok] <- stats::qt(1 - a, df[ok])
      v$t <- tt
      v$prt <- prt
      v$lclm2 <- mz - q2 * stderr
      v$uclm2 <- mz + q2 * stderr
      v$lclm1 <- mz - q1 * stderr
      v$uclm1 <- mz + q1 * stderr
      v$lclm <- if (isTRUE(sp$two_sided)) v$lclm2 else v$lclm1
      v$uclm <- if (isTRUE(sp$two_sided)) v$uclm2 else v$uclm1
    }
  }
  # the sign of zero: SUM and MEAN are +0
  v$sum[v$sum == 0] <- 0
  v$mean[v$mean == 0] <- 0
  # MIN / MAX: the first value of the cell equal to the extreme
  if (any(c("min", "max", "range") %in% stats)) {
    first_eq <- function(m) {
      hit <- which(xv == m[gh])
      xv[hit[!duplicated(gh[hit])]]
    }
    v$min <- first_eq(collapse::fmin(xv, g = g, na.rm = FALSE, use.g.names = FALSE))
    v$max <- first_eq(collapse::fmax(xv, g = g, na.rm = FALSE, use.g.names = FALSE))
    v$range <- v$max - v$min
  }
  qs <- intersect(stats, means_quantile_stats)
  if (length(qs)) {
    o <- order(gh, xv, method = "radix")
    xs <- xv[o]
    qf <- function(p) means_grouped_quantile(xs, st, nh, p, sp$qntldef)
    for (s in setdiff(qs, "qrange")) {
      v[[s]] <- qf(pctl_of(s))
    }
    if ("qrange" %in% qs) {
      v$qrange <- qf(0.75) - qf(0.25)
    }
    # a 0 quantile of data with both 0 and -0: the one-cell kernel fails loud
    negz <- rep(FALSE, H)
    negz[gh[xv == 0 & 1 / xv < 0]] <- TRUE
    if (any(negz)) {
      zq <- rep(FALSE, H)
      for (s in setdiff(qs, "qrange")) {
        zq <- zq | (!is.na(v[[s]]) & v[[s]] == 0)
      }
      bad_h <- bad_h | (negz & zq)
    }
  }
  for (s in intersect(cols, names(v))) {
    out[has, s] <- as.numeric(v[[s]])
  }
  # NaN or an infinite value: the one-cell kernel fails loud
  bad_h <- bad_h |
    rowSums(
      !is.finite(out[has, , drop = FALSE]) &
        !is.na(out[has, , drop = FALSE]) |
        is.nan(out[has, , drop = FALSE])
    ) >
      0
  bad[has] <- bad[has] | bad_h
  list(value = out, bad = bad)
}

# means_quantile() of every cell: `xs` the values sorted within each cell
# (cells one after the other, cell k from st[k], nh[k] values).
means_grouped_quantile <- function(xs, st, nh, p, def = 5L) {
  fuzz <- 1e-9
  at <- function(k) xs[st + pmin(pmax(k, 1), nh) - 1]
  np <- if (def == 4L) (nh + 1) * p else nh * p
  j <- floor(np + fuzz)
  g <- np - j
  g[abs(g) < fuzz] <- 0
  lo <- at(j)
  hi <- at(j + 1)
  switch(
    as.character(def),
    "1" = (1 - g) * lo + g * hi,
    "2" = ifelse(
      abs(g - 0.5) < fuzz,
      ifelse(j %% 2 == 0, lo, hi),
      at(round(np))
    ),
    "3" = ifelse(g == 0, lo, hi),
    "4" = ifelse(j < 1, xs[st], ifelse(j >= nh, xs[st + nh - 1], (1 - g) * lo + g * hi)),
    "5" = ifelse(
      j < 1,
      xs[st],
      ifelse(j >= nh, xs[st + nh - 1], lo + ifelse(g == 0, 0.5, 1) * (hi - lo))
    )
  )
}
