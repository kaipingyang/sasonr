# The single-value fast paths of the run-time functions and the column-wise
# SUM, N, NMISS, MEAN, MIN and MAX give the values, conditions and log records
# of the general code they bypass (the reference copies in
# helper-fast-paths-reference.R), exactly (identical() on the bits), on
# random and edge inputs.

fp_ns <- asNamespace("sasonr")

# Run `f` on `args` with a fresh run-time state, inside a step (a session is
# bound) or outside: the value (or the error), the warnings and messages, the
# records of the run-time state and the flag of a checked call afterwards.
fp_run <- function(f, args, in_step = TRUE) {
  act <- fp_ns$.active
  old <- fp_ns$sas_rt_active(if (in_step) fp_session else NULL)
  on.exit(fp_ns$sas_rt_active(old), add = TRUE)
  if (in_step) {
    act$rt <- fp_ns$new_rt_state()
  }
  conds <- list()
  keep <- function(cnd) {
    conds[[length(conds) + 1L]] <<- list(class(cnd), conditionMessage(cnd))
  }
  val <- tryCatch(
    withCallingHandlers(
      do.call(f, args),
      warning = function(w) {
        keep(w)
        invokeRestart("muffleWarning")
      },
      message = function(m) {
        keep(m)
        invokeRestart("muffleMessage")
      }
    ),
    error = function(e) list(error = class(e), message = conditionMessage(e))
  )
  list(
    value = val,
    conditions = conds,
    rt = if (!is.null(act$rt)) as.list(act$rt, all.names = TRUE, sorted = TRUE),
    flag = act$fn_layer
  )
}
fp_session <- fp_ns$SasSession$new()

fp_same <- function(new, ref, args, label, in_step = TRUE) {
  a <- fp_run(new, args, in_step)
  b <- fp_run(ref, args, in_step)
  ok <- identical(a, b, num.eq = FALSE, single.NA = FALSE)
  if (!ok) {
    differ <- names(a)[!mapply(identical, a, b, MoreArgs = list(num.eq = FALSE, single.NA = FALSE))]
    testthat::fail(paste0(
      label,
      " (",
      paste(differ, collapse = ", "),
      "): ",
      paste(deparse(args, control = "hexNumeric"), collapse = " "),
      "\n",
      paste(deparse(a[differ], control = "hexNumeric"), collapse = " "),
      "\n",
      paste(deparse(b[differ], control = "hexNumeric"), collapse = " ")
    ))
  } else {
    testthat::succeed()
  }
  invisible(ok)
}

fp_special <- c(lapply(c("_", LETTERS), function(k) sas_missing(paste0(".", k))))
fp_numbers <- c(
  list(
    0,
    -0,
    1,
    -1,
    0.5,
    -0.5,
    0.1,
    0.123,
    2.5,
    -2.5,
    0.125,
    1.005,
    1e15 + 0.5,
    2^53,
    2^53 + 2,
    -2^53,
    1e300,
    -1e300,
    .Machine$double.xmax,
    -.Machine$double.xmax,
    .Machine$double.xmin,
    5e-324,
    -5e-324,
    1e-310,
    Inf,
    -Inf,
    NA_real_,
    NaN
  ),
  fp_special
)
fp_random_number <- function() {
  switch(
    sample(4L, 1L),
    fp_numbers[[sample(length(fp_numbers), 1L)]],
    round(stats::runif(1, -1000, 1000), sample(0:4, 1L)),
    stats::rnorm(1) * 10^sample(-8:8, 1L),
    sample(-5:5, 1L) + 0.5
  )
}
# a numeric argument: one number, or a vector of `n` numbers
fp_random_arg <- function(n) {
  if (n == 1L || stats::runif(1) < 0.3) {
    return(fp_random_number())
  }
  vapply(seq_len(n), function(i) fp_random_number(), 0)
}
fp_strings <- c(
  "fghij",
  "ab   ",
  "",
  " ",
  "   x",
  "a b c ",
  "héllo",
  "日本 ",
  NA,
  strrep("x", 300),
  "ABCDEFGHIJ"
)

test_that("SUM, N, NMISS, MEAN, MIN and MAX give the values and conditions of the row-wise code", {
  set.seed(20261203)
  fns <- c("sum", "n", "nmiss", "mean", "min", "max")
  for (i in seq_len(1500)) {
    n <- if (stats::runif(1) < 0.6) 1L else sample(c(2L, 7L, 50L), 1L)
    k <- sample(1:6, 1L)
    args <- lapply(seq_len(k), function(j) fp_random_arg(n))
    for (fn in fns) {
      fp_same(fp_ns$fn_layer_impl[[fn]], fp_ref[[paste0("sas_f_", fn)]], args, fn)
    }
  }
  # every argument missing, of one kind or of different kinds
  for (a in fp_special) {
    for (b in list(a, NA_real_, fp_special[[3]])) {
      for (fn in fns) {
        fp_same(fp_ns$fn_layer_impl[[fn]], fp_ref[[paste0("sas_f_", fn)]], list(a, b), fn)
      }
    }
  }
  # signed zeros, overflow, infinite and long vectors, other argument types
  odd <- list(
    list(-0),
    list(-0, 0),
    list(0, -0),
    list(NA_real_, -0),
    list(-0, NA_real_, 0),
    list(.Machine$double.xmax, .Machine$double.xmax),
    list(Inf, -Inf),
    list(1e308, 1e308, -Inf),
    list(stats::runif(1e5), stats::runif(1e5), 1),
    list(numeric(0)),
    list(numeric(0), 1),
    list(numeric(0), numeric(0)),
    list(1L, 2L),
    list(NA_integer_, 3),
    list(TRUE, 2),
    list("a", 2),
    list("3", 2),
    list(c(a = 1), 2),
    list(as.Date(1), 2),
    list(),
    list(c(1, NA, -0), c(-0, NA, 2))
  )
  pool <- c(fp_numbers, list(NA_real_, -0, 0))
  long <- function() vapply(sample(length(pool), 3000, replace = TRUE), function(j) pool[[j]], 0)
  for (k in 1:4) {
    odd[[length(odd) + 1L]] <- lapply(seq_len(k), function(j) long())
  }
  # all-missing rows of one special missing kind in a long vector
  sp <- vapply(sample(27, 3000, replace = TRUE), function(j) fp_special[[j]], 0)
  odd[[length(odd) + 1L]] <- list(sp, sp, c(NA_real_, 1))
  odd[[length(odd) + 1L]] <- list(sp, rev(sp))
  for (args in odd) {
    for (fn in fns) {
      fp_same(fp_ns$fn_layer_impl[[fn]], fp_ref[[paste0("sas_f_", fn)]], args, fn)
    }
  }
})

test_that("ROUND, ROUNDE and ROUNDZ give the values and conditions of the row-wise code", {
  set.seed(20261204)
  units <- c(
    list(1, 0.1, 0.01, 0.001, 0.5, 0.25, 1 / 3, 1 / 7, 10, 100, 1e-10, 0.3, 2^-20, 1e15, 7),
    list(0, -1, NA_real_, .Machine$double.xmin / 2, .Machine$double.xmin, 1e-300, 1L, 2L),
    fp_special[c(1, 2, 27)]
  )
  for (fn in c("round", "rounde", "roundz")) {
    for (i in seq_len(1500)) {
      x <- fp_random_number()
      u <- units[[sample(length(units), 1L)]]
      args <- if (stats::runif(1) < 0.1) list(x) else list(x, u, .at = c(2L, 31L))
      fp_same(fp_ns$fn_layer_impl[[fn]], fp_ref[[paste0("sas_f_", fn)]], args, fn)
    }
    for (x in fp_numbers) {
      for (u in units) {
        fp_same(fp_ns$fn_layer_impl[[fn]], fp_ref[[paste0("sas_f_", fn)]], list(x, u), fn)
      }
    }
    vx <- vapply(1:200, function(i) fp_random_number(), 0)
    fp_same(fp_ns$fn_layer_impl[[fn]], fp_ref[[paste0("sas_f_", fn)]], list(vx, 0.01), fn)
    uv <- vapply(units, function(u) as.numeric(u)[1], 0)
    fp_same(fp_ns$fn_layer_impl[[fn]], fp_ref[[paste0("sas_f_", fn)]], list(vx, uv), fn)
    # long vectors of every kind of value and unit (valid units: one failing
    # value stops the whole call)
    pool <- c(fp_numbers, list(0.125, 2.675, -1.005, 12345.5))
    lx <- vapply(sample(length(pool), 5000, replace = TRUE), function(j) pool[[j]], 0)
    for (u in list(1, 0.01, 0.5, 1 / 3, 1 / 7, 0.3, 10)) {
      fp_same(fp_ns$fn_layer_impl[[fn]], fp_ref[[paste0("sas_f_", fn)]], list(lx, u), fn)
    }
    ux <- sample(uv, 5000, replace = TRUE)
    fp_same(fp_ns$fn_layer_impl[[fn]], fp_ref[[paste0("sas_f_", fn)]], list(lx, ux), fn)
    lr <- stats::rnorm(5000) * 10^sample(-6:6, 5000, replace = TRUE)
    fp_same(fp_ns$fn_layer_impl[[fn]], fp_ref[[paste0("sas_f_", fn)]], list(lr, 0.01), fn)
    fp_same(
      fp_ns$fn_layer_impl[[fn]],
      fp_ref[[paste0("sas_f_", fn)]],
      list(lr, sample(uv[1:15], 5000, TRUE)),
      fn
    )
    # an infinite unit: the same values (its R warning comes once per call)
    expect_identical(
      suppressWarnings(fp_ns$fn_layer_impl[[fn]](lx, Inf)),
      suppressWarnings(fp_ref[[paste0("sas_f_", fn)]](lx, Inf))
    )
    fp_same(fp_ns$fn_layer_impl[[fn]], fp_ref[[paste0("sas_f_", fn)]], list(1L, 0.1), fn)
    fp_same(fp_ns$fn_layer_impl[[fn]], fp_ref[[paste0("sas_f_", fn)]], list(TRUE, 0.1), fn)
    fp_same(fp_ns$fn_layer_impl[[fn]], fp_ref[[paste0("sas_f_", fn)]], list(c(a = 1.25), 0.1), fn)
    fp_same(fp_ns$fn_layer_impl[[fn]], fp_ref[[paste0("sas_f_", fn)]], list(numeric(0), 0.1), fn)
  }
  # the unit of the last call is remembered: alternating units
  for (i in seq_len(300)) {
    args <- list(fp_random_number(), units[[sample(15L, 1L)]])
    fp_same(fp_ns$fn_layer_impl$round, fp_ref$sas_f_round, args, "round")
  }
})

test_that("SUBSTR, LENGTH and the character store give the values and conditions of the row-wise code", {
  set.seed(20261205)
  pos <- list(1, 2, 3, 0, -1, 5, 6, 1.7, NA_real_, 100, 1e10, 2L, fp_special[[2]])
  lens <- list(NULL, 1, 2, 0, -1, NA_real_, 10, 2.9, 3L, 1e10)
  xs <- c(
    as.list(fp_strings),
    list(12.5, -0, NA_real_, c("ab", "cde  "), character(0), factor("ab"))
  )
  for (x in xs) {
    for (p in pos) {
      for (l in lens) {
        args <- c(list(x, p), if (!is.null(l)) list(l), list(.at = c(3L, 41L)))
        fp_same(fp_ns$fn_layer_impl$substr, fp_ref$sas_f_substr, args, "substr")
      }
    }
    fp_same(fp_ns$fn_layer_impl$length, fp_ref$sas_f_length, list(x), "length")
    fp_same(fp_ns$chr_wide, fp_ref$chr_wide, list(x), "chr_wide")
    for (len in list(0, 1, 2, 5, 5L, 10, 256, 257, 300, 2.5, -1, NA_integer_, c(2L, 3L))) {
      # sas_as_char() takes character or numeric values and whole lengths
      # from 0 (the row-wise code went on with other arguments)
      if (
        anyNA(len) ||
          any(len < 0) ||
          any(len != trunc(len)) ||
          !(is.character(x) || is.double(x))
      ) {
        if (
          !(length(len) == 1L &&
            !anyNA(len) &&
            len >= 0 &&
            len == trunc(len) &&
            fp_ns$chr_ascii1(x))
        ) {
          expect_error(fp_ns$sas_as_char(x, len), class = "sasonr_error")
        }
        next
      }
      # one value and one length per value: sas_as_char() recycles the value
      # (the row-wise code cut it to the first length only)
      if (length(x) == 1L && length(len) > 1L) {
        fp_same(
          function(x, len) fp_ns$sas_as_char(x[1L], len),
          fp_ref$sas_rt_char,
          list(rep_len(x, length(len)), len),
          "sas_as_char (recycled)"
        )
        next
      }
      fp_same(fp_ns$sas_as_char, fp_ref$sas_rt_char, list(x, len), "sas_as_char")
    }
  }
  wide <- c("café", "é", "x")
  fp_same(fp_ns$chr_wide, fp_ref$chr_wide, list(wide), "chr_wide")
  latin <- "caf\xe9"
  Encoding(latin) <- "latin1"
  fp_same(fp_ns$chr_wide, fp_ref$chr_wide, list(latin), "chr_wide")
  fp_same(fp_ns$sas_as_char, fp_ref$sas_rt_char, list(c(a = "ab"), 5L), "sas_rt_char")
  chars <- c(letters[1:3], " ", "\u00e9", "\u65e5", "\u00df")
  lv <- vapply(
    seq_len(3000),
    function(i) {
      paste(sample(chars, sample(0:8, 1L), replace = TRUE), collapse = "")
    },
    ""
  )
  lv[sample(3000, 100)] <- NA
  ascii <- lv[!is.na(lv) & !fp_ns$chr_wide(lv)]
  for (p in list(1, 2, sample(-1:10, 3000, TRUE))) {
    for (l in list(NULL, 1, 3, sample(-1:10, 3000, TRUE))) {
      args <- c(list(lv, p), if (!is.null(l)) list(l), list(.at = c(3L, 41L)))
      fp_same(fp_ns$fn_layer_impl$substr, fp_ref$sas_f_substr, args, "substr")
      args[[1]] <- ascii
      fp_same(fp_ns$fn_layer_impl$substr, fp_ref$sas_f_substr, args, "substr")
    }
  }
  fp_same(fp_ns$fn_layer_impl$length, fp_ref$sas_f_length, list(lv), "length")
  for (len in list(1L, 3L, 8L, 30L, sample(0:12, 3000, TRUE))) {
    fp_same(fp_ns$sas_as_char, fp_ref$sas_rt_char, list(lv, len), "sas_rt_char")
  }
  for (i in seq_len(500)) {
    x <- paste0(
      paste(sample(c(letters, " "), sample(0:12, 1L), replace = TRUE), collapse = ""),
      strrep(" ", sample(0:3, 1L))
    )
    args <- list(x, sample(-1:14, 1L), sample(-1:14, 1L), .at = c(3L, 41L))
    fp_same(fp_ns$fn_layer_impl$substr, fp_ref$sas_f_substr, args, "substr")
    fp_same(fp_ns$fn_layer_impl$length, fp_ref$sas_f_length, list(x), "length")
    fp_same(fp_ns$sas_as_char, fp_ref$sas_rt_char, list(x, sample(0:14, 1L)), "sas_rt_char")
  }
})

test_that("subscripts, comparisons, arithmetic and argument counts give the results of the general code", {
  set.seed(20261206)
  for (i in list(1, 3, 5, 0, 6, 2.5, NA_real_, -1, 3L, c(a = 2), fp_special[[2]], c(1, 2), 1e10)) {
    for (lo in list(1L, 0L, -2L)) {
      fp_same(fp_ns$sas_rt_idx, fp_ref$sas_rt_idx, list(i, lo, 5L), "sas_rt_idx")
    }
  }
  ops <- c("eq", "ne", "lt", "le", "gt", "ge")
  vals <- c(fp_numbers, list(3L, TRUE, "a", "b ", c(1, NA), numeric(0), as.Date(3)))
  for (k in seq_len(3000)) {
    a <- vals[[sample(length(vals), 1L)]]
    b <- vals[[sample(length(vals), 1L)]]
    op <- sample(ops, 1L)
    fp_same(fp_ns[[paste0("sas_", op)]], fp_ref[[paste0("sas_rt_", op)]], list(a, b), op)
    o <- sample(c("+", "-", "*"), 1L)
    if (!is.character(a) && !is.character(b)) {
      args <- list(a, b, o, .at = c(2L, 29L), .gen_a = stats::runif(1) < 0.3)
      fp_same(fp_ns$sas_rt_arith, fp_ref$sas_rt_arith, args, "sas_rt_arith")
    }
    fp_same(fp_ns$sas_rt_num, fp_ref$sas_rt_num, list(a, c(1L, 2L)), "sas_rt_num")
    args <- list(c(2L, 31L), a, b, .exact = stats::runif(1) < 0.5)
    fp_same(fp_ns$sas_rt_mv_args, fp_ref$sas_rt_mv_args, args, "sas_rt_mv_args")
  }
  fp_same(fp_ns$sas_rt_mv_args, fp_ref$sas_rt_mv_args, list(c(2L, 31L)), "sas_rt_mv_args")
})

test_that("a wrapper call inside a step gives the results of the general wrapper path", {
  set.seed(20261207)
  # the wrapper without its fast path: the general call of fn_layer_call()
  general <- function(name) {
    w <- fp_ns[[paste0("sas_f_", name)]]
    g <- function() NULL
    formals(g) <- formals(w)
    body(g) <- body(w)[[3]]
    environment(g) <- environment(w)
    g
  }
  calls <- list(
    list("abs", list(-0.5)),
    list("abs", list(fp_special[[3]])),
    list("sum", list(1, 2, NA_real_)),
    list("max", list(1, fp_special[[2]])),
    list("round", list(1.25, 0.1, .at = c(2L, 3L))),
    list("round", list(1.25, -1, .at = c(2L, 3L))),
    list("round", list(1.25, 0.1)),
    list("substr", list("abcde", 2, 9, .at = c(3L, 41L))),
    list("substr", list("héllo", 2, 2, .at = c(3L, 41L))),
    list("length", list("ab  ")),
    list("upcase", list("ab")),
    list("put", list(1.5, "8.2")),
    list("sqrt", list(-1)),
    list("log", list(c(1, 0, NA)))
  )
  for (cl in calls) {
    for (in_step in c(TRUE, FALSE)) {
      w <- fp_ns[[paste0("sas_f_", cl[[1]])]]
      fp_same(w, general(cl[[1]]), cl[[2]], cl[[1]], in_step)
    }
  }
  # a wrapper call in the arguments of another and in an implementation
  nested <- function(f) function(x) f(sas_f_abs(x), 0.1, .at = c(1L, 2L))
  fp_same(nested(sas_f_round), nested(general("round")), list(-1.26), "nested")
})
