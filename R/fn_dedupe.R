# Evaluation on the distinct argument values -------------------------------------
#
# A column of a clinical data set has few distinct values (dates, visit
# names, codes): a function called on the whole column computes the same
# result many times.  For a function whose result depends on nothing but its
# argument values (`fn_dd_pure`), a long call (at least `fn_dd_cfg$min_n`
# rows) whose argument rows have few distinct tuples (at most
# `fn_dd_cfg$max_share` of the rows) is evaluated once per distinct tuple and
# the results are mapped back to the rows.
#
# The result is the result of the call on all rows: the same values,
# attributes and encodings.  Only a call that is quiet on the distinct rows is
# mapped back: when that call signals any condition (a warning, an error, a
# message) or changes the diagnostic state of the run (a data-error NOTE,
# `_ERROR_`, the places of a merged NOTE, anything else in the run-time or
# compile-time state), its result and its records are dropped and the call
# runs again on all rows, so the NOTEs, their counts and their order are those
# of the call on all rows.  Only in strict mode (the default): with
# options(sasonr.strict = FALSE) a gate may write its warning once per
# feature, which a dropped call would use up.
#
# Rows are the same when every argument is the same in every bit: a number by
# its 64 bits (special missing values, NaN payloads, -0), a character value by
# its text and its declared encoding.  Arguments of length 1 and the
# arguments whose names start with a dot (`.at`, `.len` ...) are passed
# unchanged; a list argument (other than the format of PUT and INPUT), an
# argument with attributes or of another length leaves the call as it is.
#
# Entry points: the wrapper of each function in `fn_dd_pure` (fn_layer_wrap())
# and sas_rt_fcall() with the wrapper as its function (translated code,
# %SYSFUNC).  Calls that an implementation makes (inside a checked call) and
# calls inside a distinct-row evaluation are left as they are.

# The pure functions: the result depends on the argument values only (no
# session state that changes during a call, no clock, no random numbers, no
# queue of earlier rows, no macro or file access).  A function not listed is
# never evaluated this way.
fn_dd_pure <- c(
  "abs",
  "anyalnum",
  "anyalpha",
  "anydigit",
  "anylower",
  "anyprint",
  "anypunct",
  "anyspace",
  "anyupper",
  "arcos",
  "arsin",
  "atan",
  "atan2",
  "band",
  "beta",
  "blshift",
  "bnot",
  "bor",
  "brshift",
  "bxor",
  "byte",
  "cat",
  "cats",
  "catt",
  "catx",
  "cdf",
  "ceil",
  "ceilz",
  "char",
  "choosec",
  "choosen",
  "cinv",
  "cmiss",
  "coalesce",
  "coalescec",
  "collate",
  "comb",
  "compare",
  "compbl",
  "compress",
  "constant",
  "cos",
  "cosh",
  "count",
  "countc",
  "countw",
  "css",
  "cv",
  "datdif",
  "datejul",
  "datepart",
  "day",
  "dequote",
  "dhms",
  "divide",
  "exp",
  "fact",
  "find",
  "findc",
  "findw",
  "finv",
  "first",
  "floor",
  "floorz",
  "gamma",
  "gcd",
  "geomean",
  "harmean",
  "hms",
  "hour",
  "ifc",
  "ifn",
  "index",
  "indexc",
  "indexw",
  "input",
  "inputc",
  "inputn",
  "int",
  "intck",
  "intnx",
  "intz",
  "juldate",
  "juldate7",
  "klength",
  "ksubstr",
  "kurtosis",
  "largest",
  "lcm",
  "left",
  "length",
  "lengthc",
  "lengthm",
  "lengthn",
  "lgamma",
  "log",
  "log10",
  "log2",
  "logbeta",
  "logcdf",
  "logpdf",
  "logsdf",
  "lowcase",
  "max",
  "mdy",
  "mean",
  "median",
  "min",
  "minute",
  "missing",
  "mod",
  "modz",
  "month",
  "n",
  "nmiss",
  "notalnum",
  "notalpha",
  "notdigit",
  "notlower",
  "notprint",
  "notpunct",
  "notspace",
  "notupper",
  "nvalid",
  "ordinal",
  "pctl",
  "pdf",
  "perm",
  "poisson",
  "probbnml",
  "probchi",
  "probf",
  "probit",
  "probnorm",
  "probt",
  "propcase",
  "put",
  "putc",
  "putn",
  "qtr",
  "quantile",
  "quote",
  "range",
  "rank",
  "repeat",
  "reverse",
  "right",
  "round",
  "rounde",
  "roundz",
  "scan",
  "sdf",
  "second",
  "sign",
  "sin",
  "sinh",
  "skewness",
  "smallest",
  "sqrt",
  "std",
  "stderr",
  "strip",
  "substr",
  "substrn",
  "sum",
  "tan",
  "tanh",
  "timepart",
  "tinv",
  "translate",
  "transtrn",
  "tranwrd",
  "trim",
  "trimn",
  "upcase",
  "uss",
  "var",
  "verify",
  "week",
  "weekday",
  "whichc",
  "whichn",
  "year",
  "yrdif"
)

# The same names as an environment (one lookup per call).
fn_dd_set <- list2env(
  stats::setNames(as.list(rep(TRUE, length(fn_dd_pure))), fn_dd_pure),
  parent = emptyenv()
)

# The thresholds: the number of rows from which a call is looked at, the
# largest share of distinct rows that is evaluated this way, and the estimate
# made first on `sample_n` evenly spaced rows (more than `sample_share` of
# them distinct: the call runs as it is).
fn_dd_cfg <- list2env(
  list(min_n = 2048L, max_share = 0.25, sample_n = 1000L, sample_share = 0.5),
  parent = emptyenv()
)

# TRUE when a call may be evaluated on its distinct rows: strict mode, not a
# call that an implementation makes, not inside a distinct-row evaluation.
fn_dd_free <- function() {
  act <- .active
  !identical(.fn_state$fn_layer, TRUE) &&
    is.null(act$fn_dd) &&
    !isFALSE(getOption("sasonr.strict", TRUE))
}

# The wrapper of `name` on the distinct rows of its arguments (fn_layer_wrap()):
# `vals` and `given` as in fn_layer_call().  list(value) or NULL (the call
# runs as it is).
fn_dd_wrapper <- function(name, vals, given) {
  info <- fn_layer_info[[name]]
  fml <- info$fml
  args <- list()
  fixed <- logical()
  for (i in seq_along(fml)) {
    if (fml[i] == "...") {
      d <- vals[[i]]
      args <- c(args, d)
      fixed <- c(fixed, rep(FALSE, length(d)))
    } else if (given[i]) {
      args[fml[i]] <- list(vals[[i]])
      fixed <- c(
        fixed,
        startsWith(fml[i], ".") || (fml[i] == "fmt" && !is.null(info$fmt))
      )
    }
  }
  f <- fn_layer_wrapper[[name]]
  fn_dd_run(args, fixed, function(a) do.call(f, a))
}

# sas_rt_fcall() of the wrapper of `name` on the distinct rows of `args` (the
# SAS arguments by position).  list(value) or NULL.
fn_dd_fcall <- function(name, f, args, .at, .exact) {
  fixed <- rep(FALSE, length(args))
  if (name %in% names(fn_layer_fmt_arg) && length(args) >= 2L) {
    fixed[2L] <- TRUE
  }
  fn_dd_run(args, fixed, function(a) {
    do.call(sas_rt_fcall, c(list(name, f), a, list(.at = .at, .exact = .exact)))
  })
}

# `run(args)` on the distinct rows of `args` (a list of argument values;
# `fixed`: those passed unchanged), mapped back to the rows: list(value), or
# NULL when the call is not evaluated this way (short, too many distinct rows,
# arguments of another kind, or a call that was not quiet).
fn_dd_run <- function(args, fixed, run) {
  n <- 0L
  for (i in which(!fixed)) {
    v <- args[[i]]
    if (is.null(v)) {
      next
    }
    if (!is.atomic(v) || !is.null(attributes(v))) {
      return(NULL)
    }
    n <- max(n, length(v))
  }
  if (n < fn_dd_cfg$min_n) {
    return(NULL)
  }
  len <- lengths(args)
  rows <- which(!fixed & len == n)
  if (any(!fixed & len > 1L & len != n)) {
    return(NULL)
  }
  keys <- lapply(args[rows], fn_dd_key)
  if (any(vapply(keys, is.null, TRUE))) {
    return(NULL)
  }
  cols <- unlist(keys, recursive = FALSE, use.names = FALSE)
  # an estimate first: evenly spaced rows with many distinct tuples leave the
  # call as it is without grouping the whole column
  smp <- unique(as.integer(seq(1, n, length.out = fn_dd_cfg$sample_n)))
  ks <- fn_dd_group(lapply(cols, `[`, smp), length(smp))
  if (is.null(ks) || attr(ks, "n") > length(smp) * fn_dd_cfg$sample_share) {
    return(NULL)
  }
  id <- fn_dd_group(cols, n)
  if (is.null(id)) {
    return(NULL)
  }
  k <- attr(id, "n")
  if (k > n * fn_dd_cfg$max_share) {
    return(NULL)
  }
  id <- as.vector(id)
  first <- vctrs::vec_unique_loc(id)
  for (i in rows) {
    args[[i]] <- args[[i]][first]
  }
  res <- fn_dd_quiet(function() run(args))
  if (is.null(res)) {
    return(NULL)
  }
  v <- res[[1L]]
  if (!is.atomic(v) || !is.null(attributes(v)) || length(v) != k) {
    return(NULL)
  }
  list(v[id])
}

# The group of each row of the key columns `cols` (vctrs::vec_group_id(),
# with the number of groups as attribute "n"), or NULL when they cannot be
# grouped.
fn_dd_group <- function(cols, n) {
  key <- vctrs::new_data_frame(cols, n = n)
  names(key) <- paste0("k", seq_along(key))
  tryCatch(vctrs::vec_group_id(key), error = function(e) NULL)
}

# The key columns of one argument: a number by its two 32-bit halves, a
# character value by its text and, when any value declares one, its encoding;
# integer and logical values as they are.  NULL for text with values marked
# "bytes" (vctrs does not compare them with other encodings).
fn_dd_key <- function(x) {
  if (is.double(x)) {
    b <- readBin(writeBin(x, raw()), "integer", n = 2L * length(x))
    return(list(b[c(TRUE, FALSE)], b[c(FALSE, TRUE)]))
  }
  if (is.character(x)) {
    enc <- Encoding(x)
    if (all(enc == "unknown")) {
      return(list(x))
    }
    if (any(enc == "bytes")) {
      return(NULL)
    }
    return(list(x, match(enc, c("unknown", "UTF-8", "latin1", "bytes"))))
  }
  list(x)
}

# `f()` with its records kept only when it was quiet: list(value) when it
# signalled no condition and left the run-time and compile-time states as it
# found them; else NULL, with the states restored.
fn_dd_quiet <- function(f) {
  act <- .active
  rt <- act$rt
  ct <- act$ct
  s_rt <- fn_dd_state(rt)
  s_ct <- fn_dd_state(ct)
  act$fn_dd <- TRUE
  on.exit(act$fn_dd <- NULL)
  quiet <- TRUE
  v <- withRestarts(
    withCallingHandlers(
      f(),
      condition = function(cnd) {
        if (!inherits(cnd, "interrupt")) invokeRestart("fn_dd_drop")
      }
    ),
    fn_dd_drop = function() {
      quiet <<- FALSE
      NULL
    }
  )
  if (quiet && identical(fn_dd_state(rt), s_rt) && identical(fn_dd_state(ct), s_ct)) {
    return(list(v))
  }
  fn_dd_restore(rt, s_rt)
  fn_dd_restore(ct, s_ct)
  NULL
}

# The bindings of a state environment (NULL for none).  Unchanged bindings are
# the same objects, so comparing two of these costs little.
fn_dd_state <- function(env) {
  if (is.null(env)) NULL else as.list.environment(env, all.names = TRUE, sorted = TRUE)
}

fn_dd_restore <- function(env, saved) {
  if (is.null(env)) {
    return(invisible())
  }
  extra <- setdiff(ls(env, all.names = TRUE), names(saved))
  if (length(extra)) {
    rm(list = extra, envir = env)
  }
  list2env(saved, envir = env)
  invisible()
}

# `f(x)` computed once per distinct value of `x` (the same in every bit and,
# for text, in its declared encoding) and mapped back to the elements.
fn_dd_map <- function(x, f) {
  if (length(x) < 2L) {
    return(f(x))
  }
  cols <- fn_dd_key(x)
  id <- if (!is.null(cols)) fn_dd_group(cols, length(x))
  if (is.null(id)) {
    return(f(x))
  }
  id <- as.vector(id)
  f(x[vctrs::vec_unique_loc(id)])[id]
}
