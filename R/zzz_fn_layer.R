# The function layer: one checker for every call --------------------------------
#
# Every exported sas_fn_* function is a wrapper that passes its call to
# fn_layer_call(), whoever calls it: ordinary R code, a hand-written step form,
# or translated code inside a submission.  The checker:
#   - the feature registry (strict mode, registry.R): an approximate,
#     unsupported or unregistered function fails loud with
#     `sasonr_strict_error` (with options(sasonr.strict = FALSE) the strict
#     warning, see strict_gate());
#   - the format registry for PUT() and INPUT() (a format given as text such as
#     "8.2" is parsed first) and, as before, for PUTN/PUTC/INPUTN/INPUTC;
#     user formats of the session pass;
#   - character arguments with bytes outside ASCII (sas_rt_chr_arg());
#   - the argument domain of the policy table (fn_policy.R) through
#     fn_call(): arguments outside the exact domain go through the strict
#     gate, invalid arguments give SAS's missing result and a data error.
# `options(sasonr.strict = FALSE)` is the one switch; there is no per-call
# opt-out.
#
# The context decides only where the messages go:
#   - inside a submission or a step form (a session is running): data errors
#     are log events of the session (spec 06), with the place `.at` when
#     translated code gives it (fn_call()) and without a place otherwise;
#     strict warnings are recorded for the one NOTE at the end of the
#     submission;
#   - plain R (no session running): a data error (the invalid-argument NOTE,
#     invalid data, a mathematical operation that could not be performed,
#     `_ERROR_` set) is a warning of class `sasonr_data_error` that carries the
#     NOTE text; a strict warning is given once per feature and R session.
#
# No message is written twice.  The analyzer checks the functions, formats and
# contexts of translated code before the step runs, and the run-time checker
# checks the same call again:
#   - strict mode: the analyzer fails first, so the step never reaches the
#     run-time gate of that call;
#   - options(sasonr.strict = FALSE): the first gate that sees a feature (the
#     analyzer for translated code) writes the warning and records the feature
#     for the end-of-submission NOTE; the run-time gate finds it recorded and
#     writes nothing (log_approx_add(), once per feature and submission);
#   - the context of a function (DATA step, WHERE, PROC SQL, %SYSFUNC) is
#     checked by the analyzer only (only it knows the context); the run-time
#     gate of a call inside a submission checks the registry status;
#   - data errors are written by the policy step only (fn_call()), once
#     per call: translated code (and %SYSFUNC) calls
#     fn_call(name, sas_fn_<name>, ...); fn_call() recognises the
#     wrapper, runs the checks of the layer on the values it holds
#     (fn_layer_unwrap()) and calls the implementation itself, so the policy
#     step runs once.
# The checks that do not change the call (fn_layer_check(), the registry gate
# and its cache) are in fn_policy.R, below the layer that calls them.
# Calls that an implementation makes to another function run unchecked (the
# outer call was checked).  Decisions that do not depend on the values (the
# registry status of a function or format) are cached, so the checker costs a
# fixed amount per call plus one pass over the values of each character
# argument: a vectorised step checks each call once per vector, not per row.
#
# This file is collated last: every exported sas_fn_* function is
# replaced here by a wrapper with the same arguments that calls the
# implementation (kept in the table `fn_layer_impl`) through fn_layer_call(),
# or, for the common call inside a step, directly after fn_layer_fast().

# The function layer's own re-entry flags (spec 04 section 4.7): `fn_layer`,
# TRUE while a checked call runs (calls that its implementation makes run
# unchecked), and `chr_bytes`, TRUE inside a call whose character arguments
# are already byte text (chr_bytes_call(), runtime.R).  Not part of a session.
.fn_state <- new.env(parent = emptyenv())

# The run-time helpers of translated PROC SQL code, exported as sas_rt_<name>
# and not wrapped by the function layer.
fn_layer_internal <- c(
  "cvt_c2n",
  "cvt_n2c",
  "sqlcase",
  "sqlinlist",
  "sqllike",
  "sqlmonotonic"
)

# The R name of the function-layer function `name`: sas_rt_<name> for the
# helpers above, sas_fn_<name> otherwise.
fn_r_name <- function(name) {
  paste0(ifelse(name %in% fn_layer_internal, "sas_rt_", "sas_fn_"), name)
}

# Arguments that name a format (PUT) or an informat (INPUT).
fn_layer_fmt_arg <- c(put = "format", input = "informat")

# A call of the wrapper of `name` (fn_layer_wrap()).  `env`: the frame of the
# wrapper, whose arguments are those of the implementation; `inner`: the call
# of the implementation with these arguments; `vals`: the value of each
# argument (NULL when omitted or empty; `...` as a list) and `given`: which
# arguments are given, both evaluated in the wrapper on first use.  Each
# argument is evaluated once: the checks force the promises of the wrapper,
# which the implementation then receives.
# The common case of fn_layer_call(), decided before it: a call inside a step
# (a session is running, no checked call around it) of a function that the
# policy table does not list, without a format argument, with every argument
# given (apart from `...` and the place `.at`).  Runs the checks and sets the flag of a checked call; the wrapper
# then calls the implementation itself and clears the flag on exit (the same
# steps as fn_layer_call(), without its evaluation of the call).  FALSE for
# every other call (fn_layer_call()).
fn_layer_fast <- function(name, vals, given) {
  if (identical(.fn_state$fn_layer, TRUE) || !fn_in_session()) {
    return(FALSE)
  }
  info <- fn_layer_info[[name]]
  if (info$policy || !is.null(info$fmt) || !all(given | info$opt)) {
    return(FALSE)
  }
  # character NA: the general call (fn_layer_call())
  if (fn_layer_na_any(vals, info$na_pos)) {
    return(FALSE)
  }
  fn_layer_check(name, vals, TRUE, info$chr)
  .fn_state$fn_layer <- TRUE
  TRUE
}

# PUT() and INPUT() inside a step (a session is running, no checked call
# around it) of one value `x` that is not missing, with a format given as a
# parsed specification (translated code), PUT without `align`, INPUT with its
# `qq` and its place `at` or without them: the checks of fn_layer_call() on these
# values (the registry gate of the function, a subnormal argument of INPUT,
# the format registry), then the flag of a checked call.  TRUE when the
# wrapper calls the implementation itself; FALSE for every other call, which
# goes the general way (fn_layer_call()).  PUT and INPUT have no policy entry
# and their character arguments are not checked (fn_layer_chr_skip).
fn_layer_fast_fmt <- function(name, x, fmt, at = NULL, qq = "") {
  if (identical(.fn_state$fn_layer, TRUE) || !fn_in_session()) {
    return(FALSE)
  }
  if (
    !(is.character(x) || is.double(x)) ||
      length(x) != 1L ||
      is.na(x) ||
      !is.list(fmt) ||
      !is.character(fmt$name) ||
      !(is.null(at) || is.integer(at)) ||
      !(is.character(qq) && length(qq) == 1L && !is.na(qq))
  ) {
    return(FALSE)
  }
  # character or logical NA in the format (fn_layer_na_any()) or, for INPUT,
  # a subnormal number in it (fn_layer_check()): the general call
  for (v in fmt) {
    if (
      ((is.character(v) || is.logical(v)) && anyNA(v)) ||
        is.list(v) ||
        (name == "input" && has_subnormal(v))
    ) {
      return(FALSE)
    }
  }
  if (is.null(fn_layer_ok$sub[[name]])) {
    fn_layer_registry(name, TRUE)
  }
  if (name == "input" && is.double(x) && x != 0 && abs(x) < sas_double_min) {
    abort_subnormal("INPUT")
  }
  fn_layer_fmt(fmt, fn_layer_fmt_arg[[name]])
  .fn_state$fn_layer <- TRUE
  TRUE
}

# A format given as one text ("yymmdd10.", as translated code writes it): its
# parsed specification (cached, fn_layer_fmt_parse()), so that the call takes
# the fast way of a parsed specification.  Anything else, and a text that
# does not parse, as it is (the general call checks it, fn_layer_fmt()).
fn_layer_fmt_text_spec <- function(fmt) {
  if (!is.character(fmt) || length(fmt) != 1L || is.na(fmt) || !nzchar(trimws(fmt))) {
    return(fmt)
  }
  spec <- fn_layer_ok$fmt_text[[fmt]]
  if (!is.null(spec)) {
    return(spec)
  }
  tryCatch(fn_layer_fmt_parse(fmt), error = function(err) fmt)
}

# The branches of the wrappers of PUT and INPUT for fn_layer_fast_fmt().
fn_layer_fmt_fast_branch <- list(
  put = quote(
    if (missing(align) && fn_layer_fast_fmt("put", x, fmt <- fn_layer_fmt_text_spec(fmt))) {
      on.exit(.fn_state$fn_layer <- NULL)
      return(fn_layer_result("put", fn_layer_impl[["put"]](x, fmt)))
    }
  ),
  input = quote(
    if (
      fn_layer_fast_fmt(
        "input",
        s,
        fmt <- fn_layer_fmt_text_spec(fmt),
        if (!missing(.at)) .at,
        if (missing(qq)) "" else qq
      )
    ) {
      on.exit(.fn_state$fn_layer <- NULL)
      return(fn_layer_result(
        "input",
        fn_layer_impl[["input"]](
          s,
          fmt,
          if (missing(qq)) "" else qq,
          if (missing(.at)) NULL else .at
        )
      ))
    }
  )
)

fn_layer_call <- function(name, env, inner, vals, given) {
  info <- fn_layer_info[[name]]
  # omitted arguments stay out of the call: passed on, an omitted argument with
  # a default would not be missing() in the implementation
  keep <- given | info$dots
  if (!all(keep)) {
    inner <- inner[c(TRUE, keep)]
  }
  if (identical(.fn_state$fn_layer, TRUE)) {
    return(eval(inner, env))
  }
  # the arguments first, before the flag of a checked call is set: a sas_fn_*
  # call in an argument is a call of its own and passes the checks itself
  force(vals)
  # character NA is the blank value: the wrapper again with " " in its place
  if (fn_layer_na_any(vals, info$na_pos)) {
    return(fn_layer_na_call(name, fn_layer_wrapper[[name]], vals, given))
  }
  in_sub <- fn_in_session()
  if (in_sub && !info$policy) {
    # inside a step: the checks, then the implementation; its data errors go
    # to the step
    fn_layer_check(name, vals, TRUE, info$chr)
    if (!is.null(info$fmt) && given[info$fmt_pos]) {
      fn_layer_fmt_arg_set(vals[[info$fmt_pos]], info$fmt, env)
    }
    .fn_state$fn_layer <- TRUE
    on.exit(.fn_state$fn_layer <- NULL, add = TRUE)
    return(fn_layer_result(name, eval(inner, env)))
  }
  .fn_state$fn_layer <- TRUE
  if (in_sub) {
    rt <- .fn_sink$state()
    on.exit(.fn_state$fn_layer <- NULL, add = TRUE)
  } else {
    # plain R: a diagnostic state of its own (fn_sink.R)
    rt <- .fn_sink$state_new()
    old_rt <- .fn_sink$bind(rt)
    on.exit(
      {
        .fn_state$fn_layer <- NULL
        .fn_sink$bind(old_rt)
      },
      add = TRUE
    )
  }
  fn_layer_check(name, vals, in_sub, info$chr)
  if (!is.null(info$fmt) && given[info$fmt_pos]) {
    fn_layer_fmt_arg_set(vals[[info$fmt_pos]], info$fmt, env)
  }
  if (!info$policy) {
    return(fn_layer_direct(name, rt, fn_layer_result(name, eval(inner, env))))
  }
  # the policy table reads the SAS arguments by position, as translated code
  # passes them: formals in order, NULL for an empty or omitted one before a
  # given one, `...` in place; the implementation gets the call as written
  run <- function(...) eval(inner, env)
  at <- info$at_pos
  args <- fn_layer_args(info, vals, given)
  .at <- if (!is.na(at)) vals[[at]]
  # fn_call() on these values without do.call(): `run` takes no arguments
  # of its own
  invoke <- function(f, has_at) f()
  if (in_sub) {
    # data errors and step exceptions belong to the running step
    return(fcall_args(name, run, args, .at, TRUE, invoke))
  }
  fn_layer_direct(name, rt, fcall_args(name, run, args, .at, TRUE, invoke))
}

# The result of a function without a policy entry: an infinite value (an
# overflow, which SAS cannot store and no NOTE accounts for) and a number below
# the smallest normal number (has_subnormal(); INPUT and INPUTN store the bits
# HEX16. reads) fail loud.
fn_layer_result <- function(name, res) {
  if (is.double(res)) {
    if (any(is.infinite(res))) {
      abort_unsupported(sprintf("%s with a result that overflows", toupper(name)))
    }
    if (has_subnormal(res) && !name %in% c("input", "inputn")) {
      abort_subnormal(toupper(name))
    }
  }
  res
}

# A call from plain R: `expr` (the call) with a step exception (there is no
# step to stop) failing loud, and the data errors it recorded as warnings.
fn_layer_direct <- function(name, rt, expr) {
  res <- withCallingHandlers(
    expr,
    sasonr_step_exception = function(e) {
      abort_unsupported(sprintf(
        "%s with these arguments outside a DATA step (a step exception, which stops the step)",
        toupper(name)
      ))
    }
  )
  fn_layer_data_errors(rt, name)
  res
}

# fn_layer_positional() with the plan of the function: without `...` the
# values of the SAS arguments up to the last one given.
fn_layer_args <- function(info, vals, given) {
  if (info$any_dots) {
    return(fn_layer_positional(info$fml, vals, given))
  }
  g <- which(given[info$sas_pos])
  vals[info$sas_pos[seq_len(if (length(g)) g[length(g)] else 0L)]]
}

# The SAS arguments of a call by position (see fn_layer_call()): arguments
# whose names start with a dot are not SAS arguments.
fn_layer_positional <- function(fml, vals, given) {
  out <- list()
  last <- 0L
  for (i in seq_along(fml)) {
    if (fml[i] == "...") {
      out <- c(out, vals[[i]])
      if (given[i]) {
        last <- length(out)
      }
      next
    }
    if (startsWith(fml[i], ".")) {
      next
    }
    out[length(out) + 1L] <- list(vals[[i]])
    if (given[i]) last <- length(out)
  }
  out[seq_len(last)]
}

# The format argument of PUT()/INPUT() checked; a format given as text is
# replaced by its parsed specification in the frame of the wrapper.
fn_layer_fmt_arg_set <- function(fmt, kind, env) {
  spec <- fn_layer_fmt(fmt, kind)
  if (is.character(fmt)) {
    assign("fmt", spec, envir = env)
  }
  invisible()
}

# A format or informat of PUT()/INPUT() given as text ("8.2", "$char10.") or as
# a parsed specification; checked against the registry unless it is a user
# format.
fn_layer_fmt <- function(fmt, kind) {
  if (is.character(fmt)) {
    if (length(fmt) != 1L || is.na(fmt) || !nzchar(trimws(fmt))) {
      abort_unsupported(sprintf("a %s given as anything but one format name", kind))
    }
    # the parsed text is kept (the parse depends on the text only)
    fmt <- fn_layer_ok$fmt_text[[fmt]] %||% fn_layer_fmt_parse(fmt)
  }
  if (!is.list(fmt) || is.null(fmt$name)) {
    abort_unsupported(sprintf("a %s that is neither text nor a parsed specification", kind))
  }
  # a registry name that passes is remembered (a user format of the session
  # passes putn_check() too, but is not remembered)
  key <- paste(kind, fmt_registry_name(fmt))
  if (!isTRUE(fn_layer_ok$fmt[[key]])) {
    putn_check(fmt, kind)
    nm <- fmt_registry_name(fmt)
    prec <- feature_precision(kind, nm)
    if (!feature_gated(feature_status(kind, nm), prec) && !precision_varies(prec)) {
      fn_layer_ok$fmt[[key]] <- TRUE
    }
  }
  fmt
}

# sas_fmt_text() of a format given as text, kept for the next call (at most
# 1000 texts).
fn_layer_fmt_parse <- function(text) {
  spec <- sas_fmt_text(text)
  cache <- fn_layer_ok$fmt_text
  if (length(cache) >= 1000L) {
    cache <- fn_layer_ok$fmt_text <- new.env(parent = emptyenv())
  }
  cache[[text]] <- spec
  spec
}

# The data errors a direct call recorded, as warnings of class sasonr_data_error.
fn_layer_data_errors <- function(rt, name) {
  msgs <- rt$notes %||% character()
  n_events <- rt$event_n %||% 0L
  if (n_events > 0L) {
    events <- rt$event_buf
    msgs <- c(
      msgs,
      vapply(seq_len(n_events), function(k) fn_message_body(events[[k]]), "")
    )
  }
  if (!length(msgs) && !isTRUE(rt$err) && !length(.fn_sink$places(rt, "math.failed"))) {
    return(invisible())
  }
  if (!length(msgs) && length(.fn_sink$places(rt, "math.failed"))) {
    msgs <- fn_message_body(fn_message_record("math.failed.summary"))
  }
  if (!length(msgs) && isTRUE(rt$err)) {
    msgs <- sprintf("_ERROR_ is set to 1 by this call of %s.", toupper(name))
  }
  for (m in unique(msgs)) {
    rlang::warn(m, class = "sasonr_data_error", name = toupper(name), note = m)
  }
  invisible()
}


# Character NA as the blank value (and logical NA) -------------------------------
#
# SAS has no character missing value distinct from blank: a missing character
# value is blank.  The function layer therefore reads a character `NA` in a
# SAS argument as the blank value " " (the missing value of a $1 variable and
# the value of the literal ''), so f(NA_character_) is f(" "): the result SAS
# gives for a blank argument.  (The empty string "" stays as it is: it is the
# zero-length value that TRIMN and similar functions return.)  Numeric NA is
# the numeric missing value and is not touched.  A logical NA (R's bare NA,
# an all-NA column) is read by the type of its SAS argument: blank in a
# character argument, the numeric missing value in a numeric one, fail loud
# where the argument takes either type.  This is the one place of the
# rule: a call of the wrapper (fn_layer_call(); fn_layer_fast() leaves such a
# call to it) and fn_call() (translated code, %SYSFUNC) call
# fn_layer_na_any() on the argument values and, when it is TRUE, call again
# with fn_layer_na_blank() of the values.  A call that an implementation makes
# (inside a checked call) is not looked at.
# fn_layer_na_any() and fn_layer_na_blank() are in fn_policy.R (fn_call()
# uses them).

# The wrapper `f` of `name` called again with the blank value in place of
# character NA and logical NA read by the type of its argument
# (fn_layer_na_blank()): the given arguments by name, the values of `...` in
# place; arguments whose names start with a dot are passed unchanged.  The
# SAS position of an argument counts the arguments before it, each value of
# `...` one.
fn_layer_na_call <- function(name, f, vals, given) {
  fml <- fn_layer_info[[name]]$fml
  build <- function(either) {
    args <- list()
    p <- 1L
    for (i in seq_along(fml)) {
      if (fml[i] == "...") {
        d <- vals[[i]]
        args <- c(args, fn_layer_na_blank(d, name, p, either))
        p <- p + length(d)
      } else if (!startsWith(fml[i], ".")) {
        if (given[i]) {
          args[fml[i]] <- fn_layer_na_blank(vals[i], name, p, either)
        }
        p <- p + 1L
      } else if (given[i]) {
        args[fml[i]] <- vals[i]
      }
    }
    args
  }
  # PUT: the format decides (a character format reads the blank value)
  if (name == "put" && given[match("fmt", fml)]) {
    fmt <- vals[[match("fmt", fml)]]
    is_chr <- if (is.character(fmt)) {
      startsWith(trimws(fmt[1]), "$")
    } else {
      isTRUE(fmt$char)
    }
    return(do.call(f, build(if (is_chr) "char" else "num")))
  }
  args <- tryCatch(build(NULL), sasonr_na_either = function(e) e)
  if (!inherits(args, "sasonr_na_either")) {
    return(do.call(f, args))
  }
  # inside a session the two calls would write their log messages twice
  if (fn_in_session()) {
    resignal(args)
  }
  # a logical NA in an argument of either type: both readings (the blank
  # value, the numeric missing value); the result when they agree, value and
  # data errors alike, else the error
  run <- function(either) {
    conds <- list()
    value <- tryCatch(
      withCallingHandlers(
        do.call(f, build(either)),
        warning = function(w) {
          conds[[length(conds) + 1L]] <<- w
          invokeRestart("muffleWarning")
        }
      ),
      error = function(e) e
    )
    list(value = value, conds = vapply(conds, conditionMessage, ""), raw = conds)
  }
  a <- run("char")
  b <- run("num")
  if (
    inherits(a$value, "error") ||
      !identical(a$value, b$value) ||
      !identical(a$conds, b$conds)
  ) {
    resignal(args)
  }
  for (w in a$raw) {
    warning(w)
  }
  a$value
}

fn_layer_wrap <- function(name, impl) {
  fml <- names(formals(impl))
  syms <- lapply(fml, as.name)
  args <- syms
  names(args) <- ifelse(fml == "...", "", fml)
  inner <- as.call(c(list(call("[[", quote(fn_layer_impl), name)), args))
  # per argument: its value (NULL when omitted or empty, `...` as a list) and
  # whether it is given
  vals <- as.call(c(
    list(quote(list)),
    lapply(seq_along(fml), function(i) {
      if (fml[i] == "...") {
        quote(list(...))
      } else {
        bquote(if (missing(.(syms[[i]]))) NULL else .(syms[[i]]))
      }
    })
  ))
  given <- as.call(c(
    list(quote(c)),
    lapply(seq_along(fml), function(i) {
      if (fml[i] == "...") quote(...length() > 0L) else bquote(!missing(.(syms[[i]])))
    })
  ))
  f <- function() NULL
  formals(f) <- formals(impl)
  # the common case first (fn_layer_fast()): the wrapper sets the flag of a
  # checked call itself and calls the implementation directly
  body(f) <- bquote({
    if (fn_layer_fast(.(name), .(vals), .(given))) {
      on.exit(.fn_state$fn_layer <- NULL)
      return(fn_layer_result(.(name), .(inner)))
    }
    fn_layer_call(.(name), environment(), quote(.(inner)), .(vals), .(given))
  })
  # a pure function: a long call first on its distinct rows (fn_dedupe.R);
  # the number of rows is the longest argument (each value of `...` counted).
  # A call that an implementation makes is not looked at (its arguments stay
  # unevaluated until the implementation reads them).
  if (isTRUE(fn_dd_set[[name]])) {
    len <- if ("..." %in% fml) {
      bquote(max(0L, lengths(.(vals)), lengths(list(...))))
    } else {
      bquote(max(0L, lengths(.(vals))))
    }
    dd <- bquote(
      if (!identical(.fn_state$fn_layer, TRUE) && .(len) >= fn_dd_cfg$min_n && fn_dd_free()) {
        r <- fn_dd_wrapper(.(name), .(vals), .(given))
        if (!is.null(r)) {
          return(r[[1L]])
        }
      }
    )
    body(f) <- as.call(c(list(as.name("{"), dd), as.list(body(f))[-1L]))
  }
  # PUT() and INPUT() of one value with a parsed format: the branch of
  # fn_layer_fmt_fast_branch, before the common case (fn_layer_fast())
  one <- fn_layer_fmt_fast_branch[[name]]
  if (!is.null(one)) {
    b <- as.list(body(f))
    k <- length(b)
    body(f) <- as.call(c(b[seq_len(k - 2L)], list(one), b[c(k - 1L, k)]))
  }
  environment(f) <- environment(impl)
  attr(f, "sasonr_fn") <- name
  f
}

# The implementations and, per function, what the checker needs: the argument
# names (`fml`), whether the policy table lists it (`policy`), whether its
# character arguments are checked (`chr`), the kind and position of its format
# argument (`fmt`, `fmt_pos`), the position of `.at` (`at_pos`) and the
# positions of the SAS arguments and `...` (`na_pos`, fn_layer_na_any()).
# `fn_layer_wrapper`: the wrappers (fn_layer_na_call()).
fn_layer_impl <- new.env(parent = emptyenv())
fn_layer_info <- new.env(parent = emptyenv())
fn_layer_wrapper <- new.env(parent = emptyenv())

local({
  ns <- topenv()
  for (fn in ls(ns, pattern = "^sas_fn_")) {
    # a replacement function (`sas_fn_substr<-`) is not a SAS function call
    # and takes a value argument; it calls the value layer directly
    if (endsWith(fn, "<-")) {
      next
    }
    name <- sub("^sas_fn_", "", fn)
    impl <- get(fn, envir = ns)
    fml <- names(formals(impl))
    assign(name, impl, envir = fn_layer_impl)
    fmt <- if (name %in% names(fn_layer_fmt_arg) && "fmt" %in% fml) fn_layer_fmt_arg[[name]]
    fn_layer_info[[name]] <- list(
      fml = fml,
      dots = fml == "...",
      any_dots = "..." %in% fml,
      # positions of the SAS arguments (names without a leading dot)
      sas_pos = which(!startsWith(as.character(fml), ".")),
      policy = name %in% names(fn_policy),
      chr = !name %in% fn_layer_chr_skip,
      fmt = fmt,
      fmt_pos = match("fmt", fml),
      at_pos = match(".at", fml),
      # arguments a call may leave out on the common way (fn_layer_fast()):
      # `...` and the place `.at`, which only translated code gives
      opt = fml == "..." | fml == ".at",
      na_pos = which(!startsWith(as.character(fml), ".") | fml == "...")
    )
    w <- fn_layer_wrap(name, impl)
    assign(name, w, envir = fn_layer_wrapper)
    assign(fn, w, envir = ns)
  }
})

# The value layer (values.R) -----------------------------------------------------
#
# The public operators and value rules (sas_eq(), sas_add(), sas_as_char() ...)
# pass the same checker.  They are not functions of the feature registry (a SAS
# program reaches them as operators and statements, which the analyzer checks)
# and their character arguments need no check, so the checker only decides
# where their messages go:
#   - inside a submission or a step form, or inside a checked call: the
#     implementation runs as it is; its data errors go to the running step;
#   - plain R: the call runs with a run-time state of its own and its data
#     errors become warnings of class `sasonr_data_error` (fn_layer_direct()).
# Translated code calls them inside the step, where the wrapper costs one test.

fn_layer_values <- c(
  "sas_eq",
  "sas_ne",
  "sas_lt",
  "sas_le",
  "sas_gt",
  "sas_ge",
  "sas_in",
  "sas_between",
  "sas_true",
  "sas_not",
  "sas_and",
  "sas_or",
  "sas_add",
  "sas_sub",
  "sas_mul",
  "sas_div",
  "sas_pow",
  "sas_neg",
  "sas_concat",
  "sas_max_op",
  "sas_min_op",
  "sas_first",
  "sas_last",
  "sas_as_char",
  "sas_cumsum"
)

fn_layer_value_impl <- new.env(parent = emptyenv())

# The wrapper has the arguments and the body of the implementation, after one
# test of the context (no second call frame: translated code calls these
# functions per row in a row-by-row step).
fn_layer_value_wrap <- function(name, impl) {
  f <- function() NULL
  formals(f) <- formals(impl)
  body(f) <- bquote({
    if (!fn_in_session() && !identical(.fn_state$fn_layer, TRUE)) {
      return(fn_layer_value_call(.(name), environment(), quote(.(body(impl)))))
    }
    .(body(impl))
  })
  environment(f) <- environment(impl)
  attr(f, "sasonr_value") <- name
  f
}

# A call of a value function from plain R (fn_layer_value_wrap()): the
# arguments are evaluated first (a call in an argument is checked on its own),
# then the call runs with its own run-time state.
fn_layer_value_call <- function(name, env, inner) {
  for (a in names(formals(fn_layer_value_impl[[name]]))) {
    if (a == "...") {
      eval(quote(list(...)), env)
    } else if (!eval(call("missing", as.name(a)), env)) {
      get(a, envir = env)
    }
  }
  .fn_state$fn_layer <- TRUE
  rt <- .fn_sink$state_new()
  old_rt <- .fn_sink$bind(rt)
  on.exit(
    {
      .fn_state$fn_layer <- NULL
      .fn_sink$bind(old_rt)
    },
    add = TRUE
  )
  fn_layer_direct(name, rt, eval(inner, env))
}

local({
  ns <- topenv()
  for (fn in fn_layer_values) {
    impl <- get(fn, envir = ns)
    assign(fn, impl, envir = fn_layer_value_impl)
    assign(fn, fn_layer_value_wrap(fn, impl), envir = ns)
  }
})
