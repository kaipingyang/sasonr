# The function-layer helper sas_rt_fcall() before its fixed cost per call was
# cut: the reference of test-fn-layer-overhead.R.

prev_sas_rt_fcall <- function(.name, .f, ..., .at = NULL, .exact = TRUE) {
  rt <- rt_diag()
  args <- list(...)
  # `.f` the sas_f_* wrapper: the checker of the function layer on these
  # values, then the implementation (zzz_fn_layer.R)
  impl <- fn_layer_unwrap(.name, .f, args)
  if (!is.null(impl)) {
    .f <- impl
  }
  p <- fn_policy[[.name]]
  n <- if (length(args)) max(lengths(args)) else 1L
  miss <- rep(FALSE, n)
  pos <- p$pos %||% seq_along(args)
  for (k in pos[pos <= length(args)]) {
    a <- args[[k]]
    if (is.numeric(a) && length(a)) miss <- miss | rep_len(is.na(a), n)
  }
  dom <- if (is.null(p$dom)) rep("ok", n) else rep_len(p$dom(args), n)
  if (p$miss != "none") {
    dom[miss] <- "ok"
  }
  if (any(dom == "exc")) {
    sas_step_exception(.at)
  }
  if (any(dom == "?")) {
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
  }
  approx <- dom == "?"
  dom[approx] <- "ok"
  num <- !identical(fn_table[[.name]]$type, "char")
  blank <- if (num) NA_real_ else ""
  # no valid row: the implementation is not called (arguments may be of the wrong type)
  fargs <- if (".at" %in% names(formals(.f))) c(args, list(.at = .at)) else args
  # R warnings of the implementation (NaNs produced ...) are not log messages:
  # the NOTEs come from the policy above.  Only that warning class is
  # muffled; any other warning reaches the caller.
  res <- if (all(miss & p$miss != "none" | dom != "ok")) {
    rep(blank, n)
  } else {
    withCallingHandlers(
      if (is.null(impl)) rlang::exec(.f, !!!fargs) else prev_fcall_run(.f, fargs, nested = TRUE),
      warning = function(w) {
        if (grepl("NaNs produced|value out of range", conditionMessage(w))) {
          invokeRestart("muffleWarning")
        }
      },
      # outside the exact domain (sasonr.strict = FALSE) the implementation
      # may not handle the arguments at all: that is not implemented
      error = function(e) {
        if (any(approx) && !inherits(e, "sasonr_error")) unsupported_domain(.name, .at)
      }
    )
  }
  # an implementation that returns no value for these arguments (an omitted
  # argument it does not handle) is not implemented for them either
  if (!length(res) && n > 0L) {
    unsupported_domain(.name, .at)
  }
  # a missing or infinite result outside the exact domain would become a
  # data error (NOTE, _ERROR_) that the implementation made up
  if (any(approx)) {
    ra <- rep_len(res, n)[approx]
    if (anyNA(ra) || (num && any(is.infinite(ra)))) unsupported_domain(.name, .at)
  }
  if (num && p$nan != "none") {
    bad_res <- !miss & dom == "ok" & (is.infinite(res) | is.na(res))
    dom[bad_res] <- p$nan
  }
  note <- function(kind, rows) {
    k <- sum(rows)
    if (k == 0) {
      return()
    }
    switch(
      kind,
      mv = {
        if (!.exact) {
          rt$mv_rerun <- TRUE
        }
        log_place("mv.generated", at = .at, n = k)
      },
      math = note_math(.at, k),
      inv = note_invalid_arg(.name, NULL, .at, args, rows, math = p$math),
      err = rt_error(),
      NULL
    )
  }
  if (p$miss != "none") {
    note(p$miss, miss)
  }
  for (kind in c("inv", "math", "mv", "err")) {
    note(kind, dom == kind)
  }
  set_blank <- (miss & p$miss != "none") | dom != "ok"
  if (any(set_blank)) {
    res[set_blank] <- blank
  }
  if (num && .name %in% plain_missing_fns) {
    res[is.na(res)] <- NA_real_
  }
  if (!num) {
    res[is.na(res)] <- ""
  }
  res
}

# The implementation of a sas_rt_fcall() call.  `nested`: `f` is the
# implementation of a checked sas_f_* call, and the calls it makes to other
# functions are not checked again (zzz_fn_layer.R).
prev_fcall_run <- function(f, fargs, nested = FALSE) {
  if (nested && !isTRUE(.active$fn_layer)) {
    .active$fn_layer <- TRUE
    on.exit(.active$fn_layer <- NULL, add = TRUE)
  }
  rlang::exec(f, !!!fargs)
}
