# A step exception (an internal failure, e.g. CONSTANT('EXACTINT', 1E300)):
# sasonr writes the exception block twice, stops the DATA step and keeps the
# observations its output data sets hold so far.  sasonr supports
# it for a step that runs once without writing an observation before the
# failing statement (no SET/MERGE/UPDATE/MODIFY/INFILE/INPUT, no OUTPUT, no
# DO loop): the outputs are left with 0 observations.  Anything else fails
# loud.

# Raised from generated code (sas_rt_fcall) at the failing call.
sas_step_exception <- function(.at = NULL) {
  rlang::abort(
    "step exception",
    class = c("sasonr_step_exception", "sasonr_error"),
    sas_line = .at[1] %||% NULL
  )
}

# One pass, no observation written before the failing statement.
step_runs_once <- function(step) {
  bad <- c(
    "set",
    "merge",
    "update",
    "modify",
    "infile",
    "input",
    "datalines",
    "cards",
    "output",
    "do",
    "link",
    "goto"
  )
  walk <- function(stmts) {
    for (s in stmts) {
      if (!is.list(s) || is.null(s$stmt)) {
        next
      }
      if (tolower(s$stmt) %in% bad) {
        return(FALSE)
      }
      # every nested statement: IF then/else, DO bodies, SELECT whens and otherwise
      if (!walk(stmt_children(s))) return(FALSE)
    }
    TRUE
  }
  walk(step$stmts)
}

engine_step_exception <- function(eng, step, tr, e) {
  if (!identical(step$type, "data") || !step_runs_once(step)) {
    abort_unsupported(
      "a step exception (crash) in a DATA step that may have written observations before it",
      e$sas_line %||% NULL
    )
  }
  # on_error = "abort": stop at the first ERROR, as for a stopped step
  if (!identical(eng$on_error, "sas")) {
    abort_runtime("an exception stopped the DATA step", e$sas_line %||% step$line)
  }
  eng$status <- "error"
  env_append_vec(eng, "errors", "An exception has been encountered.")
  if (is.null(eng$error_line)) {
    eng$error_line <- e$sas_line %||% NA_integer_
  }
  log_boundary(eng)
  log_emit(eng, id = "step.exception", task = "DATASTEP")
  if (isTRUE(eng$session$options$notes)) {
    log_emit(eng, id = "step.stopped")
  }
  for (nm in tr$outputs) {
    m <- tr$meta[[nm]]
    old <- stopped_output_exists(eng, nm)
    log_emit(
      eng,
      id = "ds.incomplete",
      name = toupper(nm),
      nobs = 0L,
      nvar = length(m$vars %||% character())
    )
    if (old) {
      log_emit(eng, id = "ds.not_replaced_stopped", name = toupper(nm))
      meta_restore_kept(eng, nm)
    } else {
      engine_empty_dataset(eng, nm, m, lib_ok = TRUE)
    }
  }
  # a new member of a permanent library is written with 0 observations
  lib_flush(eng)
  eng$meta_before <- NULL
  # Under SYNTAXCHECK (the batch default) a DATA step that creates a data set
  # and ends with an exception sets SYSERR and SYSCC to 20002, and
  # syntax-check mode starts at the next step: the "OBS=0" NOTE is written
  # after that step's lines (engine_exec_steps(), as after an ERROR in a
  # global statement).  Supported: a DATA step that creates a data set comes
  # next.  DATA _NULL_ and NOSYNTAXCHECK are not implemented: SYSERR and
  # SYSCC fail loud when referenced, and so does a later step after DATA
  # _NULL_.
  if (identical(eng$on_error, "sas")) {
    nosc <- isTRUE(eng$session$options$nosyntaxcheck)
    if (!nosc && !isTRUE(step$null) && length(tr$outputs)) {
      err_set_macro(eng, syserr = 20002, syscc = 20002)
    } else {
      mac_auto_unknown(
        eng$session$macro,
        c("syserr", "syscc"),
        "a DATA step that ended with an exception"
      )
    }
    if (!nosc) {
      eng$sc_pending <- TRUE
      eng$sc_pending_what <- if (!isTRUE(step$null) && length(tr$outputs)) {
        "exception"
      } else {
        "exception_null"
      }
    }
  }
  invisible()
}
