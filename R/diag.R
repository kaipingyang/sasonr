# Run-time diagnostics: _ERROR_, data-error NOTEs and the PDV dump.
#
# Run-time helpers flag data errors through the run-time diagnostic state of
# the active session (`rt_diag()`, session.R): invalid function arguments,
# division by zero, overflow, invalid data.
# L3 code copies the flag into `_ERROR_` after each statement that can raise
# one (sas_rt_err_sync) and writes the SAS-style PDV dump at the end of the
# iteration (sas_rt_iter_dump). Vectorised (L1/L2) code only needs to know that
# an error happened at all: the engine then re-runs the step as L3.
#
# Fields of the run-time state (`SasSession$rt`): prx (PRXPARSE ids, numbered per step) and
# prx_cache, per submission: on_warn, on_error, on_note (log callbacks of
# the engine); per step evaluation (rt_reset()): err, stop_step, notes,
# places (mv.generated, math.failed: log_place()), mv_rerun, reads, proc_notes, flow_note.  The format catalog, filerefs
# and the LINESIZE/NOTES options are separate session components.

rt_reset <- function(rt = rt_diag()) {
  rt$err <- FALSE
  rt$stop_step <- FALSE
  rt$allow_partial_stop <- FALSE
  rt$notes <- character()
  # the step wrote the last PDV dump allowed by ERRORS= (sas_rt_iter_dump())
  rt$errors_full <- FALSE
  log_places_reset(rt)
  rt$mv_rerun <- FALSE
  # the iterations of the step's one reader (rerun_rows.R; `rt$row_keep`, the
  # rows the engine runs again, is set around a run and not reset here)
  rt$row_n <- NULL
  rt$reads <- list()
  # the translation facts of the step's reads (engine_eval(); notes.R,
  # rt_read_open()) and the reads of each data set so far
  rt$read_static <- NULL
  rt$read_seen <- list()
  rt$read_last <- NULL
  # buffer WARNINGs written per CAT function call (cat_overflow_log())
  rt$cat_warn <- list()
  # a MERGE with repeats of BY values in more than one data set (log NOTE)
  rt$merge_repeats <- FALSE
  # a STOP statement ran in the step (the MERGE NOTE above is then not written)
  rt$stop_stmt <- FALSE
  # an iteration read nothing and the step stopped (looping NOTE)
  rt$looping <- FALSE
  rt$proc_notes <- character()
  rt$flow_note <- FALSE
  # the lines a FILE PRINT step wrote (sas_rt_print_file()), or NULL
  rt$print_n <- NULL
  # a procedure that read an empty data set and wrote nothing (the "No
  # observations in data set" NOTE, as PROC PRINT)
  rt$no_obs_note <- FALSE
  # ODS OUTPUT requests of the step and the NOTEs of the data sets written (ods_output.R)
  rt$ods_output <- list()
  rt$ods_notes <- list()
  rt$trace_lines <- NULL
  rt$ods_missing <- character()
  invisible()
}

#' Record the number of lines FILE PRINT wrote
#'
#' The callback [sas_rt_print_file()] uses for the line count; generated code
#' passes this function.
#' @param n The number of lines written to file PRINT.
#' @export
#' @keywords internal
sas_rt_print_n <- function(n) {
  rt <- rt_diag()
  rt$print_n <- n
  invisible(n)
}

# The engine's implementation of the diagnostics sink of the function layer
# (fn_sink.R): the records go to the run-time state of the bound session
# (rt_diag()) and its log places.  Installed by sas_rt_active() (session.R)
# while a session is bound.
fn_sink_engine <- function() {
  list(
    engine = function() TRUE,
    error = rt_error,
    event = fn_sink_event_engine,
    place = log_place,
    place_check = log_place_check,
    mv_count = sas_mv_count,
    mv_count1 = mv_count1,
    mv_rerun = function() {
      rt <- .active$rt
      if (!is.null(rt)) {
        rt$mv_rerun <- TRUE
      }
      invisible()
    },
    approx = log_approx_add,
    # (also while the engine searches for the rows with a data error:
    # rerun_rows.R)
    errors_full = function() {
      rt <- rt_diag()
      isTRUE(rt$errors_full) || isTRUE(rt$row_probe)
    },
    state = rt_diag,
    state_new = new_rt_state,
    bind = function(st) {
      old <- .active$rt
      .active$rt <- st
      invisible(old)
    },
    mark = function() {
      list(rt = fn_dd_state(.active$rt), ct = fn_dd_state(.active$ct))
    },
    rewind = function(mark) {
      fn_dd_restore(.active$rt, mark$rt)
      fn_dd_restore(.active$ct, mark$ct)
      invisible()
    },
    places = log_places_get,
    map_unique = fn_dd_map
  )
}

# Flag a data error; `note` (if any) is queued for the log.
rt_error <- function(note = NULL, set_error = TRUE) {
  rt <- rt_diag()
  if (set_error) {
    rt$err <- TRUE
  }
  if (!is.null(note) && length(rt$notes) < 1000L) {
    rt$notes <- c(rt$notes, note)
  }
  invisible()
}

# Record one structured function-layer event in the engine's log buffer.  The
# event owns the limit and the `_ERROR_` decision; the log text is the table
# body with its severity prefix, wrapped when the table asks for it.
fn_sink_event_engine <- function(id, at = NULL, ...) {
  rec <- fn_message_record(id, at, list(...))
  fn_message_require_at(rec)
  rt <- rt_diag()
  sets_error <- isTRUE(rec$info$sets_error)
  if (sets_error) {
    rt$err <- TRUE
  }
  if (.fn_sink$errors_full() || length(rt$notes) >= 1000L) {
    return(invisible(FALSE))
  }
  line <- paste0(rec$info$severity, ": ", fn_message_body(rec))
  if (!is.na(rec$info$wrap_indent)) {
    line <- log_wrap(line, indent = rec$info$wrap_indent, ls = rt_linesize())
  }
  rt_error(line, set_error = FALSE)
  invisible(TRUE)
}

#' Value of a WHERE condition
#'
#' sasonr evaluates a WHERE condition without data-error NOTEs (missing values
#' generated, invalid arguments of functions and of `**`, invalid numeric
#' data, mathematical operations that could not be performed) and without
#' setting `_ERROR_`: those records of the evaluation are dropped.  An ERROR
#' message of a function and a division by zero in the condition are not
#' supported.
#' @export
#' @keywords internal
sas_rt_where_cond <- function(x) {
  # the SAS truth of the condition (sas_true()): a logical without NA
  e <- substitute(x)
  rt <- rt_diag()
  saved <- list(
    err = rt$err,
    notes = rt$notes,
    places = log_places_save(rt),
    mv_rerun = rt$mv_rerun
  )
  # the function layer can tell that the values it computes are evaluated
  # as part of a WHERE condition (the median/percentile interpolation
  # overflow fails loud here, but is an invalid argument in a DATA step)
  old_where <- .fn_state$where
  .fn_state$where <- TRUE
  on.exit(.fn_state$where <- old_where, add = TRUE)
  x <- truth(x, e)
  n0 <- length(saved$notes)
  added <- if (length(rt$notes) > n0) rt$notes[(n0 + 1L):length(rt$notes)] else character()
  if (any(startsWith(added, "ERROR"))) {
    abort_unsupported(paste0(
      "an ERROR of a function in a WHERE condition (",
      sub("^ERROR: ", "", added[startsWith(added, "ERROR")][1]),
      ")"
    ))
  }
  if (any(startsWith(added, "NOTE: Division by zero detected"))) {
    abort_unsupported("a division by zero in a WHERE condition")
  }
  cat_warn <- grepl("^WARNING: In a call to the CAT", added)
  rt$notes <- c(saved$notes, added[cat_warn])
  log_places_restore(rt, saved$places)
  rt$mv_rerun <- saved$mv_rerun
  rt$err <- saved$err
  # the observations read (notes.R, rt_read_open()); a constant condition is
  # one value for all rows
  k <- length(rt$reads)
  if (k > 0L) {
    n0 <- rt$reads[[k]]$n
    keep <- !is.na(x) & x
    if (length(keep) == 1L && n0 != 1L) {
      keep <- rep(keep, n0)
    }
    rt_read_count(rt, sum(keep))
    if (identical(rt$read_last, "where")) {
      rt$read_last <- NULL
      rt$row_n <- sum(keep)
      if (!is.null(rt$row_keep)) {
        x <- keep & cumsum(keep) %in% rt$row_keep
      }
    }
  }
  x
}

#' Copy a pending data error into `_ERROR_` (and its NOTEs into the log)
#'
#' Called from generated L3 code after statements that can raise data errors
#' (and at the end of each iteration, sas_rt_iter_end()). `pdv`: the program
#' data vector (an environment, changed in place; a list is returned
#' changed); `env`: the frame of the step (its log buffer and state).
#' @export
#' @keywords internal
sas_rt_err_sync <- function(pdv, env = parent.frame()) {
  rt <- rt_diag()
  if (!rt$err && length(rt$notes) == 0) {
    return(invisible(pdv))
  }
  if (length(rt$notes) > 0) {
    notes <- rt$notes
    rt$notes <- character()
    if (rt$err && errors_limit_reached(env)) {
      # ERRORS=20 was reached in an earlier iteration: the data-error NOTEs of
      # later iterations are not written
      if (!all(startsWith(notes, "NOTE:"))) {
        abort_unsupported("a data-error WARNING or ERROR after the ERRORS= limit was reached")
      }
      notes <- character()
    }
    # NONOTES leaves out the NOTEs, not the ERRORs and WARNINGs
    log_buffer_add(env, if (rt_notes_on()) notes else notes[!startsWith(notes, "NOTE")])
  }
  if (rt$err) {
    pdv[["_error_"]] <- 1
  }
  rt$err <- FALSE
  pdv
}

#' Prepare the PDV dump of a step
#' @param vars PDV variable names in order; `names` their display names;
#'   `fmts` named list of formats.
#' @export
#' @keywords internal
sas_rt_dump_spec <- function(vars, names, fmts = list()) {
  d <- new.env(parent = emptyenv())
  d$vars <- vars
  d$names <- names
  d$fmts <- fmts
  d$count <- 0L
  rt <- rt_diag()
  rt$errors_full <- FALSE
  d
}

dump_value <- function(v, fmt) {
  if (is.character(v)) {
    out <- strip_both(if (is.null(fmt)) v else sas_fmt_apply(v, fmt))
    return(ifelse(nzchar(out), out, " "))
  }
  trimws(sas_fmt_apply(v, fmt))
}

#' The lines of PUT _ALL_: every variable of the PDV as `name=value`, then
#' `_ERROR_` and `_N_`, as in the error dump
#' @export
#' @keywords internal
sas_rt_put_all <- function(pdv, st) {
  spec <- st$dump
  vals <- vapply(
    seq_along(spec$vars),
    function(k) {
      v <- spec$vars[k]
      paste0(spec$names[k], "=", dump_value(pdv[[v]], spec$fmts[[v]]))
    },
    ""
  )
  items <- c(
    vals,
    paste0("_ERROR_=", dump_value(pdv[["_error_"]], NULL)),
    paste0("_N_=", dump_value(pdv[["_n_"]], NULL))
  )
  dump_wrap(items, rt_linesize())
}

# The ERRORS= option (only the default, 20, is implemented: proc.R): the
# number of iterations with _ERROR_ set whose NOTEs and PDV dump are written.
errors_limit <- 20L

# Has the step written the last PDV dump allowed by ERRORS=?  `env` is the
# frame of the generated row-by-row code (its state `.st` holds the dump spec).
errors_limit_reached <- function(env) {
  st <- get0(".st", envir = env)
  spec <- if (is.environment(st)) st$dump
  is.environment(spec) && !is.null(spec$count) && spec$count >= errors_limit
}

#' End-of-iteration PDV dump when `_ERROR_` is set
#'
#' Returns the log lines: the input buffer (with the RULE line the first time
#' in a step) when an INPUT record is current, then
#' `var=value ... _ERROR_=1 _N_=n`. At most 20 dumps per step (ERRORS=20).
#' @export
#' @keywords internal
sas_rt_iter_dump <- function(pdv, spec, inf = NULL) {
  # the state of a row-by-row step holds its dump spec
  if (is.environment(spec) && !is.null(spec$dump)) {
    spec <- spec$dump
  }
  err <- pdv[["_error_"]]
  if (is.null(err) || !sas_true(err)) {
    return(character())
  }
  spec$count <- spec$count + 1L
  if (spec$count > errors_limit) {
    return(character())
  }
  out <- character()
  if (spec$count == errors_limit) {
    # later invalid-argument NOTEs are discarded: note_invalid_arg() no
    # longer builds them
    rt <- rt_diag()
    rt$errors_full <- TRUE
    # the last dump: the WARNING comes before the input buffer and the dump
    out <- c(
      msg = "WARNING: Limit set by ERRORS= option reached.  Further errors of this type will not be printed."
    )
  }
  if (!is.null(inf)) {
    out <- c(out, input_buffer_lines(inf))
  }
  vals <- vapply(
    seq_along(spec$vars),
    function(k) {
      v <- spec$vars[k]
      paste0(spec$names[k], "=", dump_value(pdv[[v]], spec$fmts[[v]]))
    },
    ""
  )
  items <- c(
    vals,
    paste0("_ERROR_=", dump_value(err, NULL)),
    paste0("_N_=", dump_value(pdv[["_n_"]], NULL))
  )
  c(out, dump_wrap(items, rt_linesize()))
}

# Pack `var=value` items into log lines of at most `ls` columns.  An item that
# is itself wider than the line is cut at the line size and ends the dump.
dump_wrap <- function(items, ls) {
  lines <- character()
  cur <- ""
  for (it in items) {
    if (nzchar(cur) && nchar(cur) + 1L + nchar(it) > ls) {
      lines <- c(lines, cur)
      cur <- ""
    }
    if (nchar(it) > ls) {
      # an item wider than the line continues on the next lines, cut every `ls` columns
      if (nzchar(cur)) {
        lines <- c(lines, cur)
      }
      starts <- seq(1L, nchar(it), by = ls)
      chunks <- substring(it, starts, pmin(starts + ls - 1L, nchar(it)))
      lines <- c(lines, chunks[-length(chunks)])
      cur <- chunks[length(chunks)]
      next
    }
    cur <- if (nzchar(cur)) paste(cur, it) else it
  }
  c(lines, cur)
}
