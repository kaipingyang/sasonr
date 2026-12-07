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
  rt$notes <- character()
  # the step wrote the last PDV dump allowed by ERRORS= (sas_rt_iter_dump())
  rt$errors_full <- FALSE
  log_places_reset(rt)
  rt$mv_rerun <- FALSE
  rt$reads <- list()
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

# Flag a data error; `note` (if any) is queued for the log.
rt_error <- function(note = NULL) {
  rt <- rt_diag()
  rt$err <- TRUE
  if (!is.null(note) && length(rt$notes) < 1000L) {
    rt$notes <- c(rt$notes, note)
  }
  invisible()
}

at_text <- function(.at) {
  if (is.null(.at) || length(.at) < 2 || anyNA(.at)) {
    return("")
  }
  log_place_check(.at)
  sprintf(" at line %d column %d", as.integer(.at[1]), as.integer(.at[2]))
}

arg_ord <- c("first", "second", "third", "fourth", "fifth")

# A character argument in an invalid-argument NOTE: at most 12 characters are
# shown ("'abababababab'[12 of 200 characters shown]").  Vectorised.
note_chr <- function(v, trim = TRUE) {
  t <- if (trim) chr_rtrim(v) else v
  out <- paste0("'", ifelse(nzchar(t), gsub("'", "''", t, fixed = TRUE), " "), "'")
  long <- which(nchar(t) > 12)
  if (length(long)) {
    out[long] <- sprintf(
      "'%s'[12 of %d characters shown]",
      substr(t[long], 1L, 12L),
      nchar(v[long])
    )
  }
  out
}

# The invalid-argument NOTEs of several calls at once, in row order, as
# note_invalid_arg() writes them one call at a time: `argn` per call 0 (the
# NOTE "Invalid argument to function F(...)") or the number of the invalid
# argument (the numbered NOTE); `cols`: the argument values, one vector per
# argument and one element per call.  Each call counts as a place where a
# mathematical operation could not be performed and sets `_ERROR_`;
# rt_error() keeps at most 1000 NOTEs.
note_invalid_rows <- function(fname, argn, .at, cols) {
  k <- length(argn)
  if (!k) {
    return(invisible())
  }
  vals <- lapply(cols, function(v) {
    # each distinct value written once
    if (is.character(v)) {
      fn_dd_map(v, note_chr)
    } else {
      fn_dd_map(v, function(u) trimws(sas_fmt_best(u, 12L)))
    }
  })
  at <- at_text(.at)
  call <- paste0(toupper(fname), "(", do.call(paste, c(vals, sep = ",")), ")")
  log_place("math.failed", at = .at, n = k)
  rt <- rt_diag()
  rt$err <- TRUE
  room <- max(0L, 1000L - length(rt$notes))
  if (room > 0L) {
    s <- seq_len(min(k, room))
    rt$notes <- c(
      rt$notes,
      ifelse(
        argn[s] == 0L,
        sprintf("NOTE: Invalid argument to function %s%s.", call[s], at),
        sprintf("NOTE: Argument %d to function %s%s is invalid.", argn[s], call[s], at)
      )
    )
  }
  invisible()
}

# `args`/`bad`: the argument values and the failing elements; the NOTE shows
# the arguments of the failing call, e.g. "Invalid argument to function LOG(-1)".
note_invalid_arg <- function(
  fname,
  argn = NULL,
  .at = NULL,
  args = NULL,
  bad = NULL,
  numbered = FALSE,
  math = TRUE,
  trim = TRUE
) {
  if (isTRUE(rt_diag()$errors_full)) {
    # the ERRORS= limit was reached: the NOTE would be discarded
    # (sas_rt_err_sync()), so only the place is counted and the error flagged
    if (math && (numbered || !is.null(args))) {
      log_place("math.failed", at = .at, n = sum(bad %||% TRUE))
    }
    return(rt_error())
  }
  if (numbered) {
    # "NOTE: Argument 2 to function SCAN('a b c',0) at line 3 column 7 is invalid."
    i <- if (is.null(bad)) 1L else which(bad)[1]
    vals <- vapply(
      args,
      function(a) {
        v <- a[min(i, length(a))]
        if (is.character(v)) note_chr(v, trim) else trimws(sas_fmt_best(v, 12L))
      },
      ""
    )
    if (math) {
      log_place("math.failed", at = .at, n = sum(bad %||% TRUE))
    }
    return(rt_error(sprintf(
      "NOTE: Argument %d to function %s(%s)%s is invalid.",
      argn,
      toupper(fname),
      paste(vals, collapse = ","),
      at_text(.at)
    )))
  }
  what <- if (is.null(argn)) "argument" else paste(arg_ord[argn], "argument")
  call <- toupper(fname)
  if (!is.null(args)) {
    i <- if (is.null(bad)) 1L else which(bad)[1]
    vals <- vapply(
      args,
      function(a) {
        v <- a[min(i, length(a))]
        if (is.null(v) || length(v) == 0) {
          ""
        } else if (is.character(v)) {
          note_chr(v, trim)
        } else {
          trimws(sas_fmt_best(v, 12L))
        }
      },
      ""
    )
    call <- paste0(call, "(", paste(vals, collapse = ","), ")")
    # the failed call also counts as a place where a mathematical operation
    # could not be performed (summary NOTE at the end of the step)
    if (math) log_place("math.failed", at = .at, n = sum(bad %||% TRUE))
  }
  rt_error(sprintf("NOTE: Invalid %s to function %s%s.", what, call, at_text(.at)))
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
  rt <- rt_diag()
  saved <- list(
    err = rt$err,
    notes = rt$notes,
    places = log_places_save(rt),
    mv_rerun = rt$mv_rerun
  )
  force(x)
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
  rt$notes <- saved$notes
  log_places_restore(rt, saved$places)
  rt$mv_rerun <- saved$mv_rerun
  rt$err <- saved$err
  x
}

# Overflow and similar: counted per place, reported at the end of the step.
note_math <- function(.at = NULL, n = 1L) {
  rt <- rt_diag()
  rt$err <- TRUE
  log_place("math.failed", at = .at, n = n)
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
    out <- strip_both(if (is.null(fmt)) v else sas_format(v, fmt))
    return(ifelse(nzchar(out), out, " "))
  }
  trimws(sas_format(v, fmt))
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
