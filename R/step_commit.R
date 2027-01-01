# The write set of a step: what a step changes outside its own frame is
# applied once, when the engine keeps the run that made it.
#
# A DATA step may be run more than once before the engine keeps a result:
# the vectorised attempt, the runs of the search for the rows with a data
# error (rerun_rows.R), the row-by-row re-run.  A run that is discarded must
# leave nothing behind that a user can observe.  The step's effects are of
# three kinds:
#
#   - WORK members: a run that may be discarded writes them into a scratch
#     view of WORK (work_stage()); the engine copies the outputs of the run it
#     keeps into WORK.
#   - external files (FILE with PUT): sas_rt_file_write() queues the write in
#     the run-time state while the engine runs a step (`rt$file_pending`, a
#     list reset at the start of every run by engine_eval()); the engine
#     applies the queue of the run it keeps once the step has ended (after
#     step_finish() and lib_flush(); step_files_commit()) and drops the
#     others.  Outside a step (a script run by hand) the file is written at
#     once.  FILE PRINT output goes to the listing of the run's own frame
#     (`.lst`), which the engine reads only from the run it keeps.
#   - the session's metadata, sort information, unordered flags and _LAST_:
#     the engine sets them for the outputs before the step runs (the step's
#     code and its end read them).  The state before the step is kept
#     (step_undo_point()); when the step ends with a condition that the
#     engine does not handle as a stopped step (a fail-loud condition, or any
#     error under on_error = "abort"), the session goes back to it, the WORK
#     members the step wrote included (step_undo()).  A step stopped by an
#     ERROR under on_error = "sas" follows errors.R.
#
# Checking or translating a program (no execution) writes no file: ODS
# destinations stay virtual (engine_global()).
#
# Re-runs read the step's inputs as they were before the step: the WORK
# members (a staged run leaves WORK as it was) and the metadata the step was
# translated with (`meta_in` in engine_exec_steps()), not the metadata of its
# outputs.

# Apply the queued file writes of the run the engine keeps, in order, and end
# the queue.
step_files_commit <- function(rt) {
  q <- rt$file_pending
  rt$file_pending <- NULL
  for (w in q) {
    rt_file_write_now(w$path, w$lines, w$mod)
  }
  invisible()
}

# The state of the session a step changes before it runs (its outputs: their
# WORK members and metadata, the unordered flags, _LAST_).
step_undo_point <- function(session, outputs) {
  list(
    meta = session$meta,
    unordered = session$unordered,
    last = session$last,
    last_view = session$last_view,
    last_ods = session$last_ods,
    data = lapply(
      stats::setNames(outputs, outputs),
      function(nm) get0(nm, envir = session$work, inherits = FALSE)
    )
  )
}

# Put the session back to the state step_undo_point() kept (eng$step_undo)
# and drop the queued file writes.
step_undo <- function(eng) {
  u <- eng$step_undo
  eng$step_undo <- NULL
  eng$session$rt$file_pending <- NULL
  if (is.null(u)) {
    return(invisible())
  }
  s <- eng$session
  for (nm in names(u$data)) {
    if (is.null(u$data[[nm]])) {
      if (exists(nm, envir = s$work, inherits = FALSE)) rm(list = nm, envir = s$work)
    } else {
      assign(nm, u$data[[nm]], envir = s$work)
    }
  }
  s$meta <- u$meta
  s$unordered <- u$unordered
  if (!identical(s$last, u$last)) {
    s$last <- u$last
    mac_set_last(eng$mses, u$last)
  }
  s$last_view <- u$last_view
  s$last_ods <- u$last_ods
  # the DuckDB registrations of members the step replaced or created (a
  # registration names the version of the member it was made from)
  reg <- s$sql$reg
  if (!is.null(reg)) {
    for (nm in names(u$data)) {
      e <- reg[[nm]]
      if (!is.null(e) && !isTRUE(e$external)) {
        d <- u$data[[nm]]
        if (is.null(d) || !identical(e$addr, rlang::obj_address(d))) {
          sql_duck_forget(s, nm)
        }
      }
    }
  }
  invisible()
}
