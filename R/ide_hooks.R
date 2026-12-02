# The subscriptions of the IDE layer to the session events (session.R,
# spec 13 section 8).  The engine emits the events; it never calls the IDE
# layer by name.  Subscribing is made when the package is loaded (zzz.R) and
# again replaces the same subscriber (one per feature and event).

ide_hooks_subscribe <- function() {
  # the results page (ide_results.R)
  hooks <- list(
    program_started = ide_results_on_start,
    step_finished = ide_results_on_step,
    program_finished = ide_results_on_finish,
    result_print = ide_results_on_print,
    session_closed = ide_results_on_close
  )
  for (event in names(hooks)) {
    session_hook(event, "results_page", ide_hooks_guard("results_page", hooks[[event]]))
  }
  # the markers and the links to the program (ide_diagnostics.R)
  hooks <- list(
    program_started = ide_diag_on_start,
    program_finished = ide_diag_on_finish,
    session_closed = ide_diag_on_close
  )
  for (event in names(hooks)) {
    session_hook(event, "markers", ide_hooks_guard("markers", hooks[[event]]))
  }
  # the session in the Connections pane (ide_connections.R)
  hooks <- list(
    session_opened = ide_conn_on_open,
    program_started = ide_conn_on_start,
    program_finished = ide_conn_on_finish,
    session_closed = ide_conn_on_close
  )
  for (event in names(hooks)) {
    session_hook(event, "connections", ide_hooks_guard("connections", hooks[[event]]))
  }
  # the log tab (ide_logtab.R)
  hooks <- list(
    program_started = ide_logtab_on_start,
    program_finished = ide_logtab_on_finish,
    session_closed = ide_logtab_on_close
  )
  for (event in names(hooks)) {
    session_hook(event, "log_tab", ide_hooks_guard("log_tab", hooks[[event]]))
  }
  # a filter: its handler returns the printed lines (unchanged on a failure)
  session_hook("log_print", "hyperlinks", ide_hooks_filter_guard("hyperlinks", ide_diag_on_print))
  invisible()
}

# A subscriber of feature `feature` that never breaks a run: an R error in
# `fun` gives one warning per feature (ide_warn_once()) and the answer FALSE.
# Only a stop of a submission before it runs ("sasonr_hook_stop") passes.
ide_hooks_guard <- function(feature, fun) {
  force(fun)
  function(...) {
    tryCatch(
      fun(...),
      error = function(e) {
        if (inherits(e, "sasonr_hook_stop")) {
          stop(e)
        }
        ide_hooks_warn(feature, e)
        FALSE
      }
    )
  }
}

# A filter subscriber of feature `feature` (session_filter()): an R error in
# `fun` gives the warning of ide_hooks_guard() and the value unchanged.
ide_hooks_filter_guard <- function(feature, fun) {
  force(fun)
  function(value, ...) {
    tryCatch(fun(value, ...), error = function(e) {
      ide_hooks_warn(feature, e)
      value
    })
  }
}

# One warning per feature and R session; an invalid setting (class
# "sasonr_ide_option") is warned about once, whichever feature reads it.
ide_hooks_warn <- function(feature, e) {
  key <- if (inherits(e, "sasonr_ide_option")) conditionMessage(e) else feature
  ide_warn_once(feature, conditionMessage(e), key)
}
