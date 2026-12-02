# The subscriptions of the IDE layer to the session events (session.R,
# spec 13 section 8).  The engine emits the events; it never calls the IDE
# layer by name.  Subscribing is made when the package is loaded and again
# replaces the same subscriber (one per feature and event).

.onLoad <- function(libname, pkgname) {
  ide_hooks_subscribe()
  invisible()
}

ide_hooks_subscribe <- function() {
  # the results page (ide_results.R)
  session_hook("step_finished", "results_page", ide_results_on_event)
  session_hook("program_finished", "results_page", ide_results_on_event)
  session_hook("result_print", "results_page", ide_results_on_print)
  invisible()
}
