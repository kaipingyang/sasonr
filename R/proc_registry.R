# PROC registry and driver.
#
# One entry per procedure that runs on the ODS pipeline:
#   compute(df, spec, settings)  returns list(tables = <sasonr_ods_table>...,
#                     data = <named list of OUT= data sets>, events = <log
#                     lines>, and optionally macro, reads_reset, freq_lines:
#                     see proc_result.R); `settings` is a sas_settings() value
#   listing(tables, settings)  the listing of the tables (default:
#                     render_listing_tables() with the templates)
#   templates         listing template of each table (render_listing())
# Aliases map to their entry (SUMMARY runs the MEANS entry).  Procedures not
# in the registry keep their own run-time helper.

proc_registry <- list(
  # PROC COMPARE: the listing is rendered from the computed comparison
  compare = list(compute = function(df, spec, settings) compare_compute(df, spec, settings),
                 templates = c(CompareDatasets = "compare.datasets"),
                 listing = function(tables, settings) compare_render(tables[[1L]], settings$linesize)),
  means = list(compute = function(d, spec, settings) means_compute(d, spec), templates = c(Summary = "base.summary"),
               ods_output = function(tables, spec, line) means_ods_output(tables, spec, line)),
  # no procedure title line; the tables of a step are written page by page
  tabulate = list(compute = function(d, spec, settings) tab_compute_out(d, spec, settings), templates = c(Table = "base.tabulate"),
                  proctitle = FALSE,
                  listing = function(tables, settings) tab_listing_tables(tables, settings$linesize),
                  ods_output = function(tables, spec, line) tab_output_data(tables, spec, line)),
  # the procedure title is part of the listing of the tables (freq_listing_tables())
  freq = list(compute = function(d, spec, settings) freq_compute(d, spec), templates = c(Freq = "base.freq.lines"),
              listing = function(tables, settings) freq_listing_tables(tables, settings$center)),
  # NOPRINT with OUTPUT OUT= only (block U1): no listing
  # printed output: the lines of proc_univariate_print.R (with their centring units)
  univariate = list(compute = function(d, spec, settings) univ_compute(d, spec, settings$linesize), templates = character(),
                    proctitle = FALSE, listing = function(tables, settings) do.call(lst_c, lapply(tables, function(t) attr(t, "lines", exact = TRUE)))),
  # one table per page (BY group); no procedure title
  print = list(compute = function(d, spec, settings) print_compute(d, spec), templates = c(Print = "base.print"),
               proctitle = FALSE, listing = function(tables, settings) print_listing_tables(tables, settings$linesize))
)
proc_registry_alias <- c(summary = "means")

proc_registry_entry <- function(name) {
  name <- tolower(name)
  key <- if (name %in% names(proc_registry_alias)) proc_registry_alias[[name]] else name
  e <- proc_registry[[key]]
  if (is.null(e)) rlang::abort(paste0("PROC ", toupper(name), " is not in the PROC registry"), class = "sasonr_internal_error")
  e
}

#' Run a procedure of the PROC registry
#'
#' The step form of a registry procedure: runs the procedure on the input
#' data with the settings of the session (a snapshot, `sas_settings()`),
#' then merges the step diagnostics of the result into the session (the
#' messages, the ODS OUTPUT NOTEs, the macro variables). The translated code
#' merges the rest: the data sets go to WORK through `sas_rt_store()`, the
#' listing and the tables to the session's destinations.
#' @param name The procedure name as written (`"means"`, `"summary"`).
#' @param df Input data (after WHERE).
#' @param spec Specification built by the translator.
#' @param settings The settings of the step (`.settings` in the translated
#'   code: the snapshot of the session when the step starts).
#' @return The result of the procedure (a `sasonr_proc_result`).
#' @export
#' @keywords internal
sas_rt_proc <- function(name, df, spec, settings) {
  res <- proc_compute(name, df, spec, settings)
  proc_merge_session(res)
  res
}

# The procedure form of a registry procedure (pure): input data, the spec
# and the settings in, the result object out.  It reads no session: the
# listing width, CENTER and the ODS OUTPUT requests come from `settings`, the
# user formats from `settings$formats` (installed for the format engine by
# with_fmt_catalog()).
proc_compute <- function(name, df, spec, settings) {
  if (!inherits(settings, "sasonr_settings")) {
    rlang::abort("`settings` must be a sasonr_settings object.", class = "sasonr_internal_error")
  }
  with_fmt_catalog(settings$formats, proc_compute_in(name, df, spec, settings))
}

# The computation of a registry entry alone (no ODS OUTPUT, no listing), for
# the data-level functions (data_api.R): the raw result of its compute().
proc_compute_core <- function(name, df, spec, settings) {
  with_fmt_catalog(settings$formats, proc_registry_entry(name)$compute(df, spec, settings))
}

proc_compute_in <- function(name, df, spec, settings) {
  e <- proc_registry_entry(name)
  res <- e$compute(df, spec, settings)
  diag <- proc_result_diag(reads_reset = isTRUE(res$reads_reset), freq_lines = isTRUE(res$freq_lines))
  reqs <- settings$ods_output
  # PROC PRINT: the engine writes the WARNING of a pending request (run.R)
  if (length(reqs) > 0 && !tolower(name) %in% c("print", "freq")) {
    # ODS OUTPUT data sets (ods_output.R): PROC MEANS and PROC TABULATE
    if (is.null(e$ods_output) || !tolower(name) %in% c("means", "tabulate")) {
      abort_unsupported(paste0("ODS OUTPUT in a PROC ", toupper(name), " step"), spec$line)
    }
    ods <- ods_output_write(res$tables, spec, reqs, e$ods_output, name)
    diag$ods_notes <- ods$notes
    diag$ods_missing <- ods$missing
    clash <- intersect(names(ods$data), names(res$data))
    if (length(clash) > 0) abort_unsupported(paste0("an ODS OUTPUT data set that is also an OUTPUT data set (WORK.", toupper(clash[1]), ")"), spec$line)
    res$data <- c(ods$data, res$data)
  }
  listing <- if (is.null(e$listing)) {
    render_listing_tables(res$tables, paste0("The ", toupper(name), " Procedure"), settings$linesize)
  } else {
    e$listing(res$tables, settings)
  }
  validate_sasonr_proc_result(new_sasonr_proc_result(
    tables = res$tables, out = res$data, listing = listing, messages = res$events %||% character(),
    macro = res$macro %||% list(), pages = attr(listing, "pages", exact = TRUE),
    groups = attr(listing, "groups", exact = TRUE), diag = diag
  ))
}

# The session merge of a procedure result that the translated code does not
# do itself: the step diagnostics (the messages and the ODS OUTPUT NOTEs and
# WARNING go to the log at the end of the step, log.R) and the automatic macro
# variables.
proc_merge_session <- function(res) {
  rt <- rt_diag()
  if (length(res$messages) > 0) rt$proc_notes <- c(rt$proc_notes, res$messages)
  d <- res$diag
  if (isTRUE(d$reads_reset)) rt$reads <- list()
  if (isTRUE(d$freq_lines)) rt$freq_lines <- TRUE
  if (length(d$ods_notes)) rt$ods_notes <- c(rt$ods_notes, d$ods_notes)
  if (length(d$ods_missing)) rt$ods_missing <- c(rt$ods_missing, d$ods_missing)
  if (length(res$macro)) {
    ses <- sas_rt_active()
    for (nm in names(res$macro)) {
      m <- res$macro[[nm]]
      assign(nm, m$value, envir = ses$macro$globals)
      # an unknown value fails loud when it is read, not silently wrong
      if (!is.null(m$unknown)) mac_auto_unknown(ses$macro, nm, m$unknown) else ses$macro$auto_unknown[[nm]] <- NULL
    }
  }
  invisible(res)
}

# Listing renderers ---------------------------------------------------------------

listing_templates <- list(
  base.summary = function(tb, ls, ps) listing_base_summary(tb, ls),
  base.tabulate = function(tb, ls, ps) tab_listing_tables(list(tb), ls),
  base.print = function(tb, ls, ps) listing_base_print(tb, ls),
  compare.datasets = function(tb, ls, ps) compare_render(tb, ls, ps),
  compare.empty = function(tb, ls, ps) character()
)

#' @noRd
render_listing <- function(table, ls, ps = NULL) {
  f <- listing_templates[[attr(table, "template", exact = TRUE)]]
  if (is.null(f)) {
    rlang::abort(paste0("No listing template ", attr(table, "template", exact = TRUE)), class = "sasonr_internal_error")
  }
  f(table, ls, ps)
}

# The listing of one step: the byline before the first table of each BY
# group, the procedure title before the first table, then each table.
render_listing_tables <- function(tables, title, ls, ps = NULL) {
  out <- character()
  titled <- FALSE
  group <- NULL
  for (tb in tables) {
    by <- attr(tb, "by", exact = TRUE)
    if (!is.null(by) && !identical(by$group, group)) {
      out <- lst_c(out, lst_by_block("", by$text))
      group <- by$group
    }
    if (!titled) {
      out <- lst_c(out, lst_lines(c(title, "")))
      titled <- TRUE
    }
    out <- lst_c(out, render_listing(tb, ls, ps))
  }
  out
}
