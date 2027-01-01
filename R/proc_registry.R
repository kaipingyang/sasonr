# PROC registry and driver.
#
# One entry per procedure that runs on the ODS pipeline:
#   compute(df, spec, settings)  returns list(tables = <sasonr_ods_table>...,
#                     data = <named list of OUT= data sets>, events = <log
#                     lines>, and optionally macro, reads_reset, freq_lines:
#                     see proc_result.R; listing: the listing of a procedure
#                     without ODS tables); `settings` is a sas_settings() value
#   listing(tables, settings)  the listing of the tables (default:
#                     render_listing_tables() with the templates)
#   templates         listing template of each table (render_listing())
#   ods_output        optional: function(tables, spec, line) that builds the
#                     ODS OUTPUT data set (list(data, meta)) of the tables of
#                     one name (ods_output.R): the data sets of `ODS OUTPUT`
#                     and of `res@ods` (proc_ods_data())
#   ods_match_all     optional: function(tables, spec, line) that accepts the
#                     MATCH_ALL form (one data set per output object) of
#                     several tables of one name or fails loud; without it
#                     that form fails loud
#   titles            optional: function(titles, r) that places the TITLE
#                     lines in the listing `r$listing` (proc_listing_titles();
#                     default: once above it)
#   form              the procedure form (spec 12), for a procedure that has
#                     one: list(step_spec = function(step, meta, last),
#                     outputs = function(spec)).  `step_spec` builds the
#                     computation from the step IR, shared by the translator
#                     and the procedure form, returning list(spec, inp,
#                     warnings) (`inp`: the reading of the main input,
#                     proc_input(), whose argument is the first `ds_in` role;
#                     optionally `reads`, the readings of further inputs by
#                     role, given to the computation as `spec$inputs`;
#                     `read = FALSE`: the step reads no observations, the
#                     computation gets NULL: PROC PRINT without variables
#                     to print);
#                     `outputs` gives the output data sets the translation
#                     knows: list(names, meta, warnings); optional
#                     `run_warnings = TRUE`: the WARNINGs of `step_spec` are
#                     written when the step runs (else at compile time);
#                     optional `member = TRUE`: the procedure describes its
#                     input member (CONTENTS), so the snapshot of a step
#                     gives it the member's own metadata (proc_form_input()).
#                     The translation is
#                     translate_proc_form() (it reads the input and computes:
#                     `.r <- sas_rt_proc(...)`, `merge = TRUE`); the listing
#                     of the result starts with the TITLE lines of the
#                     settings (proc_listing_titles()), and the step layer
#                     merges the result into the session (step_finish(),
#                     step_layer.R).  Its API entry (proc_api_spec) gives
#                     `options_fn`, `options_of` and the data set arguments
#                     `ds` / `ds_in`.
# Aliases map to their entry (SUMMARY runs the MEANS entry).  Procedures not
# in the registry keep their own run-time helper.

proc_registry <- list(
  # PROC COMPARE: the listing is rendered from the computed comparison
  compare = list(
    compute = function(df, spec, settings) compare_compute(df, spec, settings),
    form = list(
      step_spec = function(step, meta, last) compare_step_spec(step, meta, last),
      outputs = function(spec) compare_form_outputs(spec)
    ),
    templates = c(CompareDatasets = "compare.datasets"),
    listing = function(tables, settings) compare_render(tables[[1L]], settings@linesize)
  ),
  means = list(
    compute = function(d, spec, settings) proc_execute(means_ir_of(spec), d),
    templates = c(Summary = "base.summary"),
    ods_output = function(tables, spec, line) means_ods_output(tables, spec, line),
    ods_match_all = function(tables, spec, line) means_ods_match_all(tables, spec, line),
    # two empty lines between the tables of two TYPES within a BY group (one
    # ends each table)
    table_gap = "",
    form = list(
      step_spec = function(step, meta, last) means_step_spec(step, meta, last),
      outputs = function(spec) means_form_outputs(spec)
    )
  ),
  # no procedure title line; the tables of a step are written page by page
  tabulate = list(
    compute = function(d, spec, settings) tab_compute_out(d, spec, settings),
    templates = c(Table = "base.tabulate"),
    proctitle = FALSE,
    titles = function(titles, r) tab_listing_titles(titles, r),
    listing = function(tables, settings) tab_listing_tables(tables, settings@linesize),
    ods_output = function(tables, spec, line) tab_output_data(tables, spec, line),
    form = list(
      step_spec = function(step, meta, last) tab_step_spec(step, meta, last),
      outputs = function(spec) tab_form_outputs(spec),
      run_warnings = TRUE
    )
  ),
  # the procedure title is part of the listing of the tables (freq_listing_tables())
  freq = list(
    compute = function(d, spec, settings) proc_execute(freq_ir_of(spec), d),
    templates = c(
      OneWayFreqs = "base.freq.oneway",
      CrossTabFreqs = "base.freq.crosstab",
      ChiSq = "base.freq.chisq"
    ),
    ods_output = function(tables, spec, line) freq_ods_output(tables, spec, line),
    listing = function(tables, settings) freq_listing_tables(tables, settings@center),
    form = list(
      step_spec = function(step, meta, last) freq_step_spec(step, meta, last),
      outputs = function(spec) freq_form_outputs(spec)
    )
  ),
  # NOPRINT with OUTPUT OUT= only (block U1): no listing
  # printed output: the lines of proc_univariate_print.R (with their centring units)
  univariate = list(
    compute = function(d, spec, settings) univ_compute(d, spec, settings@linesize),
    templates = character(),
    proctitle = FALSE,
    titles = function(titles, r) univ_listing_titles(titles, r$tables),
    listing = function(tables, settings) {
      do.call(lst_c, lapply(tables, function(t) ods_table_get(t, "lines")))
    },
    form = list(
      step_spec = function(step, meta, last) univ_step_spec(step, meta, last),
      outputs = function(spec) univ_form_outputs(spec)
    )
  ),
  # no ODS tables: the listing comes with the computation (`listing` of its
  # result); the procedure form describes the member itself, so the snapshot
  # of a step carries its data set label, type and sort information (`member`)
  contents = list(
    compute = function(d, spec, settings) contents_compute(d, spec, settings),
    templates = character(),
    form = list(
      step_spec = function(step, meta, last) contents_step_spec(step, meta, last),
      outputs = function(spec) contents_form_outputs(spec),
      member = TRUE
    )
  ),
  # no ODS table and no listing: the OUT= data set is the product
  transpose = list(
    compute = function(d, spec, settings) transpose_compute(d, spec, settings),
    templates = character(),
    form = list(
      step_spec = function(step, meta, last) transpose_step_spec(step, meta, last),
      outputs = function(spec) transpose_form_outputs(spec)
    )
  ),
  # no ODS table and no listing: the OUT= data set is the product
  rank = list(
    compute = function(d, spec, settings) rank_compute(d, spec, settings),
    templates = character(),
    form = list(
      step_spec = function(step, meta, last) rank_step_spec(step, meta, last),
      outputs = function(spec) rank_form_outputs(spec)
    )
  ),
  # one table per page (BY group); no procedure title
  print = list(
    compute = function(d, spec, settings) print_compute(d, spec),
    templates = c(Print = "base.print"),
    proctitle = FALSE,
    listing = function(tables, settings) print_listing_tables(tables, settings@linesize),
    form = list(
      step_spec = function(step, meta, last) print_step_spec(step, meta, last),
      outputs = function(spec) print_form_outputs(spec)
    )
  )
)
# PROC REPORT R1: the listing of one report; no procedure title
proc_registry$report <- list(
  compute = function(d, spec, settings) report_compute(d, spec, settings),
  templates = c(Report = "base.report"),
  proctitle = FALSE,
  listing = function(tables, settings) report_listing_tables(tables, settings),
  form = list(
    step_spec = function(step, meta, last) report_step_spec(step, meta, last),
    outputs = function(spec) report_form_outputs(spec),
    run_warnings = TRUE
  )
)
proc_registry_alias <- c(summary = "means")

proc_registry_key <- function(name) {
  name <- tolower(name)
  if (name %in% names(proc_registry_alias)) proc_registry_alias[[name]] else name
}

proc_registry_entry <- function(name) {
  name <- tolower(name)
  key <- proc_registry_key(name)
  e <- proc_registry[[key]]
  if (is.null(e)) {
    rlang::abort(
      paste0("PROC ", toupper(name), " is not in the PROC registry"),
      class = "sasonr_internal_error"
    )
  }
  e
}

# The title and label questions the ODS HTML layer asks of the PROC registry:
# whether a procedure prints its title line, and the FREQ statistic labels.
proc_label <- function(what, name = NULL) {
  switch(
    what,
    proctitle = {
      key <- proc_registry_key(name)
      !identical(proc_registry[[key]]$proctitle, FALSE)
    },
    freq_labels = all_labels_freq,
    abort_unsupported(paste0("unknown ODS label question: ", what))
  )
}

# Whether procedure `name` (as written) has its procedure form (spec 12).
proc_has_form <- function(name) {
  if (!rlang::is_string(name)) {
    return(FALSE)
  }
  name <- tolower(name)
  key <- if (name %in% names(proc_registry_alias)) proc_registry_alias[[name]] else name
  !is.null(proc_registry[[key]]$form)
}

# The procedure form part of the registry entry of `name` (fails when it has none).
proc_form_entry <- function(name) {
  f <- proc_registry_entry(name)$form
  if (is.null(f)) {
    rlang::abort(
      paste0("PROC ", toupper(name), " has no procedure form"),
      class = "sasonr_internal_error"
    )
  }
  f
}

#' Run a procedure of the PROC registry
#'
#' Runs the procedure on the input data with the settings of the session (a
#' snapshot, `sas_settings()`). For a procedure with its procedure form the
#' step layer then merges the whole result into the session
#' (`proc_merge_session()`); for the others this merges the step diagnostics
#' (the messages, the ODS OUTPUT NOTEs, the macro variables) and the
#' translated code the rest: the data sets go to WORK through
#' `sas_rt_store()`, the listing and the tables to the session's
#' destinations.
#' @param name The procedure name as written (`"means"`, `"summary"`).
#' @param df Input data (after WHERE).
#' @param spec Specification built by the translator.
#' @param settings The settings of the step (`.settings` in the translated
#'   code: the snapshot of the session when the step starts).
#' @param inputs The further input data sets of the step, read by its code
#'   (`.in`: PROC COMPARE COMPARE=, PROC TABULATE CLASSDATA=), by role; `NULL` when it has none.
#' @return The result of the procedure (a `sasonr_proc_result`).
#' @export
#' @keywords internal
sas_rt_proc <- function(name, df, spec, settings, inputs = NULL) {
  # the observations of the input data set size PROC PRINT's Obs column
  if (".obs" %in% names(df) && is.null(attr(df$.obs, "nobs")) && is.character(spec$data)) {
    attr(df$.obs, "nobs") <- rt_member_nobs(spec$data)
  }
  if (proc_has_form(name)) {
    # a step of sas_proc_step(): the procedure form computes it (proc_form.R)
    pf <- rt_diag()$proc_form
    return(
      if (!is.null(pf)) {
        proc_form_of_step(pf, name, df, spec, settings, inputs)
      } else {
        proc_compute(name, df, spec, settings, inputs)
      }
    )
  }
  res <- proc_compute(name, df, spec, settings)
  proc_merge_diag(sas_rt_active(), res)
  res
}

# The number of observations of the member `name` of the active session (a
# WORK member or a member of a library), NA when it is not known (a view, a
# member that is not found).
rt_member_nobs <- function(name) {
  s <- sas_rt_active()
  d <- if (!is.null(s)) get0(name, envir = s$work, inherits = FALSE)
  if (is.null(d) && grepl(".", name, fixed = TRUE)) {
    d <- tryCatch(sas_rt_lib_member(name), error = function(e) NULL)
  }
  if (is.data.frame(d)) nrow(d) else NA_real_
}

# The procedure form of a registry procedure (pure): input data, the spec
# and the settings in, the result object out.  It reads no session: the
# listing width, CENTER and the ODS OUTPUT requests come from `settings`, the
# user formats from `settings@formats` (installed for the format engine by
# with_fmt_catalog()).
proc_compute <- function(name, df, spec, settings, inputs = NULL) {
  if (!S7::S7_inherits(settings, sas_settings)) {
    rlang::abort("`settings` must be a sasonr_settings object.", class = "sasonr_internal_error")
  }
  with_fmt_catalog(settings@formats, proc_compute_in(name, df, spec, settings, inputs))
}

proc_compute_in <- function(name, df, spec, settings, inputs = NULL) {
  e <- proc_registry_entry(name)
  # the further inputs of the step (PROC COMPARE COMPARE=) reach the computation in its spec
  res <- e$compute(df, if (length(inputs)) c(spec, list(inputs = inputs)) else spec, settings)
  diag <- proc_result_diag(
    reads_reset = isTRUE(res$reads_reset),
    freq_lines = isTRUE(res$freq_lines)
  )
  reqs <- settings@ods_output
  # PROC PRINT: the engine writes the WARNING of a pending request (run.R)
  if (length(reqs) > 0 && !tolower(name) %in% "print") {
    # ODS OUTPUT data sets (ods_output.R): PROC MEANS, PROC TABULATE, PROC FREQ
    if (is.null(e$ods_output) || !tolower(name) %in% c("means", "tabulate", "freq")) {
      abort_unsupported(paste0("ODS OUTPUT in a PROC ", toupper(name), " step"), spec$line)
    }
    ods <- ods_output_write(res$tables, spec, reqs, e$ods_output, name)
    diag$ods_notes <- ods$notes
    diag$ods_missing <- ods$missing
    clash <- intersect(names(ods$data), names(res$data))
    if (length(clash) > 0) {
      abort_unsupported(
        paste0(
          "an ODS OUTPUT data set that is also an OUTPUT data set (WORK.",
          toupper(clash[1]),
          ")"
        ),
        spec$line
      )
    }
    res$data <- c(ods$data, res$data)
  }
  # the listing is rendered when it is asked for (proc_result_listing()): the
  # session merge asks only while the LISTING destination receives it
  # (proc_merge_session()), a result outside a session when it is printed
  # PROC FREQ output that is not an ODS table yet (freq_table_lines()) is a
  # part of the listing only: the tables of the result leave it out (the
  # result records it, `diag$freq_lines`)
  tables <- Filter(
    function(tb) !identical(ods_table_get(tb, "template"), "base.freq.lines"),
    res$tables
  )
  out <- validate_sasonr_proc_result(new_sasonr_proc_result(
    tables = tables,
    out = res$data,
    messages = res$events %||% character(),
    macro = res$macro %||% list(),
    diag = diag,
    # the ODS OUTPUT data sets of the tables, built when asked (`res@ods`)
    ods = if (!is.null(e$ods_output)) {
      list(proc = proc_registry_key(name), spec = spec, formats = settings@formats)
    }
  ))
  # (its own frame: the input data of the step is not kept)
  attr(out, "listing_lazy") <- proc_listing_lazy(
    list(
      name = name,
      e = e,
      res = list(listing = res$listing, tables = res$tables),
      settings = settings,
      line = spec$line
    )
  )
  out
}

# The listing of procedure `name` (registry entry `e`) from its computation
# `res` under `settings`: list(listing, lst, pages, groups, marked) (the
# fields of a procedure result, and the pages with their marks).  `line` the
# SAS line of the step.
proc_render_listing <- function(name, e, res, settings, line) {
  # (a computation without ODS tables gives its listing itself: CONTENTS)
  listing <- if (!is.null(res$listing)) {
    res$listing
  } else if (is.null(e$listing)) {
    render_listing_tables(
      res$tables,
      paste0("The ", toupper(name), " Procedure"),
      settings@linesize,
      between = e[["table_gap"]] %||% character()
    )
  } else {
    e$listing(res$tables, settings)
  }
  pages <- attr(listing, "pages", exact = TRUE)
  groups <- attr(listing, "groups", exact = TRUE)
  # a procedure form: the TITLE lines of the settings head its listing (the
  # step passes the session's, spec 12 section 14 question 2)
  if (!is.null(e$form)) {
    listing <- proc_listing_titles(name, settings@titles, listing, res$tables, pages, groups)
  }
  # the listing as pages under the settings (a step's own listing file)
  marked <- proc_result_pages(listing, settings, line)
  list(listing = lst_text(marked), lst = listing, pages = pages, groups = groups, marked = marked)
}

# The listing of a procedure result, rendered once when it is first read
# (proc_result_listing()): an environment holding the arguments `args` of
# proc_render_listing().
proc_listing_lazy <- function(args) {
  cache <- new.env(parent = emptyenv())
  cache$args <- args
  cache
}

# The listing parts of procedure result `x` (proc_render_listing()): those
# of a result whose listing is rendered when read (rendered once, then
# kept), else its fields.
proc_result_listing <- function(x) {
  cache <- attr(x, "listing_lazy", exact = TRUE)
  if (!is.environment(cache)) {
    return(list(
      listing = .subset2(x, "listing"),
      lst = .subset2(x, "lst"),
      pages = .subset2(x, "pages"),
      groups = .subset2(x, "groups"),
      marked = attr(x, "listing_pages", exact = TRUE)
    ))
  }
  if (is.null(cache$parts)) {
    a <- cache$args
    # the user formats of the settings, as for the computation (proc_compute())
    cache$parts <- with_fmt_catalog(
      a$settings@formats,
      proc_render_listing(a$name, a$e, a$res, a$settings, a$line)
    )
    cache$args <- NULL
  }
  cache$parts
}

# The pages of the listing `lst` of a procedure result under its settings
# (FORMDLIM=, LINESIZE, CENTER), as the first output of a listing.
proc_result_pages <- function(lst, settings, line = NULL) {
  if (isTRUE(settings@center) && length(lst) && !lst_marked(lst)) {
    abort_unsupported("this procedure output under CENTER (its centring is not implemented)", line)
  }
  lst_paginate(
    lst,
    list(formdlim = settings@formdlim, linesize = settings@linesize, center = settings@center),
    TRUE,
    line
  )
}

# The listing of procedure `name` headed by the TITLE lines `titles` (those
# of the settings, spec 12 section 14 question 2): the one helper every
# procedure form uses (proc_compute_in()).  By default the titles and a
# blank line go above the listing once (none without a listing); a registry
# entry with `titles = function(titles, r)` places them itself, `r` holding
# the listing, the tables and the pages and BY groups of the listing
# (TABULATE per BY group, UNIVARIATE per analysis variable).
proc_listing_titles <- function(
  name,
  titles,
  listing,
  tables = list(),
  pages = NULL,
  groups = NULL
) {
  name <- tolower(name)
  key <- if (name %in% names(proc_registry_alias)) proc_registry_alias[[name]] else name
  place <- proc_registry[[key]]$titles
  if (is.null(place)) {
    return(sas_rt_titles_once(titles, listing))
  }
  place(titles, list(listing = listing, tables = tables, pages = pages, groups = groups))
}

# The session merge of a procedure result (spec 12 section 2: a step = the
# procedure on a snapshot of the session + this merge).  `s` the session,
# `res` the result, `step` the step IR (its name and line).  It changes `s`
# only, and only from `res`:
#   - the messages and the step diagnostics, queued for the log at the end of
#     the step (log_step_close(): the computation's WARNINGs and NOTEs, the
#     ODS OUTPUT NOTEs and WARNING);
#   - the automatic macro variables the procedure sets;
#   - the OUTPUT (and ODS OUTPUT) data sets in WORK, with their metadata.
# It returns what the step layer writes to the session's destinations:
# list(listing, tables, meta) (the listing starts with the TITLE lines of
# the settings the procedure was given).  The step layer (step_finish(),
# step_layer.R; proc_step_merge() calls this) keeps what every step has,
# DATA steps included: the end-of-step NOTEs (the read NOTEs the reading of
# the input recorded), syntax-check mode outputs and SYSERR, the listing and
# the ODS destinations; the engine (engine_exec_steps()) the source echo.
proc_merge_session <- function(s, res, step) {
  if (!inherits(s, "SasSession")) {
    rlang::abort("`s` must be a session.", class = "sasonr_internal_error")
  }
  if (!inherits(res, "sasonr_proc_result")) {
    rlang::abort(
      paste0("PROC ", toupper(step$name), " gave no procedure result to merge"),
      class = "sasonr_internal_error"
    )
  }
  proc_merge_diag(s, res)
  meta <- sas_rt_store(s$work, res$out)
  if (length(meta)) {
    s$meta[names(meta)] <- meta
  }
  # the listing only while the LISTING destination receives it, or while a
  # check on the step's listing needs its lines (proc_listing_needed())
  lst <- if (proc_listing_needed(s, step)) res$lst else character()
  list(listing = lst, tables = res$tables, meta = meta)
}

# Whether the session merge of procedure step `step` writes its listing
# (proc_merge_session()): while the LISTING destination is open; with it
# closed when no destination is open (the WARNING of the step layer), or
# when a check of the engine reads the lines of the listing (OPTIONS
# MISSING=, NOBYLINE with a BY statement, ODS ESCAPECHAR: step_finish(),
# engine_add_listing()).  Otherwise the listing is not rendered.
proc_listing_needed <- function(s, step) {
  o <- s$options
  isTRUE(s$ods_dest@listing_open) ||
    ods_no_destination(s) ||
    !identical(o$missing %||% ".", ".") ||
    (identical(o$byline, FALSE) &&
      any(vapply(step$stmts %||% list(), function(x) identical(x$stmt, "by"), NA))) ||
    nzchar(s$ods_settings@escapechar)
}

# The part of the merge that the translated code of a procedure without a
# procedure form does not do itself: the step diagnostics and the automatic
# macro variables (no session: nothing to merge into).
proc_merge_diag <- function(s, res) {
  if (is.null(s)) {
    return(invisible(res))
  }
  rt <- s$rt
  if (length(res$messages) > 0) {
    rt$proc_notes <- c(rt$proc_notes, res$messages)
  }
  d <- res$diag
  if (isTRUE(d$reads_reset)) {
    rt$reads <- list()
  }
  if (isTRUE(d$freq_lines)) {
    rt$freq_lines <- TRUE
  }
  if (length(d$ods_notes)) {
    rt$ods_notes <- c(rt$ods_notes, d$ods_notes)
  }
  if (length(d$ods_missing)) {
    rt$ods_missing <- c(rt$ods_missing, d$ods_missing)
  }
  if (length(res$macro)) {
    ms <- mac_session_live(s)
    tmp_mp <- NULL
    if (is.null(ms)) {
      tmp_mp <- MacroProcessor$new(symtab = s$symtab, macros = s$macros)
      ms <- tmp_mp$live
    }
    for (nm in names(res$macro)) {
      m <- res$macro[[nm]]
      mv_global_set(ms, nm, m$value)
      # an unknown value fails loud when it is read, not silently wrong
      if (!is.null(m$unknown)) {
        mac_auto_unknown(ms, nm, m$unknown)
      } else {
        mv_auto_unknown_del(ms, nm)
      }
    }
    if (!is.null(tmp_mp)) {
      s$symtab <- tmp_mp$sync()$symtab
    }
  }
  invisible(res)
}

# Listing renderers ---------------------------------------------------------------

listing_templates <- list(
  base.summary = function(tb, ls, ps) listing_base_summary(tb, ls),
  base.tabulate = function(tb, ls, ps) tab_listing_tables(list(tb), ls),
  base.print = function(tb, ls, ps) listing_base_print(tb, ls),
  base.report = function(tb, ls, ps) listing_base_report(tb, ls, ps),
  compare.datasets = function(tb, ls, ps) compare_render(tb, ls, ps),
  compare.empty = function(tb, ls, ps) character()
)

#' @noRd
render_listing <- function(table, ls, ps = NULL) {
  f <- listing_templates[[ods_table_get(table, "template")]]
  if (is.null(f)) {
    rlang::abort(
      paste0("No listing template ", ods_table_get(table, "template")),
      class = "sasonr_internal_error"
    )
  }
  f(table, ls, ps)
}

# The listing of one step: the byline before the first table of each BY
# group, the procedure title before the first table, then each table; the
# lines `between` separate two tables of one BY group.
render_listing_tables <- function(tables, title, ls, ps = NULL, between = character()) {
  out <- character()
  titled <- FALSE
  group <- NULL
  for (tb in tables) {
    by <- ods_table_get(tb, "by")
    if (!is.null(by) && !identical(by$group, group)) {
      out <- lst_c(out, lst_by_block("", by$text))
      group <- by$group
    } else if (titled && length(between)) {
      out <- lst_c(out, lst_lines(between))
    }
    if (!titled) {
      out <- lst_c(out, lst_lines(c(title, "")))
      titled <- TRUE
    }
    out <- lst_c(out, render_listing(tb, ls, ps))
  }
  out
}
