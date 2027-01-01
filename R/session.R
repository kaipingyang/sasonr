# The session: every piece of mutable state a SAS program can change.
#
# A `SasSession` (R6) owns the state kept between steps and between
# submissions: the WORK library and its metadata, the user format catalog,
# the macro symbol tables and macro definitions, system options, statement
# settings, filerefs, `_LAST_`, the SQL back-end connection, the cumulative log and
# listing, and the diagnostic state of the step being compiled (`ct`) or run
# (`rt`).  `sas_run()` drives one *submission* against a session; the
# per-submission bookkeeping (steps translated, phase, syntax-check mode,
# ERRORs of this submission) lives in the engine environment of that call
# (run.R), not in the session; only the step verbs of a script, one
# submission per step, carry syntax-check mode in the session (`check_mode`).
#
# Generated step code does not receive the session as an argument: the engine
# binds the active session for the duration of a submission
# (`sas_rt_active(session)`, restored with `on.exit()`), and the run-time
# helpers read it through `sas_rt_active()` / `rt_diag()` / `ct_diag()`.
# The only package-level mutable objects are that binding slot (`.active`),
# which holds a reference to the bound session, never run state of its own,
# the subscribers of the session events (`.hooks`, set when the package
# is loaded), the subscribers that have failed (`.hooks_failed`) and the
# function layer's own re-entry flags (`.fn_state`, zzz_fn_layer.R).  There
# is no default session: a function-layer call outside any
# submission (`sas_fn_round()` in the user's own code) runs without hidden
# state - its diagnostics go to a throw-away state (rt_diag(), ct_diag()), it
# sees no user formats and no filerefs (a fileref fails loud), uses the
# default LINESIZE (or its `.ls` argument), and PRXPARSE ids need an explicit
# `session =` (sas_fn_prxparse()).
#
# Package-level objects that are *not* run state (built at load time or
# read-once caches, never written by a run): the registries
# (`registry_cache`, registry.R), the SASHELP store (`sashelp_cache`,
# sashelp.R), function/format tables (`fn_table`, `fn_policy`,
# `sysfunc_table`, `.pnt_gl` ...).  R options read per submission
# (`sasonr.step_notes`) or at use (`sasonr.strict`, `sasonr.on_error`,
# `sasonr.sashelp_dir`) are user policy, not session state.

SasSession <- R6::R6Class(
  "SasSession",
  cloneable = FALSE,
  public = list(
    # work: WORK library: an environment, member name (lower case) -> tibble.
    work = NULL,
    # meta: WORK metadata: member -> list(vars, type, len, formats, disp, ...).
    meta = NULL,
    # unordered: WORK members without a defined row order (PROC SQL without ORDER BY).
    unordered = NULL,
    # views: PROC SQL views: name -> query (re-run on each reference).
    views = NULL,
    # last: `_LAST_`: the most recently created data set (set with session_set_last()).
    last = NULL,
    # last_view: TRUE when `_LAST_` is a PROC SQL view.
    last_view = FALSE,
    # ods_settings: sas_ods_settings value of the TITLE, FOOTNOTE and ODS
    # statement settings that carry across steps and submissions.
    ods_settings = NULL,
    # ods_dest: sas_ods_dest value of the open destinations and their page
    # count (mirror of the legacy destination fields until they move).
    ods_dest = NULL,
    # ods_listing: TRUE while the LISTING destination is open (ODS LISTING; /
    # ODS LISTING CLOSE; / ODS _ALL_ CLOSE;).
    ods_listing = TRUE,
    # lst_page_count: the number of pages of the session listing so far.
    lst_page_count = 0L,
    # page_carry: the line count of the log page at the end of the last
    # counted submission, list(sub, count) (and `why` when it is an estimate),
    # or NULL before the first (log_paging.R).
    page_carry = NULL,
    # stopped_tail: the last submission with a step ended with a PROC step
    # stopped by an ERROR (log_ends_stopped(); the next step's echo starts
    # with two blank lines, log_stopped_gaps()).
    stopped_tail = FALSE,
    # printed_pages: the pages the running procedure step printed so far,
    # list(proc, from, to, eng, step), or NULL (log_printed_add()); kept in
    # the session because a PROC SQL step of a script may span several
    # submissions.
    printed_pages = NULL,
    # sql_piece: while a script submits a piece of a PROC SQL step,
    # list(cont, open): it continues the step of the previous piece (it does
    # not start with PROC SQL) / the step goes on after it (no QUIT at its
    # end); NULL otherwise (sql_step_submit()).
    sql_piece = NULL,
    # ods_html: TRUE while the HTML destination of the results is open (ODS HTML; / ODS HTML CLOSE;).
    ods_html = TRUE,
    # ods_html_file: NULL, or list(file, outputs) while ODS HTML FILE= is open (written at ODS HTML CLOSE).
    ods_html_file = NULL,
    # ods_rtf: NULL, or list(file, outputs) while ODS RTF FILE= is open (written at ODS RTF CLOSE).
    ods_rtf = NULL,
    # last_ods: TRUE after a step wrote several ODS OUTPUT data sets and no other data set (which one becomes `_LAST_` is not modelled).
    last_ods = FALSE,
    # formats: User format catalog (WORK.FORMATS): environment, key -> format definition.
    formats = NULL,
    # filerefs: FILENAME assignments: fileref -> path.
    filerefs = NULL,
    # libs: the libraries of LIBNAME by libref: list(engine, path, readonly).
    # Their members that steps read or wrote live in `work` and `meta` under
    # the two-level key "ref.member" (library.R); lib_files: per such key the
    # file and its signature when the session last read or wrote it.
    libs = NULL,
    lib_files = NULL,
    # macro: Macro symbol tables (global table, local frames) and macro definitions.
    macro = NULL,
    # options: System options (environment): linesize, notes, nosyntaxcheck, the listing
    #   layout (center, date, number, pagesize, formdlim).
    options = NULL,
    # sql: SQL back end: environment with the lazily opened DuckDB connection.
    sql = NULL,
    # work_out: per member read in from R, its character columns as they came
    #   in (the result form of a member no step changed, work_out_set()).
    work_out = NULL,
    # work_res: per member, the result form last given (work_out_member())
    #   with the stored data frame it was made from.
    work_res = NULL,
    # events: The events of that log (log.R).
    events = NULL,
    # event_ends: The number of events after each submission (log.R).
    event_ends = NULL,
    # log_programs: The program of each submission (the source echo, log.R).
    log_programs = NULL,
    # listing: Cumulative procedure output of all submissions.
    listing = NULL,
    # rt: Run-time diagnostics of the step being executed (data errors, NOTE counters,
    #   observations read, PRXPARSE ids) and the log callbacks of the current submission.
    rt = NULL,
    # ct: Compile-time diagnostics of the step being translated.
    ct = NULL,
    # busy: TRUE while a submission runs (a nested submission to the same session is refused).
    busy = FALSE,
    # check_mode: syntax-check mode as the step verbs of a script carry it from one
    #   verb to the next (script_submit()): NULL, or list(on, pending, pending_what);
    #   sas_run() sets it back to NULL (a run is a program of its own).
    check_mode = NULL,
    # id: a name of the session, unique in this R session (the folder of its
    #   results page, ide_results.R).
    id = NULL,
    # user: TRUE for a session made by sas_session() (not for the throw-away
    #   session of sas_run() without `session`).
    user = FALSE,
    # sas_session(log = "none"): no step NOTEs and no log page headers
    log_none = FALSE,
    # file: the SAS program file of sas_session(file =) (NULL: none)
    file = NULL,
    # ide_hint: TRUE for the session of the addins (ide_addins.R): an ERROR
    #   "File WORK.X.DATA does not exist." gets a NOTE with sas_work_add().
    ide_hint = FALSE,
    # ide_sources: the R expression each WORK member came from when the
    #   dialog of the addins added it (ide_work_gadget.R), by member.
    ide_sources = NULL,
    # submissions: the number of submissions started (session_enter()).
    submissions = 0L,

    # A new session with an empty WORK library and SAS default options.
    initialize = function() {
      self$id <- basename(tempfile("session"))
      self$work <- new.env(parent = emptyenv())
      self$meta <- list()
      self$unordered <- character()
      self$views <- list()
      self$ods_settings <- sas_ods_settings()
      self$ods_dest <- sas_ods_dest()
      self$formats <- new.env(parent = emptyenv())
      self$filerefs <- list()
      self$macro <- new_macro_session()
      self$options <- new_session_options()
      self$sql <- new.env(parent = emptyenv())
      self$work_out <- new.env(parent = emptyenv())
      self$work_res <- new.env(parent = emptyenv())
      log_session_init(self)
      self$listing <- character()
      self$rt <- new_rt_state()
      self$ct <- new_ct_state()
      invisible(self)
    },

    # Close the SQL back-end connection (it is reopened on demand).
    # @param reuse Keep the connection for the next session (sql_duck_close()).
    close = function(reuse = FALSE) {
      sql_duck_close(self$sql, reuse = reuse)
      # the subscribers drop what they keep for the session (ide_hooks.R)
      session_emit("session_closed", self)
      invisible(self)
    },

    # Print a short summary.
    # @param ... Unused.
    print = function(...) {
      mem <- work_members(self)
      cat(
        "<SasSession> WORK: ",
        length(mem),
        " data set",
        if (length(mem) != 1L) "s",
        if (length(mem)) ": ",
        paste(toupper(mem), collapse = " "),
        "\n",
        sep = ""
      )
      invisible(self)
    }
  ),
  private = list(
    finalize = function() self$close()
  )
)

# System options of a session, set by OPTIONS statements (engine_global()).
# The listing layout starts at NOCENTER (a listing read in the R console has
# no use for the blank margin of centred output; the R option
# sasonr.center = TRUE or the environment variable SASONR_CENTER=TRUE start at
# CENTER, the SAS default) NODATE NONUMBER FORMDLIM='' (the R option
# sasonr.formdlim or the environment variable SASONR_FORMDLIM give another
# start value) PAGESIZE=MAX; DATE, NUMBER, a FORMDLIM= of more than one character or
# PAGESIZE= fail loud when a
# procedure writes output under them, as does CENTER for output whose
# centring is not implemented (engine_add_listing(), listing_center.R).  Options whose
# only implemented value is the SAS default are not session fields: other
# values fail loud in the OPTIONS statement (YEARCUTOFF=1940, ERRORS=20).  Set by
# OPTIONS later: missing (MISSING=, miss_text()), byline, landscape and
# margins_set.  The session encoding is not implemented: fixed values are used
# where it matters (INFILE reads latin1 bytes, input.R; PROC CONTENTS reports
# UTF-8, proc_contents.R).
#' @noRd
mac_opt_default <- function(name) {
  switch(
    name,
    minoperator = FALSE,
    mindelimiter = " ",
    mautosource = TRUE,
    mrecall = FALSE,
    sasautos = NULL,
    symbolgen = FALSE,
    mlogic = FALSE,
    mlogicnest = FALSE,
    NULL
  )
}

# Macro system options live as R options sasonr.<name> (spec 23 section 18).
#' @noRd
mac_opt_get <- function(name) {
  getOption(paste0("sasonr.", name), mac_opt_default(name))
}

# Set one macro option for the running submission and record the session's
# value on session$options so it persists across submissions of that session.
#' @noRd
mac_option_set <- function(session, name, value) {
  if (!is.null(session)) {
    session$options[[name]] <- value
  }
  options(stats::setNames(list(value), paste0("sasonr.", name)))
  invisible()
}

# Apply a session's macro option values for the calling submission or step
# frame, restoring the caller's R options when that frame exits.
#' @noRd
macro_session_local_options <- function(session, .env = parent.frame()) {
  o <- session$options
  nms <- c(
    "minoperator",
    "mindelimiter",
    "mautosource",
    "mrecall",
    "sasautos",
    "symbolgen",
    "mlogic",
    "mlogicnest"
  )
  vals <- lapply(nms, function(nm) o[[nm]])
  vals <- stats::setNames(vals, paste0("sasonr.", nms))
  withr::local_options(vals, .local_envir = .env)
  invisible()
}

# Run-scoped macro adapter context (callbacks, execution mode, bridge state,
# translation state, log marks, CALL EXECUTE queue and handle table). Held on
# session$rt$macro_ctx, never on the macro session symbol bag.
#' @noRd
new_macro_ctx <- function() {
  ad <- new.env(parent = emptyenv())
  ad$open_handles <- new.env(parent = emptyenv())
  ad$executes <- NULL
  ad$step_opts <- NULL
  ad$rt_vars <- NULL
  ad$rt_prefixes <- character()
  ad$rt_ctx <- NULL
  ad$rt_amp_mode <- NULL
  ad$rt_let_hit <- FALSE
  ad$rt_probes <- list()
  ad$rt_probe_n <- 0L
  ad$rt_touch_code <- FALSE
  ad$rt_touch_line <- NULL
  ad$rt_touch_other <- FALSE
  ad$ml_flag <- logical()
  ad$ml_undo <- list()
  ad$ml_cache <- NULL
  ad$mp_tab <- list()
  ad$ce_queue <- list()
  ad$ce_queue_n <- 0L
  ad
}

new_session_options <- function() {
  o <- new.env(parent = emptyenv())
  o$linesize <- 132L
  o$notes <- TRUE
  o$nosyntaxcheck <- FALSE
  o$center <- isTRUE(getOption(
    "sasonr.center",
    identical(toupper(Sys.getenv("SASONR_CENTER")), "TRUE")
  ))
  # whether the program set CENTER or NOCENTER (the HTML output is centred
  # unless the program asks for NOCENTER)
  o$center_set <- FALSE
  o$date <- FALSE
  o$number <- FALSE
  o$pagesize <- Inf
  o$formdlim <- settings_default_formdlim()
  for (nm in c(
    "minoperator",
    "mindelimiter",
    "mautosource",
    "mrecall",
    "sasautos",
    "symbolgen",
    "mlogic",
    "mlogicnest"
  )) {
    v <- mac_opt_get(nm)
    if (!is.null(v)) {
      o[[nm]] <- v
    }
  }
  o
}

# Run-time diagnostics (diag.R, notes.R): reset per step by rt_reset().
new_rt_state <- function() {
  rt <- new.env(parent = emptyenv())
  rt$prx <- list()
  rt$prx_cache <- list()
  rt$on_warn <- NULL
  rt$on_error <- NULL
  rt$on_note <- NULL
  rt_reset(rt)
  rt
}

# Compile-time diagnostics (notes.R): reset per step by ct_reset().
new_ct_state <- function() {
  ct <- new.env(parent = emptyenv())
  ct_reset(ct)
  ct
}

# The binding slot: the session bound by the submission being run, and its
# diagnostic environments (cached for the per-row helpers).
.active <- new.env(parent = emptyenv())
.active$session <- NULL
.active$macro_ctx <- new_macro_ctx()
.active$macro_cache <- new.env(parent = emptyenv())

# Adapter context and session-lifetime macro caches of the active submission
# (fallback holder for standalone calls outside a bound submission).
#' @noRd
mac_ctx <- function() {
  .active$rt$macro_ctx %||% .active$macro_ctx
}

#' @noRd
mac_cache <- function() {
  .active$rt %||% .active$macro_cache
}

# The active session.  Without an argument: the session bound by the
# submission being run (NULL outside a run).  With `session`: binds it (or
# unbinds with NULL) and returns the previously bound session invisibly;
# callers register the restore with on.exit() before binding.
sas_rt_active <- function(session) {
  if (missing(session)) {
    return(.active$session)
  }
  old <- .active$session
  .active$session <- session
  .active$rt <- if (is.null(session)) NULL else session$rt
  .active$ct <- if (is.null(session)) NULL else session$ct
  # the diagnostics sink of the function layer follows the binding (fn_sink.R)
  fn_sink_use(if (!is.null(session)) fn_sink_engine())
  invisible(old)
}

# Fast paths for the helpers called per row (sas_rt_err_sync, rt_error ...).
# Outside a submission each call gets a throw-away state: what a standalone
# function call records (data-error NOTEs, counters) is discarded.
rt_diag <- function() .active$rt %||% new_rt_state()
ct_diag <- function() .active$ct %||% new_ct_state()

# The current LINESIZE (log and PUT line width); the SAS default outside a run.
rt_linesize <- function() .active$session$options$linesize %||% 132L
rt_center <- function() isTRUE(.active$session$options$center)

# The current NOTES/NONOTES setting; NOTES outside a run.
rt_notes_on <- function() {
  s <- .active$session
  is.null(s) || isTRUE(s$options$notes)
}

# Start a submission on `session`.  A submission rebinds the session's macro
# executor, line counter, PRXPARSE ids and log callbacks to its own engine, so
# a second submission to the same session while one runs (sas_run() called
# from code the first one runs) would write into the inner engine and leave
# the outer one corrupted: it is refused before anything is changed.  A
# subscriber of "program_started" may stop the submission here too, before
# anything is changed (an IDE feature set to TRUE that the IDE does not offer).
session_enter <- function(session) {
  if (isTRUE(session$busy)) {
    rlang::abort(
      "A session cannot run a submission while another submission to it is running.",
      class = "sasonr_error"
    )
  }
  session_emit("program_started", session)
  session$busy <- TRUE
  session$submissions <- session$submissions + 1L
  invisible(session)
}

# Session events (spec 13 section 8).  The engine emits an event when a
# submission starts ("program_started", before anything runs), when a step
# ends ("step_finished", with the procedure outputs of the step), when a
# submission ends ("program_finished"), when a result of sas_run() is printed
# with its HTML document ("result_print", with the viewer) and when a session
# is closed ("session_closed"); the layers above it (the IDE layer,
# ide_hooks.R) subscribe to them.  The engine never calls a subscriber by
# name, so calls go from the top layer down only.  A handler gets the
# arguments of session_emit(); it reads them and never changes them.  The
# value of session_emit() is TRUE when a handler returned TRUE (for
# "result_print": the HTML document is shown already).
#
# sas_session() emits "session_opened" with the new session; a stop from one
# of its handlers is a failure like any other (the session is never lost).
#
# A handler never breaks or changes a run: an R error in it gives one warning
# per handler and R session, and the run goes on.  The one exception is an
# error of class "sasonr_hook_stop" from a "program_started" handler: it
# stops the submission before anything runs.
.hooks <- new.env(parent = emptyenv())
.hooks_failed <- new.env(parent = emptyenv())

# Subscribe `fun` to `event` under the name `id`; `fun = NULL` removes it.
session_hook <- function(event, id, fun) {
  handlers <- .hooks[[event]] %||% list()
  handlers[[id]] <- fun
  assign(event, handlers, envir = .hooks)
  invisible()
}

# Call the handlers of `event` with `...`.
session_emit <- function(event, ...) {
  answer <- FALSE
  handlers <- .hooks[[event]]
  for (id in names(handlers)) {
    ok <- tryCatch(
      isTRUE(handlers[[id]](...)),
      error = function(e) {
        if (event == "program_started" && inherits(e, "sasonr_hook_stop")) {
          stop(e)
        }
        session_hook_failed(event, id, e)
        FALSE
      }
    )
    if (ok) answer <- TRUE
  }
  answer
}

# Pass `value` through the handlers of `event` (with `...`): each handler
# returns the value for the next one ("log_print": the printed log lines of a
# result, which the IDE layer may give links).  A handler that fails, or
# returns something that is not a character vector of the same length, is
# skipped (one warning per handler and R session, session_hook_failed()).
session_filter <- function(event, value, ...) {
  handlers <- .hooks[[event]]
  for (id in names(handlers)) {
    value <- tryCatch(
      {
        out <- handlers[[id]](value, ...)
        if (!is.character(out) || length(out) != length(value)) {
          rlang::abort("the handler did not return the lines it was given")
        }
        out
      },
      error = function(e) {
        session_hook_failed(event, id, e)
        value
      }
    )
  }
  value
}

# The warning of a failed handler, once per handler and R session.
session_hook_failed <- function(event, id, e) {
  key <- paste0(event, ":", id)
  if (isTRUE(.hooks_failed[[key]])) {
    return(invisible())
  }
  assign(key, TRUE, envir = .hooks_failed)
  rlang::warn(
    paste0(
      "The ",
      id,
      " handler of the ",
      event,
      " event failed: ",
      conditionMessage(e),
      "\nsasonr goes on without it."
    ),
    class = "sasonr_hook_warning"
  )
  invisible()
}

# End a submission: drop the per-submission closures (they hold the engine of
# the submission) and release the session.
session_leave <- function(session) {
  m <- session$macro
  m$frames <- list()
  rt <- session$rt
  ad <- rt$macro_ctx
  if (!is.null(ad)) {
    ad$exec <- NULL
    ad$on_put <- NULL
    ad$on_step_options <- NULL
    ad$on_dd_end <- NULL
    ad$step_opts <- NULL
    ad$executes <- NULL
    ad$on_global_write <- NULL
    ad$on_mprint <- NULL
    ad$on_mlogic <- NULL
    ad$on_ds_meta <- NULL
    ad$sql_flush <- NULL
    ad$on_gate0_skip <- NULL
    ad$exist_members <- NULL
    ad$ce_queue <- list()
    ad$ce_queue_n <- 0L
    h <- ad$open_handles
    if (!is.null(h)) {
      hn <- ls(h, all.names = TRUE)
      if (length(hn)) {
        rm(list = hn, envir = h)
      }
    }
  }
  rt$on_warn <- NULL
  rt$on_error <- NULL
  rt$on_note <- NULL
  session$busy <- FALSE
  invisible(session)
}

# Set `_LAST_` (a WORK member name) and the SYSLAST / SYSDSN automatic macro
# variables with it.  `_LAST_` is the last output data set of a
# DATA step, PROC SORT, MEANS, FREQ, TRANSPOSE or CONTENTS OUT=; a table or
# view PROC SQL creates (CREATE TABLE / VIEW, ALTER TABLE); the BASE= data set
# of APPEND.
# PRINT, FORMAT, SQL INSERT / UPDATE / DELETE / DROP / SELECT, DATASETS DELETE
# / CHANGE / MODIFY / KILL and PROC DELETE leave it, also when they delete or
# rename the member it names.
session_set_last <- function(session, name, view = FALSE) {
  session$last <- name
  session$last_view <- view
  session$last_ods <- FALSE
  mac_set_last(session$macro, name)
  invisible(session)
}

# The WORK members of a session, sorted: its WORK environment also holds the
# members of permanent libraries under their two-level keys (library.R).
work_members <- function(session) {
  m <- ls(session$work)
  sort(m[!grepl(".", m, fixed = TRUE)])
}

# Build a `sas_settings` snapshot from session options, format catalog and
# explicit `ods` (a `sas_ods_settings` value). Renderer layout limits (FORMDLIM
# width) are checked by the listing step when it renders.
step_settings <- function(s, ods) {
  if (!S7::S7_inherits(ods, sas_ods_settings)) {
    rlang::abort("`ods` must be a sas_ods_settings value.", class = "sasonr_error")
  }
  o <- s$options
  fmts <- s$formats
  catalog <- if (is.environment(fmts)) {
    as.list(fmts, all.names = TRUE, sorted = TRUE)
  } else {
    as.list(fmts)
  }
  sasonr.functions::sas_settings(
    linesize = as.integer(o$linesize %||% 132L),
    pagesize = as.numeric(o$pagesize %||% Inf),
    center = isTRUE(o$center),
    formdlim = o$formdlim %||% "",
    formats = catalog,
    ods_output = ods@ods_output,
    ods_trace = isTRUE(ods@ods_trace),
    titles = ods@titles %||% character(),
    footnotes = ods@footnotes %||% character()
  )
}

# Snapshot settings of a session from its interactive `ods_settings` value.
# Replaces the session form of `sas_settings()`.
session_settings <- function(s) {
  if (!is.environment(s) || !inherits(s, "SasSession")) {
    rlang::abort("`s` must be a session from `sas_session()`.", class = "sasonr_error")
  }
  step_settings(s, s$ods_settings %||% sas_ods_settings())
}

# The escape character as NULL when unset (settings store "" for none).
ods_escapechar_or_null <- function(ods) {
  esc <- ods@escapechar
  if (is.null(esc) || !nzchar(esc)) NULL else esc
}

# Destination value mirror of the session's legacy destination fields.
session_ods_dest_value <- function(s) {
  sas_ods_dest(
    listing_open = isTRUE(s$ods_listing),
    html_open = isTRUE(s$ods_html),
    html_file = s$ods_html_file,
    rtf_file = s$ods_rtf,
    lst_page_count = as.integer(s$lst_page_count %||% 0L)
  )
}

# Sync the session's `ods_dest` mirror from the legacy destination fields.
session_ods_dest_sync <- function(s) {
  s$ods_dest <- session_ods_dest_value(s)
  invisible(s)
}
