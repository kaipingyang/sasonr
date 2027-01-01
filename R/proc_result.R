# The result of one procedure (spec 12 section 6): an S7 value (a list with
# the fields below, class `sasonr_proc_result`), never changed once made,
# recording one step only.  It is self-contained: its properties `@out` and
# `@ods` are built from its own fields, so they work after the session that
# ran the step is gone.  The session merge writes it into the
# session: the listing, the ODS tables, the OUT= data sets, the messages, the
# macro variables (proc_merge_session() for a procedure with its procedure
# form; sas_rt_proc() and the generated code of the step for the others).
#
# Fields:
#   tables    the ODS tables (sasonr_ods_table), in order
#   out       the OUT= (and ODS OUTPUT) data sets: named list of list(data, meta)
#   listing   the lines of the listing file of the step, its pages written
#             under the FORMDLIM= of its settings (listing_pages.R); no page
#             numbers
#   lst       the listing of the step with its marks (lst object,
#             listing_center.R; the TITLE lines of the settings and the page
#             breaks, listing_pages.R): what the session merge writes to the
#             session listing
#   messages  the WARNINGs and NOTEs of the computation, in order
#   status    "ok" (a procedure that stops raises a condition today)
#   macro     automatic macro variables the step sets: named list of
#             list(value, unknown) (`unknown`: the reason a later read fails
#             loud, or NULL)
#   pages, groups  the page and BY-group layout of the listing (PROC TABULATE)
#             (a registry procedure renders `listing`, `lst`, `pages` and
#             `groups` when they are first read: `x$listing` and
#             proc_result_listing() read them, proc_registry.R; the stored
#             fields are empty then)
#   call      the call of the procedure form (`sas_proc_means(...)`), or NULL
#             (a step that a program runs)
#   obs       the observations of the main input: list(read, used,
#             excluded) (`read`: those of the input data set; `used`: after
#             its data set options and WHERE; `excluded` = read - used), or
#             NULL
#   diag      step diagnostics the session merge records until the log layer
#             takes them from `messages`: ods_notes (ODS OUTPUT data set
#             NOTEs), ods_missing (requested tables the step does not
#             produce), reads_reset (the step reads nothing), freq_lines
#             (PROC FREQ output that is not an ODS table yet)
#   ods       what builds the ODS OUTPUT data sets of the tables (`res@ods`):
#             list(proc, spec, formats) (the registry procedure whose
#             `ods_output` writer builds them, the spec of the step and the
#             user formats of its settings), or NULL (no such writer)
#   macros    the macro variables the statements of a PROC SQL step set (INTO :,
#             SQLOBS, SQLRC): a named character vector (empty for the others)
#   plan      reserved for the DuckDB plan of a PROC SQL step; NULL

proc_result_fields <- c(
  "tables",
  "out",
  "listing",
  "lst",
  "messages",
  "status",
  "macro",
  "pages",
  "groups",
  "diag",
  "call",
  "obs",
  "ods",
  "macros",
  "plan"
)

proc_result_diag <- function(
  ods_notes = list(),
  ods_missing = character(),
  reads_reset = FALSE,
  freq_lines = FALSE
) {
  list(
    ods_notes = ods_notes,
    ods_missing = ods_missing,
    reads_reset = reads_reset,
    freq_lines = freq_lines
  )
}

new_sasonr_proc_result <- function(
  tables = list(),
  out = list(),
  listing = character(),
  lst = character(),
  messages = character(),
  status = "ok",
  macro = list(),
  pages = NULL,
  groups = NULL,
  diag = proc_result_diag(),
  call = NULL,
  obs = NULL,
  ods = NULL,
  macros = stats::setNames(character(), character()),
  plan = NULL
) {
  sasonr_proc_result(list(
    tables = tables,
    out = out,
    listing = listing,
    lst = lst,
    messages = messages,
    status = status,
    macro = macro,
    pages = pages,
    groups = groups,
    diag = diag,
    call = call,
    obs = obs,
    ods = ods,
    macros = macros,
    plan = plan
  ))
}

# The S7 class of a procedure result.  The fields stay list elements (`x$tables`,
# read by the session merge and the renderers); the two user-facing parts are
# properties computed from them when read:
#   @out  the OUT= (and OUTPUT statement) data sets as tibbles, named by the data
#         set in lower case
#   @ods  a `sas_ods` value holding the ODS tables in `@tables` and giving their
#         ODS OUTPUT data sets in `@output` (named by the ODS table names as
#         SAS spells them, the tables of one name stacked)
# `package = NULL` keeps the S3 class name `sasonr_proc_result` (its print,
# format and as_tibble methods).
sasonr_proc_result <- S7::new_class(
  "sasonr_proc_result",
  parent = S7::class_list,
  package = NULL,
  properties = list(
    out = S7::new_property(
      S7::class_list,
      getter = function(self) lapply(.subset2(self, "out"), out_data_tibble)
    ),
    ods = S7::new_property(
      sas_ods,
      getter = function(self) proc_result_ods(self)
    )
  ),
  constructor = function(.data = list()) S7::new_object(.data)
)

# The pure writer inputs of a procedure result's `@output` (an internal S7
# value, no closures or environments): `proc` is the registry key of the
# procedure's `ods_output` writer ("" when the procedure has none), `spec` its
# step specification and `formats` the format catalog of its settings.
sas_proc_ods_writer <- S7::new_class(
  "sas_proc_ods_writer",
  package = "sasonr",
  properties = list(
    proc = S7::new_property(S7::class_character, default = ""),
    spec = S7::new_property(S7::class_list, default = list()),
    formats = S7::new_property(S7::class_list, default = list()),
    call = S7::new_property(S7::class_any, default = NULL),
    untabled = S7::new_property(S7::class_logical, default = FALSE),
    is_print = S7::new_property(S7::class_logical, default = FALSE)
  ),
  validator = function(self) {
    if (length(self@proc) != 1L || is.na(self@proc)) {
      return("`proc` must be a single string")
    }
    if (length(self@untabled) != 1L || is.na(self@untabled)) {
      return("`untabled` must be a single logical value")
    }
    if (length(self@is_print) != 1L || is.na(self@is_print)) {
      return("`is_print` must be a single logical value")
    }
    if (!is.null(self@call) && !is.call(self@call)) {
      return("`call` must be a call or NULL")
    }
    NULL
  }
)

# Internal subclass of `sas_ods` for a procedure result: only `@output` is
# overridden, computing the procedure's ODS OUTPUT data sets on each read
# from `@tables` and `@writer` (no data set is stored).
sas_proc_ods <- S7::new_class(
  "sas_proc_ods",
  package = "sasonr",
  parent = sas_ods,
  properties = list(
    writer = sas_proc_ods_writer,
    output = S7::new_property(
      S7::class_list,
      getter = function(self) proc_ods_output_value(self@tables, self@writer)
    )
  )
)

# Stamp one procedure result's ODS tables with the step's ODS settings
# context (titles, footnotes, segments, proclabel, escapechar, styled flag and
# step number) via sasonr.ods stamping helpers; returns a new result value.
proc_result_stamp_context <- function(res, ods_settings, step_no = 0L) {
  if (!inherits(res, "sasonr_proc_result")) {
    return(res)
  }
  st <- as.integer(step_no %||% 0L)
  if (is.na(st) || st < 0L) {
    st <- 0L
  }
  props <- list(
    titles = ods_settings@titles,
    footnotes = ods_settings@footnotes,
    title_segs = ods_settings@title_segs,
    footnote_segs = ods_settings@footnote_segs,
    proclabel = ods_settings@proclabel,
    escapechar = ods_settings@escapechar,
    styled = any(ods_settings@titles_styled) || any(ods_settings@footnotes_styled),
    step = st
  )
  tabs <- do.call(ods_stamp_tables, c(list(res$tables), props))
  out <- res
  out[["tables"]] <- tabs
  validate_sasonr_proc_result(out)
}

validate_sasonr_proc_result <- function(x) {
  bad <- function(msg) {
    rlang::abort(paste0("Invalid sasonr_proc_result: ", msg), class = "sasonr_internal_error")
  }
  if (!inherits(x, "sasonr_proc_result")) {
    bad("not of class sasonr_proc_result")
  }
  if (!identical(names(unclass(x)), proc_result_fields)) {
    bad(paste0("the fields must be ", paste(proc_result_fields, collapse = ", ")))
  }
  if (
    !is.list(x$tables) ||
      is.data.frame(x$tables) ||
      !all(vapply(x$tables, ods_table_is, NA))
  ) {
    bad("`tables` must be a list of ODS tables")
  }
  o <- x$out
  if (
    !is.list(o) ||
      is.data.frame(o) ||
      (length(o) > 0L && (is.null(names(o)) || any(!nzchar(names(o)))))
  ) {
    bad("`out` must be a named list of data sets")
  }
  if (!all(vapply(o, function(d) is.list(d) && is.data.frame(d$data), NA))) {
    bad("each `out` data set must be list(data, meta)")
  }
  if (!is.character(.subset2(x, "listing")) || anyNA(.subset2(x, "listing"))) {
    bad("`listing` must be character lines")
  }
  if (!is.character(.subset2(x, "lst")) || anyNA(.subset2(x, "lst"))) {
    bad("`lst` must be character lines")
  }
  if (!is.character(x$messages) || anyNA(x$messages)) {
    bad("`messages` must be a character vector")
  }
  if (!rlang::is_string(x$status) || !x$status %in% c("ok", "error")) {
    bad("`status` must be \"ok\" or \"error\"")
  }
  m <- x$macro
  if (!is.list(m) || (length(m) > 0L && (is.null(names(m)) || any(!nzchar(names(m)))))) {
    bad("`macro` must be a named list")
  }
  if (
    !all(vapply(
      m,
      function(v) {
        is.list(v) &&
          rlang::is_string(v$value) &&
          (is.null(v$unknown) || rlang::is_string(v$unknown))
      },
      NA
    ))
  ) {
    bad("each `macro` entry must be list(value = <string>, unknown = NULL or <string>)")
  }
  d <- x$diag
  if (!is.list(d) || !identical(names(d), names(proc_result_diag()))) {
    bad("`diag` must come from proc_result_diag()")
  }
  if (!is.null(x$call) && !is.call(x$call)) {
    bad("`call` must be a call or NULL")
  }
  ob <- x$obs
  if (
    !is.null(ob) &&
      !(is.list(ob) &&
        identical(names(ob), c("read", "used", "excluded")) &&
        all(vapply(ob, function(v) rlang::is_integerish(v, n = 1L, finite = TRUE), NA)))
  ) {
    bad("`obs` must be list(read, used, excluded) or NULL")
  }
  od <- x$ods
  if (!is.null(od) && !(is.list(od) && identical(names(od), c("proc", "spec", "formats")))) {
    bad("`ods` must be list(proc, spec, formats) or NULL")
  }
  mv <- x$macros
  if (
    !is.character(mv) ||
      anyNA(mv) ||
      (length(mv) && (is.null(names(mv)) || any(!nzchar(names(mv)))))
  ) {
    bad("`macros` must be a named character vector")
  }
  if (!is.null(x$plan)) {
    bad("`plan` is reserved and must be NULL")
  }
  x
}
