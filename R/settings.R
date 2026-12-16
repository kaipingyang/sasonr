# The settings of a procedure (spec 12 section 7): what the PROC computations
# and the listing renderers read from the session, as one S3 value.  A step
# takes a snapshot of its session (settings_of_session()) and passes it to the
# procedure; the procedure never reads the session itself.  The value never
# changes once made: the format catalog is a copy of the session's.

#' Settings of a procedure
#'
#' The session context a procedure reads, as one value: LINESIZE, PAGESIZE,
#' CENTER, the user format catalog, the pending ODS OUTPUT requests, ODS TRACE
#' and the TITLE lines. `sas_settings()` builds one from its arguments (the SAS
#' defaults for the others); `sas_settings(s)` takes the snapshot of the
#' session `s`. A settings object never changes once made: the format catalog
#' it holds is a copy, so later statements in the session do not reach it.
#'
#' A procedure form such as [sas_proc_means()] on a data frame reads its
#' settings from its `.settings` argument (by default `sas_settings()`, the
#' SAS defaults). Run as a step in a session ([sas_proc_step()] or
#' [sas_run()]), a procedure is given the snapshot of that session instead:
#' its options, formats and TITLE lines.
#'
#' @param session A session from [sas_session()] to take the snapshot of; then
#'   no other argument may be given.
#' @param linesize LINESIZE: one whole number from 64 to 256 (default 132).
#' @param pagesize PAGESIZE: `Inf` (no page breaks, the default) or one whole
#'   number of at least 15. A finite PAGESIZE also breaks the log into pages,
#'   each starting with the page header line `The sasonr System` after a
#'   form feed and a blank line (under NODATE NONUMBER). The first log page counts `options(sasonr.log_start_lines)`
#'   lines before the program (default 0): the start-up lines of a batch log.
#'   In a session the line count runs on over its submissions: a page that
#'   one submission begins is filled by the next.
#' @param center CENTER (`TRUE`) or NOCENTER (`FALSE`). The default is the
#'   CENTER setting of a new session (`options(sasonr.center)`).
#' @param formdlim FORMDLIM: `""` (a form feed starts each page after the
#'   first, the default) or one character, written over the line between two
#'   lines holding one blank at the start of each page. The default is the
#'   FORMDLIM= setting of a new session (`options(sasonr.formdlim)`).
#' @param formats The user format catalog: a catalog from [sas_proc_format()]
#'   (several combined with `c()`), or a named list of format definitions,
#'   keyed `"value:name"`, `"value:$name"` or `"invalue:name"`. The snapshot
#'   of a session that ran PROC FORMAT, `sas_settings(s)`, holds the
#'   session's catalog.
#' @param ods_output The pending ODS OUTPUT requests (a list), as a session
#'   holds them after an ODS OUTPUT statement.
#' @param ods_trace ODS TRACE ON (`TRUE`) or OFF (`FALSE`, the default).
#' @param titles The TITLE lines (a character vector, TITLE1 first) that head
#'   the printed output. The default is the TITLE line of a new session:
#'   `"The sasonr System"`, sasonr's counterpart of the default title of SAS. The R option
#'   `sasonr.default_title` gives another one; `""` or `character()` means no
#'   title, as after a `TITLE;` statement.
#' @param footnotes The FOOTNOTE lines (a character vector, FOOTNOTE1 first)
#'   at the bottom of each page. The default is none. Procedures that break
#'   their output into pages (PROC REPORT) count them.
#' @return A `sasonr_settings` object (a list with the fields `linesize`,
#'   `pagesize`, `center`, `formdlim`, `formats`, `ods_output`, `ods_trace`,
#'   `titles` and `footnotes`). Printing it shows a short summary.
#' @seealso [sas_proc_means()], [sas_proc_step()].
#' @examples
#' sas_settings(linesize = 100)
#' # TITLE lines head the listing of the procedure
#' adlb <- data.frame(arm = c("A", "A", "B", "B"), aval = c(10.2, 11.8, 10.9, 10.4))
#' titles <- c("Table 14.1", "Safety population")
#' res <- adlb |>
#'   sas_proc_means(
#'     stats = c(n, mean),
#'     class = arm,
#'     var = aval,
#'     .settings = sas_settings(titles = titles)
#'   )
#' sas_ods_listing(res)
#' # the snapshot of a session: its options and TITLE lines
#' s <- sas_session()
#' invisible(sas_run("options linesize=80; title 'Lab values';", session = s))
#' sas_settings(s)
#' sas_session_close(s)
#' @export
sas_settings <- function(
  session = NULL,
  linesize = 132L,
  pagesize = Inf,
  center = settings_default_center(),
  formdlim = settings_default_formdlim(),
  formats = list(),
  ods_output = list(),
  ods_trace = FALSE,
  titles = settings_default_titles(),
  footnotes = character()
) {
  if (!is.null(session)) {
    if (!inherits(session, "SasSession")) {
      rlang::abort("`session` must be a session from `sas_session()`.", class = "sasonr_error")
    }
    given <- names(which(c(
      linesize = !missing(linesize),
      pagesize = !missing(pagesize),
      center = !missing(center),
      formdlim = !missing(formdlim),
      formats = !missing(formats),
      ods_output = !missing(ods_output),
      ods_trace = !missing(ods_trace),
      titles = !missing(titles),
      footnotes = !missing(footnotes)
    )))
    if (length(given)) {
      rlang::abort(
        paste0("`sas_settings()` takes a session or settings, not both (`", given[1], "`)."),
        class = "sasonr_error"
      )
    }
    return(settings_of_session(session))
  }
  if (
    is.numeric(linesize) &&
      length(linesize) == 1L &&
      !is.na(linesize) &&
      linesize == round(linesize)
  ) {
    linesize <- as.integer(linesize)
  }
  # a catalog of sas_proc_format() is the list of its definitions
  if (inherits(formats, "sasonr_format_catalog")) {
    formats <- unclass(formats)
  }
  validate_sas_settings(new_sas_settings(
    linesize = linesize,
    pagesize = pagesize,
    center = center,
    formdlim = formdlim,
    formats = formats,
    ods_output = ods_output,
    ods_trace = ods_trace,
    titles = titles,
    footnotes = footnotes
  ))
}

# The CENTER default of a new session (new_session_options()).
settings_default_center <- function() {
  isTRUE(getOption("sasonr.center", identical(toupper(Sys.getenv("SASONR_CENTER")), "TRUE")))
}

# The TITLE lines of a new session: TITLE1 "The sasonr System", sasonr's
# counterpart of the documented default title (sasonr is not SAS).  The R
# option sasonr.default_title or the environment variable
# SASONR_DEFAULT_TITLE give another one; "" (or character(0)) starts without
# a title, as after a TITLE statement without text.
settings_default_titles <- function() {
  t <- as.character(getOption(
    "sasonr.default_title",
    Sys.getenv("SASONR_DEFAULT_TITLE", unset = "The sasonr System")
  ))
  if (length(t) && !is.na(t[1L]) && nzchar(t[1L])) t[1L] else character()
}

# The FORMDLIM= default of a new session (new_session_options()): '', as in
# SAS; the R option sasonr.formdlim or the environment variable
# SASONR_FORMDLIM give another one.
settings_default_formdlim <- function() {
  as.character(getOption("sasonr.formdlim", Sys.getenv("SASONR_FORMDLIM", "")))
}

new_sas_settings <- function(
  linesize = 132L,
  pagesize = Inf,
  center = FALSE,
  formdlim = "",
  formats = list(),
  ods_output = list(),
  ods_trace = FALSE,
  titles = character(),
  footnotes = character()
) {
  structure(
    list(
      linesize = linesize,
      pagesize = pagesize,
      center = center,
      formdlim = formdlim,
      formats = formats,
      ods_output = ods_output,
      ods_trace = ods_trace,
      titles = titles,
      footnotes = footnotes
    ),
    class = c("sasonr_settings", "list")
  )
}

validate_sas_settings <- function(x) {
  bad <- function(msg) rlang::abort(paste0("Invalid settings: ", msg), class = "sasonr_error")
  if (!inherits(x, "sasonr_settings")) {
    bad("not a sasonr_settings object")
  }
  need <- c(
    "linesize",
    "pagesize",
    "center",
    "formdlim",
    "formats",
    "ods_output",
    "ods_trace",
    "titles",
    "footnotes"
  )
  if (!identical(names(unclass(x)), need)) {
    bad(paste0("the fields must be ", paste(need, collapse = ", ")))
  }
  ls <- x$linesize
  if (!is.integer(ls) || length(ls) != 1L || is.na(ls) || ls < 64L || ls > 256L) {
    bad("`linesize` must be one whole number from 64 to 256")
  }
  ps <- x$pagesize
  if (
    !is.numeric(ps) ||
      length(ps) != 1L ||
      is.na(ps) ||
      ps < 15 ||
      (is.finite(ps) && ps != round(ps))
  ) {
    bad("`pagesize` must be Inf or one whole number of at least 15")
  }
  if (!rlang::is_bool(x$center)) {
    bad("`center` must be TRUE or FALSE")
  }
  if (!rlang::is_string(x$formdlim) || nchar(x$formdlim) > 1L) {
    bad("`formdlim` must be \"\" or one character")
  }
  if (!rlang::is_bool(x$ods_trace)) {
    bad("`ods_trace` must be TRUE or FALSE")
  }
  f <- x$formats
  if (
    !is.list(f) || is.object(f) || (length(f) > 0L && (is.null(names(f)) || any(!nzchar(names(f)))))
  ) {
    bad("`formats` must be a named list of format definitions")
  }
  if (!all(grepl("^(value|invalue):", names(f)))) {
    bad("the keys of `formats` must start with value: or invalue:")
  }
  if (!all(vapply(f, is.list, NA))) {
    bad("each format definition must be a list")
  }
  if (!is.list(x$ods_output) || is.object(x$ods_output)) {
    bad("`ods_output` must be a list of requests")
  }
  if (!is.character(x$titles) || anyNA(x$titles)) {
    bad("`titles` must be a character vector")
  }
  if (!is.character(x$footnotes) || anyNA(x$footnotes)) {
    bad("`footnotes` must be a character vector")
  }
  x
}

# The snapshot of a session: its options, a copy of its format catalog, its
# pending ODS OUTPUT requests and its TITLE lines.
settings_of_session <- function(s) {
  o <- s$options
  fmts <- s$formats
  catalog <- if (is.environment(fmts)) {
    as.list(fmts, all.names = TRUE, sorted = TRUE)
  } else {
    as.list(fmts)
  }
  new_sas_settings(
    linesize = o$linesize %||% 132L,
    pagesize = o$pagesize %||% Inf,
    center = isTRUE(o$center),
    formdlim = o$formdlim %||% "",
    formats = catalog,
    ods_output = s$ods_output %||% list(),
    ods_trace = isTRUE(s$ods_trace),
    titles = s$titles %||% character(),
    footnotes = s$footnotes %||% character()
  )
}

#' @export
format.sasonr_settings <- function(x, ...) {
  c(
    "<sasonr settings>",
    paste0("  linesize: ", x$linesize, "  pagesize: ", format(x$pagesize), "  center: ", x$center),
    paste0(
      "  user formats: ",
      length(x$formats),
      "  ODS OUTPUT requests: ",
      length(x$ods_output),
      "  ODS TRACE: ",
      x$ods_trace
    ),
    paste0("  titles: ", length(x$titles))
  )
}

#' @export
print.sasonr_settings <- function(x, ...) {
  cat(format(x, ...), sep = "\n")
  invisible(x)
}
