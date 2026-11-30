# The settings of a procedure (spec 12 section 7): what the PROC computations
# and the listing renderers read from the session, as one S3 value.  A step
# takes a snapshot of its session (settings_of_session()) and passes it to the
# procedure; the procedure never reads the session itself.  The value never
# changes once made: the format catalog is a copy of the session's.

#' Settings of a procedure
#'
#' The session context a procedure reads: LINESIZE, PAGESIZE, CENTER, the
#' user format catalog, the ODS OUTPUT requests, ODS TRACE and the TITLE
#' lines. `sas_settings()` builds one from its arguments (the SAS defaults
#' otherwise); `sas_settings(s)` takes the snapshot of a session.
#' @param session A session to take the snapshot of (then no other argument).
#' @param linesize,pagesize LINESIZE (64 to 256) and PAGESIZE (`Inf` or a
#'   whole number of at least 15).
#' @param center CENTER (`TRUE`) or NOCENTER (`FALSE`).
#' @param formats The user format catalog: a named list of format
#'   definitions (keys `"value:name"`, `"value:$name"`, `"invalue:name"`).
#' @param ods_output The pending ODS OUTPUT requests (a list).
#' @param ods_trace ODS TRACE ON.
#' @param titles The TITLE lines.
#' @return A `sasonr_settings` object.
#' @noRd
sas_settings <- function(session = NULL, linesize = 132L, pagesize = Inf,
                         center = settings_default_center(), formats = list(),
                         ods_output = list(), ods_trace = FALSE, titles = character()) {
  if (!is.null(session)) {
    if (!inherits(session, "SasSession")) {
      rlang::abort("`session` must be a session from `sas_session()`.", class = "sasonr_error")
    }
    given <- names(which(c(linesize = !missing(linesize), pagesize = !missing(pagesize), center = !missing(center),
                           formats = !missing(formats), ods_output = !missing(ods_output),
                           ods_trace = !missing(ods_trace), titles = !missing(titles))))
    if (length(given)) {
      rlang::abort(paste0("`sas_settings()` takes a session or settings, not both (`", given[1], "`)."),
                   class = "sasonr_error")
    }
    return(settings_of_session(session))
  }
  if (is.numeric(linesize) && length(linesize) == 1L && !is.na(linesize) && linesize == round(linesize)) {
    linesize <- as.integer(linesize)
  }
  validate_sas_settings(new_sas_settings(
    linesize = linesize, pagesize = pagesize, center = center, formats = formats,
    ods_output = ods_output, ods_trace = ods_trace, titles = titles
  ))
}

# The CENTER default of a new session (new_session_options()).
settings_default_center <- function() {
  isTRUE(getOption("sasonr.center", identical(toupper(Sys.getenv("SASONR_CENTER")), "TRUE")))
}

new_sas_settings <- function(linesize = 132L, pagesize = Inf, center = FALSE, formats = list(),
                             ods_output = list(), ods_trace = FALSE, titles = character()) {
  structure(
    list(linesize = linesize, pagesize = pagesize, center = center, formats = formats,
         ods_output = ods_output, ods_trace = ods_trace, titles = titles),
    class = c("sasonr_settings", "list")
  )
}

validate_sas_settings <- function(x) {
  bad <- function(msg) rlang::abort(paste0("Invalid settings: ", msg), class = "sasonr_error")
  if (!inherits(x, "sasonr_settings")) bad("not a sasonr_settings object")
  need <- c("linesize", "pagesize", "center", "formats", "ods_output", "ods_trace", "titles")
  if (!identical(names(unclass(x)), need)) bad(paste0("the fields must be ", paste(need, collapse = ", ")))
  ls <- x$linesize
  if (!is.integer(ls) || length(ls) != 1L || is.na(ls) || ls < 64L || ls > 256L) {
    bad("`linesize` must be one whole number from 64 to 256")
  }
  ps <- x$pagesize
  if (!is.numeric(ps) || length(ps) != 1L || is.na(ps) || ps < 15 || (is.finite(ps) && ps != round(ps))) {
    bad("`pagesize` must be Inf or one whole number of at least 15")
  }
  if (!rlang::is_bool(x$center)) bad("`center` must be TRUE or FALSE")
  if (!rlang::is_bool(x$ods_trace)) bad("`ods_trace` must be TRUE or FALSE")
  f <- x$formats
  if (!is.list(f) || is.object(f) || (length(f) > 0L && (is.null(names(f)) || any(!nzchar(names(f)))))) {
    bad("`formats` must be a named list of format definitions")
  }
  if (!all(grepl("^(value|invalue):", names(f)))) bad("the keys of `formats` must start with value: or invalue:")
  if (!all(vapply(f, is.list, NA))) bad("each format definition must be a list")
  if (!is.list(x$ods_output) || is.object(x$ods_output)) bad("`ods_output` must be a list of requests")
  if (!is.character(x$titles) || anyNA(x$titles)) bad("`titles` must be a character vector")
  x
}

# The snapshot of a session: its options, a copy of its format catalog, its
# pending ODS OUTPUT requests and its TITLE lines.
settings_of_session <- function(s) {
  o <- s$options
  fmts <- s$formats
  catalog <- if (is.environment(fmts)) as.list(fmts, all.names = TRUE, sorted = TRUE) else as.list(fmts)
  new_sas_settings(
    linesize = o$linesize %||% 132L, pagesize = o$pagesize %||% Inf, center = isTRUE(o$center),
    formats = catalog, ods_output = s$ods_output %||% list(), ods_trace = isTRUE(s$ods_trace),
    titles = s$titles %||% character()
  )
}

#' @export
format.sasonr_settings <- function(x, ...) {
  c("<sasonr settings>",
    paste0("  linesize: ", x$linesize, "  pagesize: ", format(x$pagesize), "  center: ", x$center),
    paste0("  user formats: ", length(x$formats), "  ODS OUTPUT requests: ", length(x$ods_output),
           "  ODS TRACE: ", x$ods_trace),
    paste0("  titles: ", length(x$titles)))
}

#' @export
print.sasonr_settings <- function(x, ...) {
  cat(format(x, ...), sep = "\n")
  invisible(x)
}
