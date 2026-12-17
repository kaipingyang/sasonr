# ODS statements as step verbs of a script (spec 20 ODS family).
#
# Each verb writes the ODS statement it stands for and submits it to the
# session like any other global statement (script_submit()), so a script and
# sas_run() share one implementation (engine_global()): a destination file
# is written when the destination closes, never while a program is only
# checked or translated.  With `.sas_src` the verb submits that SAS text (the
# log echoes the program as written) after checking that it is the same
# statement as the arguments; an edited call without `.sas_src` submits the
# statement built from the arguments.

#' ODS statements in a script
#'
#' These verbs are the ODS global statements of a SAS program, called on a
#' session from [sas_session()]. [sas_script()] writes them for the ODS
#' statements of a program.
#'
#' | SAS statement | verb |
#' |---|---|
#' | `ods listing;` | `sas_ods_open(s, "listing")` |
#' | `ods html;` | `sas_ods_open(s, "html")` |
#' | `ods html file='f.html' style=HTMLBlue;` | `sas_ods_open(s, "html", file = "f.html", style = "HTMLBlue")` |
#' | `ods rtf file='f.rtf' bodytitle;` | `sas_ods_open(s, "rtf", file = "f.rtf", bodytitle = TRUE)` |
#' | `ods html close;` | `sas_ods_close(s, "html")` |
#' | `ods _all_ close;` | `sas_ods_close(s, "_all_")` |
#' | `ods output Summary=m;` | `sas_ods_output(s, Summary = "m")` |
#' | `ods proclabel 'Demographics';` | `sas_ods_proclabel(s, "Demographics")` |
#'
#' A session starts with the LISTING destination open, as a batch
#' program does. An HTML or RTF file is written when its destination closes
#' (`sas_ods_close()` for it or for `"_all_"`, or the end of [sas_run()]).
#'
#' `sas_ods_output()` asks the next procedure step to write ODS tables as
#' data sets: each argument names a table (`Summary`) or its path
#' (`Means.Summary`) and gives the data set (`"m"` or `"work.m"`). Table
#' names keep the spelling of SAS (`OneWayFreqs`) and match in any case, as
#' in SAS. The requests end with that step. A procedure result gives its
#' tables without a request: `res@ods` ([sasonr_proc_result]).
#'
#' `sas_ods_proclabel()` sets the label of the next procedure step in the
#' contents of [sas_results()]; the listing and the HTML and RTF files do not
#' change.
#'
#' `ODS RESULTS ON`, `ODS RESULTS OFF` and `ODS NORESULTS` control the links
#' of the Results window of the SAS windowing environment and change no
#' output: a script has no call for them.
#'
#' Options these verbs do not take, and destinations other than LISTING,
#' HTML and RTF, are not supported and raise an error of class
#' `sasonr_unsupported`.
#'
#' @param session A session from [sas_session()].
#' @param destination The destination: `"listing"`, `"html"` or `"rtf"`;
#'   `sas_ods_close()` also takes `"_all_"` (every open destination).
#' @param file The file of the HTML or RTF destination (required for RTF).
#' @param style The style of the HTML destination: `NULL` (the default
#'   style) or `"HTMLBlue"`.
#' @param bodytitle For RTF: titles and footnotes in the body of the document
#'   instead of its page headers and footers (`BODYTITLE`).
#' @param ... `<table> = "<data set>"` pairs: an ODS table name or path and
#'   the WORK data set it is written to.
#' @param label The procedure label.
#' @param .sas_src The SAS source of the statement, [sas_src()]: its program
#'   lines and text (optional; it gives the line numbers and the source echo
#'   of the log). It must be the same statement as the other arguments.
#' @return The session, invisibly.
#' @examples
#' s <- sas_session(work = list(a = data.frame(x = c(2, 1, 3))))
#' f <- tempfile(fileext = ".html")
#' s |> sas_ods_open("html", file = f, style = "HTMLBlue")
#' s |> sas_ods_output(Summary = "m")
#' s |> sas_proc_step(sas_proc_means(data = "a", var = x))
#' s |> sas_ods_close("html")
#' file.exists(f)
#' # TRUE
#' names(sas_work(s)$m)
#' # the columns of the Summary table
#' @name sas_ods_verbs
NULL

#' @rdname sas_ods_verbs
#' @export
sas_ods_open <- function(
  session,
  destination = c("listing", "html", "rtf"),
  file = NULL,
  style = NULL,
  bodytitle = FALSE,
  .sas_src = NULL
) {
  destination <- rlang::arg_match(destination)
  if (!is.null(file) && !rlang::is_string(file)) {
    rlang::abort("`file` must be a single string.", class = "sasonr_error")
  }
  if (!is.null(style) && !rlang::is_string(style)) {
    rlang::abort("`style` must be a single string.", class = "sasonr_error")
  }
  if (!rlang::is_bool(bodytitle)) {
    rlang::abort("`bodytitle` must be TRUE or FALSE.", class = "sasonr_error")
  }
  if (destination == "listing" && (!is.null(file) || !is.null(style) || bodytitle)) {
    abort_unsupported("ODS LISTING with FILE=, STYLE= or BODYTITLE")
  }
  if (destination == "html") {
    if (bodytitle) {
      abort_unsupported("ODS HTML with BODYTITLE")
    }
    if (!is.null(style) && tolower(style) != "htmlblue") {
      abort_unsupported(paste0("ODS HTML STYLE=", toupper(style), " (supported: HTMLBlue)"))
    }
    if (!is.null(style) && is.null(file)) {
      abort_unsupported("ODS HTML STYLE= without FILE=")
    }
  }
  if (destination == "rtf") {
    if (is.null(file)) {
      abort_unsupported("ODS RTF without FILE=")
    }
    if (!is.null(style)) {
      abort_unsupported("ODS RTF STYLE= (the default style only)")
    }
  }
  text <- paste0(
    "ods ",
    destination,
    if (!is.null(file)) paste0(" file=", ods_sas_str(file)),
    if (!is.null(style)) " style=HTMLBlue",
    if (bodytitle) " bodytitle",
    ";"
  )
  ods_verb_submit(session, text, .sas_src)
}

#' @rdname sas_ods_verbs
#' @export
sas_ods_close <- function(
  session,
  destination = c("listing", "html", "rtf", "_all_"),
  .sas_src = NULL
) {
  destination <- rlang::arg_match(destination)
  ods_verb_submit(session, paste0("ods ", destination, " close;"), .sas_src)
}

#' @rdname sas_ods_verbs
#' @export
sas_ods_output <- function(session, ..., .sas_src = NULL) {
  req <- rlang::list2(...)
  nms <- names(req) %||% rep("", length(req))
  if (!length(req) || any(!nzchar(nms))) {
    rlang::abort(
      "`...` must be named: `<table> = \"<data set>\"`.",
      class = "sasonr_error"
    )
  }
  ok_ds <- vapply(req, rlang::is_string, NA)
  if (!all(ok_ds)) {
    rlang::abort("Each data set in `...` must be a single string.", class = "sasonr_error")
  }
  ds <- unlist(req, use.names = FALSE)
  name <- "[A-Za-z_][A-Za-z0-9_]*"
  bad <- !grepl(paste0("^", name, "(\\.", name, "){0,2}$"), nms) |
    !grepl(paste0("^", name, "(\\.", name, ")?$"), ds)
  if (any(bad)) {
    abort_unsupported(paste0(
      "ODS OUTPUT ",
      nms[bad][1],
      "=",
      ds[bad][1],
      " (supported: a table name or path and a one- or two-level data set name)"
    ))
  }
  text <- paste0("ods output ", paste0(nms, "=", ds, collapse = " "), ";")
  ods_verb_submit(session, text, .sas_src)
}

#' @rdname sas_ods_verbs
#' @export
sas_ods_proclabel <- function(session, label, .sas_src = NULL) {
  if (!rlang::is_string(label)) {
    rlang::abort("`label` must be a single string.", class = "sasonr_error")
  }
  ods_verb_submit(session, paste0("ods proclabel ", ods_sas_str(label), ";"), .sas_src)
}

# A SAS string literal of `x` in single quotes (no macro resolution).
ods_sas_str <- function(x) paste0("'", gsub("'", "''", x, fixed = TRUE), "'")

# Submit the ODS statement `text` of a verb: the text of `.sas_src` when it
# is the same statement (its log echo and line numbers), else an error.
ods_verb_submit <- function(session, text, .sas_src) {
  if (is.null(.sas_src)) {
    return(script_submit(session, text, 1L))
  }
  .sas_src <- script_src_checked(.sas_src)
  if (!identical(ods_stmt_key(text), ods_stmt_key(.sas_src$text))) {
    rlang::abort(
      c(
        "`.sas_src` is not the ODS statement the arguments give.",
        i = paste0("The arguments give: ", text),
        i = "Leave out `.sas_src` after editing the call."
      ),
      class = "sasonr_error"
    )
  }
  script_submit(session, .sas_src$text, .sas_src$lines[1], src = .sas_src)
}

# The ODS statement of SAS text `text` without its places (NULL when the text
# is not one ODS statement sasonr parses).
ods_stmt_key <- function(text) {
  st <- tryCatch(sas_parse(text)$steps, error = function(e) NULL)
  if (length(st) != 1L || !identical(st[[1]]$type, "global")) {
    return(NULL)
  }
  strip <- function(x) {
    if (!is.list(x)) {
      return(x)
    }
    x[c("line", "span", "col")] <- NULL
    lapply(x, strip)
  }
  strip(st[[1]])
}
