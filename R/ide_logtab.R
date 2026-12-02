#' The log of a session in an editor tab
#'
#' Writes the log of every submission to a session, in order, to a `.log`
#' file and opens it in an editor tab of the IDE, with the cursor on its last
#' line. It is the log window of a SAS client: the text is the log that
#' printing a result shows in the console, without colours.
#'
#' The tab is off by default, because the console already shows the log.
#' `options(sasonr.log_tab = TRUE)` (or the environment variable
#' `SASONR_LOG_TAB=true`) turns it on for every session made with
#' [sas_session()]: in an interactive R session the file is rewritten and
#' opened at its last line after each submission. In an IDE that cannot
#' open a file at a line, that setting stops each submission with an error
#' before it runs (see [sasonr_ide]). `sas_log_tab()` opens or refreshes the
#' tab whatever the option says.
#'
#' The file is `<tempdir>/sasonr/<session id>.log`; it is deleted when the
#' session is closed. In a session that is not interactive and while knitr
#' renders a document, `sas_log_tab()` writes the file and does not open it.
#' The tab only shows the log: the session and its results are not changed.
#'
#' RStudio, Positron and VS Code open the file with
#' `rstudioapi::navigateToFile()`; Positron reuses its tab when the file is
#' opened again.
#'
#' @param session A session from [sas_session()].
#' @return The path of the file, invisibly.
#' @examples
#' s <- sas_session()
#' sas_run(
#'   "
#' data a;
#'   x = 1;
#'   put x=;
#' run;
#' ",
#'   session = s
#' )
#' f <- sas_log_tab(s)
#' readLines(f)
#' sas_session_close(s)
#' @seealso [sas_log()] for the log as a character vector, [sasonr_ide] for
#'   the options.
#' @export
sas_log_tab <- function(session) {
  check_session(session)
  # an invalid setting stops here, before the file is written
  ide_setting("sasonr.ide", "SASONR_IDE")
  caps <- ide_caps()
  file <- ide_logtab_write(session)
  if (ide_logtab_can_open(caps)) {
    ide_logtab_open(file, caps)
  }
  invisible(as.character(file))
}

# The log tab (spec 13 section 8): the model is the plain log of the
# session (sas_log(), the text a printed result shows without colours); the
# adapter opens its file with rstudioapi::navigateToFile() through
# ide_call().  The tab only reads the log: the session is not changed.
# The file is rewritten whole after each submission (not appended to), so
# that it is always the text of sas_log(session).

# The file: <tempdir>/sasonr/<session id>.log.
ide_logtab_file <- function(session) {
  dir <- file.path(tempdir(), "sasonr")
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  file.path(dir, paste0(session$id, ".log"))
}

# The model: the log of every submission to the session, in order, as plain
# lines.
ide_logtab_lines <- function(session) {
  as.character(sas_log(session, "plain"))
}

# Write the log file of `session` in UTF-8 (the whole log, each time); the
# path, with the number of lines as attribute "lines".
ide_logtab_write <- function(session) {
  file <- ide_logtab_file(session)
  lines <- enc2utf8(ide_logtab_lines(session))
  writeLines(lines, file, useBytes = TRUE)
  structure(file, lines = length(lines))
}

# Whether the tab is opened: an interactive session that is not knitr, the
# IDE features not turned off, and an IDE that opens a file at a line.
ide_logtab_can_open <- function(caps) {
  !isFALSE(ide_setting("sasonr.ide", "SASONR_IDE")) &&
    isTRUE(caps$interactive) &&
    !isTRUE(caps$knitr) &&
    isTRUE(caps$navigate)
}

# The adapter: open `file` with the cursor on `line` (column 1).  In
# RStudio, wait until the cursor is there (ide_logtab_settle()).
ide_logtab_api <- function(file, line, ide = "terminal") {
  rstudioapi::navigateToFile(file, line = line, column = 1L)
  # The name of the IDE is used here only for a workaround of one IDE's
  # behaviour, never to decide whether the feature is used.
  if (!identical(ide, "rstudio")) {
    return(invisible(FALSE))
  }
  ide_logtab_settle(file, line)
}

# RStudio moves the cursor of a tab that is already open before it reloads
# the rewritten file, so the cursor can stay at the end of the old text.
# Move the cursor again until the editor shows it on `line`, for at most
# `wait` seconds.  Stops at once when the editor context cannot be read or
# the active editor holds another file.
ide_logtab_settle <- function(file, line, wait = 1) {
  if (!ide_has_fun("getSourceEditorContext")) {
    return(invisible(FALSE))
  }
  path <- normalizePath(file, mustWork = FALSE)
  deadline <- Sys.time() + wait
  repeat {
    ctx <- tryCatch(rstudioapi::getSourceEditorContext(), error = function(e) NULL)
    if (is.null(ctx) || !identical(normalizePath(ctx$path %||% "", mustWork = FALSE), path)) {
      return(invisible(FALSE))
    }
    at <- tryCatch(ctx$selection[[1]]$range$start[[1]], error = function(e) NA)
    if (identical(as.integer(at), as.integer(line))) {
      return(invisible(TRUE))
    }
    if (Sys.time() > deadline) {
      return(invisible(FALSE))
    }
    Sys.sleep(0.1)
    rstudioapi::navigateToFile(file, line = line, column = 1L)
  }
}

# Open `file` (from ide_logtab_write()) at its last line: TRUE when the call
# did not fail; a failure gives one warning (ide_call()).
ide_logtab_open <- function(file, caps = ide_caps()) {
  n <- max(1L, attr(file, "lines", exact = TRUE) %||% 1L)
  ok <- ide_call(
    function(f, l) {
      ide_logtab_api(f, l, caps$ide)
      TRUE
    },
    normalizePath(as.character(file), mustWork = FALSE),
    n,
    .feature = "log_tab",
    .caps = caps
  )
  isTRUE(ok)
}

# The subscribers (ide_hooks.R).  A failure in one gives one warning
# (ide_hooks_guard()) and the run goes on unchanged.

# "program_started": whether the submission opens the tab at its end (a
# session of the user and the log_tab feature).  An explicit TRUE without
# the capability stops the submission here, before it runs.
ide_logtab_on_start <- function(session) {
  ide_env$logtabs[[session$id]] <- NULL
  if (!isTRUE(session$user)) {
    return(FALSE)
  }
  on <- tryCatch(
    ide_feature_on("log_tab"),
    sasonr_ide_unavailable = function(e) {
      class(e) <- c("sasonr_hook_stop", class(e))
      stop(e)
    }
  )
  if (on) {
    ide_env$logtabs[[session$id]] <- TRUE
  }
  FALSE
}

# "program_finished": rewrite the file and open it at its last line.
ide_logtab_on_finish <- function(session) {
  if (!isTRUE(ide_env$logtabs[[session$id]])) {
    return(FALSE)
  }
  ide_env$logtabs[[session$id]] <- NULL
  caps <- ide_caps()
  ide_logtab_open(ide_logtab_write(session), caps)
  FALSE
}

# "session_closed": delete the file.
ide_logtab_on_close <- function(session) {
  ide_env$logtabs[[session$id]] <- NULL
  file <- file.path(tempdir(), "sasonr", paste0(session$id, ".log"))
  if (file.exists(file)) {
    unlink(file)
  }
  FALSE
}
