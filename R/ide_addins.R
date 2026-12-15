#' Submit SAS code from the editor
#'
#' Two RStudio addins submit SAS code from the source editor, like the
#' submit commands of a SAS client:
#'
#' * **Submit SAS file** (`sasonr_addin_run_file()`) submits the whole
#'   document of the editor. A document that has a file is saved first; a
#'   new document that was never saved (or whose path is not a file on disk,
#'   such as `Untitled-1`) is submitted as it is. A document
#'   whose file name ends in something other than `.sas` is not submitted.
#' * **Submit SAS selection** (`sasonr_addin_run_selection()`) submits the
#'   selected text, or the line of the cursor when nothing is selected.
#'
#' Both run the code with [sas_run()] in the session held by the variable
#' `sasonr_session` of the global environment, and print the result. The
#' first submission creates that session with [sas_session()]. Later
#' submissions run in the same session, so the WORK data sets, macro
#' variables and formats of one submission are there for the next, and
#' the code typed in the console can use the session too:
#' `sas_view(sasonr_session, "trial")`. A variable `sasonr_session` that
#' holds something other than a session is not replaced: the addin stops
#' with an error.
#'
#' Before the run, a program that reads WORK data sets that are not in
#' WORK opens a dialog to add data frames for them (see
#' [sasonr_work_dialog]).
#'
#' Printing the result shows the log and the listing in the console and
#' updates the results page, the Markers pane and the Connections pane,
#' the same as a result printed from the console (see [sasonr_ide]). The
#' ERROR and WARNING lines point to the temporary copy of the submitted
#' code; for a whole document its lines are the lines of the file.
#'
#' The addins are in the Addins menu of RStudio and can be given keyboard
#' shortcuts there (Tools > Modify Keyboard Shortcuts). In VS Code and
#' Positron the command "R: Launch RStudio Addin" lists them. They need an
#' IDE with a source editor: elsewhere they stop with an error of class
#' `sasonr_ide_unavailable`.
#'
#' @return The result of [sas_run()], invisibly; `NULL` when there is no
#'   code to submit.
#' @seealso [sas_run_job()] for long programs.
#' @name sasonr_addins
NULL

#' @rdname sasonr_addins
#' @export
sasonr_addin_run_file <- function() {
  ctx <- ide_addin_editor()
  path <- ide_addin_path(ctx)
  if (nzchar(path)) {
    if (!grepl("[.]sas$", path, ignore.case = TRUE)) {
      sasonr_abort(
        paste0(
          "The document in the editor is not a SAS program: ",
          basename(path),
          ". Submit SAS file submits a .sas file or a new document that was never saved."
        ),
        "sasonr_addin"
      )
    }
    ide_call(ide_addin_save_api, ctx$id, .feature = "addins")
  }
  ide_addin_submit(ide_addin_file_code(ctx), empty = "the document is empty")
}

#' @rdname sasonr_addins
#' @export
sasonr_addin_run_selection <- function() {
  ide_addin_submit(ide_addin_selection_code(ide_addin_editor()))
}

# Addins (spec 13 section 8): thin entry points.  The model turns an editor
# context (rstudioapi::getSourceEditorContext(): id, path, contents,
# selection) into the code to submit; the adapters read the context and save
# the document through ide_call().  The run itself is sas_run() in the
# session of the global variable `sasonr_session` (owner, 2026-12-02).

# The code of the whole document.
ide_addin_file_code <- function(ctx) {
  paste(as.character(ctx$contents), collapse = "\n")
}

# The code of the selections, or the line of the cursor when every
# selection is empty.
ide_addin_selection_code <- function(ctx) {
  sel <- ctx$selection
  text <- vapply(sel, function(x) paste(as.character(x$text), collapse = "\n"), "")
  text <- text[nzchar(text)]
  if (length(text)) {
    return(paste(text, collapse = "\n"))
  }
  row <- if (length(sel)) sel[[1]]$range$start[[1]] else NA
  lines <- as.character(ctx$contents)
  if (is.na(row) || row < 1 || row > length(lines)) {
    return("")
  }
  lines[[row]]
}

# The file of the document; "" for a new document (no path, or a path that
# is not a file on disk, such as "Untitled-1" in VS Code and Positron).
ide_addin_path <- function(ctx) {
  path <- ctx$path
  if (!rlang::is_string(path) || is.na(path) || !nzchar(path) || !file.exists(path)) "" else path
}

# The calls of the IDE (functions of their own, so that tests can mock them).
ide_addin_editor_api <- function() rstudioapi::getSourceEditorContext()
ide_addin_save_api <- function(id) rstudioapi::documentSave(id)

# The context of the document in the source editor; an error when there is
# none (no IDE, no open document, a failing call).
ide_addin_editor <- function(caps = ide_caps()) {
  why <- NULL
  ctx <- if (isTRUE(caps$interactive) && !isTRUE(caps$knitr) && pkg_installed("rstudioapi")) {
    withCallingHandlers(
      ide_call(ide_addin_editor_api, .feature = "addins", .caps = caps),
      sasonr_ide_warning = function(w) {
        why <<- conditionMessage(w)
        invokeRestart("muffleWarning")
      }
    )
  }
  if (is.null(ctx) || is.null(ctx$contents)) {
    ide_env$warned <- setdiff(ide_env$warned, "addins")
    sasonr_abort(
      paste0(
        "No document is open in the source editor of an IDE",
        if (!is.null(why)) paste0(" (", sub("\n.*$", "", why), ")"),
        ". The addins submit SAS code from the editor of RStudio, Positron or VS Code;",
        " elsewhere use sas_run()."
      ),
      "sasonr_ide_unavailable"
    )
  }
  ctx
}

# Run `code` in the session of the global variable `sasonr_session` (made
# when it is missing) and print the result.
ide_addin_submit <- function(code, empty = "the selection or the line is empty") {
  if (!nzchar(trimws(code))) {
    cli::cli_inform(
      c("i" = "Nothing to submit: {empty}."),
      class = "sasonr_message"
    )
    return(invisible(NULL))
  }
  s <- ide_addin_session()
  # the WORK data sets the program reads and WORK lacks (ide_work_gadget.R)
  if (isFALSE(ide_work_precheck(code, s))) {
    return(invisible(NULL))
  }
  res <- sas_run(code, session = s)
  print(res)
  invisible(res)
}

# The session of the addins: `sasonr_session` in the global environment
# (ide_addin_env(), a function of its own so that tests can mock it).
ide_addin_env <- function() globalenv()

ide_addin_session <- function(env = ide_addin_env()) {
  s <- get0("sasonr_session", envir = env, inherits = FALSE)
  if (is.null(s)) {
    s <- sas_session()
    s$ide_hint <- TRUE
    assign("sasonr_session", s, envir = env)
    cli::cli_inform(
      c("i" = "Created the session {.code sasonr_session} for the code submitted from the editor."),
      class = "sasonr_message"
    )
    return(s)
  }
  if (!R6::is.R6(s) || !inherits(s, "SasSession")) {
    sasonr_abort(
      paste0(
        "The variable `sasonr_session` of the global environment is not a session of sas_session(),",
        " so the addin does not replace it. Rename or remove it, then submit again."
      ),
      "sasonr_addin"
    )
  }
  s$ide_hint <- TRUE
  s
}
