#' Run a long SAS program in the background
#'
#' `sas_run_job()` runs a SAS program file with [sas_run()] in another R
#' process, so the console stays free while it runs. The result is saved to
#' an RDS file when the program ends; read it back with `readRDS()`.
#'
#' Where the program runs:
#'
#' * In RStudio it runs as a background job (`rstudioapi::jobRunScript()`).
#'   The Background Jobs pane lists it with its progress: a line per step
#'   as it ends, then the log and the listing.
#' * Elsewhere (Positron, VS Code, a terminal, `Rscript`) it runs in a
#'   background R process of the callr package. The log and the listing go
#'   to a text file next to the result (`.log` instead of `.rds`). The
#'   process is in `job$process`: `job$process$is_alive()` tells whether it
#'   still runs, and `job$process$get_result()` returns the result once it
#'   has ended.
#'
#' Without RStudio's background jobs and without the callr package,
#' `sas_run_job()` stops with an error of class `sasonr_ide_unavailable`.
#' `options(sasonr.jobs = FALSE)` uses the callr process in RStudio too (see
#' [sasonr_ide]).
#'
#' The program runs in a session of its own, as `sas_run(code)` without a
#' session: the WORK data sets of the console session are not there; give
#' data frames with `work =`. The IDE features (results page, Markers,
#' Connections) are not used in the background process. The result is the
#' one `sas_run()` returns in the console.
#'
#' The result file is written only when the run ends without an R error
#' (an ERROR in the SAS log is not an R error). After an R error the job
#' output (or the log file) shows the error, and the result file is not
#' there.
#'
#' @param file The SAS program file (`.sas`).
#' @param ... Arguments of [sas_run()]: `work`, `level`, `on_error`. A
#'   `session` cannot be given: the program runs in another R process.
#' @param result The RDS file for the result. `NULL` (the default) is a new
#'   file in the temporary directory of this R session, named after the
#'   program (`<tempdir>/sasonr/prog-<random>.rds`); it is removed when R
#'   ends, so give a path to keep the result.
#' @param name The name of the job; the default is the file name.
#' @return A `sasonr_job` object, invisibly: a list with `name`, `file`,
#'   `result` (the RDS file), `log` (the log file of a callr process,
#'   otherwise `NULL`), `backend` (`"rstudio"` or `"callr"`), `id` (the
#'   RStudio job) and `process` (the callr process).
#' @examples
#' \dontrun{
#' job <- sas_run_job("long_program.sas")
#' # ... later, when the job has ended
#' res <- readRDS(job$result)
#' res
#' }
#' @seealso [sas_run()], [sasonr_addins] for submitting code from the
#'   editor.
#' @export
sas_run_job <- function(file, ..., result = NULL, name = NULL) {
  if (!rlang::is_string(file) || !file.exists(file) || dir.exists(file)) {
    rlang::abort("`file` must be the path of an existing SAS program file.", class = "sasonr_error")
  }
  args <- list(...)
  if (length(args) && (is.null(names(args)) || any(!nzchar(names(args))))) {
    rlang::abort(
      "The arguments in `...` must be named (`work`, `level`, `on_error`).",
      class = "sasonr_error"
    )
  }
  bad <- setdiff(names(args), c("work", "level", "on_error"))
  if (length(bad)) {
    rlang::abort(
      paste0(
        "`sas_run_job()` takes the arguments `work`, `level` and `on_error` of sas_run(), not ",
        paste0("`", bad, "`", collapse = ", "),
        if ("session" %in% bad) " (the program runs in another R process, in a session of its own)",
        "."
      ),
      class = "sasonr_error"
    )
  }
  if (!is.null(result) && !rlang::is_string(result)) {
    rlang::abort("`result` must be the path of an RDS file, or NULL.", class = "sasonr_error")
  }
  file <- normalizePath(file, mustWork = TRUE)
  name <- name %||% basename(file)
  if (!rlang::is_string(name)) {
    rlang::abort("`name` must be a string.", class = "sasonr_error")
  }
  spec <- ide_job_spec(file, args, result, name)
  caps <- ide_caps()
  job <- NULL
  if (ide_feature_on("jobs", caps)) {
    job <- ide_job_start_rstudio(spec, caps)
  }
  if (is.null(job)) {
    job <- ide_job_start_callr(spec)
  }
  ide_job_inform(job)
  invisible(job)
}

#' @export
print.sasonr_job <- function(x, ...) {
  cat("<sasonr job> ", x$name, "\n", sep = "")
  where <- if (identical(x$backend, "rstudio")) {
    "RStudio background job"
  } else {
    "background R process (callr)"
  }
  cat("Runs as:  ", where, "\n", sep = "")
  if (!is.null(x$process)) {
    cat("Running:  ", if (isTRUE(x$process$is_alive())) "yes" else "no", "\n", sep = "")
  }
  cat(
    "Result:   ",
    x$result,
    if (file.exists(x$result)) "" else " (not written yet)",
    "\n",
    sep = ""
  )
  if (!is.null(x$log)) {
    cat("Log:      ", x$log, "\n", sep = "")
  }
  invisible(x)
}

# Background runs (spec 13 section 8): the model is the job spec (program,
# arguments of sas_run(), result file), written to an RDS file that the
# background process reads with ide_job_run(); the adapters start that
# process as an RStudio background job (rstudioapi::jobRunScript() through
# ide_call()) or as a callr process.

ide_job_dir <- function() {
  dir <- file.path(tempdir(), "sasonr")
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  dir
}

# The spec of a job, saved to <tempdir>/sasonr/job-<random>.rds.
ide_job_spec <- function(file, args, result, name) {
  code <- paste(readLines(file, warn = FALSE), collapse = "\n")
  stem <- sub("[.][^.]*$", "", basename(file))
  if (is.null(result)) {
    result <- tempfile(paste0(stem, "-"), tmpdir = ide_job_dir(), fileext = ".rds")
  }
  result <- file.path(normalizePath(dirname(result), mustWork = FALSE), basename(result))
  if (!dir.exists(dirname(result))) {
    rlang::abort(
      paste0("The folder of `result` does not exist: ", dirname(result)),
      class = "sasonr_error"
    )
  }
  spec <- list(
    name = name,
    file = file,
    code = code,
    args = args,
    result = result,
    log = sub("([.]rds)?$", ".log", result, ignore.case = TRUE),
    path = tempfile("job-", tmpdir = ide_job_dir(), fileext = ".rds")
  )
  saveRDS(spec, spec$path)
  spec
}

# The background process: run the program of the spec in `path`, report
# each step as it ends, save the result and print it.  No IDE feature is
# used there.
ide_job_run <- function(path) {
  spec <- readRDS(path)
  old <- options(sasonr.ide = FALSE)
  on.exit(options(old), add = TRUE)
  n <- 0L
  start <- Sys.time()
  session_hook("step_finished", "job_progress", function(...) {
    n <<- n + 1L
    cat(sprintf(
      "Step %d finished (%.1f s)\n",
      n,
      as.numeric(difftime(Sys.time(), start, units = "secs"))
    ))
    FALSE
  })
  on.exit(session_hook("step_finished", "job_progress", NULL), add = TRUE)
  cat("Running ", spec$file, "\n", sep = "")
  res <- do.call(sas_run, c(list(spec$code), spec$args))
  saveRDS(res, spec$result)
  cat("\nThe result is saved to ", spec$result, "\n\n", sep = "")
  print(res)
  invisible(res)
}

# The script of an RStudio background job: the library paths of this R
# session, then ide_job_run().
ide_job_script <- function(spec) {
  path <- sub("[.]rds$", ".R", spec$path)
  writeLines(
    c(
      paste0(".libPaths(", paste(deparse(.libPaths()), collapse = ""), ")"),
      paste0("sasonr:::ide_job_run(", deparse(spec$path), ")")
    ),
    path
  )
  path
}

# The calls of the background (functions of their own, so that tests can
# mock them).  The RStudio call returns a list, so that a job id of NULL is
# not taken for a failed call (ide_call() returns NULL on a failure).
ide_job_rstudio_api <- function(script, name, dir) {
  list(id = rstudioapi::jobRunScript(script, name = name, workingDir = dir))
}
# `package = TRUE` keeps the namespace of ide_job_run() in the process.
ide_job_callr_api <- function(spec) {
  callr::r_bg(
    ide_job_run,
    args = list(spec$path),
    stdout = spec$log,
    stderr = "2>&1",
    supervise = TRUE,
    package = TRUE
  )
}

# Adapter 1: an RStudio background job; NULL when the call fails (one
# warning, then the callr process).
ide_job_start_rstudio <- function(spec, caps = ide_caps()) {
  script <- ide_job_script(spec)
  out <- ide_call(ide_job_rstudio_api, script, spec$name, getwd(), .feature = "jobs", .caps = caps)
  if (is.null(out)) {
    return(NULL)
  }
  ide_job_new(spec, "rstudio", id = out$id)
}

# Adapter 2: a callr background process, kept in ide_env$jobs (a process
# whose object is collected is killed).
ide_job_has_callr <- function() rlang::is_installed("callr")

ide_job_start_callr <- function(spec) {
  if (!ide_job_has_callr()) {
    sasonr_abort(
      paste0(
        "sas_run_job() needs background jobs (rstudioapi::jobRunScript() in RStudio)",
        " or the callr package. Install callr: install.packages(\"callr\")."
      ),
      "sasonr_ide_unavailable"
    )
  }
  proc <- ide_job_callr_api(spec)
  ide_env$jobs <- c(ide_env$jobs, list(proc))
  ide_job_new(spec, "callr", process = proc, log = spec$log)
}

ide_job_new <- function(spec, backend, id = NULL, process = NULL, log = NULL) {
  structure(
    list(
      name = spec$name,
      file = spec$file,
      result = spec$result,
      log = log,
      backend = backend,
      id = id,
      process = process
    ),
    class = "sasonr_job"
  )
}

ide_job_inform <- function(job) {
  read <- paste0("res <- readRDS(", deparse(job$result), ")")
  msg <- if (identical(job$backend, "rstudio")) {
    c(
      "i" = "{.file {job$name}} runs as a background job (Background Jobs pane).",
      " " = "When it has ended: {.code {read}}"
    )
  } else {
    c(
      "i" = "{.file {job$name}} runs in a background R process.",
      " " = "The log is written to {.file {job$log}}.",
      " " = "When it has ended: {.code {read}}"
    )
  }
  cli::cli_inform(msg, class = c("sasonr_job_started", "sasonr_message"))
}
