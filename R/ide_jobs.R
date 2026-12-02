#' Run a long SAS program in the background
#'
#' `sas_run_job()` runs a SAS program file with [sas_run()] in another R
#' process, so the console stays free while it runs. The result is saved to
#' an RDS file when the program ends; read it back with `readRDS()`.
#'
#' @section Where the program runs:
#'
#' * In RStudio it runs as a background job (`rstudioapi::jobRunScript()`).
#'   The Background Jobs pane lists it with its progress: a line per step
#'   as it ends, then the log and the listing.
#' * Elsewhere (Positron, VS Code, a terminal, `Rscript`) it runs in a
#'   background R process of the callr package. The progress lines, the log
#'   and the listing go to a text file next to the result (`.log` instead of
#'   `.rds`). The process is in `job$process`: `job$process$is_alive()`
#'   tells whether it still runs.
#'
#' Without RStudio's background jobs and without the callr package,
#' `sas_run_job()` stops with an error of class `sasonr_ide_unavailable`.
#' `options(sasonr.jobs = FALSE)` uses the callr process in RStudio too (see
#' [sasonr_ide]).
#'
#' @section The background R process:
#'
#' The process starts like a new R session: it reads the startup files
#' (`.Rprofile`) in both cases. Then it takes the settings of the console:
#'
#' * the library paths (`.libPaths()`);
#' * every `sasonr.*` option (`sasonr.center`, `sasonr.on_error`,
#'   `sasonr.strict`, `sasonr.sashelp_dir`, ...) and every `SASONR_*`
#'   environment variable, except those of the IDE features (see
#'   [sasonr_ide]), which are off in the background process.
#'
#' So the program gives the result that `sas_run()` gives in the console.
#' The program file is read as UTF-8 text, as the editor of the IDE reads it.
#'
#' The program runs in a session of its own, as `sas_run(code)` without a
#' session: the WORK data sets of the console session are not there; give
#' data frames with `work =`.
#'
#' The process loads the installed sasonr, not a development copy loaded
#' with `pkgload::load_all()`. When the sasonr of the console is not the
#' installed one, `sas_run_job()` gives a warning of class
#' `sasonr_job_version`.
#'
#' @section The result:
#'
#' The result file is written when the run ends without an R error (an
#' ERROR in the log of the program is not an R error). A status file next to it
#' (`.status`) says `running`, `done`, or `failed:` with the R error; the
#' printed job shows it. A result or log file of an earlier run with the
#' same name is removed when the job starts.
#'
#' Unless `result =` names another file, the files of a job are kept in the
#' user cache directory of sasonr, `tools::R_user_dir("sasonr", "cache")`,
#' in the folder `jobs`. They are kept after R ends (and after a restart of
#' R while a job runs); remove them when they are no longer needed.
#'
#' @param file The SAS program file (`.sas`).
#' @param ... Arguments of [sas_run()]: `work`, `level`, `on_error`. A
#'   `session` cannot be given: the program runs in another R process.
#' @param result The RDS file for the result. `NULL` (the default) is a new
#'   file named after the program in the `jobs` folder of the user cache
#'   directory (`<cache>/jobs/prog-<random>.rds`).
#' @param name The name of the job; the default is the file name.
#' @return A `sasonr_job` object, invisibly: a list with `name`, `file`,
#'   `result` (the RDS file), `status` (the status file), `log` (the log
#'   file of a callr process, otherwise `NULL`), `backend` (`"rstudio"` or
#'   `"callr"`), `id` (the RStudio job) and `process` (the callr process).
#' @examples
#' \dontrun{
#' job <- sas_run_job("long_program.sas")
#' job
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
  ide_job_check_install()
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
  cat("Status:   ", ide_job_status(x), "\n", sep = "")
  cat("Result:   ", x$result, "\n", sep = "")
  if (!is.null(x$log)) {
    cat("Log:      ", x$log, "\n", sep = "")
  }
  invisible(x)
}

# Background runs (spec 13 section 8): the model is the job spec (program,
# arguments of sas_run(), options and environment variables of the console,
# result file), written to an RDS file that the background process reads
# with ide_job_run(); the adapters start that process as an RStudio
# background job (rstudioapi::jobRunScript() through ide_call()) or as a
# callr process.

# The options and environment variables of the IDE features: not passed to
# the background process (its IDE features are off).
ide_job_ide_options <- function() {
  paste0("sasonr.", c("ide", names(ide_features), "view_rows"))
}

# The folder of the job files: <user cache>/jobs (kept across restarts of R).
ide_job_dir <- function() {
  dir <- file.path(tools::R_user_dir("sasonr", "cache"), "jobs")
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  dir
}

# The sasonr that the background process loads is the installed one: a
# warning when the console runs another copy (pkgload::load_all(), another
# version).
ide_job_check_install <- function() {
  inst <- find.package("sasonr", lib.loc = .libPaths(), quiet = TRUE)
  if (!length(inst)) {
    sasonr_abort(
      "sas_run_job() needs sasonr installed in a library of .libPaths(): the background process loads it from there.",
      "sasonr_ide_unavailable"
    )
  }
  inst <- inst[[1]]
  loaded <- tryCatch(getNamespaceInfo("sasonr", "path"), error = function(e) "")
  inst_ver <- tryCatch(
    read.dcf(file.path(inst, "DESCRIPTION"), "Version")[[1]],
    error = function(e) ""
  )
  same_path <- identical(
    normalizePath(loaded, mustWork = FALSE),
    normalizePath(inst, mustWork = FALSE)
  )
  if (!same_path || !identical(inst_ver, as.character(getNamespaceVersion("sasonr")))) {
    rlang::warn(
      paste0(
        "The background process loads the installed sasonr ",
        inst_ver,
        " (",
        inst,
        "), not the sasonr of this R session (",
        getNamespaceVersion("sasonr"),
        ", ",
        loaded,
        "). Install this copy to run it in the background."
      ),
      class = "sasonr_job_version"
    )
  }
  invisible()
}

# The spec of a job, saved to <job dir>/job-<random>.rds.  An earlier
# result, log or status file of the same name is removed first.
ide_job_spec <- function(file, args, result, name) {
  code <- paste(readLines(file, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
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
  base <- sub("[.]rds$", "", result, ignore.case = TRUE)
  opts <- options()
  opts <- opts[grepl("^sasonr[.]", names(opts))]
  opts <- opts[setdiff(names(opts), ide_job_ide_options())]
  env <- Sys.getenv()
  env <- env[grepl("^SASONR_", names(env))]
  env <- env[setdiff(names(env), toupper(sub("^sasonr[.]", "SASONR_", ide_job_ide_options())))]
  spec <- list(
    name = name,
    file = file,
    code = code,
    args = args,
    options = opts,
    envvars = as.list(env),
    result = result,
    log = paste0(base, ".log"),
    status = paste0(base, ".status"),
    path = tempfile("job-", tmpdir = ide_job_dir(), fileext = ".rds")
  )
  unlink(c(spec$result, spec$log, spec$status))
  writeLines("running", spec$status)
  saveRDS(spec, spec$path)
  spec
}

# The background process: set the options and environment variables of the
# console, run the program of the spec in `path`, report each step as it
# ends, save the result and print it.  No IDE feature is used there.  The
# status file says "done" or "failed: <error>"; the spec (it holds a copy of
# `work`) and the script of an RStudio job are removed at the end.
ide_job_run <- function(path) {
  spec <- readRDS(path)
  on.exit(unlink(c(path, sub("[.]rds$", ".R", path))), add = TRUE)
  old <- options(c(spec$options, list(sasonr.ide = FALSE)))
  on.exit(options(old), add = TRUE)
  if (length(spec$envvars)) {
    vars <- names(spec$envvars)
    had <- vars[vars %in% names(Sys.getenv())]
    old_env <- Sys.getenv(had, names = TRUE)
    on.exit(
      {
        Sys.unsetenv(setdiff(vars, had))
        if (length(old_env)) do.call(Sys.setenv, as.list(old_env))
      },
      add = TRUE
    )
    do.call(Sys.setenv, spec$envvars)
  }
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
  res <- tryCatch(
    do.call(sas_run, c(list(spec$code), spec$args)),
    error = function(e) {
      writeLines(paste0("failed: ", gsub("\n", " ", conditionMessage(e))), spec$status)
      stop(e)
    }
  )
  saveRDS(res, spec$result)
  writeLines("done", spec$status)
  cat("\nThe result is saved to ", spec$result, "\n\n", sep = "")
  print(res)
  invisible(res)
}

# The status of a job for print(): the status file, and for a callr
# process that is gone without one, a failure.
ide_job_status <- function(job) {
  st <- tryCatch(readLines(job$status, warn = FALSE)[1], error = function(e) NA_character_)
  if (is.na(st)) {
    return("unknown (no status file)")
  }
  if (identical(st, "running") && !is.null(job$process) && !isTRUE(job$process$is_alive())) {
    return("failed: the process ended without a result (see the log)")
  }
  if (identical(st, "done")) {
    return("done")
  }
  st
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
# `package = TRUE` keeps the namespace of ide_job_run() in the process;
# `user_profile = TRUE` reads .Rprofile, as an RStudio job does.
ide_job_callr_api <- function(spec) {
  callr::r_bg(
    ide_job_run,
    args = list(spec$path),
    libpath = .libPaths(),
    stdout = spec$log,
    stderr = "2>&1",
    supervise = TRUE,
    package = TRUE,
    user_profile = TRUE
  )
}

# Adapter 1: an RStudio background job; NULL when the call fails (one
# warning, then the callr process).
ide_job_start_rstudio <- function(spec, caps = ide_caps()) {
  script <- ide_job_script(spec)
  out <- ide_call(ide_job_rstudio_api, script, spec$name, getwd(), .feature = "jobs", .caps = caps)
  if (is.null(out)) {
    unlink(script)
    return(NULL)
  }
  ide_job_new(spec, "rstudio", id = out$id)
}

# Adapter 2: a callr background process, kept in ide_env$jobs (a process
# whose object is collected is killed).
ide_job_has_callr <- function() rlang::is_installed("callr")

ide_job_start_callr <- function(spec) {
  if (!ide_job_has_callr()) {
    unlink(c(spec$path, spec$status))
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
      status = spec$status,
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
