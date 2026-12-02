# Background runs (spec 13, step 6): sas_run_job() as an RStudio background
# job or a callr process, both mocked; the background process itself
# (ide_job_run()) runs here.

jb_prog <- "data trial;\n  input id dose;\n  datalines;\n1 10\n2 20\n;\nrun;\nproc means data=trial n mean; var dose; run;"

jb_file <- function(env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  f <- file.path(dir, "prog.sas")
  writeLines(jb_prog, f)
  f
}

# An IDE (fake_caps(...)) whose job calls are recorded in `calls`.
jb_local_ide <- function(..., fail = FALSE, env = parent.frame()) {
  local_ide_clean(env)
  calls <- new.env()
  calls$rstudio <- list()
  calls$callr <- list()
  caps <- fake_caps(...)
  # the job files go to a temporary user cache; the installed-copy check is
  # left out (the tests run a development copy)
  calls$cache <- withr::local_tempdir(.local_envir = env)
  withr::local_envvar(R_USER_CACHE_DIR = calls$cache, .local_envir = env)
  local_mocked_bindings(
    ide_caps = function(refresh = FALSE) caps,
    ide_job_check_install = function() invisible(),
    ide_job_rstudio_api = function(script, name, dir) {
      if (fail) {
        stop("jobs are off")
      }
      calls$rstudio[[length(calls$rstudio) + 1L]] <- list(script = script, name = name, dir = dir)
      list(id = "job-1")
    },
    ide_job_callr_api = function(spec) {
      calls$callr[[length(calls$callr) + 1L]] <- spec
      structure(list(is_alive = function() FALSE), class = "fake_process")
    },
    .env = env
  )
  calls
}

test_that("in RStudio the program runs as a background job", {
  calls <- jb_local_ide()
  f <- jb_file()
  expect_message(job <- sas_run_job(f), "background job", class = "sasonr_job_started")
  expect_s3_class(job, "sasonr_job")
  expect_identical(job$backend, "rstudio")
  expect_identical(job$id, "job-1")
  expect_length(calls$rstudio, 1L)
  expect_length(calls$callr, 0L)
  expect_identical(calls$rstudio[[1]]$name, "prog.sas")
  # the script loads the library paths and runs the spec
  script <- readLines(calls$rstudio[[1]]$script)
  expect_match(script[[1]], "^[.]libPaths[(]")
  expect_match(script[[2]], "ide_job_run")
  expect_false(file.exists(job$result))
})

test_that("the job writes the result sas_run() gives, with a line per step", {
  calls <- jb_local_ide()
  f <- jb_file()
  suppressMessages(job <- sas_run_job(f, name = "my run"))
  expect_identical(job$name, "my run")
  spec_path <- sub(".*ide_job_run[(]\"(.*)\"[)]$", "\\1", readLines(calls$rstudio[[1]]$script)[[2]])
  out <- capture.output(res <- ide_job_run(spec_path))
  expect_true(file.exists(job$result))
  saved <- readRDS(job$result)
  ref <- sas_run(jb_prog)
  expect_identical(saved$work, ref$work)
  expect_identical(saved$listing, ref$listing)
  expect_identical(saved$log, ref$log)
  expect_identical(sum(grepl("^Step [0-9]+ finished", out)), 2L)
  expect_true(any(grepl("The MEANS Procedure", out)))
  # the progress subscriber is gone afterwards
  expect_null(.hooks$step_finished$job_progress)
})

test_that("elsewhere the program runs in a callr process", {
  skip_if_not_installed("callr")
  calls <- jb_local_ide(jobs = FALSE, ide = "positron")
  f <- jb_file()
  res_file <- file.path(dirname(f), "keep.rds")
  expect_message(
    job <- sas_run_job(f, result = res_file, work = list(extra = data.frame(x = 1))),
    "background R process"
  )
  expect_identical(job$backend, "callr")
  expect_length(calls$rstudio, 0L)
  spec <- calls$callr[[1]]
  expect_identical(spec$result, normalizePath(res_file, mustWork = FALSE))
  expect_identical(job$log, sub("[.]rds$", ".log", job$result))
  expect_named(spec$args, "work")
  expect_length(ide_env$jobs, 1L)
  # the (mocked) process is gone without a result: failed
  expect_output(print(job), "Status:   failed: the process ended without a result")
})

test_that("options(sasonr.jobs = FALSE) and a non-interactive session use callr", {
  skip_if_not_installed("callr")
  calls <- jb_local_ide()
  withr::local_options(sasonr.jobs = FALSE)
  suppressMessages(job <- sas_run_job(jb_file()))
  expect_identical(job$backend, "callr")
  calls2 <- jb_local_ide(interactive = FALSE)
  suppressMessages(job <- sas_run_job(jb_file()))
  expect_identical(job$backend, "callr")
  expect_length(calls2$rstudio, 0L)
})

test_that("a failing job call warns once and falls back to callr", {
  skip_if_not_installed("callr")
  calls <- jb_local_ide(fail = TRUE)
  expect_warning(
    suppressMessages(job <- sas_run_job(jb_file())),
    class = "sasonr_ide_warning"
  )
  expect_identical(job$backend, "callr")
  expect_length(calls$callr, 1L)
})

test_that("without jobs and without callr sas_run_job() fails loud", {
  jb_local_ide(jobs = FALSE)
  local_mocked_bindings(ide_job_has_callr = function() FALSE)
  expect_error(sas_run_job(jb_file()), "callr", class = "sasonr_ide_unavailable")
})

test_that("sasonr.jobs = TRUE without background jobs fails loud", {
  jb_local_ide(jobs = FALSE)
  withr::local_options(sasonr.jobs = TRUE)
  expect_error(sas_run_job(jb_file()), class = "sasonr_ide_unavailable")
})

test_that("the arguments are checked", {
  jb_local_ide()
  f <- jb_file()
  expect_error(sas_run_job(file.path(dirname(f), "none.sas")), class = "sasonr_error")
  s <- sas_session()
  withr::defer(sas_session_close(s))
  expect_error(sas_run_job(f, session = s), "another R process", class = "sasonr_error")
  expect_error(sas_run_job(f, 1), "named", class = "sasonr_error")
  expect_error(sas_run_job(f, result = 1), class = "sasonr_error")
  expect_error(
    sas_run_job(f, result = "/no/such/dir/x.rds"),
    "does not exist",
    class = "sasonr_error"
  )
})

# The spec file of the RStudio job started last.
jb_spec_path <- function(calls) {
  sub(
    ".*ide_job_run[(]\"(.*)\"[)]$",
    "\\1",
    readLines(calls$rstudio[[length(calls$rstudio)]]$script)[[2]]
  )
}

test_that("the job files go to the jobs folder of the user cache", {
  calls <- jb_local_ide()
  suppressMessages(job <- sas_run_job(jb_file()))
  dir <- normalizePath(file.path(calls$cache, "R", "sasonr", "jobs"), mustWork = FALSE)
  expect_identical(normalizePath(dirname(job$result)), dir)
  expect_match(basename(job$result), "^prog-.*[.]rds$")
  expect_identical(readLines(job$status), "running")
  expect_output(print(job), "Status:   running")
})

test_that("the job takes the sasonr options and variables of the console, not the IDE ones", {
  calls <- jb_local_ide()
  withr::local_options(
    sasonr.center = TRUE,
    sasonr.step_notes = FALSE,
    sasonr.results_page = TRUE,
    sasonr.view_rows = 5
  )
  withr::local_envvar(SASONR_SASHELP_DIR = "/data/sashelp", SASONR_MARKERS = "false")
  suppressMessages(sas_run_job(jb_file()))
  spec <- readRDS(jb_spec_path(calls))
  expect_true(spec$options$sasonr.center)
  expect_false(spec$options$sasonr.step_notes)
  expect_false(any(
    c("sasonr.results_page", "sasonr.view_rows", "sasonr.ide") %in% names(spec$options)
  ))
  expect_identical(spec$envvars$SASONR_SASHELP_DIR, "/data/sashelp")
  expect_null(spec$envvars$SASONR_MARKERS)
  # the background process sets them while the program runs, then restores
  seen <- NULL
  local_mocked_bindings(sas_run = function(code, ...) {
    seen <<- list(
      center = getOption("sasonr.center"),
      ide = getOption("sasonr.ide"),
      dir = Sys.getenv("SASONR_SASHELP_DIR")
    )
    stop("stop here")
  })
  withr::local_options(sasonr.center = FALSE)
  withr::local_envvar(SASONR_SASHELP_DIR = NA)
  expect_error(capture.output(ide_job_run(jb_spec_path(calls))), "stop here")
  expect_identical(seen, list(center = TRUE, ide = FALSE, dir = "/data/sashelp"))
  expect_false(getOption("sasonr.center"))
  expect_identical(Sys.getenv("SASONR_SASHELP_DIR"), "")
})

test_that("the option sasonr.center changes the listing of the job as in the console", {
  calls <- jb_local_ide()
  withr::local_options(sasonr.center = TRUE)
  suppressMessages(job <- sas_run_job(jb_file()))
  withr::local_options(sasonr.center = FALSE)
  capture.output(ide_job_run(jb_spec_path(calls)))
  withr::local_options(sasonr.center = TRUE)
  expect_identical(readRDS(job$result)$listing, sas_run(jb_prog)$listing)
})

test_that("an R error leaves no result, a failed status, and no spec file", {
  calls <- jb_local_ide()
  suppressMessages(job <- sas_run_job(jb_file(), level = "L3"))
  path <- jb_spec_path(calls)
  local_mocked_bindings(sas_run = function(code, ...) stop("the engine broke"))
  expect_error(capture.output(ide_job_run(path)), "the engine broke")
  expect_false(file.exists(job$result))
  expect_identical(readLines(job$status), "failed: the engine broke")
  expect_output(print(job), "Status:   failed: the engine broke")
  expect_false(file.exists(path))
  expect_false(file.exists(sub("[.]rds$", ".R", path)))
})

test_that("a finished job removes its spec and script and says done", {
  calls <- jb_local_ide()
  suppressMessages(job <- sas_run_job(jb_file()))
  path <- jb_spec_path(calls)
  capture.output(ide_job_run(path))
  expect_false(file.exists(path))
  expect_false(file.exists(sub("[.]rds$", ".R", path)))
  expect_output(print(job), "Status:   done")
})

test_that("an earlier result of the same name is removed when the job starts", {
  calls <- jb_local_ide()
  f <- jb_file()
  res_file <- file.path(dirname(f), "keep.rds")
  saveRDS("old result", res_file)
  writeLines("old log", sub("[.]rds$", ".log", res_file))
  suppressMessages(job <- sas_run_job(f, result = res_file))
  expect_false(file.exists(res_file))
  expect_false(file.exists(sub("[.]rds$", ".log", res_file)))
  expect_identical(readLines(job$status), "running")
})

test_that("the callr process gets the spec, the library paths, the log and the profile", {
  skip_if_not_installed("callr")
  local_ide_clean()
  got <- NULL
  local_mocked_bindings(r_bg = function(...) got <<- list(...), .package = "callr")
  spec <- list(path = "/x/job-1.rds", log = "/x/prog.log")
  ide_job_callr_api(spec)
  expect_identical(got[[1]], ide_job_run)
  expect_identical(got$args, list("/x/job-1.rds"))
  expect_identical(got$libpath, .libPaths())
  expect_identical(got$stdout, "/x/prog.log")
  expect_identical(got$stderr, "2>&1")
  expect_true(got$package)
  expect_true(got$user_profile)
  expect_true(got$supervise)
})

test_that("a sasonr that is not the installed one gives a warning", {
  local_ide_clean()
  lib <- withr::local_tempdir()
  dir.create(file.path(lib, "sasonr"))
  writeLines(c("Package: sasonr", "Version: 0.0.0.1"), file.path(lib, "sasonr", "DESCRIPTION"))
  withr::local_libpaths(lib, action = "prefix")
  expect_warning(ide_job_check_install(), "0.0.0.1", class = "sasonr_job_version")
  withr::local_libpaths(withr::local_tempdir(), action = "replace")
  expect_error(ide_job_check_install(), class = "sasonr_ide_unavailable")
})
