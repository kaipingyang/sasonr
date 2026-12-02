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
  local_mocked_bindings(
    ide_caps = function(refresh = FALSE) caps,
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
  expect_output(print(job), "Running:  no")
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
