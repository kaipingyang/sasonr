# The addins (spec 13, step 6): the code of the document or the selection,
# the session `sasonr_session`, and the editor calls, which are mocked
# (helper-ide.R for the capabilities).

ad_prog <- "data trial;\n  input id dose;\n  datalines;\n1 10\n2 20\n;\nrun;\nproc print data=trial; run;"

# An editor context as rstudioapi::getSourceEditorContext() returns it.
ad_ctx <- function(contents, path = "", sel_text = "", row = 1L) {
  list(
    id = "doc1",
    path = path,
    contents = contents,
    selection = list(list(
      range = list(start = c(row = row, column = 1L), end = c(row = row, column = 1L)),
      text = sel_text
    ))
  )
}

# A file on disk (the document of the editor has a path that exists).
ad_file <- function(name, env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  path <- file.path(dir, name)
  writeLines("", path)
  path
}

# An interactive session in an IDE with an editor holding `ctx`; the
# session of the addins lives in `calls$env`, saves are recorded.
ad_local_ide <- function(ctx, fail = FALSE, env = parent.frame()) {
  local_ide_clean(env)
  calls <- new.env()
  calls$saved <- character()
  calls$env <- new.env()
  local_mocked_bindings(
    ide_interactive = function() TRUE,
    ide_caps = function(refresh = FALSE) fake_caps(),
    ide_addin_editor_api = function() {
      if (fail) {
        stop("no editor here")
      }
      ctx
    },
    ide_addin_save_api = function(id) {
      calls$saved <- c(calls$saved, id)
      invisible(TRUE)
    },
    ide_addin_env = function() calls$env,
    # (the dialog of missing WORK data sets: test-ide-work-data.R)
    ide_work_gadget_ok = function(...) FALSE,
    .env = env
  )
  withr::local_options(
    viewer = NULL,
    connectionObserver = NULL,
    knitr.in.progress = NULL,
    sasonr.results_page = FALSE,
    sasonr.markers = FALSE,
    sasonr.connections = FALSE,
    sasonr.hyperlinks = FALSE,
    .local_envir = env
  )
  withr::defer(
    if (inherits(calls$env$sasonr_session, "SasSession")) {
      sas_session_close(calls$env$sasonr_session)
    },
    envir = env
  )
  calls
}

test_that("the code of a document is all its lines", {
  ctx <- ad_ctx(c("data a;", "  x = 1;", "run;"))
  expect_identical(ide_addin_file_code(ctx), "data a;\n  x = 1;\nrun;")
})

test_that("the code of a selection is its text, or the line of the cursor", {
  lines <- c("data a;", "  x = 1;", "run;")
  expect_identical(ide_addin_selection_code(ad_ctx(lines, sel_text = "x = 1;")), "x = 1;")
  expect_identical(ide_addin_selection_code(ad_ctx(lines, row = 3L)), "run;")
  # several selections are joined, empty ones left out
  ctx <- ad_ctx(lines)
  ctx$selection <- list(
    list(range = list(start = c(1, 1)), text = "data a;"),
    list(range = list(start = c(2, 1)), text = ""),
    list(range = list(start = c(3, 1)), text = "run;")
  )
  expect_identical(ide_addin_selection_code(ctx), "data a;\nrun;")
  # a cursor outside the document gives no code
  expect_identical(ide_addin_selection_code(ad_ctx(lines, row = 9L)), "")
})

test_that("Submit SAS file runs the document in sasonr_session and prints the result", {
  calls <- ad_local_ide(ad_ctx(strsplit(ad_prog, "\n")[[1]], path = ad_file("prog.sas")))
  expect_message(
    out <- capture.output(res <- sasonr_addin_run_file()),
    class = "sasonr_message"
  )
  expect_identical(calls$saved, "doc1")
  s <- calls$env$sasonr_session
  expect_true(inherits(s, "SasSession"))
  expect_s3_class(res, "sasonr_result")
  expect_true(any(grepl("WORK.TRIAL", out)))
  expect_identical(sas_work(s)$trial$dose, c(10, 20))
  # the result is the one sas_run() gives
  ref <- sas_run(ad_prog)
  expect_identical(res$work, ref$work)
  expect_identical(res$listing, ref$listing)
})

test_that("a new document is submitted without saving; the session is kept", {
  calls <- ad_local_ide(ad_ctx(strsplit(ad_prog, "\n")[[1]]))
  suppressMessages(capture.output(sasonr_addin_run_file()))
  expect_identical(calls$saved, character())
  s <- calls$env$sasonr_session
  # a second submission runs in the same session, without a message
  local_mocked_bindings(
    ide_addin_editor_api = function() ad_ctx("data b; set trial; run;", row = 1L)
  )
  expect_no_message(capture.output(res <- sasonr_addin_run_selection()))
  expect_identical(calls$env$sasonr_session, s)
  expect_identical(sas_work(s)$b$id, c(1, 2))
})

test_that("Submit SAS file refuses a document that is not a SAS program", {
  calls <- ad_local_ide(ad_ctx("x <- 1", path = ad_file("analysis.R")))
  expect_error(sasonr_addin_run_file(), class = "sasonr_addin")
  expect_identical(calls$saved, character())
  expect_null(calls$env$sasonr_session)
})

test_that("a variable sasonr_session that is not a session is not replaced", {
  calls <- ad_local_ide(ad_ctx("data a; x = 1; run;"))
  assign("sasonr_session", 42, envir = calls$env)
  expect_error(sasonr_addin_run_selection(), "not a session", class = "sasonr_addin")
  expect_identical(calls$env$sasonr_session, 42)
})

test_that("an empty line submits nothing", {
  calls <- ad_local_ide(ad_ctx(c("data a;", "", "run;"), row = 2L))
  expect_message(res <- sasonr_addin_run_selection(), "Nothing to submit")
  expect_null(res)
  expect_null(calls$env$sasonr_session)
})

test_that("without an editor the addins stop with a clear error", {
  ad_local_ide(NULL, fail = TRUE)
  expect_error(sasonr_addin_run_selection(), "no editor here", class = "sasonr_ide_unavailable")
  # again: the error does not depend on the one warning per session
  expect_error(sasonr_addin_run_file(), "source editor", class = "sasonr_ide_unavailable")
  # an editor without an open document
  local_mocked_bindings(ide_addin_editor_api = function() NULL)
  expect_error(sasonr_addin_run_selection(), class = "sasonr_ide_unavailable")
})

test_that("in a session that is not interactive the editor is not called", {
  local_ide_clean()
  called <- FALSE
  local_mocked_bindings(
    ide_caps = function(refresh = FALSE) fake_caps(interactive = FALSE),
    ide_addin_editor_api = function() {
      called <<- TRUE
      ad_ctx("data a; run;")
    }
  )
  expect_error(sasonr_addin_run_selection(), class = "sasonr_ide_unavailable")
  expect_false(called)
})

test_that("the addins are listed in addins.dcf with their bindings", {
  dcf <- system.file("rstudio", "addins.dcf", package = "sasonr")
  skip_if(!nzchar(dcf), "addins.dcf not found")
  x <- read.dcf(dcf)
  expect_identical(
    unname(x[, "Name"]),
    c("Submit SAS file", "Submit SAS selection", "Manage WORK data")
  )
  expect_identical(
    unname(x[, "Binding"]),
    c("sasonr_addin_run_file", "sasonr_addin_run_selection", "sasonr_addin_work")
  )
  expect_true(all(x[, "Binding"] %in% getNamespaceExports("sasonr")))
})

test_that("a path that is not a file on disk is a new document", {
  calls <- ad_local_ide(ad_ctx(strsplit(ad_prog, "\n")[[1]], path = "Untitled-1"))
  suppressMessages(capture.output(res <- sasonr_addin_run_file()))
  expect_identical(calls$saved, character())
  expect_s3_class(res, "sasonr_result")
})

test_that("an empty document submits nothing, with its own message", {
  calls <- ad_local_ide(ad_ctx(c("", "  ")))
  expect_message(res <- sasonr_addin_run_file(), "the document is empty")
  expect_null(res)
  expect_null(calls$env$sasonr_session)
})
