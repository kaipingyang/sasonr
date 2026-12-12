# The log tab (spec 13, step 7): the session log as a .log file, opened
# with rstudioapi::navigateToFile() at its last line.  The IDE is mocked
# (helper-ide.R).

lt_first <- "
data a;
  input x;
  put x=;
  datalines;
1
2
;
run;
"

lt_second <- "
data b;
  set a;
  y = x + 1;
run;
"

# An interactive session in an IDE that opens files at a line; the calls
# are recorded in `seen$calls` (file, line).  `api` replaces the
# recording adapter.
lt_local_ide <- function(api = NULL, env = parent.frame(), ...) {
  local_ide_clean(env)
  seen <- new.env()
  seen$calls <- list()
  api <- api %||%
    function(file, line, ...) {
      seen$calls[[length(seen$calls) + 1L]] <- list(file = file, line = line)
      TRUE
    }
  caps <- fake_caps(...)
  local_mocked_bindings(
    ide_interactive = function() TRUE,
    ide_caps = function(refresh = FALSE) caps,
    ide_logtab_api = api,
    .env = env
  )
  withr::local_options(knitr.in.progress = NULL, .local_envir = env)
  seen
}

lt_file <- function(s) file.path(tempdir(), "sasonr", paste0(s$id, ".log"))

test_that("the log tab is off by default", {
  seen <- lt_local_ide()
  s <- sas_session()
  withr::defer(sas_session_close(s))
  sas_run(lt_first, session = s)
  expect_length(seen$calls, 0L)
  expect_false(file.exists(lt_file(s)))
})

test_that("the file holds the plain session log, the text the console prints", {
  seen <- lt_local_ide()
  withr::local_options(sasonr.log_tab = TRUE)
  s <- sas_session()
  withr::defer(sas_session_close(s))
  r1 <- sas_run(lt_first, session = s)
  f <- lt_file(s)
  expect_identical(readLines(f), r1$log)
  expect_false(any(grepl("\033[", readLines(f), fixed = TRUE)))
  expect_length(seen$calls, 1L)
  expect_identical(normalizePath(seen$calls[[1]]$file), normalizePath(f))
  # the cursor at the end of the log
  expect_identical(seen$calls[[1]]$line, length(r1$log))
})

test_that("each submission rewrites the file with the whole session log", {
  seen <- lt_local_ide()
  withr::local_options(sasonr.log_tab = TRUE)
  s <- sas_session()
  withr::defer(sas_session_close(s))
  r1 <- sas_run(lt_first, session = s)
  r2 <- sas_run(lt_second, session = s)
  lines <- readLines(lt_file(s))
  expect_identical(lines, c(r1$log, r2$log))
  expect_identical(lines, as.character(sas_log(s)))
  expect_length(seen$calls, 2L)
  expect_identical(seen$calls[[2]]$line, length(lines))
})

test_that("the environment variable turns the log tab on", {
  seen <- lt_local_ide()
  withr::local_envvar(SASONR_LOG_TAB = "true")
  s <- sas_session()
  withr::defer(sas_session_close(s))
  sas_run(lt_first, session = s)
  expect_length(seen$calls, 1L)
})

test_that("sas_log_tab() opens the tab while the option is off", {
  seen <- lt_local_ide()
  s <- sas_session()
  withr::defer(sas_session_close(s))
  r1 <- sas_run(lt_first, session = s)
  f <- sas_log_tab(s)
  expect_identical(normalizePath(f), normalizePath(lt_file(s)))
  expect_identical(readLines(f), r1$log)
  expect_length(seen$calls, 1L)
  expect_identical(seen$calls[[1]]$line, length(r1$log))
  expect_error(sas_log_tab(list()), class = "sasonr_error")
})

test_that("a session without submissions gives an empty file at line 1", {
  seen <- lt_local_ide()
  s <- sas_session()
  withr::defer(sas_session_close(s))
  f <- sas_log_tab(s)
  expect_identical(readLines(f), character())
  expect_identical(seen$calls[[1]]$line, 1L)
})

test_that("the file is deleted when the session is closed", {
  lt_local_ide()
  withr::local_options(sasonr.log_tab = TRUE)
  s <- sas_session()
  sas_run(lt_first, session = s)
  f <- lt_file(s)
  expect_true(file.exists(f))
  sas_session_close(s)
  expect_false(file.exists(f))
})

test_that("a run without a session opens no log tab", {
  seen <- lt_local_ide()
  withr::local_options(sasonr.log_tab = TRUE)
  sas_run(lt_first)
  expect_length(seen$calls, 0L)
})

test_that("no IDE call outside an interactive session, in knitr or with sasonr.ide = FALSE", {
  seen <- lt_local_ide()
  withr::local_options(sasonr.log_tab = TRUE)
  s <- sas_session()
  withr::defer(sas_session_close(s))
  withr::with_options(list(sasonr.ide = FALSE), sas_run(lt_first, session = s))
  expect_length(seen$calls, 0L)
  local_mocked_bindings(ide_caps = function(refresh = FALSE) fake_caps(knitr = TRUE))
  sas_run(lt_first, session = s)
  expect_length(seen$calls, 0L)
  local_mocked_bindings(
    ide_interactive = function() FALSE,
    ide_caps = function(refresh = FALSE) fake_caps(interactive = FALSE)
  )
  sas_run(lt_first, session = s)
  expect_length(seen$calls, 0L)
  # the explicit call writes the file and opens nothing
  f <- sas_log_tab(s)
  expect_identical(readLines(f), as.character(sas_log(s)))
  expect_length(seen$calls, 0L)
})

test_that("TRUE without the capability fails before the submission runs", {
  seen <- lt_local_ide(navigate = FALSE)
  s <- sas_session()
  withr::defer(sas_session_close(s))
  # off by default: nothing happens
  expect_no_warning(sas_run(lt_first, session = s))
  withr::local_options(sasonr.log_tab = TRUE)
  expect_error(sas_run(lt_second, session = s), class = "sasonr_ide_unavailable")
  expect_false("b" %in% ls(s$work))
  expect_identical(s$submissions, 1L)
  expect_false(s$busy)
  expect_length(seen$calls, 0L)
  # the explicit call writes the file and opens nothing
  expect_true(file.exists(sas_log_tab(s)))
  expect_length(seen$calls, 0L)
})

test_that("a failing navigateToFile() gives one warning and leaves the results unchanged", {
  lt_local_ide(api = function(file, line, ...) stop("no editor"))
  withr::local_options(sasonr.log_tab = TRUE)
  s <- sas_session()
  withr::defer(sas_session_close(s))
  expect_warning(r1 <- sas_run(lt_first, session = s), class = "sasonr_ide_warning")
  expect_no_warning(r2 <- sas_run(lt_second, session = s))
  expect_identical(r1$status, "ok")
  expect_identical(r1$log, sas_run(lt_first)$log)
  expect_true("b" %in% ls(s$work))
  # the file is still written
  expect_identical(readLines(lt_file(s)), c(r1$log, r2$log))
})

test_that("sas_log_tab() files are deleted on close with the option off", {
  lt_local_ide()
  s <- sas_session()
  sas_run(lt_first, session = s)
  f <- sas_log_tab(s)
  expect_true(file.exists(f))
  sas_session_close(s)
  expect_false(file.exists(f))
})

test_that("an invalid SASONR_IDE stops sas_log_tab() before the file is written", {
  seen <- lt_local_ide()
  s <- sas_session()
  withr::defer(sas_session_close(s))
  withr::local_envvar(SASONR_IDE = "maybe")
  expect_error(sas_log_tab(s), class = "sasonr_ide_option")
  expect_false(file.exists(lt_file(s)))
  expect_length(seen$calls, 0L)
})

test_that("the file is UTF-8, also for non-ASCII and latin1 text", {
  seen <- lt_local_ide()
  withr::local_options(sasonr.log_tab = TRUE)
  s <- sas_session()
  withr::defer(sas_session_close(s))
  r1 <- sas_run("data a;\n  x = 'café µg';\n  put x=;\nrun;", session = s)
  lines <- readLines(lt_file(s), encoding = "UTF-8")
  expect_identical(lines, enc2utf8(r1$log))
  expect_true(any(grepl("café µg", lines, fixed = TRUE)))
  # a latin1 string in the model is written as UTF-8
  latin <- iconv("x=café", "UTF-8", "latin1")
  Encoding(latin) <- "latin1"
  local_mocked_bindings(ide_logtab_lines = function(session) c("NOTE: a", latin))
  f <- ide_logtab_write(s)
  raw <- readBin(f, "raw", file.size(f))
  expect_identical(raw, charToRaw(enc2utf8(paste0("NOTE: a\n", "x=café\n"))))
  expect_identical(attr(f, "lines"), 2L)
})

# A mocked RStudio editor for the adapter: `reload_after` polls of the
# editor show the old text and the cursor where navigateToFile() left it
# before the reload (the end of the old text, line `old`).
lt_editor <- function(f, reload_after, old = 6L, path = f, env = parent.frame()) {
  ed <- new.env()
  ed$nav <- 0L
  ed$polls <- 0L
  ed$cursor <- 1L
  local_mocked_bindings(
    navigateToFile = function(file, line = -1L, column = -1L, ...) {
      ed$nav <- ed$nav + 1L
      ed$cursor <- if (ed$polls >= reload_after) line else old
      invisible()
    },
    getSourceEditorContext = function(...) {
      ed$polls <- ed$polls + 1L
      list(
        path = path,
        contents = character(),
        selection = list(list(range = list(start = c(row = ed$cursor, column = 1))))
      )
    },
    .package = "rstudioapi",
    .env = env
  )
  ed
}

test_that("in RStudio the adapter moves the cursor again until it is on the line", {
  skip_if_not_installed("rstudioapi")
  f <- withr::local_tempfile(lines = paste("line", 1:11))
  local_mocked_bindings(ide_has_fun = function(name) TRUE)
  # the reload comes after two polls
  ed <- lt_editor(f, reload_after = 2L)
  expect_true(ide_logtab_api(f, 11L, "rstudio"))
  expect_identical(ed$cursor, 11L)
  expect_gt(ed$nav, 1L)
  # the reload came before the first poll, the cursor is still at the old end
  ed <- lt_editor(f, reload_after = 0L)
  ed$polls <- 0L
  local_mocked_bindings(
    navigateToFile = function(file, line = -1L, column = -1L, ...) {
      ed$nav <- ed$nav + 1L
      # the first call lands before the reload, the later ones after it
      ed$cursor <- if (ed$nav == 1L) 6L else line
      invisible()
    },
    .package = "rstudioapi"
  )
  expect_true(ide_logtab_api(f, 11L, "rstudio"))
  expect_identical(ed$cursor, 11L)
  expect_identical(ed$nav, 2L)
  # the cursor already on the line: one call
  ed <- lt_editor(f, reload_after = 0L)
  expect_true(ide_logtab_api(f, 11L, "rstudio"))
  expect_identical(ed$nav, 1L)
})

test_that("the adapter stops early and stays bounded", {
  skip_if_not_installed("rstudioapi")
  f <- withr::local_tempfile(lines = paste("line", 1:11))
  local_mocked_bindings(ide_has_fun = function(name) TRUE)
  # other IDEs: no polling at all
  ed <- lt_editor(f, reload_after = 100L)
  expect_false(ide_logtab_api(f, 11L, "positron"))
  expect_identical(ed$polls, 0L)
  expect_identical(ed$nav, 1L)
  # another file in the editor: stop at the first poll
  ed <- lt_editor(f, reload_after = 0L, path = "other.R")
  expect_false(ide_logtab_api(f, 11L, "rstudio"))
  expect_identical(ed$polls, 1L)
  # no editor context: stop at the first poll
  local_mocked_bindings(getSourceEditorContext = function(...) NULL, .package = "rstudioapi")
  expect_false(ide_logtab_settle(f, 11L))
  local_mocked_bindings(
    getSourceEditorContext = function(...) stop("no context"),
    .package = "rstudioapi"
  )
  expect_false(ide_logtab_settle(f, 11L))
  # a cursor that never arrives: give up after `wait`
  ed <- lt_editor(f, reload_after = 1e6L)
  expect_false(ide_logtab_settle(f, 11L, wait = 0.2))
  # without getSourceEditorContext(): no wait
  local_mocked_bindings(ide_has_fun = function(name) FALSE)
  expect_false(ide_logtab_settle(f, 11L))
})

test_that("the adapter gives up after `wait` in bounded time", {
  skip_if_not_perf()
  skip_if_not_installed("rstudioapi")
  f <- withr::local_tempfile(lines = paste("line", 1:11))
  local_mocked_bindings(ide_has_fun = function(name) TRUE)
  ed <- lt_editor(f, reload_after = 1e6L)
  t0 <- Sys.time()
  expect_false(ide_logtab_settle(f, 11L, wait = 0.2))
  expect_lt(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1)
})
