# Error navigation (spec 13, step 3): the diagnostics model, the temporary
# program copies, the Markers pane adapter and the links in the printed log.
# The IDE is mocked (helper-ide.R).

dg_prog <- "data a;\n  x = 1;\nrun;\ndata c;\n  set a;\n  drop z;\nrun;\ndata d;\n  x = 1 +;\nrun;\n"
dg_clean <- "data e;\n  x = 2;\nrun;\n"

# An interactive session in an IDE with the capabilities `...` (fake_caps());
# the calls of the Markers pane are recorded in `seen$calls`.
dg_local_ide <- function(..., env = parent.frame()) {
  local_ide_clean(env)
  caps <- fake_caps(...)
  seen <- new.env()
  seen$calls <- list()
  local_mocked_bindings(
    ide_interactive = function() caps$interactive,
    ide_caps = function(refresh = FALSE) caps,
    ide_markers_api = function(markers) {
      seen$calls <- c(seen$calls, list(markers))
      invisible()
    },
    .env = env
  )
  withr::local_options(viewer = NULL, .local_envir = env)
  seen
}

dg_print <- function(x) paste(utils::capture.output(print(x)), collapse = "\n")

test_that("the diagnostics give file, line, column, type and message", {
  seen <- dg_local_ide(interactive = FALSE)
  res <- sas_run(on_error = "sas", dg_prog)
  d <- sas_markers(res)
  expect_named(d, c("file", "line", "column", "type", "message"))
  expect_identical(d$type, c("ERROR", "WARNING"))
  expect_identical(d$line, c(9L, 10L))
  expect_identical(d$column, c(NA_integer_, NA_integer_))
  expect_identical(d$message[[1]], "ERROR: unexpected ';' in expression")
  expect_match(d$message[[2]], "^WARNING: The data set WORK.D may be incomplete")
  # the temporary copy holds the program with the line numbers of the log
  expect_identical(unique(d$file), d$file[[1]])
  expect_identical(
    normalizePath(dirname(d$file[[1]])),
    normalizePath(file.path(tempdir(), "sasonr"))
  )
  expect_identical(readLines(d$file[[1]])[9], "  x = 1 +;")
  # not interactive: no call of the IDE
  expect_length(seen$calls, 0L)
})

test_that("a session gives the copies <session>-<n>.sas and every submission", {
  dg_local_ide(interactive = FALSE)
  s <- sas_session()
  withr::defer(sas_session_close(s))
  sas_run(on_error = "sas", dg_prog, session = s)
  sas_run(on_error = "sas", dg_clean, session = s)
  sas_run(on_error = "sas", "data f;\n  y = 1 +;\nrun;\n", session = s)
  d <- sas_markers(s)
  expect_identical(d$type, c("ERROR", "WARNING", "ERROR", "WARNING"))
  expect_identical(basename(d$file), paste0(s$id, "-", c(1, 1, 3, 3), ".sas"))
  expect_identical(d$line, c(9L, 10L, 2L, 3L))
  expect_error(sas_markers(list()), class = "sasonr_error")
})

test_that("the markers are shown after a submission and cleared after a clean one", {
  seen <- dg_local_ide()
  s <- sas_session()
  withr::defer(sas_session_close(s))
  sas_run(on_error = "sas", dg_prog, session = s)
  expect_length(seen$calls, 1L)
  m <- seen$calls[[1]]
  expect_length(m, 2L)
  expect_identical(vapply(m, `[[`, "", "type"), c("error", "warning"))
  expect_identical(vapply(m, `[[`, 1L, "line"), c(9L, 10L))
  expect_identical(vapply(m, `[[`, 1L, "column"), c(1L, 1L))
  expect_identical(basename(m[[1]]$file), paste0(s$id, "-1.sas"))
  expect_identical(m[[1]]$message, "ERROR: unexpected ';' in expression")
  # a clean submission clears them once
  sas_run(on_error = "sas", dg_clean, session = s)
  expect_length(seen$calls, 2L)
  expect_length(seen$calls[[2]], 0L)
  sas_run(on_error = "sas", dg_clean, session = s)
  expect_length(seen$calls, 2L)
  # a run without a session shows its markers too; sas_markers() points to
  # the copy written at its end
  res <- sas_run(on_error = "sas", dg_prog)
  expect_length(seen$calls, 3L)
  expect_identical(sas_markers(res)$file[[1]], seen$calls[[3]][[1]]$file)
})

test_that("the markers are off with the option, without the capability, in knitr", {
  for (case in list(
    list(opt = FALSE, caps = list()),
    list(opt = NULL, caps = list(markers = FALSE)),
    list(opt = NULL, caps = list(interactive = FALSE)),
    list(opt = NULL, caps = list(knitr = TRUE))
  )) {
    seen <- do.call(dg_local_ide, case$caps)
    withr::local_options(sasonr.markers = case$opt)
    sas_run(on_error = "sas", dg_prog)
    expect_length(seen$calls, 0L)
  }
  # sas_markers() still shows them when the option is FALSE
  seen <- dg_local_ide()
  withr::local_options(sasonr.markers = FALSE)
  sas_markers(sas_run(on_error = "sas", dg_prog))
  expect_length(seen$calls, 1L)
})

test_that("markers = TRUE without the Markers pane stops before the run", {
  dg_local_ide(markers = FALSE)
  withr::local_options(sasonr.markers = TRUE)
  s <- sas_session()
  withr::defer(sas_session_close(s))
  expect_error(sas_run(on_error = "sas", dg_clean, session = s), class = "sasonr_ide_unavailable")
  expect_length(ls(s$work), 0L)
})

test_that("a failing Markers call gives one warning and leaves the result unchanged", {
  dg_local_ide()
  local_mocked_bindings(ide_markers_api = function(markers) stop("no pane"))
  expect_warning(res <- sas_run(on_error = "sas", dg_prog), class = "sasonr_ide_warning")
  expect_no_warning(res2 <- sas_run(on_error = "sas", dg_prog))
  withr::local_options(sasonr.ide = FALSE)
  ref <- sas_run(on_error = "sas", dg_prog)
  expect_identical(res$log, ref$log)
  expect_identical(res2$work, ref$work)
})

test_that("non-interactive and knitr: no IDE call and the same printed text", {
  withr::local_options(sasonr.ide = FALSE)
  ref <- dg_print(sas_run(on_error = "sas", dg_prog))
  withr::local_options(sasonr.ide = NULL)
  for (caps in list(list(interactive = FALSE), list(knitr = TRUE))) {
    seen <- do.call(dg_local_ide, caps)
    withr::local_options(cli.hyperlink = TRUE, cli.hyperlink_file = TRUE)
    out <- dg_print(sas_run(on_error = "sas", dg_prog))
    expect_identical(out, ref)
    expect_length(seen$calls, 0L)
  }
})

test_that("without a Markers pane the ERROR and WARNING lines are links", {
  for (style in c("plain", "ansi")) {
    withr::local_options(
      sasonr.log_style = if (style == "plain") "plain",
      cli.num_colors = if (style == "ansi") 256L else 1L
    )
    withr::local_options(sasonr.ide = FALSE)
    ref <- dg_print(sas_run(on_error = "sas", dg_prog))
    withr::local_options(sasonr.ide = NULL)
    seen <- dg_local_ide(markers = FALSE, ide = "positron")
    withr::local_options(cli.hyperlink = TRUE, cli.hyperlink_file = TRUE)
    s <- sas_session()
    res <- sas_run(on_error = "sas", dg_prog, session = s)
    sas_session_close(s)
    out <- dg_print(res)
    links <- regmatches(out, gregexpr("\033\\]8;[^\a]*;[^\a]+\a", out))[[1]]
    expect_length(links, 2L)
    expect_match(links[[1]], paste0(s$id, "-1.sas"), fixed = TRUE)
    expect_match(links[[1]], "line = 9", fixed = TRUE)
    expect_match(links[[2]], "line = 10", fixed = TRUE)
    # the text is the same; only the links are added
    bare <- gsub("\033\\]8;[^\a]*;[^\a]*\a", "", out)
    expect_identical(bare, ref)
    # the result itself is unchanged
    expect_false(any(grepl("\033", res$log, fixed = TRUE)))
    expect_length(seen$calls, 0L)
  }
})

test_that("links: off with the option or without support; RStudio uses markers", {
  withr::local_options(sasonr.ide = FALSE, sasonr.log_style = "plain")
  ref <- dg_print(sas_run(on_error = "sas", dg_prog))
  withr::local_options(sasonr.ide = NULL)
  # off by option
  dg_local_ide(markers = FALSE)
  withr::local_options(cli.hyperlink = TRUE, cli.hyperlink_file = TRUE)
  withr::local_options(sasonr.hyperlinks = FALSE)
  expect_identical(dg_print(sas_run(on_error = "sas", dg_prog)), ref)
  # no hyperlink support in the console
  dg_local_ide(markers = FALSE, hyperlinks = FALSE)
  expect_identical(dg_print(sas_run(on_error = "sas", dg_prog)), ref)
  # with the Markers pane the links are added only when asked for
  dg_local_ide()
  withr::local_options(sasonr.hyperlinks = NULL)
  expect_identical(dg_print(sas_run(on_error = "sas", dg_prog)), ref)
  withr::local_options(sasonr.hyperlinks = TRUE)
  expect_match(dg_print(sas_run(on_error = "sas", dg_prog)), "\033]8;", fixed = TRUE)
})

test_that("a failing link handler prints the log as it is", {
  withr::local_options(sasonr.ide = FALSE, sasonr.log_style = "plain")
  ref <- dg_print(sas_run(on_error = "sas", dg_prog))
  withr::local_options(sasonr.ide = NULL)
  dg_local_ide(markers = FALSE)
  local_mocked_bindings(ide_links_add = function(lines, x) stop("broken"))
  withr::local_options(cli.hyperlink = TRUE, cli.hyperlink_file = TRUE)
  res <- sas_run(on_error = "sas", dg_prog)
  expect_identical(suppressWarnings(dg_print(res)), ref)
})

test_that("the place of a message gives the line and column", {
  ev <- log_events_table(
    list(
      list(
        seq = 1L,
        step = 1L,
        phase = "run",
        id = "raw",
        kind = "error",
        text = "ERROR 22-322: x",
        at = c(3L, 7L),
        src = 4L
      ),
      list(
        seq = 2L,
        step = 1L,
        phase = "run",
        id = "raw",
        kind = "warning",
        text = c("WARNING: y", "         z"),
        places = data.frame(line = 5L, col = 2L, count = 1L),
        src = 6L
      ),
      list(
        seq = 3L,
        step = 1L,
        phase = "run",
        id = "raw",
        kind = "note",
        text = "NOTE: n",
        src = 6L
      ),
      list(
        seq = 4L,
        step = 1L,
        phase = "run",
        id = "raw",
        kind = "put",
        text = "ERROR: put text",
        src = 6L
      ),
      list(
        seq = 5L,
        step = 0L,
        phase = "run",
        id = "raw",
        kind = "error",
        text = "ERROR: e",
        src = 0L
      )
    ),
    list(`1` = list(lines = character())),
    1L
  )
  d <- ide_diag_model(ev)
  expect_identical(d$line, c(3L, 5L, 1L))
  expect_identical(d$column, c(7L, 2L, NA_integer_))
  expect_identical(d$type, c("ERROR", "WARNING", "ERROR"))
  expect_identical(d$message[[2]], "WARNING: y z")
})
