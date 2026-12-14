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
  expect_identical(d$column, c(10L, NA_integer_))
  expect_identical(
    d$message[[1]],
    "ERROR 22-322: Syntax error, expecting one of the following: a name, a quoted string, a numeric constant, a datetime constant, a missing value, INPUT, PUT."
  )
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
  expect_identical(vapply(m, `[[`, 1L, "column"), c(10L, 1L))
  expect_identical(basename(m[[1]]$file), paste0(s$id, "-1.sas"))
  expect_identical(
    m[[1]]$message,
    "ERROR 22-322: Syntax error, expecting one of the following: a name, a quoted string, a numeric constant, a datetime constant, a missing value, INPUT, PUT."
  )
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


# A result made of events `evs` (lists of kind, text, at, places, src) of one
# submission of session "sessiondg", with `macro` the macro-affected lines.
dg_result <- function(evs, macro = integer()) {
  evs <- lapply(seq_along(evs), function(i) {
    c(list(seq = i, step = 1L, phase = "run", id = "raw"), evs[[i]])
  })
  prog <- list(
    lines = paste("line", 1:9),
    session = "sessiondg",
    submission = 1L,
    macro_lines = macro
  )
  ev <- log_events_table(evs, list(`1` = prog), 1L)
  structure(list(log_events = ev), class = "sasonr_result")
}

test_that("the place of a message gives the line and column", {
  x <- dg_result(
    list(
      list(kind = "error", text = "ERROR 22-322: x", at = c(3L, 7L), src = 4L),
      list(
        kind = "warning",
        text = c("WARNING: y", "         z"),
        places = data.frame(line = 5L, col = 2L, count = 1L),
        src = 6L
      ),
      list(kind = "note", text = "NOTE: n", src = 6L),
      list(kind = "put", text = "ERROR: put text", src = 6L),
      list(kind = "error", text = "ERROR: e", src = 8L)
    )
  )
  d <- ide_diag_model(x$log_events)
  expect_identical(d$line, c(3L, 5L, 8L))
  expect_identical(d$column, c(7L, 2L, NA_integer_))
  expect_identical(d$type, c("ERROR", "WARNING", "ERROR"))
  expect_identical(d$message[[2]], "WARNING: y z")
})

test_that("a message without a place has no line: no marker and no link", {
  local_ide_clean()
  x <- dg_result(list(
    list(kind = "error", text = "ERROR: a", src = 0L),
    list(kind = "error", text = "ERROR: b", src = NA_integer_),
    list(kind = "warning", text = "WARNING: c", src = 4L)
  ))
  d <- sas_markers(x)
  expect_identical(d$line, c(NA_integer_, NA_integer_, 4L))
  expect_identical(d$column, rep(NA_integer_, 3L))
  m <- ide_markers_list(d)
  expect_length(m, 1L)
  expect_identical(m[[1]]$line, 4L)
  withr::local_options(cli.hyperlink = TRUE, cli.hyperlink_file = TRUE)
  lines <- c("ERROR: a", "ERROR: b", "WARNING: c")
  items <- lapply(seq_along(lines), function(i) {
    list(type = c("error", "error", "warning")[[i]], step = 1L, sub = 1L, lines = lines[[i]])
  })
  local_mocked_bindings(log_items = function(ev, echo, compact = FALSE) items)
  out <- ide_links_add(lines, x)
  expect_identical(out[1:2], lines[1:2])
  expect_match(out[[3]], "\033]8;", fixed = TRUE)
  expect_false(grepl(":NA", out[[3]], fixed = TRUE))
  expect_match(out[[3]], "line = 4", fixed = TRUE)
})

test_that("a message on a macro-affected line keeps its line and has no column", {
  local_ide_clean()
  x <- dg_result(
    list(
      list(kind = "error", text = "ERROR: m", at = c(3L, 7L), src = 3L),
      list(kind = "error", text = "ERROR: p", at = c(4L, 2L), src = 4L)
    ),
    macro = 3L
  )
  d <- sas_markers(x)
  expect_identical(d$line, c(3L, 4L))
  expect_identical(d$column, c(NA_integer_, 2L))
})

test_that("the program record has the macro-affected lines of a run", {
  local_ide_clean()
  res <- sas_run(on_error = "sas", "%let v = 1 +;\ndata a;\n  x = &v;\nrun;\n")
  p <- attr(res$log_events, "programs")[[1]]
  expect_true(3L %in% p$macro_lines)
  d <- sas_markers(res)
  expect_identical(d$line[[1]], 3L)
  expect_identical(d$column[[1]], NA_integer_)
})

test_that("links follow the message text when the log order differs from the events", {
  local_ide_clean()
  withr::local_options(cli.hyperlink = TRUE, cli.hyperlink_file = TRUE)
  x <- dg_result(list(
    list(kind = "error", text = "ERROR: first", at = c(3L, 1L), src = 3L),
    list(kind = "error", text = "ERROR 22-322: second", at = c(5L, 2L), src = 5L),
    list(kind = "warning", text = "WARNING: third", src = 6L)
  ))
  # the log shows the numbered ERROR last (as at the end of a step)
  items <- list(
    list(type = "src", step = 1L, sub = 1L, lines = "3          line 3"),
    list(type = "error", step = 1L, sub = 1L, lines = "ERROR: first"),
    list(type = "warning", step = 1L, sub = 1L, lines = "WARNING: third"),
    list(type = "error", step = 1L, sub = 1L, lines = "ERROR 22-322: second")
  )
  local_mocked_bindings(log_items = function(ev, echo, compact = FALSE) items)
  lines <- unlist(lapply(items, `[[`, "lines"))
  out <- ide_links_add(lines, x)
  expect_identical(out[[1]], lines[[1]])
  expect_match(out[[2]], "line = 3", fixed = TRUE)
  expect_match(out[[3]], "line = 6", fixed = TRUE)
  expect_match(out[[4]], "line = 5:col = 2", fixed = TRUE)
  expect_identical(cli::ansi_strip(out), lines)
  # an item without its diagnostic: no links at all
  items[[3]]$lines <- "WARNING: other"
  lines <- unlist(lapply(items, `[[`, "lines"))
  expect_identical(ide_links_add(lines, x), lines)
})

test_that("messages with the same text at different places get no links", {
  local_ide_clean()
  withr::local_options(cli.hyperlink = TRUE, cli.hyperlink_file = TRUE)
  x <- dg_result(list(
    list(kind = "error", text = "ERROR: same", at = c(3L, 1L), src = 3L),
    list(kind = "error", text = "ERROR: same", at = c(5L, 1L), src = 5L)
  ))
  items <- list(
    list(type = "error", step = 1L, sub = 1L, lines = "ERROR: same"),
    list(type = "error", step = 1L, sub = 1L, lines = "ERROR: same")
  )
  local_mocked_bindings(log_items = function(ev, echo, compact = FALSE) items)
  lines <- c("ERROR: same", "ERROR: same")
  expect_identical(ide_links_add(lines, x), lines)
})

test_that("closing a session deletes the copies of its programs", {
  dg_local_ide(interactive = FALSE)
  s <- sas_session()
  sas_run(on_error = "sas", dg_prog, session = s)
  sas_run(on_error = "sas", dg_prog, session = s)
  f <- unique(sas_markers(s)$file)
  expect_identical(basename(f), paste0(s$id, "-", 1:2, ".sas"))
  expect_true(all(file.exists(f)))
  sas_session_close(s)
  expect_false(any(file.exists(f)))
  expect_null(ide_env$programs[[s$id]])
  # two sessions with the same program have copies of their own
  s1 <- sas_session()
  s2 <- sas_session()
  withr::defer({
    sas_session_close(s1)
    sas_session_close(s2)
  })
  f1 <- sas_markers(sas_run(on_error = "sas", dg_prog, session = s1))$file[[1]]
  f2 <- sas_markers(sas_run(on_error = "sas", dg_prog, session = s2))$file[[1]]
  expect_identical(basename(c(f1, f2)), paste0(c(s1$id, s2$id), "-1.sas"))
})

test_that("an invalid setting gives one warning for all features", {
  dg_local_ide(markers = FALSE)
  withr::local_options(cli.hyperlink = TRUE, cli.hyperlink_file = TRUE)
  s <- sas_session()
  withr::defer(sas_session_close(s))
  withr::local_options(sasonr.ide = "yes")
  n <- 0L
  withCallingHandlers(
    {
      res <- sas_run(on_error = "sas", dg_prog, session = s)
      dg_print(res)
      sas_run(on_error = "sas", dg_prog, session = s)
    },
    sasonr_ide_warning = function(w) {
      n <<- n + 1L
      invokeRestart("muffleWarning")
    }
  )
  expect_identical(n, 1L)
  # sas_markers() stops with the error of the setting
  expect_error(sas_markers(res), "sasonr.ide", class = "sasonr_ide_option")
})

test_that("a result without log events gives an error that says so", {
  x <- structure(list(log = "x"), class = "sasonr_result")
  expect_error(sas_markers(x), "no log events", class = "sasonr_error")
})

test_that("a message written for a step as a whole is at the step's first line", {
  local_ide_clean()
  prog <- paste0(
    "data trial(rename=(weight=wt));\n  input arm $ age;\n  datalines;\n",
    "A 34\nA 51\nB 47\nB 62\n;\nrun;\n\nproc print data=trial;\n  var arm weight;\nrun;\n"
  )
  d <- sas_markers(sas_run(on_error = "sas", prog))
  expect_identical(d$type, c("WARNING", "ERROR"))
  expect_match(d$message[[1]], "never been referenced", fixed = TRUE)
  expect_identical(d$line, c(1L, 12L))
  expect_identical(
    readLines(d$file[[1]])[c(1, 12)],
    c("data trial(rename=(weight=wt));", "  var arm weight;")
  )
})

test_that("the data set of a stopped step is at the step's first line", {
  local_ide_clean()
  prog <- paste0(
    "data b;\n  x = 1;\nrun;\n",
    "data a;\n  set b(keep=x zz);\n  input y;\n  datalines;\n1\n;\nrun;\n"
  )
  d <- sas_markers(sas_run(on_error = "sas", prog))
  expect_identical(d$type, c("ERROR", "WARNING"))
  expect_match(d$message[[2]], "may be incomplete", fixed = TRUE)
  expect_identical(d$line, c(5L, 4L))
})
