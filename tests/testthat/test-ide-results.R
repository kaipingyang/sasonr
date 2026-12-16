# The session results page (spec 13, step 2): the model, the page, the
# viewer adapter and its wiring through the session events.  The IDE is
# mocked (helper-ide.R).

rp_means <- "
data a;
  input grp $ x;
  datalines;
a 1
a 2
b 4
;
run;
proc means data=a n mean;
  var x;
run;
"

rp_second <- "
proc means data=a n max;
  class grp;
  var x;
run;
"

# An interactive session in an IDE with a viewer that records the files it
# is given (`seen$files`).
rp_local_ide <- function(viewer = NULL, env = parent.frame()) {
  local_ide_clean(env)
  seen <- new.env()
  seen$files <- character()
  viewer <- viewer %||% function(url, ...) seen$files <- c(seen$files, url)
  local_mocked_bindings(
    ide_interactive = function() TRUE,
    ide_caps = function(refresh = FALSE) fake_caps(),
    .env = env
  )
  withr::local_options(viewer = viewer, knitr.in.progress = NULL, .local_envir = env)
  seen
}

test_that("the model lists the procedure outputs of every submission", {
  rp_local_ide()
  s <- sas_session()
  withr::defer(sas_session_close(s))
  sas_run(rp_means, session = s)
  sas_run("data b; x = 1; run;", session = s)
  sas_run(rp_second, session = s)
  m <- ide_results_model(s)
  expect_length(m, 2L)
  expect_identical(vapply(m, `[[`, 1L, "submission"), c(1L, 3L))
  expect_identical(vapply(m, `[[`, "", "proc"), c("MEANS", "MEANS"))
  expect_identical(m[[1]]$tables$label, "Summary statistics")
  ids <- c(vapply(m, `[[`, "", "id"), unlist(lapply(m, function(st) st$tables$id)))
  expect_false(anyDuplicated(ids) > 0)
})

test_that("the page has a contents panel with links to each step and table", {
  rp_local_ide()
  s <- sas_session()
  withr::defer(sas_session_close(s))
  sas_run(rp_means, session = s)
  sas_run(rp_second, session = s)
  doc <- ide_results_html(ide_results_model(s))
  expect_match(doc, '<nav class="sasonr-results-contents">', fixed = TRUE)
  m <- ide_results_model(s)
  for (st in m) {
    expect_match(doc, paste0('href="#', st$id, '"'), fixed = TRUE)
    expect_match(doc, paste0('<section id="', st$id, '"'), fixed = TRUE)
    for (id in st$tables$id) {
      expect_match(doc, paste0('href="#', id, '"'), fixed = TRUE)
      expect_match(doc, paste0('<a id="', id, '"></a>'), fixed = TRUE)
    }
  }
  expect_match(doc, "Submission 2", fixed = TRUE)
  expect_match(doc, "The MEANS Procedure", fixed = TRUE)
  # the tables are those of sas_ods_html() (with an anchor before each)
  body <- sub('.*<div class="sasonr-output">', "", sas_ods_html(sas_run(rp_means)))
  plain <- gsub('\n<a id="[^"]*"></a>', "", doc)
  expect_match(plain, sub("</div>\n</body>.*", "", body), fixed = TRUE)
})

test_that("a session without procedure output gives a page that says so", {
  rp_local_ide()
  s <- sas_session()
  withr::defer(sas_session_close(s))
  sas_run("data b; x = 1; run;", session = s)
  expect_length(ide_results_model(s), 0L)
  expect_match(ide_results_html(ide_results_model(s)), "No procedure output", fixed = TRUE)
})

test_that("output without an HTML view gets a note on the page", {
  rp_local_ide()
  s <- sas_session()
  withr::defer(sas_session_close(s))
  sas_run(
    "data a; input x y; datalines;\n1 2\n3 4\n;\nrun;\nproc compare base=a compare=a; run;",
    session = s
  )
  m <- ide_results_model(s)
  expect_false(m[[1]]$drawn)
  expect_identical(m[[1]]$proc, "COMPARE")
  doc <- ide_results_html(m)
  expect_match(doc, "has no HTML view", fixed = TRUE)
})

test_that("sas_results() writes the page under tempdir() and opens nothing in knitr", {
  local_ide_clean()
  local_mocked_bindings(
    ide_interactive = function() FALSE,
    ide_caps = function(refresh = FALSE) fake_caps(interactive = FALSE, knitr = TRUE)
  )
  called <- FALSE
  withr::local_options(viewer = function(url, ...) called <<- TRUE, knitr.in.progress = TRUE)
  s <- sas_session()
  withr::defer(sas_session_close(s))
  sas_run(rp_means, session = s)
  f <- sas_results(s)
  expect_identical(
    normalizePath(f),
    normalizePath(file.path(tempdir(), "sasonr", s$id, "results.html"))
  )
  expect_match(paste(readLines(f), collapse = "\n"), "The MEANS Procedure", fixed = TRUE)
  expect_false(called)
  expect_error(sas_results(list()), class = "sasonr_error")
})

test_that("a session that is not interactive keeps no output for the page", {
  local_ide_clean()
  local_mocked_bindings(
    ide_interactive = function() FALSE,
    ide_caps = function(refresh = FALSE) fake_caps(interactive = FALSE)
  )
  s <- sas_session()
  withr::defer(sas_session_close(s))
  sas_run(rp_means, session = s)
  expect_null(ide_env$pages[[s$id]])
  expect_match(
    paste(readLines(sas_results(s)), collapse = "\n"),
    "No procedure output",
    fixed = TRUE
  )
})

test_that("the page is refreshed once at the end of each submission with output", {
  seen <- rp_local_ide()
  s <- sas_session()
  withr::defer(sas_session_close(s))
  sas_run(paste(rp_means, rp_second), session = s)
  f <- file.path(tempdir(), "sasonr", s$id, "results.html")
  # two procedure steps, one submission: one refresh
  expect_identical(normalizePath(seen$files), normalizePath(f))
  expect_length(ide_results_model(s), 2L)
  # a submission without procedure output leaves the page
  sas_run("data b; x = 1; run;", session = s)
  expect_length(seen$files, 1L)
  sas_run(rp_second, session = s)
  expect_length(seen$files, 2L)
  # sas_results() opens it again
  sas_results(s)
  expect_length(seen$files, 3L)
})

test_that("the step verbs refresh the page too", {
  seen <- rp_local_ide()
  s <- sas_session(work = list(a = data.frame(x = c(1, 2, 4))))
  withr::defer(sas_session_close(s))
  sas_deferred(s, sas_src(1L, "proc means data=a n; var x; run;"))
  expect_length(seen$files, 1L)
})

test_that("a run without a session has no results page", {
  seen <- rp_local_ide()
  sas_run(rp_means)
  expect_length(seen$files, 0L)
  expect_length(ls(ide_env$pages), 0L)
})

test_that("the page is off with the option, outside an interactive session and in knitr", {
  seen <- rp_local_ide()
  s <- sas_session()
  withr::defer(sas_session_close(s))
  withr::with_options(list(sasonr.results_page = FALSE), sas_run(rp_means, session = s))
  withr::with_options(list(sasonr.ide = FALSE), sas_run(rp_means, session = s))
  withr::with_envvar(c(SASONR_RESULTS_PAGE = "false"), sas_run(rp_means, session = s))
  expect_length(seen$files, 0L)
  local_mocked_bindings(ide_caps = function(refresh = FALSE) fake_caps(knitr = TRUE))
  sas_run(rp_means, session = s)
  expect_length(seen$files, 0L)
  local_mocked_bindings(
    ide_interactive = function() FALSE,
    ide_caps = function(refresh = FALSE) fake_caps(interactive = FALSE)
  )
  sas_run(rp_means, session = s)
  expect_length(seen$files, 0L)
  # the explicit call still writes the page; it opens it where it can
  expect_true(file.exists(sas_results(s)))
  expect_length(seen$files, 0L)
})

test_that("sas_results() opens the page turned off, but not under sasonr.ide = FALSE", {
  seen <- rp_local_ide()
  s <- sas_session()
  withr::defer(sas_session_close(s))
  withr::local_options(sasonr.results_page = FALSE)
  sas_run(rp_means, session = s)
  expect_length(seen$files, 0L)
  f <- sas_results(s)
  expect_identical(seen$files, f)
  expect_match(paste(readLines(f), collapse = "\n"), "The MEANS Procedure", fixed = TRUE)
  withr::local_options(sasonr.ide = FALSE)
  sas_results(s)
  expect_length(seen$files, 1L)
})

test_that("without a viewer the page is left out; TRUE fails before anything runs", {
  rp_local_ide()
  local_mocked_bindings(ide_caps = function(refresh = FALSE) fake_caps(viewer = FALSE))
  s <- sas_session()
  withr::defer(sas_session_close(s))
  expect_no_warning(res <- sas_run(rp_means, session = s))
  expect_identical(res$status, "ok")
  withr::local_options(sasonr.results_page = TRUE)
  expect_error(
    sas_run("data b; x = 1; run;\nproc means data=a; run;", session = s),
    class = "sasonr_ide_unavailable"
  )
  expect_false("b" %in% ls(s$work))
  expect_identical(s$submissions, 1L)
  expect_false(s$busy)
  # the step verbs too
  expect_error(
    sas_deferred(s, sas_src(1L, "proc means data=a n; var x; run;")),
    class = "sasonr_ide_unavailable"
  )
  expect_identical(s$submissions, 1L)
  expect_false(s$busy)
})

test_that("a failing viewer gives one warning and leaves the results unchanged", {
  rp_local_ide(viewer = function(url, ...) stop("viewer gone"))
  s <- sas_session()
  withr::defer(sas_session_close(s))
  expect_warning(res <- sas_run(rp_means, session = s), class = "sasonr_ide_warning")
  expect_no_warning(sas_run(rp_second, session = s))
  ref <- withr::with_options(list(sasonr.ide = FALSE), sas_run(rp_means))
  expect_identical(res$work, ref$work)
  expect_identical(res$listing, ref$listing)
  expect_identical(res$log, ref$log)
})

test_that("printing after a failed viewer call shows the document of the result", {
  seen <- new.env()
  seen$files <- character()
  calls <- 0L
  rp_local_ide(viewer = function(url, ...) {
    calls <<- calls + 1L
    if (calls == 1L) {
      stop("viewer busy")
    }
    seen$files <- c(seen$files, url)
  })
  local_mocked_bindings(print_interactive = function() TRUE)
  withr::local_options(sasonr.print = NULL)
  s <- sas_session()
  withr::defer(sas_session_close(s))
  expect_warning(res <- sas_run(rp_means, session = s), class = "sasonr_ide_warning")
  expect_false(ide_env$pages[[s$id]]$shown)
  capture.output(print(res))
  expect_length(seen$files, 1L)
  expect_false(grepl("results.html", seen$files[[1]], fixed = TRUE))
})

test_that("printing a result the page shows shows the page at that result", {
  seen <- rp_local_ide()
  local_mocked_bindings(print_interactive = function() TRUE)
  withr::local_options(sasonr.print = NULL)
  s <- sas_session()
  withr::defer(sas_session_close(s))
  res <- sas_run(rp_means, session = s)
  res2 <- sas_run(rp_second, session = s)
  expect_length(seen$files, 2L)
  f <- file.path(tempdir(), "sasonr", s$id, "results.html")
  out <- capture.output(print(res))
  expect_true(any(grepl("Listing", out)))
  # the viewer shows the page again, at the output of the first submission
  expect_length(seen$files, 3L)
  expect_identical(normalizePath(seen$files[[3]]), normalizePath(f))
  expect_match(paste(readLines(f), collapse = "\n"), 'var target = "step-1";', fixed = TRUE)
  capture.output(print(res2))
  expect_length(seen$files, 4L)
  expect_match(paste(readLines(f), collapse = "\n"), 'var target = "step-2";', fixed = TRUE)
  # a result without a session: printing shows its own document
  capture.output(print(sas_run(rp_means)))
  expect_length(seen$files, 5L)
  expect_false(grepl("results.html", seen$files[[5]], fixed = TRUE))
  # with the page off, printing shows the document as before
  withr::local_options(sasonr.results_page = FALSE)
  res3 <- sas_run(rp_second, session = s)
  capture.output(print(res3))
  expect_length(seen$files, 6L)
  expect_false(grepl("results.html", seen$files[[6]], fixed = TRUE))
})

test_that("the page on or off gives the same log, listing, data sets and printed text", {
  rp_local_ide()
  local_mocked_bindings(print_interactive = function() TRUE)
  withr::local_options(sasonr.print = NULL)
  one <- function(opts) {
    withr::local_options(opts)
    s <- sas_session()
    withr::defer(sas_session_close(s))
    r1 <- sas_run(rp_means, session = s)
    r2 <- sas_run(paste(rp_second, "data c; set a; y = x * 2; run;"), session = s)
    list(
      log = c(r1$log, r2$log),
      listing = c(r1$listing, r2$listing),
      work = r2$work,
      session_work = sas_work(s),
      printed = c(capture.output(print(r1)), capture.output(print(r2)))
    )
  }
  on <- one(list(sasonr.results_page = NULL))
  off <- one(list(sasonr.results_page = FALSE))
  expect_identical(on, off)
})

test_that("a subscriber that fails gives one warning and leaves the run unchanged", {
  local_ide_clean()
  key <- "step_finished:test_throw"
  if (exists(key, envir = .hooks_failed)) {
    rm(list = key, envir = .hooks_failed)
  }
  withr::defer(if (exists(key, envir = .hooks_failed)) rm(list = key, envir = .hooks_failed))
  session_hook("step_finished", "test_throw", function(...) stop("boom"))
  withr::defer(session_hook("step_finished", "test_throw", NULL))
  run <- function() {
    s <- sas_session()
    withr::defer(sas_session_close(s))
    r <- sas_run(paste(rp_means, "data c; set a; run;"), session = s)
    list(log = r$log, listing = r$listing, work = r$work, status = r$status)
  }
  expect_warning(got <- run(), class = "sasonr_hook_warning")
  expect_no_warning(run())
  session_hook("step_finished", "test_throw", NULL)
  expect_identical(got, run())
})

test_that("an invalid IDE option gives one warning and the run goes on", {
  rp_local_ide()
  s <- sas_session()
  withr::defer(sas_session_close(s))
  ref <- withr::with_options(list(sasonr.ide = FALSE), sas_run(rp_means))
  withr::local_options(sasonr.ide = "yes")
  expect_warning(res <- sas_run(rp_means, session = s), class = "sasonr_ide_warning")
  expect_identical(res$status, "ok")
  expect_identical(res$work, ref$work)
  expect_identical(res$listing, ref$listing)
  expect_identical(res$log, ref$log)
})

test_that("closing a session drops the state of its page", {
  rp_local_ide()
  s <- sas_session()
  sas_run(rp_means, session = s)
  expect_false(is.null(ide_env$pages[[s$id]]))
  sas_session_close(s)
  expect_null(ide_env$pages[[s$id]])
})

test_that("the IDE layer subscribes once and hooks do not leak", {
  events <- list(
    program_started = c("results_page", "markers", "connections", "log_tab"),
    step_finished = "results_page",
    program_finished = c("results_page", "markers", "connections", "log_tab"),
    result_print = "results_page",
    session_closed = c("results_page", "markers", "connections", "log_tab"),
    session_opened = "connections",
    log_print = "hyperlinks"
  )
  for (ev in names(events)) {
    expect_identical(names(.hooks[[ev]]), events[[ev]])
  }
  before <- lapply(as.list(.hooks), names)
  hits <- 0L
  session_hook("step_finished", "test", function(session, outputs) {
    hits <<- hits + 1L
    TRUE
  })
  withr::defer(session_hook("step_finished", "test", NULL))
  expect_true(session_emit("step_finished", sas_session(), list()))
  expect_identical(hits, 1L)
  session_hook("step_finished", "test", NULL)
  expect_identical(lapply(as.list(.hooks), names), before)
  expect_false(session_emit("no_such_event", 1))
  # loading the package again does not subscribe twice
  ide_hooks_subscribe()
  expect_identical(lapply(as.list(.hooks), names), before)
})
