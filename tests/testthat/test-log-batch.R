# The log of a submission is written in batches: the lines of a step buffer
# are grouped once (one event per message and per run of PUT lines), and the
# tables and stores of the log grow in place.  The order of the log lines
# (messages and PUT output in between, steps, macro lines) is unchanged.

new_log_engine <- function() {
  eng <- new.env()
  sasonr:::log_engine_init(eng)
  eng
}

ev_kinds <- function(eng) vapply(eng$events, `[[`, "", "kind")
ev_text <- function(eng) lapply(eng$events, `[[`, "text")

# a run with the NOTEs of the steps (the tests run without them by default)
run_notes <- function(program) {
  withr::local_options(sasonr.step_notes = TRUE)
  sas_run(program)
}

test_that("lines of mixed kinds: one event per message and per run of PUT lines", {
  eng <- new_log_engine()
  lines <- c(
    "a",
    "b",
    "NOTE: one.",
    "      more of one.",
    "NOTE: two.",
    "c",
    "ERROR: three.",
    "d",
    "      e",
    "f"
  )
  sasonr:::log_emit_lines(eng, lines, phase = "run")
  expect_identical(ev_kinds(eng), c("put", "note", "note", "put", "error", "put"))
  expect_identical(
    ev_text(eng),
    list(
      c("a", "b"),
      c("NOTE: one.", "      more of one."),
      "NOTE: two.",
      "c",
      "ERROR: three.",
      c("d", "      e", "f")
    )
  )
  # every line once, in order
  expect_identical(sasonr:::log_text(eng$events), lines)
  expect_identical(vapply(eng$events, `[[`, 1L, "seq"), 1:6)
})

test_that("lines known to be PUT output stay PUT output whatever they start with", {
  eng <- new_log_engine()
  lines <- c("NOTE: put by the step", "x=1", "NOTE: a message", "WARNING: also put")
  sasonr:::log_emit_lines(eng, lines, put = c(TRUE, TRUE, FALSE, TRUE))
  expect_identical(ev_kinds(eng), c("put", "note", "put"))
  expect_identical(
    ev_text(eng),
    list(c("NOTE: put by the step", "x=1"), "NOTE: a message", "WARNING: also put")
  )
})

test_that("NONOTES keeps the WARNING and ERROR messages in their order", {
  eng <- new_log_engine()
  lines <- c("x", "NOTE: n.", "WARNING: w.", "      w2", "y", "ERROR: e.", "NOTE: m.")
  sasonr:::log_emit_lines(eng, lines, notes = FALSE)
  expect_identical(ev_kinds(eng), c("warning", "error"))
  expect_identical(ev_text(eng), list(c("WARNING: w.", "      w2"), "ERROR: e."))
})

test_that("the kind of a log line follows the last line that is not indented", {
  k <- sasonr:::log_line_kinds(
    c("      a", "NOTE: n", "      b", "      c", "x", "      d", "ERROR: e", "      f"),
    c(FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, TRUE)
  )
  expect_identical(k, c("put", "note", "note", "note", "put", "put", "error", "put"))
})

test_that("PUT lines in a row are one event: the count does not grow with them", {
  n_events <- function(n) {
    eng <- new_log_engine()
    sasonr:::log_emit_lines(eng, sprintf("i=%d", seq_len(n)), put = rep(TRUE, n))
    length(eng$events)
  }
  expect_identical(n_events(50L), 1L)
  expect_identical(n_events(200L), 1L)
  r <- run_notes("data _null_;\n do i = 1 to 200;\n put i=;\n end;\nrun;")
  expect_identical(sum(r$log_events$kind == "put"), 1L)
  expect_identical(lengths(r$log_events$text[r$log_events$kind == "put"]), 200L)
})

test_that("a NOTE between PUT lines keeps its place", {
  r <- run_notes(
    "data a;\n input x;\n put 'before ' x=;\n y = x + 1;\n put 'after ' y=;\ndatalines;\n1\nabc\n3\n;\nrun;"
  )
  expect_identical(
    as.character(sas_log(r, echo = FALSE)),
    c(
      "before x=1",
      "after y=2",
      "NOTE: Invalid data for x in line 8 1-3.",
      "before x=.",
      "after y=.",
      paste0(
        "RULE:      ----+----1----+----2----+----3----+----4----+----5",
        "----+----6----+----7----+----8----+----9----+----0"
      ),
      "8          abc",
      "x=. y=. _ERROR_=1 _N_=2",
      "before x=3",
      "after y=4",
      "NOTE: Missing values were generated as a result of performing an operation on missing values.",
      "      Each place is given by: (Number of times) at (Line):(Column).",
      "      1 at 4:8  ",
      "NOTE: The data set WORK.A has 3 observations and 2 variables."
    )
  )
  ev <- r$log_events[r$log_events$kind != "echo", ]
  expect_identical(ev$kind, c("put", "note", "put", "note", "note"))
})

test_that("the dump of _ERROR_ stays between the PUT lines", {
  r <- run_notes(
    "data a;\n x = 1;\n put 'one';\n _error_ = 1;\n put 'two';\n output;\n x = 2;\n put 'three';\nrun;"
  )
  expect_identical(
    as.character(sas_log(r, echo = FALSE)),
    c(
      "one",
      "two",
      "three",
      "x=2 _ERROR_=1 _N_=1",
      "NOTE: The data set WORK.A has 1 observations and 1 variables."
    )
  )
})

test_that("%PUT lines and the PUT lines of steps keep their order", {
  r <- run_notes(paste(
    "%macro m;",
    "%put macro one;",
    "data _null_;",
    " put 'step';",
    "run;",
    "%put macro two;",
    "%mend;",
    "%m",
    "%put open;",
    "data _null_; put 'x'; put 'y'; run;",
    sep = "\n"
  ))
  expect_identical(
    as.character(sas_log(r, echo = FALSE)),
    c("macro one", "step", "macro two", "open", "x", "y")
  )
})

test_that("the NOTEs of procedures and the PUT lines of steps keep their order", {
  r <- run_notes(paste(
    "data a; do i = 1 to 3; x = i; output; end; run;",
    "proc print data=a; run;",
    "proc sort data=a out=b; by descending x; run;",
    "data _null_; set b; put x=; run;",
    sep = "\n"
  ))
  expect_identical(
    as.character(sas_log(r, echo = FALSE)),
    c(
      "NOTE: The data set WORK.A has 3 observations and 2 variables.",
      "NOTE: There were 3 observations read from the data set WORK.A.",
      "NOTE: There were 3 observations read from the data set WORK.A.",
      "NOTE: The data set WORK.B has 3 observations and 2 variables.",
      "x=3",
      "x=2",
      "x=1",
      "NOTE: There were 3 observations read from the data set WORK.B."
    )
  )
})

test_that("a PUT statement with several lines writes them in order", {
  r <- run_notes("data _null_;\n x = 1;\n put x= / 'second' / 'third';\n put 'last';\nrun;")
  expect_identical(as.character(sas_log(r, echo = FALSE)), c("x=1", "second", "third", "last"))
})

test_that("the steps of the log are built once, not per step", {
  built <- function(n) {
    calls <- 0L
    orig <- sasonr:::log_rows_frame
    testthat::local_mocked_bindings(
      log_rows_frame = function(eng, table) {
        if (is.null(eng$log_rows$frames[[table]])) {
          calls <<- calls + 1L
        }
        orig(eng, table)
      }
    )
    r <- sas_run(paste(rep("data a; x = 1; put x=; run;", n), collapse = "\n"))
    expect_identical(nrow(attr(r$log_events, "programs")[[1]]$steps), n)
    calls
  }
  expect_identical(built(50L), built(200L))
})

test_that("the events of a session are kept per submission in order", {
  withr::local_options(sasonr.step_notes = TRUE)
  ss <- sas_session()
  progs <- c(
    "data a; x = 1; put 'first'; run;",
    "%put between;",
    "data b; set a; put 'third' x=; run;"
  )
  res <- lapply(progs, sas_run, session = ss)
  expect_identical(length(ss$event_ends), 3L)
  expect_identical(ss$event_ends[3], length(ss$events))
  for (k in 1:3) {
    evs <- sasonr:::log_submission_events(ss, k)
    expect_identical(lapply(evs, `[[`, "text"), res[[k]]$log_events$text)
    expect_true(all(vapply(evs, `[[`, 1L, "sub") == k))
  }
  expect_identical(sasonr:::log_submission_events(ss, 4L), list())
  # the session log is the logs of the submissions one after the other
  expect_identical(
    as.character(sas_log(ss, echo = FALSE)),
    unlist(lapply(res, function(r) as.character(sas_log(r, echo = FALSE))))
  )
})

test_that("the listing of a session is the listings of its submissions in order", {
  ss <- sas_session()
  r1 <- sas_run("data a; x = 1; run; proc print data=a; run;", session = ss)
  r2 <- sas_run("data b; y = 2; run; proc print data=b; run;", session = ss)
  expect_gt(length(attr(r1, "listing_pages")), 0L)
  expect_identical(
    ss$listing,
    c(as.character(attr(r1, "listing_pages")), as.character(attr(r2, "listing_pages")))
  )
})

test_that("a log view reads each event once, whatever the number of submissions", {
  seen <- function(n) {
    rows <- 0L
    orig <- sasonr:::log_sub_items
    testthat::local_mocked_bindings(
      log_sub_items = function(e, p, sub, echo) {
        rows <<- rows + nrow(e)
        orig(e, p, sub, echo)
      }
    )
    ss <- sas_session()
    for (k in seq_len(n)) {
      sas_run("data _null_; put 'x'; run;", session = ss)
    }
    ev <- sasonr:::log_session_events(ss)
    # (each run built the log of its own result too)
    rows <- 0L
    sas_log(ss, echo = FALSE)
    c(rows = rows, events = nrow(ev))
  }
  for (n in c(5L, 20L)) {
    v <- seen(n)
    expect_identical(v[["rows"]], v[["events"]])
  }
})

test_that("the HTML view keeps one block per step in order", {
  r <- run_notes(paste(rep("data a; x = 1; put x=; run;", 3), collapse = "\n"))
  h <- sas_log(r, "html")
  expect_identical(lengths(regmatches(h, gregexpr("<details", h, fixed = TRUE))), 3L)
  expect_identical(
    regmatches(h, gregexpr("DATA step \\(line [0-9]+\\)", h))[[1]],
    c("DATA step (line 1)", "DATA step (line 2)", "DATA step (line 3)")
  )
})
