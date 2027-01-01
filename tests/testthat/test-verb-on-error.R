# Every public verb that runs SAS code follows the one `on_error` rule of
# sas_run() (spec 20 §0, owner 2026-12-17): with "sas" the ERROR is in the
# log and the rest of the program follows the batch error handling
# (syntax-check mode where it applies); with "abort" the call stops with
# the same classed condition as sas_run() of the same SAS text.

verb_err_a <- data.frame(x = c(1, 2))

# What a run leaves: the R condition (class), whether the log has an ERROR
# line and the observations of a later DATA step (NA when it did not run).
verb_err_outcome <- function(cond, log, later) {
  list(
    cond = if (is.null(cond)) "none" else class(cond)[1],
    error_logged = any(startsWith(log, "ERROR")),
    later = if (is.null(later)) NA_integer_ else nrow(later)
  )
}

# The SAS text as one program of sas_run(), followed by a DATA step.
verb_err_run <- function(text, mode) {
  withr::local_options(sasonr.on_error = mode)
  r <- NULL
  cond <- tryCatch(
    {
      r <- sas_run(
        paste(text, "data later; set a; run;"),
        work = list(a = verb_err_a),
        on_error = mode
      )
      NULL
    },
    error = function(e) e
  )
  if (is.null(r)) {
    return(verb_err_outcome(cond, character(), NULL))
  }
  verb_err_outcome(cond, msgs(r), r$work$later)
}

# The verb in a session, followed by the same DATA step.
verb_err_verb <- function(verb, mode) {
  withr::local_options(sasonr.on_error = mode)
  s <- sas_session(work = list(a = verb_err_a))
  on.exit(sas_session_close(s), add = TRUE)
  cond <- tryCatch(
    {
      verb(s)
      NULL
    },
    error = function(e) e
  )
  if (!is.null(cond)) {
    return(verb_err_outcome(cond, character(), NULL))
  }
  sas_deferred(s, sas_src(20L, "data later; set a; run;"))
  verb_err_outcome(NULL, as.character(sas_log(s, echo = FALSE)), sas_work(s)$later)
}

# Each verb with a SAS text that writes an ERROR, and that text for sas_run().
verb_err_cases <- list(
  deferred_data = list(
    \(s) sas_deferred(s, sas_src(1L, "data b; y = x + ; run;")),
    "data b; y = x + ; run;"
  ),
  deferred_proc = list(
    \(s) sas_deferred(s, sas_src(1L, "proc means data=nosuch; var x; run;")),
    "proc means data=nosuch; var x; run;"
  ),
  deferred_sql = list(
    \(s) sas_deferred(s, sas_src(1L, "proc sql; create table q as select nosuchcol from a; quit;")),
    "proc sql; create table q as select nosuchcol from a; quit;"
  ),
  data_step = list(
    \(s) sas_data_step(s, "b", \(work) work, .sas_src = sas_src(1L, "data b; set nosuch; run;")),
    "data b; set nosuch; run;"
  ),
  proc_step_means = list(
    \(s) sas_proc_step(s, sas_proc_means(data = "nosuch", var = x)),
    "proc means data=nosuch; var x; run;"
  ),
  proc_step_sort = list(
    \(s) sas_proc_step(s, sas_proc_sort(data = "nosuch", by = x)),
    "proc sort data=nosuch; by x; run;"
  ),
  proc_step_freq = list(
    \(s) sas_proc_step(s, sas_proc_freq(data = "nosuch")),
    "proc freq data=nosuch; run;"
  ),
  proc_step_sql = list(
    \(s) sas_proc_step(s, sas_proc_sql("create table q as select nosuchcol from a")),
    "proc sql; create table q as select nosuchcol from a; quit;"
  ),
  proc_append = list(
    \(s) sas_proc_append(s, base = "b", data = "nosuch"),
    "proc append base=b data=nosuch; run;"
  ),
  options = list(\(s) sas_options(s, linesize = 10), "options linesize=10;"),
  global = list(\(s) sas_global(s, sas_src(1L, "options ls=10;")), "options ls=10;"),
  title = list(\(s) sas_global(s, sas_src(1L, "title 'abc;")), "title 'abc;")
)

test_that("every verb reacts to an ERROR as sas_run() does, under both on_error values", {
  for (nm in names(verb_err_cases)) {
    case <- verb_err_cases[[nm]]
    for (mode in c("sas", "abort")) {
      expect_identical(
        verb_err_verb(case[[1]], mode),
        verb_err_run(case[[2]], mode),
        label = paste0(nm, " (on_error = \"", mode, "\")")
      )
    }
  }
})

test_that("the ERROR reaches the caller: logged with \"sas\", a sasonr condition with \"abort\"", {
  for (nm in setdiff(names(verb_err_cases), c("proc_append", "options", "global", "title"))) {
    sas <- verb_err_verb(verb_err_cases[[nm]][[1]], "sas")
    expect_identical(sas$cond, "none", label = nm)
    expect_true(sas$error_logged, label = nm)
    abort <- verb_err_verb(verb_err_cases[[nm]][[1]], "abort")
    expect_match(abort$cond, "^sasonr_", label = nm)
  }
})

test_that("after a compile ERROR the session's later verbs run in syntax-check mode", {
  withr::local_options(sasonr.on_error = "sas", sasonr.step_notes = TRUE)
  s <- sas_session(work = list(a = verb_err_a))
  on.exit(sas_session_close(s), add = TRUE)
  sas_deferred(s, sas_src(1L, "data b; y = x + ; run;"))
  # global statements still run; steps compile but read no observations
  sas_title(s, "After")
  sas_proc_step(s, sas_proc_sort(data = "a", out = "c", by = x))
  sas_data_step(s, "d", \(work) work$a, .sas_src = sas_src(5L, "data d; set a; run;"))
  expect_true(any(grepl("After", unlist(s$ods_settings@titles), fixed = TRUE)))
  expect_identical(nrow(sas_work(s)$c), 0L)
  expect_identical(nrow(sas_work(s)$d), 0L)
  expect_true(
    "NOTE: Due to ERROR(s) above, sasonr set option OBS=0, enabling syntax check mode." %in%
      as.character(sas_log(s, echo = FALSE))
  )
})
