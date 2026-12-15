# The WORK data sets a program reads (ide_work_inputs.R) and the dialog of
# the addins (ide_work_gadget.R), with the dialog mocked.

wd_reads <- function(code) ide_work_scan(code)

test_that("the scan finds the data sets read before they are created", {
  expect_identical(wd_reads("data b; set a; run;"), "a")
  expect_identical(wd_reads("data a; x = 1; run; data b; set a; run;"), character())
  expect_identical(wd_reads("data a; set a; run;"), "a")
  expect_identical(wd_reads("data b; merge a(in=x) work.c; by id; run;"), c("a", "c"))
  expect_identical(wd_reads("data b; update m t; by id; run;"), c("m", "t"))
  expect_identical(wd_reads("data b; set sashelp.class lib.x; run;"), character())
  # options, name lists
  expect_identical(
    wd_reads("data b; set a(keep=x) b2 end=eof nobs=n; set p:; set d1-d3; run;"),
    c("a", "b2")
  )
  expect_identical(wd_reads("data b; if 0 then set c; set a; run;"), c("c", "a"))
  expect_identical(wd_reads("data _null_; set _last_; run;"), character())
})

test_that("names built by macro code are skipped and macro calls stop the scan", {
  expect_identical(wd_reads("%let x = 1; data b; set a; run;"), "a")
  expect_identical(wd_reads("data b; set &in; run; data c; set work.x&n; run;"), character())
  expect_identical(wd_reads("data b; set a; run; %mk; data c; set z; run;"), "a")
  expect_identical(wd_reads("data &out; set a; run; data c; set z; run;"), "a")
  expect_identical(
    wd_reads("%macro m; data x; set y; run; %mend; data z; set w; run;"),
    "w"
  )
  expect_identical(
    wd_reads("data _null_; set a; call execute('data q; run;'); run; data r; set q; run;"),
    "a"
  )
  expect_identical(wd_reads("data b; set a; run; %include 'x.sas'; data c; set z; run;"), "a")
})

test_that("the scan reads PROC SQL tables and their aliases", {
  code <- paste(
    "proc sql;",
    "create table t as select * from a as x left join work.b y on x.id = y.id, c",
    "  where x.id in (select id from d);",
    "create table u as select * from t;",
    "select * from sashelp.class;",
    "insert into e values (1);",
    "create table f like g;",
    "quit;",
    "proc print data=f; run;"
  )
  expect_identical(wd_reads(code), c("a", "b", "c", "d", "e", "g"))
  expect_identical(wd_reads("proc sql; create table a as select * from a; quit;"), "a")
  expect_identical(
    wd_reads("proc sql; create table &t as select 1 as x from z; select * from q; quit;"),
    "z"
  )
})

test_that("the scan reads hash objects and PROC options", {
  code <- paste(
    "data b; if _n_ = 1 then do; declare hash h(dataset: 'lk(where=(x > 1))');",
    "h.definekey('k'); h.definedone(); end; set a; run;",
    "data c; declare hash h2(dataset: \"&dsn\"); run;"
  )
  expect_identical(wd_reads(code), c("lk", "a"))
  code <- paste(
    "proc sort data=a out=b; by x; run;",
    "proc means data=b noprint; output out=c mean=m; run;",
    "proc print data=c(obs=5); run;",
    "proc append base=d data=e; run;",
    "proc print data=d; run;",
    "proc compare base=d compare=h; run;"
  )
  expect_identical(wd_reads(code), c("a", "e", "h"))
  expect_identical(wd_reads("proc datasets lib=work; quit; data b; set z; run;"), character())
})

test_that("data lines end a statement", {
  code <- "data a; input x; datalines;\n1\n;\nproc sql; select * from q; quit;"
  expect_identical(wd_reads(code), "q")
  # a program that does not scan has no reads
  expect_null(wd_reads("data a; x = 'abc; run;"))
})

test_that("the missing members leave out WORK and are cached by text", {
  s <- sas_session(work = list(a = data.frame(x = 1)))
  on.exit(sas_session_close(s))
  code <- "data c; set a b; run;"
  expect_identical(ide_work_missing(code, s), "b")
  expect_identical(ide_work_reads(code), c("a", "b"))
  local_mocked_bindings(ide_work_scan = function(code) stop("not cached"))
  expect_identical(ide_work_missing(code, s), "b")
})

test_that("the code of a change is sas_work_add() and PROC DATASETS", {
  expect_identical(
    ide_work_code(list(add = c(adsl = "pharmaverseadam::adsl", b = ""))),
    "sas_work_add(sasonr_session, list(adsl = pharmaverseadam::adsl))"
  )
  expect_identical(
    ide_work_code(list(add = c(a = "df"), remove = c("x", "y"), attrs = "columns")),
    c(
      "sas_work_add(sasonr_session, list(a = df), attrs = \"columns\")",
      "sas_run(\"proc datasets lib=work nolist; delete X Y; quit;\", session = sasonr_session)"
    )
  )
  expect_identical(ide_work_code(list(add = character())), character())
})

test_that("the sources are data frames and package data sets; same names come first", {
  env <- new.env()
  env$adsl <- data.frame(x = 1)
  env$n <- 3
  cands <- ide_work_candidates(env)
  expect_true("adsl" %in% cands)
  expect_false("n" %in% cands)
  expect_true("datasets::mtcars" %in% cands)
  expect_identical(ide_work_preselect("ADSL", cands), "adsl")
  expect_identical(ide_work_preselect("mtcars", cands), "datasets::mtcars")
  expect_identical(ide_work_preselect("nosuch", cands), "")
  expect_error(ide_work_eval(c(a = "n"), env), class = "sasonr_addin")
  expect_error(ide_work_eval(c(a = "stop('x')"), env), class = "sasonr_addin")
})

# The addins in an interactive RStudio with the dialog mocked: `answer` is
# what the dialog returns; the calls of the dialog are recorded.
wd_local_ide <- function(code, answer, ok = TRUE, env = parent.frame()) {
  local_ide_clean(env)
  calls <- new.env()
  calls$env <- new.env()
  calls$env$mydf <- data.frame(id = 1:2)
  calls$dialog <- list()
  ctx <- list(
    id = "doc1",
    path = "",
    contents = strsplit(code, "\n")[[1]],
    selection = list(list(range = list(start = c(1, 1), end = c(1, 1)), text = code))
  )
  local_mocked_bindings(
    ide_interactive = function() TRUE,
    ide_caps = function(refresh = FALSE) fake_caps(),
    ide_addin_editor_api = function() ctx,
    ide_addin_env = function() calls$env,
    ide_work_gadget_ok = function(...) ok,
    ide_work_gadget_api = function(members, cands, info = NULL, manage = FALSE) {
      calls$dialog <- c(calls$dialog, list(list(members = members, info = info, manage = manage)))
      answer
    },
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

test_that("a submission asks for the missing data sets, adds them and runs", {
  calls <- wd_local_ide("data b; set a; run;", list(add = c(a = "mydf")))
  out <- capture.output(res <- sasonr_addin_run_selection(), type = "output")
  expect_identical(calls$dialog[[1]]$members, "a")
  expect_false(calls$dialog[[1]]$manage)
  expect_true("sas_work_add(sasonr_session, list(a = mydf))" %in% out)
  s <- calls$env$sasonr_session
  expect_identical(nrow(sas_work(s)$b), 2L)
  expect_identical(s$ide_sources$a, "mydf")
  # the next submission finds a in WORK: no dialog
  calls$dialog <- list()
  capture.output(sasonr_addin_run_selection())
  expect_length(calls$dialog, 0L)
})

test_that("Cancel submits nothing; without the dialog the program runs", {
  calls <- wd_local_ide("data b; set a; run;", NULL)
  expect_message(res <- sasonr_addin_run_selection(), "cancelled")
  expect_null(res)
  expect_null(sas_work(calls$env$sasonr_session)$b)
  calls <- wd_local_ide("data b; set a; run;", NULL, ok = FALSE)
  withr::local_options(sasonr.on_error = "sas")
  out <- capture.output(res <- sasonr_addin_run_selection())
  expect_length(calls$dialog, 0L)
  # the session of the addins: a NOTE after the ERROR
  i <- grep("^ERROR: File WORK.A.DATA does not exist.", res$log)
  expect_length(i, 1L)
  expect_match(
    res$log[[i + 1L]],
    "^NOTE: sasonr can add a data frame as WORK.A: sas_work_add\\(sasonr_session, list\\(a = <data frame>\\)\\)."
  )
})

test_that("a run outside the addins has no NOTE after the ERROR", {
  res <- sas_run("data b; set a; run;", on_error = "sas")
  expect_true(any(grepl("^ERROR: File WORK.A.DATA does not exist", res$log)))
  expect_false(any(grepl("sasonr can add a data frame", res$log)))
})

test_that("Manage WORK data lists the members and applies the change", {
  calls <- wd_local_ide("", list(add = c(z = "mydf", a = "mydf"), remove = "c", attrs = "columns"))
  s <- sas_session(work = list(a = data.frame(x = 1:3), c = data.frame(y = 1)))
  calls$env$sasonr_session <- s
  out <- capture.output(sasonr_addin_work())
  d <- calls$dialog[[1]]
  expect_true(d$manage)
  expect_identical(d$members, c("a", "c"))
  expect_identical(unname(d$info), c("3 \u00d7 1", "1 \u00d7 1"))
  expect_identical(sort(names(sas_work(s))), c("a", "z"))
  expect_identical(names(sas_work(s)$a), "id")
  expect_true(any(grepl("delete C", out, fixed = TRUE)))
  calls <- wd_local_ide("", NULL, ok = FALSE)
  expect_error(sasonr_addin_work(), class = "sasonr_ide_unavailable")
})

# 200 steps: 100 DATA steps and 100 PROC SQL steps.  The first scan of a
# program costs about 14 ms on a pod (the lexer alone about 6 ms); a program
# submitted again comes from the cache.
test_that("the scan is linear and cached (perf tier)", {
  skip_if_not_perf()
  steps <- vapply(
    seq_len(100),
    function(i) {
      sprintf(
        "data d%d; set d%d in%d(keep=x); y = x + %d; run;\nproc sql; create table q%d as select * from d%d left join l%d on 1; quit;",
        i,
        i - 1L,
        i,
        i,
        i,
        i,
        i
      )
    },
    ""
  )
  code <- paste(steps, collapse = "\n")
  ide_work_scan(code)
  t <- system.time(
    for (k in 1:5) {
      ide_work_scan(code)
    }
  )[["elapsed"]] /
    5
  expect_lt(t, 0.020)
  # linear: 4x the program, well under 16x the time
  big <- paste(rep(code, 4), collapse = "\n")
  t4 <- system.time(
    for (k in 1:5) {
      ide_work_scan(big)
    }
  )[["elapsed"]] /
    5
  expect_lt(t4 / max(t, 1e-4), 8)
  # a program submitted again: under 1 ms
  ide_work_reads(code)
  tc <- system.time(
    for (k in 1:20) {
      ide_work_reads(code)
    }
  )[["elapsed"]] /
    20
  expect_lt(tc, 0.001)
  progs <- list.files(test_path("../../pharma"), "[.]sas$", recursive = TRUE, full.names = TRUE)
  for (p in progs) {
    code <- paste(readLines(p, warn = FALSE), collapse = "\n")
    t <- system.time(
      for (k in 1:5) {
        ide_work_scan(code)
      }
    )[["elapsed"]] /
      5
    expect_lt(t, 0.020)
  }
})
