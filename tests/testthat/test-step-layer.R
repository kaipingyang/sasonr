# The shared groundwork of the procedure forms (spec 12 step 4): the step
# layer, the main input by registered role, the listing titles from the
# settings, and the round trip of the output data set arguments.

test_that("proc_input() reads the first registered input role: COMPARE's BASE=", {
  expect_identical(sasonr:::proc_input_role("compare"), "base")
  expect_identical(sasonr:::proc_input_role("means"), "data")
  expect_identical(sasonr:::proc_input_role("summary"), "data")
  expect_identical(sasonr:::proc_input_role("tabulate"), "data")
  # procedures without registered roles read DATA=
  expect_identical(sasonr:::proc_input_role("print"), "data")
  expect_identical(sasonr:::proc_input_role("transpose"), "data")
  expect_identical(sasonr:::proc_input_role(NULL), "data")
  s <- sas_session(
    work = list(a = data.frame(x = c(1, 2, 3), y = c(4, 5, 6)), b = data.frame(x = c(1, 2)))
  )
  step <- sas_parse("proc compare base=a compare=b; run;")$steps[[1]]
  # _LAST_ (b) is not the main input: BASE= is
  inp <- sasonr:::proc_input(step, s$meta, "b")
  expect_identical(inp$ds$name, "a")
  expect_identical(inp$ds$out_names, c("x", "y"))
  expect_null(inp$where)
  # data set options on BASE= apply as on DATA=
  step <- sas_parse("proc compare base=a(keep=x where=(x > 1)) compare=b; run;")$steps[[1]]
  inp <- sasonr:::proc_input(step, s$meta, NULL)
  expect_identical(inp$ds$out_names, "x")
  # the inputs of a step: BASE= the main one, COMPARE= a further member
  pfi <- sasonr:::proc_form_input(step, s$meta, NULL)
  expect_identical(pfi$name, "a")
  expect_named(pfi$members, "b")
  expect_identical(pfi$meta@names, "x")
  # DATA= of the procedures that have it, and _LAST_ without it
  step <- sas_parse("proc means; var x; run;")$steps[[1]]
  expect_identical(sasonr:::proc_input(step, s$meta, "b")$ds$name, "b")
  expect_error(sasonr:::proc_input(step, s$meta, NULL), "no default input data set")
})

test_that("proc_listing_titles() heads a listing with the TITLE lines of the settings", {
  # the listing file lines of a step listing (FORMDLIM='', the first output)
  pg <- function(x) {
    sasonr.ods:::lst_text(sasonr.ods:::lst_paginate(
      x,
      list(formdlim = "", linesize = 132L, center = FALSE),
      TRUE
    ))
  }
  lst <- c("line 1", "line 2")
  expect_identical(
    pg(sasonr:::proc_listing_titles("means", c("T1", "T2"), lst)),
    c("T1", "T2", "", lst)
  )
  expect_identical(pg(sasonr:::proc_listing_titles("summary", character(), lst)), lst)
  # no listing: no titles
  expect_length(sasonr:::proc_listing_titles("means", "T1", character()), 0L)
  # procedures outside the registry (CONTENTS) and without a placement of their own
  expect_identical(pg(sasonr:::proc_listing_titles("contents", "T1", lst)), c("T1", "", lst))
  expect_identical(sasonr:::proc_listing_titles("freq", "T1", lst), sas_rt_titles_once("T1", lst))
  # UNIVARIATE: the page of each analysis variable, under the titles
  tabs <- list(structure(list(), lines = c("a1", "a2")), structure(list(), lines = "b1"))
  expect_identical(
    pg(sasonr:::proc_listing_titles("univariate", "T1", c("a1", "a2", "b1"), tabs)),
    c("T1", "", "a1", "a2", "\fT1", "", "b1")
  )
  expect_identical(
    sasonr:::proc_listing_titles("univariate", "T1", c("a1", "a2", "b1"), tabs),
    sasonr:::univ_listing_titles("T1", tabs)
  )
  # TABULATE: its own placement (one page here: once above it)
  expect_identical(
    sasonr:::proc_listing_titles("tabulate", "T1", lst, pages = 1L),
    sasonr:::tab_listing_titles("T1", list(listing = lst, pages = 1L))
  )
})

test_that("every executed step ends in the step layer, a procedure result merged there", {
  # a program with a DATA step and a PROC MEANS step: the step layer writes
  # the read NOTE, the data set NOTE, SYSERR and the listing
  prog <- paste0(
    "data a; input x; datalines;\n1\n2\n3\n;\nrun;\n",
    "proc means data=a(where=(x > 1)) n mean; var x; output out=m mean=mx; run;\n",
    "%put &=syserr;\n"
  )
  calls <- character()
  withr::local_options(sasonr.step_notes = TRUE)
  merge <- sasonr:::proc_step_merge
  testthat::local_mocked_bindings(
    proc_step_merge = function(eng, step, env) {
      calls <<- c(calls, step$name)
      merge(eng, step, env)
    },
    .package = "sasonr"
  )
  r <- sas_run(prog)
  expect_identical(calls, "means")
  expect_true(any(grepl(
    "There were 2 observations read from the data set WORK.A.",
    r$log,
    fixed = TRUE
  )))
  expect_true(any(grepl(
    "The data set WORK.M has 1 observations and 3 variables.",
    r$log,
    fixed = TRUE
  )))
  expect_true(any(grepl("SYSERR=0", r$log, fixed = TRUE)))
  expect_identical(r$work$m$mx, 2.5)
  expect_true(length(r$listing) > 0L)
  # the step form takes the same path
  s <- sas_session(work = list(a = data.frame(x = c(1, 2, 3))))
  s |> sas_proc_step(sas_proc_means(data = "a", stats = c(n, mean), var = x))
  expect_identical(calls, c("means", "means"))
})

# The R call of a parsed step gives the step back (proc_call_of_ir() ->
# proc_ir_of_call()); `args` arguments the call must hold as given.
expect_round_trip <- function(prog, args = list()) {
  step <- sas_parse(prog)$steps[[1]]
  call <- sasonr:::proc_call_of_ir(step)
  expect_false(is.null(call), info = prog)
  # a procedure form: the arguments of the inner call of sas_proc_step()
  inner <- if (identical(call[[1]], as.name("sas_proc_step"))) rlang::call_args(call)[[2]] else call
  for (nm in names(args)) {
    expect_identical(rlang::call_args(inner)[[nm]], args[[nm]], info = prog)
  }
  ir <- sasonr:::proc_ir_of_call(call, step$line)
  step$titles <- list()
  expect_identical(sasonr:::proc_ir_core(ir), sasonr:::proc_ir_core(step), info = prog)
}

test_that("COMPARE output data set arguments (OUT=, OUTSTATS=) survive the round trip", {
  expect_round_trip(
    "proc compare base=a compare=b out=d outnoequal outbase outcomp outdif; id x; run;",
    list(base = "a", compare = "b", out = "d")
  )
  expect_round_trip(
    "proc compare base=a compare=b out=d outstats=st noprint; var y; run;",
    list(out = "d", outstats = "st")
  )
  expect_round_trip("proc compare base=a compare=b outstats=st; run;", list(outstats = "st"))
  # data set options on an output data set
  expect_round_trip("proc compare base=a compare=b out=d(keep=x y) outall; id x; run;")
})

test_that("TABULATE output data set arguments (OUT=) survive the round trip", {
  # (the call is sas_proc_step() with the call of the procedure form)
  inner <- function(prog) {
    rlang::call_args(rlang::call_args(sasonr:::proc_call_of_ir(sas_parse(prog)$steps[[1]]))[[2]])
  }
  expect_round_trip("proc tabulate data=a out=t; class g; var x; table g, x*mean; run;")
  expect_identical(
    inner("proc tabulate data=a out=t; class g; var x; table g, x*mean; run;")[c("data", "out")],
    list(data = "a", out = "t")
  )
  expect_round_trip("proc tabulate data=a out=t classdata=cd; class g; var x; table g, x; run;")
  expect_identical(
    inner("proc tabulate data=a out=t classdata=cd; class g; var x; table g, x; run;")[c(
      "out",
      "classdata"
    )],
    list(out = "t", classdata = "cd")
  )
  # data set options on the output data set
  expect_round_trip(
    "proc tabulate data=a out=t(drop=_page_ _table_); class g; var x; table g, x*sum; run;"
  )
})
