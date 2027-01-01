# The two forms of PROC MEANS and PROC SUMMARY (spec 12 step 3): the procedure
# on a data frame and the step in a session.

pf_trial <- data.frame(
  arm = c("A", "A", "A", "B", "B", "B"),
  week = c(0, 4, 8, 0, 4, 8),
  aval = c(10.2, 11.8, NA, 10.9, 10.4, 9.7)
)
pf_prog <- paste0(
  "data trial;\n  length arm $ 4;\n  input arm $ week aval;\n  label aval = 'Analysis value';\n  format aval 6.2;\n  datalines;\n",
  "A 0 10.2\nA 4 11.8\nA 8 .\nB 0 10.9\nB 4 10.4\nB 8 9.7\n;\nrun;\n"
)

# A session after the DATA step: WORK.TRIAL with a length, a label and a format.
pf_session <- function() {
  s <- sas_session()
  invisible(sas_run(pf_prog, session = s))
  s
}

# The WORK member with the session's metadata on its columns (the snapshot the
# step gives the procedure).
pf_snapshot <- function(s, member) {
  sasonr:::meta_to_columns(tibble::as_tibble(get(member, envir = s$work)), s$meta[[member]])
}

pf_step_text <- paste0(
  "proc means data=trial(where=(week > 0)) n mean std maxdec=2;\n  class arm;\n  var aval;\n",
  "  output out=stats mean=m_aval n=n_aval;\nrun;"
)

test_that("the step's products equal the procedure's result merged into the session", {
  # the step form, computed by the procedure form
  s1 <- pf_session()
  called <- 0L
  orig <- sasonr:::proc_form_of_step
  local_mocked_bindings(proc_form_of_step = function(...) {
    called <<- called + 1L
    orig(...)
  })
  s1 |>
    sas_proc_step(
      sas_proc_means(
        data = sas_dataset("trial", where = sas_expr("week > 0")),
        options = sas_means_options(maxdec = 2),
        stats = c(n, mean, std),
        class = arm,
        var = aval,
        output = sas_means_output(out = "stats", mean = m_aval, n = n_aval)
      ),
      .sas_src = sas_src(15:19, pf_step_text)
    )
  expect_identical(called, 1L)
  # the same step of a program (computed by the engine without the procedure form)
  s2 <- pf_session()
  invisible(sas_run(paste0(pf_prog, pf_step_text), session = s2))
  expect_identical(sas_work(s1, trim = FALSE), sas_work(s2, trim = FALSE))
  expect_identical(sas_meta(s1), sas_meta(s2))
  expect_identical(sas_ods_listing(s1), sas_ods_listing(s2))
  expect_identical(
    as.character(sas_log(s1, echo = FALSE)),
    tail(as.character(sas_log(s2, echo = FALSE)), length(sas_log(s1, echo = FALSE)))
  )
  expect_identical(
    sas_macro_vars(s1, "automatic")[c("syslast", "syserr")],
    sas_macro_vars(s2, "automatic")[c("syslast", "syserr")]
  )

  # the procedure on the snapshot of WORK.TRIAL, with the settings of the session
  s0 <- pf_session()
  trial <- pf_snapshot(s0, "trial")
  res <- trial |>
    sas_proc_means(
      options = sas_means_options(maxdec = 2),
      stats = c(n, mean, std),
      class = arm,
      var = aval,
      where = sas_expr("week > 0"),
      output = sas_means_output(out = "stats", mean = m_aval, n = n_aval),
      .settings = session_settings(s0)
    )
  expect_identical(res$obs, list(read = 6L, used = 4L, excluded = 2L))
  # WORK and its metadata: the OUTPUT data sets stored as the merge stores them
  work <- new.env()
  expect_identical(
    sasonr:::sas_rt_store(work, res$out),
    list(stats = sas_meta(s1)$stats)
  )
  expect_identical(get("stats", envir = work), get("stats", envir = s1$work))
  # the listing: the session adds the page around the procedure's table blocks
  expect_identical(sas_ods_listing(res), sas_ods_listing(s1)[seq_along(sas_ods_listing(res))])
  # the log: the step's NOTEs around the procedure's messages (none here)
  expect_length(res$messages, 0L)
  # the user-facing data set: display-case names, trimmed values, attributes
  st <- res@out$stats
  expect_named(st, c("arm", "_TYPE_", "_FREQ_", "m_aval", "n_aval"))
  expect_identical(as.vector(st$arm), c("", "A", "B"))
  expect_identical(attr(st$m_aval, "label"), "Analysis value")
  expect_identical(attr(st$arm, "sasonr.length"), 4L)
})

test_that("a PROC SUMMARY step: the same products as the program, the procedure's data set", {
  text <- "proc summary data=trial nway;\n  class arm;\n  var aval;\n  output out=s2 sum=total;\nrun;"
  s1 <- pf_session()
  s1 |>
    sas_proc_step(
      sas_proc_summary(
        data = "trial",
        options = sas_means_options(nway = TRUE),
        class = arm,
        var = aval,
        output = sas_means_output(out = "s2", sum = total)
      ),
      .sas_src = sas_src(15:19, text)
    )
  s2 <- pf_session()
  invisible(sas_run(paste0(pf_prog, text), session = s2))
  expect_identical(sas_work(s1, trim = FALSE), sas_work(s2, trim = FALSE))
  expect_identical(sas_meta(s1), sas_meta(s2))
  expect_identical(as.character(sas_log(s1, echo = FALSE)), as.character(sas_log(s2, echo = FALSE)))
  res <- pf_snapshot(pf_session(), "trial") |>
    sas_proc_summary(
      options = sas_means_options(nway = TRUE),
      class = arm,
      var = aval,
      output = sas_means_output(out = "s2", sum = total)
    )
  work <- new.env()
  expect_identical(
    sasonr:::sas_rt_store(work, res$out),
    list(s2 = sas_meta(s1)$s2)
  )
  expect_identical(get("s2", envir = work), get("s2", envir = s1$work))
  expect_length(sas_ods_listing(res), 0L)
})

test_that("a procedure form reads label, format and length from its columns", {
  s0 <- pf_session()
  trial <- pf_snapshot(s0, "trial")
  res <- trial |> sas_proc_means(var = aval, output = sas_means_output(out = "o", mean = m))
  m <- res$out$o$meta
  expect_identical(m@labels[[match("m", m@names)]], "Analysis value")
  expect_identical(m@formats[[match("m", m@names)]]$text, "6.2")
  # the same data without attributes: no label, no format
  bare <- as.data.frame(lapply(sas_work(s0)$trial, as.vector))
  res2 <- bare |> sas_proc_means(var = aval, output = sas_means_output(out = "o", mean = m))
  m2 <- res2$out$o$meta
  expect_null(m2@labels[[match("m", m2@names)]])
  expect_null(m2@formats[[match("m", m2@names)]])
  # attributes another variable's (copied by R) fail loud
  copy <- trial
  copy$aval2 <- copy$aval * 2
  expect_error(sas_proc_means(copy, var = aval2), class = "sasonr_attr_inherited")
  # a value longer than the length on the column fails loud
  long <- trial
  long$arm[1] <- "ABCDEFG"
  expect_error(sas_proc_means(long, var = aval), class = "sasonr_input_error")
})

test_that("the procedure form takes settings, and errors name its own arguments", {
  r <- pf_trial |>
    sas_proc_means(stats = c(n, mean), var = aval, .settings = sas_settings(linesize = 64))
  expect_equal(which(!(nchar(sas_ods_listing(r)) <= 64L)), integer(), ignore_attr = TRUE)
  expect_error(
    sas_proc_means(pf_trial, nway = TRUE, var = aval),
    "`nway` is an option of the PROC statement"
  )
  expect_error(
    sas_proc_means(pf_trial, frobnicate = aval),
    "Unknown argument of `sas_proc_means\\(\\)`: `frobnicate`"
  )
  expect_error(sas_proc_means(pf_trial, var = aval, .settings = list()), class = "sasonr_error")
  expect_error(sas_proc_means("trial", var = aval), "must be a data frame")
  expect_error(sas_proc_means(pf_trial, where = "week > 0"), "plain string")
  s <- sas_session(work = list(trial = pf_trial))
  expect_error(
    sas_proc_step(s, sas_proc_means(data = pf_trial, var = aval)),
    "names a data set of the session"
  )
  expect_error(
    sas_proc_step(s, sas_proc_means(data = "trial", var = aval, .settings = sas_settings())),
    "given by `sas_proc_step\\(\\)`"
  )
  expect_error(sas_proc_step(s, sas_proc_delete(data = "trial")), "procedure form")
  expect_error(sas_proc_step(s, mean(1)), "procedure form")
})

test_that("sas_means_options() holds the implemented options; a list is checked the same way", {
  o <- sas_means_options(nway = TRUE, maxdec = 4, vardef = "wdf", noprint = FALSE)
  expect_s3_class(o, "sasonr_proc_options")
  expect_identical(
    unclass(o)[c("nway", "maxdec", "vardef")],
    list(nway = TRUE, maxdec = 4, vardef = "wdf")
  )
  expect_false("noprint" %in% names(o))
  expect_error(sas_means_options(frobnicate = TRUE))
  expect_error(sas_means_options(nway = "yes"), "TRUE or FALSE")
  expect_error(sas_means_options(maxdec = "4"), "one number")
  expect_error(sas_means_options(TRUE), "by its name")
  expect_output(print(o), "nway = TRUE")
  a <- pf_trial |>
    sas_proc_means(options = list(maxdec = 1, nonobs = TRUE), class = arm, var = aval)
  b <- pf_trial |>
    sas_proc_means(options = sas_means_options(maxdec = 1, nonobs = TRUE), class = arm, var = aval)
  expect_identical(sas_ods_listing(a), sas_ods_listing(b))
  expect_error(
    sas_proc_means(pf_trial, options = list(frobnicate = 1), var = aval),
    "Unknown option of PROC MEANS"
  )
  expect_error(sas_proc_means(pf_trial, options = list(1), var = aval), "named list")
  expect_error(sas_proc_means(pf_trial, options = "nway", var = aval), "sas_means_options")
  # the options of the step text are the arguments of the constructor
  step <- sas_parse(
    "proc means data=t maxdec=3 alpha=0.1 nway qntldef=2 order=freq; var x; run;"
  )$steps[[1]]
  call <- sasonr:::proc_call_of_ir(step)
  expect_identical(
    rlang::call_args(call)[[2]]$options,
    quote(sas_means_options(maxdec = 3, alpha = 0.1, nway = TRUE, qntldef = 2, order = "freq"))
  )
})

test_that("the result: tables, tibble, tidy, glance, log, HTML, call", {
  r <- pf_trial |>
    sas_proc_means(stats = c(n, mean), class = arm, var = aval, where = sas_expr("week > 0"))
  expect_identical(
    r$call,
    quote(sas_proc_means(
      data = pf_trial,
      class = arm,
      var = aval,
      where = sas_expr("week > 0"),
      stats = c(n, mean)
    ))
  )
  tb <- tibble::as_tibble(r)
  expect_named(tb, c("arm", "NObs", "aval_N", "aval_Mean"))
  expect_identical(as.vector(tb$aval_Mean), c(11.8, (10.4 + 9.7) / 2))
  expect_length(r@ods@output, 1L)
  expect_s3_class(r@ods@output[[1]], "tbl_df")
  expect_match(sas_ods_html(r), "<table", fixed = TRUE)
  expect_s3_class(sas_log(r), "sasonr_log")
  skip_if_not_installed("generics")
  expect_identical(generics::tidy(r), tb)
  g <- generics::glance(r)
  expect_identical(g$procedure, "MEANS")
  expect_identical(c(g$obs_read, g$obs_used), c(6L, 4L))
  expect_identical(g$tables, 1L)
  # BY groups: the BY variables in front
  sorted <- pf_trial[order(pf_trial$arm), ]
  rb <- sorted |> sas_proc_means(stats = c(n), var = aval, by = arm)
  expect_named(tibble::as_tibble(rb), c("arm", "aval_N"))
  expect_identical(generics::glance(rb)$by_groups, 2L)
})

test_that("printing: listing in a terminal, one line without printed output, never at call time", {
  expect_silent(r <- pf_trial |> sas_proc_means(stats = c(n, mean), class = arm, var = aval))
  withr::local_options(sasonr.print = NULL)
  out <- capture.output(print(r))
  expect_true(any(grepl("The MEANS Procedure", out, fixed = TRUE)))
  withr::local_options(sasonr.print = "listing")
  expect_identical(capture.output(print(r)), format(r))
  r2 <- pf_trial |>
    sas_proc_means(
      options = sas_means_options(noprint = TRUE),
      var = aval,
      output = sas_means_output(out = "m", mean = m)
    )
  expect_output(print(r2), "^<sasonr procedure result: 0 ODS tables, 1 output data set \\(M\\)")
  withr::local_options(sasonr.print = "nonsense")
  expect_error(print(r), "sasonr.print")
  # html: the document goes to the viewer when R runs interactively
  seen <- NULL
  withr::local_options(sasonr.print = "html", viewer = function(f) seen <<- f)
  expect_output(print(r), "The MEANS Procedure")
  expect_null(seen)
  local_mocked_bindings(print_interactive = function() TRUE)
  expect_silent(print(r))
  expect_true(file.exists(seen))
  expect_match(paste(readLines(seen), collapse = "\n"), "<table", fixed = TRUE)
  skip_if_not_installed("knitr")
  withr::local_options(sasonr.print = NULL)
  k <- knitr::knit_print(r)
  expect_match(as.character(k), "<iframe srcdoc=", fixed = TRUE)
  # the frame takes the height of the document; the page background fills it
  expect_match(as.character(k), "onload=\"[^\"]*scrollHeight[^\"]*ResizeObserver")
  expect_match(as.character(k), "class=&quot;sasonr-page&quot;", fixed = TRUE)
})

test_that("the step is the procedure on the snapshot merged into the session (proc_merge_session())", {
  text <- "title 'Lab values';\nproc means data=trial n mean maxdec=2;\n  class arm;\n  var aval;\n  output out=stats mean=m_aval;\nrun;"
  s1 <- pf_session()
  invisible(sas_run(paste0(pf_prog, text), session = s1))
  # the procedure on the snapshot, with the settings of the session before the step
  s0 <- pf_session()
  invisible(sas_run("title 'Lab values';", session = s0))
  res <- pf_snapshot(s0, "trial") |>
    sas_proc_means(
      options = sas_means_options(maxdec = 2),
      stats = c(n, mean),
      class = arm,
      var = aval,
      output = sas_means_output(out = "stats", mean = m_aval),
      .settings = session_settings(s0)
    )
  step <- sas_parse(text)$steps[[1]]
  m <- sasonr:::proc_merge_session(s0, res, step)
  expect_identical(get("stats", envir = s0$work), get("stats", envir = s1$work))
  expect_identical(sas_meta(s0)$stats, sas_meta(s1)$stats)
  expect_identical(m$meta, list(stats = s1$meta$stats))
  expect_identical(m$tables, res$tables)
  # the listing of the step: the procedure's listing with its marks (the
  # TITLE line heads its pages)
  expect_identical(m$listing, res$lst)
  expect_identical(sas_ods_listing(res), sas_ods_listing(s1)[seq_along(sas_ods_listing(res))])
  expect_identical(sas_ods_listing(res)[1:2], c("Lab values", ""))
  expect_error(sasonr:::proc_merge_session(s0, list(), step), class = "sasonr_internal_error")
})

test_that("the procedure form's listing starts with the TITLE lines of its settings", {
  plain <- pf_trial |> sas_proc_means(stats = c(n, mean), var = aval)
  titled <- pf_trial |>
    sas_proc_means(
      stats = c(n, mean),
      var = aval,
      .settings = sas_settings(titles = c("Table 1", "Safety"))
    )
  expect_identical(sas_ods_listing(titled), c("Table 1", "Safety", "", sas_ods_listing(plain)))
  # no printed output: no title lines either
  quiet <- pf_trial |>
    sas_proc_means(
      options = sas_means_options(noprint = TRUE),
      var = aval,
      .settings = sas_settings(titles = "Table 1")
    )
  expect_length(sas_ods_listing(quiet), 0L)
  # the step passes the session's titles: they are written once
  s <- pf_session()
  invisible(sas_run("title 'Table 1';", session = s))
  s |> sas_proc_step(sas_proc_means(data = "trial", stats = c(n, mean), var = aval))
  expect_identical(sum(sas_ods_listing(s) == "Table 1"), 1L)
  expect_identical(sas_ods_listing(s)[1:2], c("Table 1", ""))
})

test_that("a library member as the data of a step reads as a WORK copy in both forms", {
  skip_if_not_installed("haven")
  f <- withr::local_tempfile(fileext = ".xpt")
  haven::write_xpt(
    data.frame(arm = c("A", "A", "B"), x = c(1, 2, 3)),
    f,
    version = 5,
    name = "MEMBER"
  )
  lib <- paste0(
    "libname xi xport '",
    f,
    "';
"
  )
  a <- sas_run(paste0(lib, "proc means data=xi.member; var x; run;"))
  b <- sas_run(paste0(lib, "data m; set xi.member; run; proc means data=m; var x; run;"))
  expect_identical(a$listing, b$listing)
  s2 <- sas_session()
  invisible(sas_run(lib, session = s2))
  s2 |> sas_proc_step(sas_proc_means(data = "xi.member", var = x))
  s3 <- sas_session()
  invisible(sas_run(paste0(lib, "data m; set xi.member; run;"), session = s3))
  s3 |> sas_proc_step(sas_proc_means(data = "m", var = x))
  expect_identical(sas_ods_listing(s2), sas_ods_listing(s3))
  # the member is in the session's store, not in WORK
  expect_false("xi.member" %in% names(sas_work(s2)))
})

test_that("the registry entry of a procedure form and its data set arguments", {
  # a procedure form: its registry entry builds the step's computation, its API
  # entry gives the options constructor and the data set arguments by role
  forms <- c("means", "summary", "freq")
  expect_equal(which(!(vapply(forms, sasonr:::proc_has_form, NA))), integer(), ignore_attr = TRUE)
  entries <- lapply(forms, sasonr:::proc_form_entry)
  expect_equal(
    which(!(vapply(entries, function(e) is.function(e$step_spec), NA))),
    integer(),
    ignore_attr = TRUE
  )
  expect_equal(
    which(!(vapply(entries, function(e) is.function(e$outputs), NA))),
    integer(),
    ignore_attr = TRUE
  )
  specs <- sasonr:::proc_api_spec[forms]
  expect_true(all(vapply(
    specs,
    function(sp) is.function(getExportedValue("sasonr", sp$options_fn)),
    NA
  )))
  expect_true(all(vapply(
    paste0("sas_proc_", forms),
    function(f) is.function(getExportedValue("sasonr", f)),
    NA
  )))
  expect_identical(
    lapply(forms, sasonr:::proc_form_ds),
    rep(list(list(input = "data", output = character())), length(forms))
  )
  others <- setdiff(
    names(sasonr:::proc_api_spec),
    c(
      forms,
      "univariate",
      "tabulate",
      "compare",
      "contents",
      "transpose",
      "rank",
      "print",
      "report"
    )
  )
  expect_false(any(vapply(others, sasonr:::proc_has_form, NA)))
  expect_false(sasonr:::proc_has_form(NULL))
  expect_error(sasonr:::proc_form_entry("sort"), class = "sasonr_internal_error")
  # TABULATE: CLASSDATA= a further input, OUT= an output
  expect_true(sasonr:::proc_has_form("tabulate"))
  expect_null(sasonr:::proc_form_entry("tabulate")$compute_spec)
  expect_identical(
    sasonr:::proc_form_ds("tabulate"),
    list(input = c("data", "classdata"), output = "out")
  )
  # the roles of the procedures that come next
  expect_identical(
    sasonr:::proc_form_ds("compare"),
    list(input = c("base", "compare"), output = c("out", "outstats"))
  )
  expect_identical(sasonr:::proc_form_ds("freq")$input, "data")
  # the arguments of a call by role: the first unnamed one is the main input
  a <- sasonr:::proc_form_split(
    "means",
    rlang::call_args(quote(sas_proc_means(adlb, var = x, stats = c(n))))
  )
  expect_identical(a$ds, list(data = quote(adlb)))
  expect_identical(names(a$stmts), "var")
  a <- sasonr:::proc_form_split(
    "compare",
    rlang::call_args(quote(f(b, compare = c2, out = "d", id = x)))
  )
  expect_identical(a$ds, list(base = quote(b), compare = quote(c2), out = "d"))
  expect_error(
    sasonr:::proc_form_split("compare", rlang::call_args(quote(f(b, base = c2)))),
    "must be named"
  )
  # the translated code of a procedure form only reads and computes; the step merges
  st <- sas_session(work = list(t = data.frame(x = 1)))
  code <- sasonr:::translate_proc_form(
    sas_parse("proc means data=t; var x; run;")$steps[[1]],
    st$meta,
    NULL
  )
  expect_match(sasonr:::step_lay_out(code)$code, "\\.r <- sas_rt_proc\\(\\s*\"means\"")
  expect_false(grepl("sas_rt_store", sasonr:::step_lay_out(code)$code, fixed = TRUE))
  expect_true(code$merge)
  # translate_proc() takes every procedure with its form there; the output data
  # sets come from the entry's `outputs`
  step <- sas_parse("proc summary data=t nway; var x; output out=o mean=m; run;")$steps[[1]]
  tr <- sasonr:::translate_proc(step, st$meta, NULL)
  expect_true(tr$merge)
  expect_identical(tr$outputs, "o")
  expect_identical(tr$meta$o@names, c("_type_", "_freq_", "m"))
  expect_identical(tr$reasons, "PROC SUMMARY")
})

# The step forms of a program run through its script (sas_script()).
pf_run_script <- function(prog) {
  env <- new.env(parent = globalenv())
  suppressMessages(eval(parse(text = as.character(sas_script(sas_translate(prog)))), env))
  env
}

test_that("a step whose OUTPUT data set becomes _LAST_ or replaces its input reads the input it was given", {
  progs <- c(
    # no DATA=: _LAST_ is TRIAL when the step starts, M after the translation
    nodata = "proc means noprint; var aval; output out=m mean=xm; run;\nproc means noprint; var xm; output out=m2 n=nx; run;",
    # OUT= replaces the input data set
    same = "data a; set trial; run;\nproc means data=a noprint; var aval; output out=a mean=xm; run;"
  )
  for (p in progs) {
    full <- paste0(pf_prog, p)
    s1 <- sas_session()
    invisible(sas_run(full, session = s1))
    env <- pf_run_script(full)
    expect_identical(sas_work(env$s, trim = FALSE), sas_work(s1, trim = FALSE))
    expect_identical(sas_meta(env$s), sas_meta(s1))
  }
  # the R calls of the step form
  s <- pf_session()
  s |>
    sas_proc_step(sas_proc_means(
      options = sas_means_options(noprint = TRUE),
      var = aval,
      output = sas_means_output(out = "m", mean = xm)
    ))
  expect_identical(sas_work(s)$m$xm, mean(pf_trial$aval, na.rm = TRUE))
  s |>
    sas_proc_step(sas_proc_means(
      options = sas_means_options(noprint = TRUE),
      var = xm,
      output = sas_means_output(out = "m", n = nx)
    ))
  expect_identical(sas_work(s)$m$nx, 1)
  s |>
    sas_proc_step(sas_proc_means(
      data = "trial",
      options = sas_means_options(noprint = TRUE),
      var = aval,
      output = sas_means_output(out = "trial", mean = xm)
    ))
  expect_named(sas_work(s)$trial, c("_TYPE_", "_FREQ_", "xm"))
})

test_that("the observations read, used and excluded in both forms", {
  s <- pf_session()
  called <- NULL
  orig <- sasonr:::proc_form_of_step
  local_mocked_bindings(proc_form_of_step = function(...) {
    called <<- orig(...)
    called
  })
  s |>
    sas_proc_step(sas_proc_means(
      data = sas_dataset("trial", where = sas_expr("week > 0")),
      options = sas_means_options(noprint = TRUE),
      var = aval
    ))
  expect_identical(called$obs, list(read = 6L, used = 4L, excluded = 2L))
  s |>
    sas_proc_step(sas_proc_means(
      data = "trial",
      options = sas_means_options(noprint = TRUE),
      var = aval,
      where = sas_expr("week > 4")
    ))
  expect_identical(called$obs, list(read = 6L, used = 2L, excluded = 4L))
  res <- pf_trial |> sas_proc_means(var = aval, where = sas_expr("week > 0"))
  expect_identical(res$obs, list(read = 6L, used = 4L, excluded = 2L))
  expect_match(format(res), "2 of 6 observations left out", fixed = TRUE, all = FALSE)
  skip_if_not_installed("generics")
  expect_identical(generics::glance(res)$obs_excluded, 2L)
})

test_that("a sorted data set as a further data set argument leaves its sort information in the session", {
  # the snapshot of such a member (COMPARE COMPARE=) carries the metadata of
  # its variables, as the main input does, not its sort information, which
  # the import of a procedure form refuses (session_add_work())
  s <- sas_session()
  invisible(sas_run(
    "data a; x = 2; output; x = 1; output; run;\nproc sort data=a out=srt; by x; run;",
    session = s
  ))
  expect_false(is.null(sas_meta(s)$srt@sortedby))
  member <- sasonr:::proc_form_member(s, "srt", sas_meta(s)$srt, 1L)
  expect_null(attr(member, "sasonr.sortedby", exact = TRUE))
  expect_identical(as.vector(member$x), c(1, 2))
  tmp <- sasonr:::proc_form_import(list(srt = member))
  expect_null(tmp$meta$srt@sortedby)
  tmp$close()
  # a data frame given to a procedure form with the sort information of a
  # sorted data set still fails loud: it cannot be checked
  sorted <- member
  attr(sorted, "sasonr.sortedby") <- sas_meta(s)$srt@sortedby
  expect_error(sorted |> sas_proc_means(var = x), class = "sasonr_unsupported")
})

test_that("sas_means_options() has the options of the PROC MEANS option parser", {
  expect_identical(names(formals(sas_means_options)), names(sasonr:::proc_option_types$means))
})

test_that("qntldef and pctldef, two names of one option, must agree", {
  expect_error(sas_means_options(qntldef = 2, pctldef = 3), "same option", class = "sasonr_error")
  expect_error(
    sas_proc_means(pf_trial, options = list(pctldef = 1, qntldef = 4), var = aval),
    "same option"
  )
  expect_identical(unclass(sas_means_options(qntldef = 2, pctldef = 2L))$qntldef, 2)
})
