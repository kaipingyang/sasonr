# The two forms of PROC TABULATE (spec 12 step 4): the procedure on a data
# frame and the step in a session.

tf_prog <- paste0(
  "data have;\n  length grp $1 sub $1;\n  input grp $ sub $ trt v w;\n  label v = 'Value';\n  datalines;\n",
  "a x 1 10 1.5\na x 2 20 2.5\na y 1 30 3.5\nb x 2 40 4.5\nb y 1 50 .\nb y 2 60 6.5\nc x 1 . 7.5\nc y 2 80 8.5\n. y 1 90 9.5\n;\nrun;\n",
  "data levels;\n  length grp $1;\n  input grp $;\n  datalines;\na\nc\nd\n;\nrun;\n",
  "proc sort data=have out=srt; by sub; run;\n"
)

tf_session <- function() {
  s <- sas_session()
  invisible(sas_run(tf_prog, session = s))
  s
}

tf_snapshot <- function(s, member) {
  sasonr:::meta_to_columns(tibble::as_tibble(get(member, envir = s$work)), s$meta[[member]])
}

# The step form (`call`, the step `text` as its source) against the same step
# of a program: WORK, metadata, listing, log and the automatic macro
# variables; `pre` global statements run first in both sessions.
tf_expect_same_step <- function(call, text, pre = NULL) {
  s1 <- tf_session()
  if (!is.null(pre)) {
    invisible(sas_run(pre, session = s1))
  }
  called <- 0L
  orig <- sasonr:::proc_form_of_step
  testthat::local_mocked_bindings(
    proc_form_of_step = function(...) {
      called <<- called + 1L
      orig(...)
    },
    .package = "sasonr"
  )
  # the step's lines in the program of the second session (after `pre`)
  n_lines <- length(strsplit(text, "\n")[[1]])
  from <- 1L + if (is.null(pre)) 0L else length(strsplit(pre, "\n")[[1]])
  rlang::inject(sas_proc_step(s1, !!call, .sas_src = sas_src(from:(from + n_lines - 1L), text)))
  expect_identical(called, 1L)
  s2 <- tf_session()
  invisible(sas_run(paste0(if (!is.null(pre)) paste0(pre, "\n"), text), session = s2))
  expect_identical(sas_work(s1, trim = FALSE), sas_work(s2, trim = FALSE))
  expect_identical(sas_meta(s1), sas_meta(s2))
  expect_identical(sas_ods_listing(s1), sas_ods_listing(s2))
  l1 <- as.character(sas_log(s1, echo = FALSE))
  expect_identical(l1, tail(as.character(sas_log(s2, echo = FALSE)), length(l1)))
  expect_identical(
    sas_macro_vars(s1, "automatic")[c("syslast", "syserr")],
    sas_macro_vars(s2, "automatic")[c("syslast", "syserr")]
  )
  invisible(list(s1 = s1, s2 = s2))
}

test_that("the step's products equal the program's and the procedure's result merged into the session", {
  text <- paste0(
    "proc tabulate data=have(where=(trt = 1)) format=8.1;\n  class grp;\n  var v;\n",
    "  table grp all, v*(n mean);\nrun;"
  )
  ss <- tf_expect_same_step(
    quote(sas_proc_tabulate(
      data = sas_dataset("have", where = sas_expr("trt = 1")),
      options = sas_tabulate_options(format = "8.1"),
      class = grp,
      var = v,
      table = sas_tabulate_table("grp all, v*(n mean)")
    )),
    text
  )
  s1 <- ss$s1
  # the procedure on the snapshot of WORK.HAVE, with the settings of the session
  s0 <- tf_session()
  have <- tf_snapshot(s0, "have")
  res <- have |>
    sas_proc_tabulate(
      options = sas_tabulate_options(format = "8.1"),
      class = grp,
      var = v,
      where = sas_expr("trt = 1"),
      table = sas_tabulate_table("grp all, v*(n mean)"),
      .settings = session_settings(s0)
    )
  expect_s3_class(res, "sasonr_proc_result")
  expect_identical(res$obs, list(read = 9L, used = 5L, excluded = 4L))
  expect_identical(
    as.character(sas_ods_listing(res)),
    tail(as.character(sas_ods_listing(s1)), length(sas_ods_listing(res)))
  )
  expect_identical(vapply(res$tables, attr, "", "name"), "Table")
  # the merge of the result into the session before the step gives its tables
  step <- sas_parse(text)$steps[[1]]
  m <- sasonr:::proc_merge_session(s0, res, step)
  expect_identical(m$tables, res$tables)
})

test_that("CLASSDATA= and EXCLUSIVE: a further input in both forms, with its read NOTE", {
  withr::local_options(sasonr.step_notes = TRUE)
  text <- "proc tabulate data=have classdata=levels exclusive;\n  class grp;\n  var v;\n  table grp, v*(n sum);\nrun;"
  ss <- tf_expect_same_step(
    quote(sas_proc_tabulate(
      data = "have",
      classdata = "levels",
      options = sas_tabulate_options(exclusive = TRUE),
      class = grp,
      var = v,
      table = sas_tabulate_table("grp, v*(n sum)")
    )),
    text
  )
  log <- as.character(sas_log(ss$s1, echo = FALSE))
  reads <- tail(grep("observations read", log, value = TRUE), 2L)
  expect_identical(
    reads,
    c(
      "NOTE: There were 9 observations read from the data set WORK.HAVE.",
      "NOTE: There were 3 observations read from the data set WORK.LEVELS."
    )
  )
  # the procedure: CLASSDATA= a data frame
  s0 <- tf_session()
  have <- tf_snapshot(s0, "have")
  levels <- tf_snapshot(s0, "levels")
  res <- have |>
    sas_proc_tabulate(
      classdata = levels,
      options = list(exclusive = TRUE),
      class = grp,
      var = v,
      table = sas_tabulate_table("grp, v*(n sum)")
    )
  expect_identical(
    as.character(sas_ods_listing(res)),
    tail(as.character(sas_ods_listing(ss$s1)), length(sas_ods_listing(res)))
  )
  # the level d of CLASSDATA= is a row; with EXCLUSIVE the level b, not in CLASSDATA=, is not
  res2 <- have |>
    sas_proc_tabulate(
      classdata = levels,
      class = grp,
      var = v,
      table = sas_tabulate_table("grp, v*(n sum)")
    )
  expect_true(any(grepl("^\\|d ", sas_ods_listing(res2))))
  expect_true(any(grepl("^\\|b ", sas_ods_listing(res2))))
  expect_true(any(grepl("^\\|d ", sas_ods_listing(res))))
  expect_false(any(grepl("^\\|b ", sas_ods_listing(res))))
  # the same data frame as both inputs
  res3 <- have |>
    sas_proc_tabulate(
      classdata = have,
      class = grp,
      var = v,
      table = sas_tabulate_table("grp, v*n")
    )
  expect_s3_class(res3, "sasonr_proc_result")
  s <- tf_session()
  # a CLASSDATA= data set that does not exist stops the step in both forms
  expect_error(
    sas_proc_step(
      s,
      sas_proc_tabulate(
        data = "have",
        classdata = "nosuch",
        class = grp,
        table = sas_tabulate_table("grp")
      )
    ),
    "WORK.NOSUCH.DATA does not exist"
  )
  expect_error(
    sas_run(
      "proc tabulate data=have classdata=nosuch; class grp; table grp; run;",
      session = tf_session()
    ),
    "WORK.NOSUCH.DATA does not exist"
  )
  # EXCLUSIVE without CLASSDATA= fails loud in both forms
  expect_error(
    have |>
      sas_proc_tabulate(
        options = list(exclusive = TRUE),
        class = grp,
        table = sas_tabulate_table("grp")
      ),
    class = "sasonr_unsupported"
  )
  expect_error(
    sas_run(
      "proc tabulate data=have exclusive; class grp; table grp; run;",
      session = tf_session()
    ),
    class = "sasonr_unsupported"
  )
})

test_that("OUT=: WORK, metadata, log and macro variables equal the program's; the procedure result's @out", {
  text <- "proc tabulate data=have out=tabout;\n  class grp;\n  var v;\n  table grp, v*(n sum);\nrun;"
  ss <- tf_expect_same_step(
    quote(sas_proc_tabulate(
      data = "have",
      out = "tabout",
      class = grp,
      var = v,
      table = sas_tabulate_table("grp, v*(n sum)")
    )),
    text
  )
  expect_true("tabout" %in% names(sas_work(ss$s1)))
  have <- tf_snapshot(tf_session(), "have")
  res <- have |>
    sas_proc_tabulate(
      out = "tabout",
      class = grp,
      var = v,
      table = sas_tabulate_table("grp, v*(n sum)")
    )
  o <- res@out$tabout
  expect_identical(lapply(o, as.vector), lapply(sas_work(ss$s1)$tabout, as.vector))
  expect_identical(attr(o$`_TYPE_`, "label"), "Type of Observation")
  expect_match(
    as.character(sas_log(res)),
    "WORK.TABOUT has 3 observations",
    fixed = TRUE,
    all = FALSE
  )
})

test_that("BY groups: the titles of the settings above each group, with #BYVAL", {
  text <- "proc tabulate data=srt;\n  by sub;\n  class grp;\n  var v;\n  table grp, v*(n mean pctn);\nrun;"
  ss <- tf_expect_same_step(
    quote(sas_proc_tabulate(
      data = "srt",
      by = sub,
      class = grp,
      var = v,
      table = sas_tabulate_table("grp, v*(n mean pctn)")
    )),
    text,
    pre = "title 'Sub is #byval(sub)';"
  )
  lst <- as.character(sas_ods_listing(ss$s1))
  expect_identical(sum(lst %in% c("Sub is x", "Sub is y")), 2L)
  # the procedure with the titles in its settings
  # (a data frame does not carry the sort order yet: the values only)
  srt <- sas_work(tf_session())$srt
  res <- srt |>
    sas_proc_tabulate(
      by = sub,
      class = grp,
      var = v,
      table = sas_tabulate_table("grp, v*(n mean pctn)"),
      .settings = sas_settings(titles = "Sub is #byval(sub)")
    )
  rl <- as.character(sas_ods_listing(res))
  expect_identical(rl[rl %in% c("Sub is x", "Sub is y")], c("Sub is x", "Sub is y"))
  expect_identical(rl[which(rl == "Sub is x") + 1:2], c("", "sub=x"))
  plain <- srt |>
    sas_proc_tabulate(
      by = sub,
      class = grp,
      var = v,
      table = sas_tabulate_table("grp, v*(n mean pctn)")
    )
  expect_identical(length(rl) - length(sas_ods_listing(plain)), 4L)
  # one table per BY group; the Table data set with BY groups is not supported
  expect_length(res$tables, 2L)
  expect_error(tibble::as_tibble(res), "BY groups", class = "sasonr_unsupported")
  skip_if_not_installed("generics")
  expect_identical(generics::glance(res)$by_groups, 2L)
  expect_identical(generics::glance(res)$procedure, "TABULATE")
})

test_that("an output of several pages: without titles the step equals the program; titles above it fail loud", {
  text <- "proc tabulate data=have;\n  class grp sub;\n  table grp, n;\n  table sub, n;\nrun;"
  call <- quote(sas_proc_tabulate(
    data = "have",
    class = c(grp, sub),
    table = sas_tabulate_table("grp, n"),
    table = sas_tabulate_table("sub, n")
  ))
  ss <- tf_expect_same_step(call, text)
  have <- tf_snapshot(tf_session(), "have")
  res <- have |>
    sas_proc_tabulate(
      class = c(grp, sub),
      table = sas_tabulate_table("grp, n"),
      table = sas_tabulate_table("sub, n")
    )
  expect_identical(res$pages, 2L)
  expect_length(res$tables, 2L)
  # titles above a page of a multi-page output: not implemented, in both
  # forms (the listing of a result is rendered when it is read)
  res_t <- have |>
    sas_proc_tabulate(
      class = c(grp, sub),
      table = sas_tabulate_table("grp, n"),
      table = sas_tabulate_table("sub, n"),
      .settings = sas_settings(titles = "T")
    )
  expect_error(sas_ods_listing(res_t), class = "sasonr_unsupported")
  s <- tf_session()
  invisible(sas_run("title 'T';", session = s))
  expect_error(rlang::inject(sas_proc_step(s, !!call)), class = "sasonr_unsupported")
  expect_error(
    sas_run(paste0("title 'T';\n", text), session = tf_session()),
    class = "sasonr_unsupported"
  )
  # a BY group of several pages under titles as well
  srt <- sas_work(tf_session())$srt
  res_t <- srt |>
    sas_proc_tabulate(
      by = sub,
      class = grp,
      table = sas_tabulate_table("grp, n"),
      table = sas_tabulate_table("n"),
      .settings = sas_settings(titles = "T")
    )
  expect_error(sas_ods_listing(res_t), class = "sasonr_unsupported")
})

test_that("WHERE, FORMAT and KEYLABEL statements and the WARNINGs: the step equals the program", {
  text <- paste0(
    "proc tabulate data=have;\n  where w > 2;\n  class grp;\n  var v;\n  format v 6.2;\n",
    "  keylabel all = 'Total';\n  table grp*grp all, v*sum;\nrun;"
  )
  ss <- tf_expect_same_step(
    quote(sas_proc_tabulate(
      data = "have",
      where = sas_expr("w > 2"),
      class = grp,
      var = v,
      format = c(v = "6.2"),
      keylabel = "all = 'Total'",
      table = sas_tabulate_table("grp*grp all, v*sum")
    )),
    text
  )
  log <- as.character(sas_log(ss$s1, echo = FALSE))
  expect_true(any(grepl("crossed with itself", log, fixed = TRUE)))
  # the procedure's messages start with the WARNING
  have <- tf_snapshot(tf_session(), "have")
  res <- have |>
    sas_proc_tabulate(
      where = sas_expr("w > 2"),
      class = grp,
      var = v,
      format = c(v = "6.2"),
      keylabel = "all = 'Total'",
      table = sas_tabulate_table("grp*grp all, v*sum")
    )
  expect_match(as.character(sas_log(res))[1], "^WARNING: A class variable is crossed with itself")
  expect_true(any(grepl("Total", sas_ods_listing(res), fixed = TRUE)))
})

test_that("the round trip of a parsed step: sas_proc_step() with the options constructor; the script runs", {
  withr::local_options(sasonr.step_notes = TRUE)
  step <- sas_parse(
    "proc tabulate data=t classdata=cd out=o missing order=freq format=comma10.2; class g; var v; table g, v*sum; run;"
  )$steps[[1]]
  call <- sasonr:::proc_call_of_ir(step)
  expect_identical(call[[1]], as.name("sas_proc_step"))
  inner <- rlang::call_args(call)[[2]]
  expect_identical(inner[[1]], as.name("sas_proc_tabulate"))
  expect_identical(
    inner$options,
    quote(sas_tabulate_options(missing = TRUE, order = "freq", format = "comma10.2"))
  )
  expect_identical(inner$classdata, "cd")
  expect_identical(inner$out, "o")
  expect_identical(inner$table, quote(sas_tabulate_table("g, v*sum")))
  expect_identical(
    sasonr:::proc_ir_core(sasonr:::proc_ir_of_call(call, 1L)),
    sasonr:::proc_ir_core(step)
  )
  # FORMAT= of a width only, and of a character-less named format
  for (f in c("8.2", "6.", "dollar8.")) {
    st <- sas_parse(paste0("proc tabulate data=t format=", f, "; class g; table g; run;"))$steps[[
      1
    ]]
    cl <- sasonr:::proc_call_of_ir(st)
    expect_identical(
      rlang::call_args(rlang::call_args(cl)[[2]])$options,
      rlang::call2("sas_tabulate_options", format = f)
    )
    expect_identical(
      sasonr:::proc_ir_core(sasonr:::proc_ir_of_call(cl, 1L)),
      sasonr:::proc_ir_core(st)
    )
  }
  # the script of a program runs it
  prog <- paste0(
    tf_prog,
    "proc tabulate data=have classdata=levels format=8.1;\n  class grp;\n  var v;\n  table grp all, v*(n sum);\nrun;\n",
    "proc tabulate data=have out=o2;\n  class grp;\n  table grp, n;\nrun;\n"
  )
  txt <- script_flat(sas_script(sas_translate(prog)))
  expect_true(any(grepl(
    "s |> sas_proc_step(sas_proc_tabulate(data = \"have\", classdata = \"levels\"",
    txt,
    fixed = TRUE
  )))
  env <- new.env(parent = globalenv())
  suppressMessages(eval(parse(text = txt), env))
  s1 <- sas_session()
  invisible(sas_run(prog, session = s1))
  expect_identical(sas_work(env$s, trim = FALSE), sas_work(s1, trim = FALSE))
  expect_identical(sas_meta(env$s), sas_meta(s1))
  expect_identical(sas_ods_listing(env$s), sas_ods_listing(s1))
  expect_identical(
    as.character(sas_log(env$s, echo = FALSE)),
    as.character(sas_log(s1, echo = FALSE))
  )
})

test_that("the translated code of a PROC TABULATE step reads and computes; the step merges", {
  st <- sas_session(work = list(t = data.frame(g = c("x", "y"), v = c(1, 2))))
  tr <- sasonr:::translate_proc(
    sas_parse("proc tabulate data=t; class g; var v; table g*g, v*sum; run;")$steps[[1]],
    st$meta,
    NULL
  )
  expect_true(tr$merge)
  expect_match(sasonr:::step_lay_out(tr)$code, "\\.r <- sas_rt_proc\\(\\s*\"tabulate\"")
  expect_false(grepl(
    "sas_rt_store|sas_rt_titles|tab_titles|\\.lst <-|\\.ods <-|\\.cd <-",
    sasonr:::step_lay_out(tr)$code
  ))
  expect_identical(tr$outputs, character())
  expect_identical(tr$reasons, "PROC TABULATE")
  # the WARNING is written when the step runs, before its NOTEs (also without NOTES)
  expect_match(
    sasonr:::step_lay_out(tr)$code,
    "\\.log <- c\\(\\s*\\.log,\\s*c\\(\\s*msg\\s*=\\s*\"WARNING: A class variable is crossed with itself"
  )
  expect_length(tr$compile_notes, 0L)
})

test_that("sas_tabulate_options() has the options of the PROC TABULATE option parser", {
  expect_identical(names(formals(sas_tabulate_options)), names(sasonr:::proc_option_types$tabulate))
  o <- sas_tabulate_options(order = "freq", missing = TRUE, exclusive = FALSE, format = "8.2")
  expect_s3_class(o, "sasonr_proc_options")
  expect_identical(
    unclass(o)[c("order", "missing", "format")],
    list(order = "freq", missing = TRUE, format = "8.2")
  )
  expect_output(print(o), "PROC TABULATE options")
  expect_error(sas_tabulate_options(missing = "yes"), "TRUE or FALSE")
  expect_error(sas_tabulate_options(format = 8.2), "one string")
  expect_error(sas_tabulate_options(noseps = TRUE))
  have <- tf_snapshot(tf_session(), "have")
  a <- have |>
    sas_proc_tabulate(
      options = list(order = "freq", format = "6.1"),
      class = grp,
      var = v,
      table = sas_tabulate_table("grp, v*sum")
    )
  b <- have |>
    sas_proc_tabulate(
      options = sas_tabulate_options(order = "freq", format = "6.1"),
      class = grp,
      var = v,
      table = sas_tabulate_table("grp, v*sum")
    )
  expect_identical(sas_ods_listing(a), sas_ods_listing(b))
  expect_error(
    sas_proc_tabulate(have, options = list(noseps = TRUE), class = grp),
    "Unknown option of PROC TABULATE"
  )
  expect_error(
    sas_proc_tabulate(have, options = sas_freq_options(nlevels = TRUE), class = grp),
    "sas_tabulate_options"
  )
  # values outside the implemented scope fail loud through the option parser
  expect_error(
    have |>
      sas_proc_tabulate(
        options = list(order = "sideways"),
        class = grp,
        table = sas_tabulate_table("grp")
      ),
    class = "sasonr_unsupported"
  )
  expect_error(
    have |>
      sas_proc_tabulate(
        options = list(format = "nosuch"),
        class = grp,
        table = sas_tabulate_table("grp")
      ),
    class = "sasonr_unsupported"
  )
  expect_null(formals(sas_proc_tabulate)$options)
})

test_that("errors name the arguments of sas_proc_tabulate()", {
  have <- tf_snapshot(tf_session(), "have")
  tab <- sas_tabulate_table("grp")
  expect_error(
    sas_proc_tabulate(have, missing = TRUE, class = grp, table = tab),
    "`missing` is an option of the PROC statement"
  )
  expect_error(
    sas_proc_tabulate(have, frobnicate = grp),
    "Unknown argument of `sas_proc_tabulate\\(\\)`: `frobnicate`"
  )
  expect_error(
    sas_proc_tabulate(have, stats = c(n), class = grp),
    "Unknown argument of `sas_proc_tabulate\\(\\)`: `stats`"
  )
  expect_error(sas_proc_tabulate("have", class = grp, table = tab), "must be a data frame")
  expect_error(
    sas_proc_tabulate(have, classdata = "levels", class = grp, table = tab),
    "`classdata` of `sas_proc_tabulate\\(\\)` must be a data frame"
  )
  expect_error(
    sas_proc_tabulate(have, out = have, class = grp, table = tab),
    "names an output data set"
  )
  expect_error(sas_proc_tabulate(have, class = grp, table = tab, where = "w > 2"), "plain string")
  expect_error(
    sas_proc_tabulate(have, class = grp, table = tab, .settings = list()),
    class = "sasonr_error"
  )
  s <- tf_session()
  expect_error(
    sas_proc_step(s, sas_proc_tabulate(data = have, class = grp, table = tab)),
    "names a data set of the session"
  )
  expect_error(
    sas_proc_step(s, sas_proc_tabulate(data = "have", classdata = have, class = grp, table = tab)),
    "names a data set of the session"
  )
  expect_error(
    sas_proc_step(s, sas_proc_tabulate(data = "have", stats = c(n), class = grp, table = tab)),
    "Unknown argument of `sas_proc_tabulate\\(\\)`: `stats`"
  )
  expect_error(
    sas_proc_step(s, sas_proc_tabulate(data = "have", frobnicate = 1, class = grp, table = tab)),
    "Unknown argument of `sas_proc_tabulate\\(\\)`: `frobnicate`"
  )
  expect_error(
    sas_proc_step(
      s,
      sas_proc_tabulate(data = "have", class = grp, table = tab, .settings = sas_settings())
    ),
    "given by `sas_proc_step\\(\\)`"
  )
  # a feature outside the scope fails loud in both forms
  expect_error(
    sas_proc_tabulate(have, class = grp, table = sas_tabulate_table("grp"), class = "sub / mlf"),
    class = "sasonr_unsupported"
  )
})

test_that("the HTML view of the tables: sas_ods_html() of the result and of its tables; ODS HTML in the session", {
  have <- tf_snapshot(tf_session(), "have")
  res <- have |>
    sas_proc_tabulate(class = grp, var = v, table = sas_tabulate_table("grp all, v*(n mean)"))
  doc <- sas_ods_html(res)
  expect_match(doc, "<table", fixed = TRUE)
  expect_match(sas_ods_html(res@ods), "<table", fixed = TRUE)
  # the step's tables go to the HTML destination of a run
  r <- sas_run(paste0(
    tf_prog,
    "proc tabulate data=have; class grp; var v; table grp all, v*(n mean); run;"
  ))
  expect_match(sas_ods_html(r), "<table", fixed = TRUE)
  withr::local_options(sasonr.print = "listing")
  expect_identical(capture.output(print(res)), format(res))
})

test_that("CLASSDATA= that names the DATA= data set is read on its own (no WHERE) in the three forms", {
  withr::local_options(sasonr.step_notes = TRUE)
  # the WHERE statement drops the level a from DATA=; CLASSDATA= keeps it
  text <- "proc tabulate data=levels classdata=levels;\n  where grp ne 'a';\n  class grp;\n  table grp;\nrun;"
  ss <- tf_expect_same_step(
    quote(sas_proc_tabulate(
      data = "levels",
      classdata = "levels",
      where = sas_expr("grp ne 'a'"),
      class = grp,
      table = sas_tabulate_table("grp")
    )),
    text
  )
  lst <- as.character(sas_ods_listing(ss$s1))
  expect_true(any(grepl("|     a      |", lst, fixed = TRUE)))
  # the read NOTEs: DATA= after its WHERE, then CLASSDATA=, once each
  for (s in ss) {
    lg <- as.character(sas_log(s, echo = FALSE))
    reads <- grep("observations read", lg, value = TRUE)
    expect_identical(
      tail(reads, 2L),
      c(
        "NOTE: There were 2 observations read from the data set WORK.LEVELS.",
        "NOTE: There were 3 observations read from the data set WORK.LEVELS."
      )
    )
  }
  # the procedure on the same data frame twice
  levels <- tf_snapshot(tf_session(), "levels")
  res <- levels |>
    sas_proc_tabulate(
      classdata = levels,
      where = sas_expr("grp ne 'a'"),
      class = grp,
      table = sas_tabulate_table("grp")
    )
  expect_identical(as.character(sas_ods_listing(res)), tail(lst, length(sas_ods_listing(res))))
  # the same with a WHERE= data set option on DATA=
  text2 <- "proc tabulate data=levels(where=(grp ne 'a')) classdata=levels;\n  class grp;\n  table grp;\nrun;"
  ss2 <- tf_expect_same_step(
    quote(sas_proc_tabulate(
      data = sas_dataset("levels", where = sas_expr("grp ne 'a'")),
      classdata = "levels",
      class = grp,
      table = sas_tabulate_table("grp")
    )),
    text2
  )
  expect_identical(as.character(sas_ods_listing(ss2$s1)), lst)
})
