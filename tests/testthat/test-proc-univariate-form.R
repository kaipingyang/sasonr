# The two forms of PROC UNIVARIATE (spec 12 step 4): the procedure on a data
# frame and the step in a session.

uf_prog <- paste0(
  "data vit;\n  length arm $ 4;\n  input arm $ week sbp dbp wt;\n  label sbp = 'Systolic';\n  format sbp 6.1;\n  datalines;\n",
  "A 0 128 80 1\nA 4 124 78 2\nA 8 . 82 1\nA 12 135 85 3\nB 0 131 79 1\nB 4 118 76 2\nB 8 121 77 1\nB 12 140 88 2\n;\nrun;\n"
)
uf_trial <- data.frame(
  arm = rep(c("A", "B"), each = 4),
  week = rep(c(0, 4, 8, 12), 2),
  sbp = c(128, 124, NA, 135, 131, 118, 121, 140),
  dbp = c(80, 78, 82, 85, 79, 76, 77, 88)
)

uf_session <- function() {
  s <- sas_session()
  invisible(sas_run(uf_prog, session = s))
  s
}

uf_snapshot <- function(s, member) {
  sasonr:::meta_to_columns(tibble::as_tibble(get(member, envir = s$work)), s$meta[[member]])
}

# The step form against the same step of a program: WORK, metadata, listing,
# log and the automatic macro variables.
uf_expect_same_step <- function(call, text) {
  s1 <- uf_session()
  called <- 0L
  orig <- sasonr:::proc_form_of_step
  testthat::local_mocked_bindings(
    proc_form_of_step = function(...) {
      called <<- called + 1L
      orig(...)
    },
    .package = "sasonr"
  )
  rlang::inject(sas_proc_step(s1, !!call, .sas_src = sas_src(20:21, text)))
  expect_identical(called, 1L)
  s2 <- uf_session()
  invisible(sas_run(paste0(uf_prog, text), session = s2))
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

test_that("the step's products equal the program's: printed output, several variables, titles", {
  text <- "title 'Vital signs';\nproc univariate data=vit;\n  var sbp dbp;\nrun;"
  # the TITLE statement belongs to the session, not to the step
  s1 <- uf_session()
  invisible(sas_run("title 'Vital signs';", session = s1))
  s1 |>
    sas_proc_step(
      sas_proc_univariate(data = "vit", var = c(sbp, dbp)),
      .sas_src = sas_src(21:23, "proc univariate data=vit;\n  var sbp dbp;\nrun;")
    )
  s2 <- uf_session()
  invisible(sas_run(paste0(uf_prog, text), session = s2))
  expect_identical(sas_ods_listing(s1), sas_ods_listing(s2))
  expect_identical(sas_meta(s1), sas_meta(s2))
  # one page per analysis variable, each under the title
  expect_identical(sum(sas_ods_listing(s1) == "Vital signs"), 2L)
  # the procedure on the snapshot, with the session's settings: its listing is
  # the table blocks of the step, each headed by the title
  s0 <- uf_session()
  invisible(sas_run("title 'Vital signs';", session = s0))
  res <- uf_snapshot(s0, "vit") |>
    sas_proc_univariate(var = c(sbp, dbp), .settings = sas_settings(s0))
  expect_length(res$tables, 2L)
  lst <- sas_ods_listing(res)
  heads <- which(lst == "Vital signs")
  expect_length(heads, 2L)
  expect_identical(heads[1], 1L)
  expect_identical(lst[heads + 1L], c("", ""))
  # without titles: the listing is the table blocks alone
  plain <- uf_snapshot(s0, "vit") |> sas_proc_univariate(var = c(sbp, dbp))
  expect_false(any(sas_ods_listing(plain) == "Vital signs"))
  expect_identical(length(lst) - length(sas_ods_listing(plain)), 4L)
})

test_that("NOPRINT with OUTPUT OUT=: WORK, metadata, log and macro variables equal the program's", {
  text <- "proc univariate data=vit noprint;\n  var sbp dbp;\n  output out=stats mean=msbp mdbp n=nsbp median=medsbp;\nrun;"
  call <- quote(sas_proc_univariate(
    data = "vit",
    options = sas_univariate_options(noprint = TRUE),
    var = c(sbp, dbp),
    output = sas_univariate_output(out = "stats", mean = c(msbp, mdbp), n = nsbp, median = medsbp)
  ))
  r <- uf_expect_same_step(call, text)
  expect_length(sas_ods_listing(r$s1), 0L)
  # the procedure on the snapshot: the OUTPUT data set as the merge stores it
  s0 <- uf_session()
  res <- uf_snapshot(s0, "vit") |>
    sas_proc_univariate(
      options = sas_univariate_options(noprint = TRUE),
      var = c(sbp, dbp),
      output = sas_univariate_output(
        out = "stats",
        mean = c(msbp, mdbp),
        n = nsbp,
        median = medsbp
      ),
      .settings = sas_settings(s0)
    )
  work <- new.env()
  expect_identical(
    lapply(sasonr:::sas_rt_store(work, res$out), meta_list),
    list(stats = sas_meta(r$s1)$stats)
  )
  expect_identical(get("stats", envir = work), get("stats", envir = r$s1$work))
  expect_identical(res$obs, list(read = 8L, used = 8L, excluded = 0L))
  st <- res@out$stats
  expect_named(st, c("nsbp", "msbp", "mdbp", "medsbp"))
  expect_identical(attr(st$msbp, "label"), "the mean, sbp")
  expect_length(sas_ods_listing(res), 0L)
  expect_output(print(res), "Output data sets.*STATS: 1 obs, 4 vars")
  withr::local_options(sasonr.print = "listing")
  expect_output(
    print(res),
    "^<sasonr procedure result: 0 ODS tables, 1 output data set \\(STATS\\)"
  )
})

test_that("BY groups, CLASS, WHERE, data set options and WEIGHT in both forms", {
  sorted <- "proc sort data=vit; by arm; run;\n"
  # BY: the program and the step after the same PROC SORT
  text <- "proc univariate data=vit noprint;\n  by arm;\n  var sbp;\n  output out=o n=n mean=m;\nrun;"
  s1 <- uf_session()
  invisible(sas_run(sorted, session = s1))
  s1 |>
    sas_proc_step(
      sas_proc_univariate(
        data = "vit",
        options = list(noprint = TRUE),
        by = arm,
        var = sbp,
        output = sas_univariate_output(out = "o", n = n, mean = m)
      ),
      .sas_src = sas_src(30:34, text)
    )
  s2 <- uf_session()
  invisible(sas_run(paste0(sorted, text), session = s2))
  expect_identical(sas_work(s1, trim = FALSE), sas_work(s2, trim = FALSE))
  expect_identical(sas_meta(s1), sas_meta(s2))
  expect_identical(sas_ods_listing(s1), sas_ods_listing(s2))
  l1 <- as.character(sas_log(s1, echo = FALSE))
  expect_identical(l1, tail(as.character(sas_log(s2, echo = FALSE)), length(l1)))
  expect_identical(nrow(sas_work(s1)$o), 2L)
  # BY with titles: no printed output, so no title lines either (a data frame
  # in BY order; the snapshot of the sorted member carries its sort
  # information, which a procedure form refuses)
  expect_error(
    uf_snapshot(s1, "vit") |>
      sas_proc_univariate(options = list(noprint = TRUE), by = arm, var = sbp),
    class = "sasonr_unsupported"
  )
  res <- uf_trial |>
    sas_proc_univariate(
      options = sas_univariate_options(noprint = TRUE),
      by = arm,
      var = sbp,
      output = sas_univariate_output(out = "o", n = n, mean = m),
      .settings = sas_settings(titles = "T")
    )
  expect_length(sas_ods_listing(res), 0L)
  expect_identical(as.vector(res@out$o$m), sas_work(s1)$o$m)
  # an unsorted BY group fails as in the program
  expect_error(
    uf_trial[c(5, 1, 2, 3, 4), ] |>
      sas_proc_univariate(
        options = list(noprint = TRUE),
        by = arm,
        var = sbp,
        output = sas_univariate_output(out = "o", n = n)
      ),
    class = "sasonr_by_unsorted"
  )
  # CLASS, WHERE and data set options
  uf_expect_same_step(
    quote(sas_proc_univariate(
      data = sas_dataset("vit", where = sas_expr("week > 0")),
      options = sas_univariate_options(noprint = TRUE),
      class = arm,
      var = sbp,
      output = sas_univariate_output(out = "c", mean = m, q1 = lo)
    )),
    "proc univariate data=vit(where=(week > 0)) noprint;\n  class arm;\n  var sbp;\n  output out=c mean=m q1=lo;\nrun;"
  )
  uf_expect_same_step(
    quote(sas_proc_univariate(
      data = "vit",
      options = sas_univariate_options(noprint = TRUE),
      var = dbp,
      where = sas_expr("arm = 'B'"),
      output = sas_univariate_output(out = "w", sum = s)
    )),
    "proc univariate data=vit noprint;\n  var dbp;\n  where arm = 'B';\n  output out=w sum=s;\nrun;"
  )
  res <- uf_trial |>
    sas_proc_univariate(
      options = list(noprint = TRUE),
      var = dbp,
      where = sas_expr("arm = 'B'"),
      output = sas_univariate_output(out = "w", sum = s)
    )
  expect_identical(res$obs, list(read = 8L, used = 4L, excluded = 4L))
  expect_identical(as.vector(res@out$w$s), sum(uf_trial$dbp[5:8]))
  # WEIGHT and VARDEF=
  uf_expect_same_step(
    quote(sas_proc_univariate(
      data = "vit",
      options = sas_univariate_options(noprint = TRUE, vardef = "wdf"),
      var = dbp,
      weight = wt,
      output = sas_univariate_output(out = "wv", mean = m, var = v)
    )),
    "proc univariate data=vit noprint vardef=wdf;\n  var dbp;\n  weight wt;\n  output out=wv mean=m var=v;\nrun;"
  )
  # PCTLPTS= and PCTLDEF=: the OUTPUT statement as its SAS text
  uf_expect_same_step(
    quote(sas_proc_univariate(
      data = "vit",
      options = sas_univariate_options(noprint = TRUE, pctldef = 4),
      var = sbp,
      output = "out=p pctlpts=10 90 pctlpre=p_"
    )),
    "proc univariate data=vit noprint pctldef=4;\n  var sbp;\n  output out=p pctlpts=10 90 pctlpre=p_;\nrun;"
  )
})

test_that("the R call of a program step is the step form, and it runs as the program", {
  prog <- paste0(
    uf_prog,
    "proc univariate data=vit noprint vardef=n;\n  var sbp;\n  output out=o std=sd;\nrun;\n",
    "proc univariate data=vit;\n  var dbp;\nrun;\n"
  )
  txt <- script_flat(sas_script(sas_translate(prog)))
  expect_true(any(grepl(
    "s |> sas_proc_step(sas_proc_univariate(data = \"vit\"",
    txt,
    fixed = TRUE
  )))
  expect_true(any(grepl(
    "sas_univariate_options(noprint = TRUE, vardef = \"n\")",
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
  # the round trip of the parsed step
  step <- sas_parse(
    "proc univariate data=t noprint pctldef=2 vardef=wgt; var x; output out=o mean=m; run;"
  )$steps[[1]]
  call <- sasonr:::proc_call_of_ir(step)
  expect_identical(
    rlang::call_args(rlang::call_args(call)[[2]])$options,
    quote(sas_univariate_options(noprint = TRUE, pctldef = 2, vardef = "wgt"))
  )
  expect_identical(
    sasonr:::proc_ir_core(sasonr:::proc_ir_of_call(call, 1L)),
    sasonr:::proc_ir_core(step)
  )
})

test_that("sas_univariate_options() has the options of the PROC UNIVARIATE option parser", {
  expect_identical(
    names(formals(sas_univariate_options)),
    names(sasonr:::proc_option_types$univariate)
  )
  o <- sas_univariate_options(noprint = TRUE, pctldef = 3)
  expect_s3_class(o, "sasonr_proc_options")
  expect_identical(unclass(o)[c("noprint", "pctldef")], list(noprint = TRUE, pctldef = 3))
  expect_output(print(o), "PROC UNIVARIATE options")
  expect_error(sas_univariate_options(normal = TRUE))
  expect_error(sas_univariate_options(noprint = "yes"), "TRUE or FALSE")
  expect_error(sas_univariate_options(pctldef = "4"), "one number")
  # the option parser checks the values
  expect_error(
    sas_proc_univariate(uf_trial, options = sas_univariate_options(pctldef = 7), var = sbp),
    "PCTLDEF"
  )
  expect_error(sas_proc_univariate(uf_trial, options = list(vardef = "x"), var = sbp), "VARDEF")
  # a list is checked by the same rules
  expect_error(
    sas_proc_univariate(uf_trial, options = list(normal = TRUE), var = sbp),
    "Unknown option of PROC UNIVARIATE"
  )
  expect_error(
    sas_proc_univariate(uf_trial, options = sas_means_options(nway = TRUE), var = sbp),
    "sas_univariate_options"
  )
  a <- uf_trial |>
    sas_proc_univariate(
      options = list(noprint = TRUE),
      var = sbp,
      output = sas_univariate_output(out = "o", mean = m)
    )
  b <- uf_trial |>
    sas_proc_univariate(
      options = sas_univariate_options(noprint = TRUE),
      var = sbp,
      output = sas_univariate_output(out = "o", mean = m)
    )
  expect_identical(a@out$o, b@out$o)
})

test_that("errors name the arguments of sas_proc_univariate(); unimplemented parts fail loud", {
  expect_error(
    sas_proc_univariate(uf_trial, noprint = TRUE, var = sbp),
    "`noprint` is an option of the PROC statement"
  )
  expect_error(
    sas_proc_univariate(uf_trial, histogram = sbp),
    "Unknown argument of `sas_proc_univariate\\(\\)`: `histogram`"
  )
  expect_error(sas_proc_univariate("vit", var = sbp), "must be a data frame")
  expect_error(sas_proc_univariate(uf_trial, var = sbp, where = "week > 0"), "plain string")
  expect_error(sas_proc_univariate(uf_trial, var = sbp, .settings = list()), class = "sasonr_error")
  s <- sas_session(work = list(vit = uf_trial))
  expect_error(
    sas_proc_step(s, sas_proc_univariate(data = uf_trial, var = sbp)),
    "names a data set of the session"
  )
  expect_error(
    sas_proc_step(s, sas_proc_univariate(data = "vit", stats = c(n), var = sbp)),
    "Unknown argument of `sas_proc_univariate\\(\\)`: `stats`"
  )
  expect_error(
    sas_proc_step(s, sas_proc_univariate(data = "vit", var = sbp, .settings = sas_settings())),
    "given by `sas_proc_step\\(\\)`"
  )
  # printed output with BY, an unimplemented statistic
  expect_error(sas_proc_univariate(uf_trial, by = arm, var = sbp), class = "sasonr_unsupported")
  expect_error(
    sas_proc_univariate(
      uf_trial,
      options = list(noprint = TRUE),
      var = sbp,
      output = "out=o gini=g"
    ),
    class = "sasonr_unsupported"
  )
})

test_that("the result: tables, listing width, log, glance, call", {
  r <- uf_trial |> sas_proc_univariate(var = c(sbp, dbp), .settings = sas_settings(linesize = 80))
  expect_identical(
    r$call,
    quote(sas_proc_univariate(
      data = uf_trial,
      var = c(sbp, dbp),
      .settings = sas_settings(linesize = 80)
    ))
  )
  expect_length(r$tables, 2L)
  expect_true(all(nchar(sas_ods_listing(r)) <= 80L))
  expect_s3_class(sas_log(r), "sasonr_log")
  withr::local_options(sasonr.print = "listing")
  expect_identical(capture.output(print(r)), format(r))
  skip_if_not_installed("generics")
  g <- generics::glance(r)
  expect_identical(g$procedure, "UNIVARIATE")
  expect_identical(c(g$obs_read, g$obs_used, g$tables), c(8L, 8L, 2L))
})

test_that("the registry entry of PROC UNIVARIATE and its translation", {
  expect_true(sasonr:::proc_has_form("univariate"))
  expect_true(is.function(sasonr:::proc_form_entry("univariate")$step_spec))
  expect_identical(sasonr:::proc_api_spec$univariate$options_fn, "sas_univariate_options")
  expect_identical(sasonr:::proc_form_ds("univariate"), list(input = "data", output = character()))
  st <- sas_session(work = list(t = data.frame(x = c(1, 2))))
  step <- sas_parse("proc univariate data=t noprint; var x; output out=o mean=m; run;")$steps[[1]]
  tr <- sasonr:::translate_proc(step, st$meta, NULL)
  expect_true(tr$merge)
  expect_identical(tr$outputs, "o")
  expect_identical(tr$reasons, "PROC UNIVARIATE")
  expect_match(sasonr:::step_lay_out(tr)$code, "\\.r <- sas_rt_proc\\(\\s*\"univariate\"")
  expect_false(grepl("sas_rt_store", sasonr:::step_lay_out(tr)$code, fixed = TRUE))
  expect_identical(tr$meta$o@names, "m")
})

test_that("the HTML view of the printed UNIVARIATE tables fails loud (no HTML view yet)", {
  res <- uf_trial |> sas_proc_univariate(var = sbp)
  expect_error(sas_ods_html(res), class = "sasonr_unsupported")
})

test_that("options = NULL is the default, as in sas_proc_means()", {
  expect_null(formals(sas_proc_univariate)$options)
})
