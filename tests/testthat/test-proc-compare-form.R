# The two forms of PROC COMPARE (spec 12 step 4): the procedure on two data
# frames and the step in a session.

cf_prog <- paste0(
  "data base;\n  length grp $ 4;\n  input id grp $ a b;\n  label a = 'Value A';\n  datalines;\n",
  "1 x 10 100\n2 x 20 200\n3 y 30 300\n4 y 40 400\n;\nrun;\n",
  "data comp;\n  length grp $ 4;\n  input id grp $ a b;\n  label a = 'Value A';\n  datalines;\n",
  "1 x 10 100\n2 x 20 205\n3 y 30 300\n4 y 40 410\n;\nrun;\n"
)

cf_session <- function() {
  s <- sas_session()
  invisible(sas_run(cf_prog, session = s))
  s
}

cf_snapshot <- function(s, member) {
  sasonr:::meta_to_columns(tibble::as_tibble(get(member, envir = s$work)), s$meta[[member]])
}

# The listing without the creation times of the Data Set Summary (they are
# the time of the run).
cf_lst <- function(x) {
  gsub("[0-9]{2}[A-Z]{3}[0-9]{2}:[0-9]{2}:[0-9]{2}:[0-9]{2}", "<dt>", as.character(x))
}

cf_auto <- c("syslast", "syserr", "sysinfo")

# The step form of `text` (its source `src`) and the same step of a program
# give the same session.
cf_expect_same_step <- function(call_fn, text, pre = "") {
  n_pre <- length(strsplit(paste0(cf_prog, pre), "\n")[[1]])
  s1 <- cf_session()
  if (nzchar(pre)) {
    invisible(sas_run(pre, session = s1))
  }
  call_fn(s1, sas_src((n_pre + 1L):(n_pre + length(strsplit(text, "\n")[[1]])), text))
  s2 <- cf_session()
  invisible(sas_run(paste0(cf_prog, pre, text), session = s2))
  expect_identical(sas_work(s1, trim = FALSE), sas_work(s2, trim = FALSE))
  expect_identical(sas_meta(s1), sas_meta(s2))
  expect_identical(cf_lst(sas_ods_listing(s1)), cf_lst(sas_ods_listing(s2)))
  n <- length(sas_log(s1, echo = FALSE))
  expect_identical(
    as.character(sas_log(s1, echo = FALSE)),
    tail(as.character(sas_log(s2, echo = FALSE)), n)
  )
  expect_identical(
    sas_macro_vars(s1, "automatic")[cf_auto],
    sas_macro_vars(s2, "automatic")[cf_auto]
  )
  invisible(list(s1 = s1, s2 = s2))
}

cf_step_text <- "proc compare base=base compare=comp out=diffs outnoequal outbase outcomp outdif;\n  id id;\nrun;"

test_that("the step's products equal the program's and the procedure's result merged into the session", {
  called <- 0L
  orig <- sasonr:::proc_form_of_step
  local_mocked_bindings(proc_form_of_step = function(...) {
    called <<- called + 1L
    orig(...)
  })
  ss <- cf_expect_same_step(
    function(s, src) {
      s |>
        sas_proc_step(
          sas_proc_compare(
            base = "base",
            compare = "comp",
            out = "diffs",
            options = sas_compare_options(
              outnoequal = TRUE,
              outbase = TRUE,
              outcomp = TRUE,
              outdif = TRUE
            ),
            id = id
          ),
          .sas_src = src
        )
    },
    cf_step_text
  )
  expect_identical(called, 1L)
  s1 <- ss$s1
  expect_identical(sas_macro_vars(s1, "automatic")$sysinfo, "4096")
  # the procedure on the snapshots of WORK.BASE and WORK.COMP, with the settings of the session
  s0 <- cf_session()
  base <- cf_snapshot(s0, "base")
  comp <- cf_snapshot(s0, "comp")
  res <- base |>
    sas_proc_compare(
      compare = comp,
      out = "diffs",
      id = id,
      options = sas_compare_options(
        outnoequal = TRUE,
        outbase = TRUE,
        outcomp = TRUE,
        outdif = TRUE
      ),
      .settings = sas_settings(s0)
    )
  expect_identical(res$macro$sysinfo$value, "4096")
  expect_identical(res$obs, list(read = 4L, used = 4L, excluded = 0L))
  work <- new.env()
  expect_identical(
    lapply(sasonr:::sas_rt_store(work, res$out), meta_list),
    list(diffs = sas_meta(s1)$diffs)
  )
  expect_identical(get("diffs", envir = work), get("diffs", envir = s1$work))
  expect_identical(
    cf_lst(sas_ods_listing(res)),
    cf_lst(sas_ods_listing(s1))[seq_along(sas_ods_listing(res))]
  )
  expect_identical(
    vapply(res$tables, attr, "", "name"),
    c("CompareDatasets", "CompareSummary", "CompareDifferences")
  )
  # the merge of the result into the session before the step gives the step's session
  step <- sas_parse(cf_step_text)$steps[[1]]
  m <- sasonr:::proc_merge_session(s0, res, step)
  expect_identical(get("diffs", envir = s0$work), get("diffs", envir = s1$work))
  expect_identical(sas_macro_vars(s0, "automatic")$sysinfo, "4096")
  expect_identical(m$tables, res$tables)
  d <- res@out$diffs
  expect_named(d, c("_TYPE_", "_OBS_", "id", "grp", "a", "b"))
  expect_identical(as.vector(d$`_TYPE_`), rep(c("BASE", "COMPARE", "DIF"), 2L))
  expect_identical(attr(d$`_TYPE_`, "label"), "Type of Observation")
})

test_that("equal data sets: SYSINFO 0 in the three forms", {
  ss <- cf_expect_same_step(
    function(s, src) {
      s |>
        sas_proc_step(
          sas_proc_compare(
            base = "base",
            compare = "base",
            options = sas_compare_options(brief = TRUE)
          ),
          .sas_src = src
        )
    },
    "proc compare base=base compare=base brief;\nrun;"
  )
  expect_identical(sas_macro_vars(ss$s1, "automatic")$sysinfo, "0")
  base <- cf_snapshot(cf_session(), "base")
  res <- base |> sas_proc_compare(compare = base, options = list(brief = TRUE))
  expect_identical(res$macro$sysinfo$value, "0")
  expect_true(any(grepl(
    "NOTE: No unequal values were found. All values compared are exactly equal.",
    sas_ods_listing(res),
    fixed = TRUE
  )))
})

test_that("PROC SORT then COMPARE with ID and BY: the sorted COMPARE= data set in the step form", {
  pre <- "proc sort data=comp out=csrt; by grp id; run;\nproc sort data=base out=bsrt; by grp id; run;\n"
  cf_expect_same_step(
    function(s, src) {
      s |>
        sas_proc_step(
          sas_proc_compare(base = "bsrt", compare = "csrt", by = grp, id = id),
          .sas_src = src
        )
    },
    "proc compare base=bsrt compare=csrt;\n  by grp;\n  id id;\nrun;",
    pre
  )
  cf_expect_same_step(
    function(s, src) {
      s |> sas_proc_step(sas_proc_compare(base = "base", compare = "csrt", id = id), .sas_src = src)
    },
    "proc compare base=base compare=csrt;\n  id id;\nrun;",
    pre
  )
  # the sort information stays in the session
  s <- cf_session()
  invisible(sas_run(pre, session = s))
  s |> sas_proc_step(sas_proc_compare(base = "bsrt", compare = "csrt", id = id))
  expect_false(is.null(sas_meta(s)$csrt$sortedby))
})

test_that("VAR and WITH, data set options on BASE=: the step equals the program", {
  cf_expect_same_step(
    function(s, src) {
      s |>
        sas_proc_step(
          sas_proc_compare(base = "base", compare = "comp", id = id, var = b, with = b),
          .sas_src = src
        )
    },
    "proc compare base=base compare=comp;\n  id id;\n  var b;\n  with b;\nrun;"
  )
  ss <- cf_expect_same_step(
    function(s, src) {
      s |>
        sas_proc_step(
          sas_proc_compare(
            base = sas_dataset("base", keep = c(id, grp, a)),
            compare = "comp",
            id = id
          ),
          .sas_src = src
        )
    },
    "proc compare base=base(keep=id grp a) compare=comp;\n  id id;\nrun;"
  )
  # B only in COMPARE=
  expect_identical(sas_macro_vars(ss$s1, "automatic")$sysinfo, "2048")
  # the read NOTEs of both data sets
  withr::local_options(sasonr.step_notes = TRUE)
  s <- cf_session()
  s |>
    sas_proc_step(sas_proc_compare(
      base = sas_dataset("base", where = sas_expr("id < 9")),
      compare = "comp",
      id = id
    ))
  lg <- as.character(sas_log(s, echo = FALSE))
  expect_true("NOTE: There were 4 observations read from the data set WORK.BASE." %in% lg)
  expect_true("NOTE: There were 4 observations read from the data set WORK.COMP." %in% lg)
  # a WHERE statement is not an argument of PROC COMPARE (the program fails loud on it too)
  s0 <- cf_session()
  expect_error(
    cf_snapshot(s0, "base") |>
      sas_proc_compare(compare = cf_snapshot(s0, "comp"), where = sas_expr("id < 4")),
    "Unknown argument of `sas_proc_compare\\(\\)`: `where`"
  )
  expect_error(
    sas_run(paste0(cf_prog, "proc compare base=base compare=comp; where id < 4; run;")),
    class = "sasonr_unsupported"
  )
})

test_that("the round trip of a parsed PROC COMPARE step: sas_proc_step() with the options constructor", {
  step <- sas_parse(
    "proc compare base=a compare=b out=d outstats=st method=absolute criterion=0.01 maxprint=5 listall; id x; var y; run;"
  )$steps[[1]]
  call <- sasonr:::proc_call_of_ir(step)
  expect_identical(call[[1]], as.name("sas_proc_step"))
  inner <- rlang::call_args(call)[[2]]
  expect_identical(inner[[1]], as.name("sas_proc_compare"))
  expect_identical(
    rlang::call_args(inner)[c("base", "compare", "out", "outstats")],
    list(base = "a", compare = "b", out = "d", outstats = "st")
  )
  expect_identical(
    inner$options,
    quote(sas_compare_options(method = "absolute", criterion = 0.01, maxprint = 5, listall = TRUE))
  )
  ir <- sasonr:::proc_ir_of_call(call, 1L)
  expect_identical(ir$options, step$options)
  expect_identical(length(ir$stmts), length(step$stmts))
  # the script of a program runs it
  prog <- paste0(
    cf_prog,
    "title 'Check';\nproc compare base=base compare=comp out=d outall; id id; run;\n"
  )
  env <- new.env(parent = globalenv())
  suppressMessages(eval(parse(text = as.character(sas_script(sas_translate(prog)))), env))
  r <- sas_run(prog)
  expect_identical(cf_lst(sas_ods_listing(env$s)), cf_lst(r$listing))
  expect_identical(sas_work(env$s)$d, r$work$d)
  expect_identical(sas_macro_vars(env$s, "automatic")$sysinfo, "4096")
})

test_that("OUTSTATS=: strict mode refuses it in both forms; without strict the forms agree", {
  s0 <- cf_session()
  base <- cf_snapshot(s0, "base")
  comp <- cf_snapshot(s0, "comp")
  withr::with_options(list(sasonr.strict = TRUE), {
    expect_error(
      base |> sas_proc_compare(compare = comp, outstats = "st"),
      class = "sasonr_unsupported"
    )
    expect_error(
      sas_proc_step(
        cf_session(),
        sas_proc_compare(base = "base", compare = "comp", outstats = "st")
      ),
      class = "sasonr_unsupported"
    )
  })
  withr::local_options(sasonr.strict = FALSE)
  ss <- cf_expect_same_step(
    function(s, src) {
      s |>
        sas_proc_step(
          sas_proc_compare(
            base = "base",
            compare = "comp",
            outstats = "st",
            var = c(a, b),
            options = sas_compare_options(noprint = TRUE)
          ),
          .sas_src = src
        )
    },
    "proc compare base=base compare=comp outstats=st noprint;\n  var a b;\nrun;"
  )
  res <- base |>
    sas_proc_compare(
      compare = comp,
      outstats = "st",
      var = c(a, b),
      options = sas_compare_options(noprint = TRUE)
    )
  expect_length(sas_ods_listing(res), 0L)
  work <- new.env()
  sasonr:::sas_rt_store(work, res$out)
  expect_identical(get("st", envir = work), get("st", envir = ss$s1$work))
})

test_that("the translated code of a PROC COMPARE step reads both data sets and computes; the step merges", {
  st <- sas_session(work = list(a = data.frame(x = c(1, 2)), b = data.frame(x = c(1, 3))))
  tr <- sasonr:::translate_proc(
    sas_parse("proc compare base=a compare=b out=o; run;")$steps[[1]],
    st$meta,
    NULL
  )
  expect_true(tr$merge)
  expect_match(sasonr:::step_lay_out(tr)$code, ".in <- list(compare = ", fixed = TRUE)
  expect_match(sasonr:::step_lay_out(tr)$code, "\\.r <- sas_rt_proc\\(\\s*\"compare\",\\s*\\.df,")
  expect_false(grepl(
    "sas_rt_store|sas_rt_titles_once|sas_rt_compare_input|\\.lst <-|\\.ods <-",
    sasonr:::step_lay_out(tr)$code
  ))
  expect_identical(tr$outputs, "o")
  expect_identical(tr$reasons, "PROC COMPARE")
})

test_that("titles come from the settings; the step writes the session's once", {
  base <- cf_snapshot(cf_session(), "base")
  comp <- cf_snapshot(cf_session(), "comp")
  plain <- base |> sas_proc_compare(compare = comp, id = id)
  titled <- base |>
    sas_proc_compare(compare = comp, id = id, .settings = sas_settings(titles = c("Table 1", "QC")))
  expect_identical(
    cf_lst(sas_ods_listing(titled)),
    c("Table 1", "QC", "", cf_lst(sas_ods_listing(plain)))
  )
  s <- cf_session()
  invisible(sas_run("title 'Table 1';", session = s))
  s |> sas_proc_step(sas_proc_compare(base = "base", compare = "comp", id = id))
  expect_identical(sum(sas_ods_listing(s) == "Table 1"), 1L)
  expect_identical(sas_ods_listing(s)[1:2], c("Table 1", ""))
})

test_that("the ODS tables of PROC COMPARE have no HTML view: sas_ods_html() fails loud; printing shows the listing", {
  base <- cf_snapshot(cf_session(), "base")
  res <- base |> sas_proc_compare(compare = cf_snapshot(cf_session(), "comp"), id = id)
  expect_error(sas_ods_html(res), class = "sasonr_unsupported")
  expect_error(sas_ods_html(res@ods), class = "sasonr_unsupported")
  r <- sas_run(paste0(cf_prog, "proc compare base=base compare=comp; id id; run;"))
  expect_error(sas_ods_html(r), class = "sasonr_unsupported")
  withr::local_options(sasonr.print = "html")
  out <- capture.output(print(res))
  expect_true(any(grepl("The COMPARE Procedure", out, fixed = TRUE)))
})

test_that("sas_compare_options() has the options of the PROC COMPARE option parser; errors name the procedure's arguments", {
  expect_identical(names(formals(sas_compare_options)), names(sasonr:::proc_option_types$compare))
  o <- sas_compare_options(method = "relative", criterion = 0.001, brief = TRUE, noprint = FALSE)
  expect_s3_class(o, "sasonr_proc_options")
  expect_identical(
    unclass(o)[c("method", "criterion", "brief")],
    list(method = "relative", criterion = 0.001, brief = TRUE)
  )
  expect_error(sas_compare_options(brief = "yes"), "TRUE or FALSE")
  expect_error(sas_compare_options(allstats = TRUE))
  base <- cf_snapshot(cf_session(), "base")
  comp <- cf_snapshot(cf_session(), "comp")
  a <- base |>
    sas_proc_compare(compare = comp, id = id, options = list(method = "absolute", criterion = 6))
  b <- base |>
    sas_proc_compare(
      compare = comp,
      id = id,
      options = sas_compare_options(method = "absolute", criterion = 6)
    )
  expect_identical(cf_lst(sas_ods_listing(a)), cf_lst(sas_ods_listing(b)))
  expect_identical(a$macro$sysinfo$value, "4096")
  expect_error(
    sas_proc_compare(base, compare = comp, options = list(allstats = TRUE)),
    "Unknown option of PROC COMPARE"
  )
  expect_error(
    sas_proc_compare(base, compare = comp, options = sas_means_options(nway = TRUE)),
    "sas_compare_options"
  )
  expect_error(
    sas_proc_compare(base, compare = comp, options = list(method = "sideways")),
    class = "sasonr_error"
  )
  expect_error(
    sas_proc_compare(base, compare = comp, brief = TRUE),
    "`brief` is an option of the PROC statement"
  )
  expect_error(
    sas_proc_compare(base, compare = comp, stats = c(n)),
    "Unknown argument of `sas_proc_compare\\(\\)`: `stats`"
  )
  expect_error(
    sas_proc_compare(base, compare = comp, x = 1),
    "Unknown argument of `sas_proc_compare\\(\\)`: `x`"
  )
  expect_error(sas_proc_compare("base", compare = comp), "must be a data frame")
  expect_error(sas_proc_compare(base, compare = "comp"), "must be a data frame")
  expect_error(sas_proc_compare(base, compare = comp, out = comp), "names an output data set")
  # without COMPARE=: not implemented, fails loud in both forms, as in a program
  expect_error(sas_proc_compare(base), "without BASE= or COMPARE=", class = "sasonr_unsupported")
  s <- cf_session()
  expect_error(
    sas_proc_step(s, sas_proc_compare(base = "base")),
    "without BASE= or COMPARE=",
    class = "sasonr_unsupported"
  )
  expect_error(
    sas_proc_step(s, sas_proc_compare(base = base, compare = "comp")),
    "names a data set of the session"
  )
  expect_error(
    sas_proc_step(s, sas_proc_compare(base = "base", compare = "comp", stats = c(n))),
    "Unknown argument of `sas_proc_compare\\(\\)`: `stats`"
  )
  expect_error(
    sas_proc_step(s, sas_proc_compare(base = "base", compare = "comp", .settings = sas_settings())),
    "given by `sas_proc_step\\(\\)`"
  )
  # data set options on COMPARE= are implemented in both forms: with
  # COMPARE=comp(where=(id=1)) against a 2-row BASE= there is one observation
  # in common, one only in BASE=, and the rest are equal
  res_keep <- sas_proc_step(
    s,
    sas_proc_compare(base = "base", compare = sas_dataset("comp", where = sas_expr("id = 1")))
  )
  lst <- cf_lst(sas_ods_listing(res_keep))
  expect_true("Number of Observations in Common: 1." %in% lst)
  expect_true("Number of Observations in WORK.BASE but not in WORK.COMP: 3." %in% lst)
  expect_true("Total Number of Observations Read from WORK.COMP: 1." %in% lst)
  expect_true(
    "NOTE: No unequal values were found. All values compared are exactly equal." %in% lst
  )
  # the BASE= data set as COMPARE= after its data set options
  res_self <- sas_proc_step(
    s,
    sas_proc_compare(
      base = sas_dataset("base", where = sas_expr("id > 1")),
      compare = sas_dataset("base", where = sas_expr("id > 1"))
    )
  )
  lst2 <- cf_lst(sas_ods_listing(res_self))
  expect_true("Number of Observations in Common: 3." %in% lst2)
})

test_that("the procedure form names the data sets after the data frames' variables", {
  base <- cf_snapshot(cf_session(), "base")
  comp <- cf_snapshot(cf_session(), "comp")
  res <- sas_proc_compare(base, compare = comp)
  expect_true("Comparison of WORK.BASE with WORK.COMP" %in% sas_ods_listing(res))
  res2 <- sas_proc_compare(base[1:2, ], compare = comp[1:2, ])
  expect_true("Comparison of WORK.BASE with WORK.COMPARE" %in% sas_ods_listing(res2))
  skip_if_not_installed("generics")
  g <- generics::glance(res)
  expect_identical(g$procedure, "COMPARE")
  expect_identical(g$output_data_sets, 0L)
})

test_that("OUTSTATS= with a character variable fails loud (no defined result yet)", {
  withr::local_options(sasonr.strict = FALSE)
  b <- data.frame(id = c(1, 2), x = c(1, 2), c = c("a", "b"))
  k <- data.frame(id = c(1, 2), x = c(1, 3), c = c("a", "c"))
  expect_error(
    sas_proc_compare(b, compare = k, id = id, outstats = "st"),
    class = "sasonr_unsupported"
  )
})

test_that("COMPARE= that names the BASE= data set is read on its own; the read NOTEs come once, BASE= first", {
  withr::local_options(sasonr.step_notes = TRUE)
  ss <- cf_expect_same_step(
    function(s, src) {
      s |>
        sas_proc_step(
          sas_proc_compare(
            base = sas_dataset("base", where = sas_expr("id < 3")),
            compare = "base",
            id = id
          ),
          .sas_src = src
        )
    },
    "proc compare base=base(where=(id < 3)) compare=base;\n  id id;\nrun;"
  )
  for (s in ss) {
    reads <- grep("observations read", as.character(sas_log(s, echo = FALSE)), value = TRUE)
    expect_identical(
      tail(reads, 2L),
      c(
        "NOTE: There were 2 observations read from the data set WORK.BASE.",
        "NOTE: There were 4 observations read from the data set WORK.BASE."
      )
    )
  }
  # two data sets: BASE= then COMPARE=, once each
  ss <- cf_expect_same_step(
    function(s, src) {
      s |> sas_proc_step(sas_proc_compare(base = "base", compare = "comp", id = id), .sas_src = src)
    },
    "proc compare base=base compare=comp;\n  id id;\nrun;"
  )
  for (s in ss) {
    reads <- grep("observations read", as.character(sas_log(s, echo = FALSE)), value = TRUE)
    expect_identical(
      tail(reads, 2L),
      c(
        "NOTE: There were 4 observations read from the data set WORK.BASE.",
        "NOTE: There were 4 observations read from the data set WORK.COMP."
      )
    )
    expect_identical(sum(grepl("data set WORK.COMP.", reads, fixed = TRUE)), 1L)
  }
  # data set options that change the variables of BASE= when COMPARE= is the same data set
  s <- cf_session()
  expect_error(
    s |>
      sas_proc_step(sas_proc_compare(
        base = sas_dataset("base", keep = c(id, a)),
        compare = "base",
        id = id
      )),
    class = "sasonr_unsupported"
  )
})
