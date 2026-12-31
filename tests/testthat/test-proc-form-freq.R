# The two forms of PROC FREQ (spec 12 step 4): the procedure on a data frame
# and the step in a session.

ff_prog <- paste0(
  "data ae;\n  length arm $ 4;\n  input subj $ arm $ sev $ wt;\n  label sev = 'Severity';\n  datalines;\n",
  "S01 A MILD 1\nS02 A MILD 2\nS03 A SEVERE 1\nS04 B MILD 3\nS05 B MODERATE 1\nS06 B SEVERE 2\nS07 B SEVERE 1\n;\nrun;\n"
)

ff_session <- function() {
  s <- sas_session()
  invisible(sas_run(ff_prog, session = s))
  s
}

ff_snapshot <- function(s, member) {
  sasonr:::meta_to_columns(tibble::as_tibble(get(member, envir = s$work)), s$meta[[member]])
}

# The step form of `text` (its source `src`) and the same step of a program
# give the same session.
ff_expect_same_step <- function(call_fn, text) {
  s1 <- ff_session()
  call_fn(s1, sas_src(15:(14L + length(strsplit(text, "\n")[[1]])), text))
  s2 <- ff_session()
  invisible(sas_run(paste0(ff_prog, text), session = s2))
  expect_identical(sas_work(s1, trim = FALSE), sas_work(s2, trim = FALSE))
  expect_identical(sas_meta(s1), sas_meta(s2))
  expect_identical(sas_ods_listing(s1), sas_ods_listing(s2))
  n <- length(sas_log(s1, echo = FALSE))
  expect_identical(
    as.character(sas_log(s1, echo = FALSE)),
    tail(as.character(sas_log(s2, echo = FALSE)), n)
  )
  expect_identical(
    sas_macro_vars(s1, "automatic")[c("syslast", "syserr")],
    sas_macro_vars(s2, "automatic")[c("syslast", "syserr")]
  )
  invisible(list(s1 = s1, s2 = s2))
}

ff_step_text <- paste0(
  "proc freq data=ae(where=(subj ne 'S07')) order=freq;\n  tables arm*sev / chisq out=counts;\n",
  "  weight wt;\nrun;"
)

test_that("the step's products equal the program's and the procedure's result merged into the session", {
  called <- 0L
  orig <- sasonr:::proc_form_of_step
  local_mocked_bindings(proc_form_of_step = function(...) {
    called <<- called + 1L
    orig(...)
  })
  ss <- ff_expect_same_step(
    function(s, src) {
      s |>
        sas_proc_step(
          sas_proc_freq(
            data = sas_dataset("ae", where = sas_expr("subj ne 'S07'")),
            options = sas_freq_options(order = "freq"),
            tables = sas_freq_tables("arm*sev / chisq out=counts"),
            weight = wt
          ),
          .sas_src = src
        )
    },
    ff_step_text
  )
  expect_identical(called, 1L)
  s1 <- ss$s1
  # the procedure on the snapshot of WORK.AE, with the settings of the session
  s0 <- ff_session()
  ae <- ff_snapshot(s0, "ae")
  res <- ae |>
    sas_proc_freq(
      options = sas_freq_options(order = "freq"),
      tables = sas_freq_tables("arm*sev / chisq out=counts"),
      weight = wt,
      where = sas_expr("subj ne 'S07'"),
      .settings = sas_settings(s0)
    )
  expect_identical(res$obs, list(read = 7L, used = 6L, excluded = 1L))
  work <- new.env()
  expect_identical(
    sasonr:::sas_rt_store(work, res$out),
    list(counts = sas_meta(s1)$counts)
  )
  expect_identical(get("counts", envir = work), get("counts", envir = s1$work))
  expect_identical(sas_ods_listing(res), sas_ods_listing(s1)[seq_along(sas_ods_listing(res))])
  # (the ChiSq table at full precision is outside the strict registry)
  expect_error(res@ods@output, class = "sasonr_strict_error")
  withr::with_options(
    list(sasonr.strict = FALSE),
    suppressWarnings(
      expect_identical(
        vapply(res$tables, function(tb) sasonr.ods::ods_table_get(tb, "name"), ""),
        c("CrossTabFreqs", "ChiSq")
      )
    )
  )
  # the merge of the result into the session before the step gives the step's session
  step <- sas_parse(ff_step_text)$steps[[1]]
  m <- sasonr:::proc_merge_session(s0, res, step)
  expect_identical(get("counts", envir = s0$work), get("counts", envir = s1$work))
  expect_identical(m$tables, res$tables)
  co <- res@out$counts
  expect_named(co, c("arm", "sev", "COUNT", "PERCENT"))
  expect_identical(attr(co$sev, "label"), "Severity")
})

test_that("BY groups, WHERE, OUT= and the OUTPUT statement: the step equals the program", {
  # (OUTPUT statement statistics are not in the strict registry)
  withr::local_options(sasonr.strict = FALSE)
  text <- paste0(
    "proc sort data=ae out=srt; by arm; run;\n",
    "proc freq data=srt noprint;\n  by arm;\n  where wt > 0;\n  tables sev / out=o1;\n  output out=o2 n;\nrun;"
  )
  s1 <- ff_session()
  invisible(sas_run("proc sort data=ae out=srt; by arm; run;", session = s1))
  s1 |>
    sas_proc_step(sas_proc_freq(
      data = "srt",
      options = sas_freq_options(noprint = TRUE),
      by = arm,
      where = sas_expr("wt > 0"),
      tables = sas_freq_tables("sev / out=o1"),
      output = "out=o2 n"
    ))
  s2 <- ff_session()
  invisible(sas_run(text, session = s2))
  expect_identical(sas_work(s1, trim = FALSE), sas_work(s2, trim = FALSE))
  expect_identical(sas_meta(s1), sas_meta(s2))
  expect_identical(
    sas_macro_vars(s1, "automatic")[c("syslast", "syserr")],
    sas_macro_vars(s2, "automatic")[c("syslast", "syserr")]
  )
  # the procedure: the same data sets, one table per BY group
  srt <- sas_work(s2)$srt
  res <- srt |> sas_proc_freq(by = arm, tables = sas_freq_tables("sev"))
  expect_identical(
    vapply(res$tables, function(tb) sasonr.ods::ods_table_get(tb, "by")$values$arm, ""),
    c("A", "B")
  )
  # the ODS OUTPUT data set of the OneWayFreqs table, the BY variable first
  tb <- tibble::as_tibble(res)
  expect_identical(
    nrow(tb),
    sum(vapply(res$tables, function(t) nrow(sasonr.ods::ods_table_data(t)), 0L))
  )
  expect_identical(names(tb)[1:3], c("arm", "Table", "F_sev"))
  skip_if_not_installed("generics")
  expect_identical(generics::glance(res)$by_groups, 2L)
  expect_identical(generics::glance(res)$procedure, "FREQ")
})

test_that("a printed BY step equals the program", {
  text <- "proc freq data=srt;\n  by arm;\n  tables sev subj*sev;\nrun;"
  s1 <- ff_session()
  invisible(sas_run("proc sort data=ae out=srt; by arm; run;", session = s1))
  s1 |>
    sas_proc_step(
      sas_proc_freq(data = "srt", by = arm, tables = sas_freq_tables("sev subj*sev")),
      .sas_src = sas_src(18:21, text)
    )
  s2 <- ff_session()
  invisible(sas_run(paste0("proc sort data=ae out=srt; by arm; run;\n", text), session = s2))
  expect_identical(sas_ods_listing(s1), sas_ods_listing(s2))
  n <- length(sas_log(s1, echo = FALSE))
  expect_identical(
    as.character(sas_log(s1, echo = FALSE)),
    tail(as.character(sas_log(s2, echo = FALSE)), n)
  )
})

test_that("the round trip of a parsed PROC FREQ step: sas_proc_step() with the options constructor", {
  step <- sas_parse(
    "proc freq data=t order=formatted nlevels; tables a*b / out=o; weight w; by x; exact fisher; run;"
  )$steps[[1]]
  call <- sasonr:::proc_call_of_ir(step)
  expect_identical(call[[1]], as.name("sas_proc_step"))
  inner <- rlang::call_args(call)[[2]]
  expect_identical(inner[[1]], as.name("sas_proc_freq"))
  expect_identical(inner$options, quote(sas_freq_options(order = "formatted", nlevels = TRUE)))
  expect_identical(inner$tables, quote(sas_freq_tables("a*b / out=o")))
  expect_identical(inner$exact, quote(sas_freq_exact(fisher)))
  # the call gives the same step
  ir <- sasonr:::proc_ir_of_call(call, 1L)
  expect_identical(ir$options, step$options)
  expect_identical(length(ir$stmts), length(step$stmts))
  # the script of a program runs it
  prog <- paste0(ff_prog, "proc freq data=ae order=freq; tables arm*sev / out=c2; weight wt; run;")
  env <- new.env(parent = globalenv())
  suppressMessages(eval(parse(text = as.character(sas_script(sas_translate(prog)))), env))
  r <- sas_run(prog)
  expect_identical(sas_ods_listing(env$s), r$listing)
  expect_identical(sas_work(env$s)$c2, r$work$c2)
})

test_that("the translated code of a PROC FREQ step reads and computes; the step merges", {
  # (OUTPUT statement statistics are not in the strict registry)
  withr::local_options(sasonr.strict = FALSE)
  st <- sas_session(work = list(t = data.frame(a = c("x", "y"))))
  tr <- sasonr:::translate_proc(
    sas_parse("proc freq data=t; tables a / out=o; output out=o2 n; run;")$steps[[1]],
    st$meta,
    NULL
  )
  expect_true(tr$merge)
  expect_match(sasonr:::step_lay_out(tr)$code, "\\.r <- sas_rt_proc\\(\\s*\"freq\"")
  expect_false(grepl(
    "sas_rt_store|sas_rt_titles_once|\\.lst <-|\\.ods <-",
    sasonr:::step_lay_out(tr)$code
  ))
  expect_identical(tr$outputs, c("o", "o2"))
  expect_identical(tr$reasons, "PROC FREQ")
})

test_that("titles come from the settings; the step writes the session's once", {
  plain <- ff_snapshot(ff_session(), "ae") |> sas_proc_freq(tables = sas_freq_tables("sev"))
  titled <- ff_snapshot(ff_session(), "ae") |>
    sas_proc_freq(
      tables = sas_freq_tables("sev"),
      .settings = sas_settings(titles = c("Table 1", "AEs"))
    )
  expect_identical(sas_ods_listing(titled), c("Table 1", "AEs", "", sas_ods_listing(plain)))
  s <- ff_session()
  invisible(sas_run("title 'Table 1';", session = s))
  s |> sas_proc_step(sas_proc_freq(data = "ae", tables = sas_freq_tables("sev")))
  expect_identical(sum(sas_ods_listing(s) == "Table 1"), 1L)
  expect_identical(sas_ods_listing(s)[1:2], c("Table 1", ""))
  s2 <- ff_session()
  invisible(sas_run("title 'Table 1';\nproc freq data=ae; tables sev; run;", session = s2))
  expect_identical(sas_ods_listing(s), sas_ods_listing(s2))
})

test_that("sas_freq_options() has the options of the PROC FREQ option parser; errors name the procedure's arguments", {
  expect_identical(names(formals(sas_freq_options)), names(sasonr:::proc_option_types$freq))
  o <- sas_freq_options(order = "freq", nlevels = TRUE, noprint = FALSE)
  expect_s3_class(o, "sasonr_proc_options")
  expect_identical(unclass(o)[c("order", "nlevels")], list(order = "freq", nlevels = TRUE))
  expect_error(sas_freq_options(nlevels = "yes"), "TRUE or FALSE")
  expect_error(sas_freq_options(frobnicate = TRUE))
  d <- data.frame(g = c("a", "b", "b"))
  a <- d |> sas_proc_freq(options = list(order = "freq"), tables = sas_freq_tables("g"))
  b <- d |> sas_proc_freq(options = sas_freq_options(order = "freq"), tables = sas_freq_tables("g"))
  expect_identical(sas_ods_listing(a), sas_ods_listing(b))
  expect_identical(sasonr.ods::ods_table_data(b$tables[[1]])$g, c("b", "a"))
  expect_error(sas_proc_freq(d, options = list(maxdec = 2)), "Unknown option of PROC FREQ")
  expect_error(sas_proc_freq(d, options = sas_means_options(nway = TRUE)), "sas_freq_options")
  expect_error(sas_proc_freq(d, options = list(order = "sideways")), class = "sasonr_error")
  expect_error(sas_proc_freq(d, nlevels = TRUE), "`nlevels` is an option of the PROC statement")
  expect_error(sas_proc_freq(d, stats = c(n)), "Unknown argument of `sas_proc_freq\\(\\)`: `stats`")
  expect_error(sas_proc_freq("ae"), "must be a data frame")
  s <- ff_session()
  expect_error(sas_proc_step(s, sas_proc_freq(data = d)), "names a data set of the session")
  expect_error(
    sas_proc_step(s, sas_proc_freq(data = "ae", stats = c(n))),
    "Unknown argument of `sas_proc_freq\\(\\)`: `stats`"
  )
})

test_that("PAGE and COMPRESS fail loud with printed output and are accepted with NOPRINT", {
  df <- data.frame(x = c("a", "b", "a"))
  expect_error(
    sas_run("data d; input x $; datalines;\na\nb\n;\nrun;\nproc freq data=d page; tables x; run;"),
    class = "sasonr_unsupported"
  )
  expect_error(
    df |> sas_proc_freq(tables = x, options = sas_freq_options(compress = TRUE)),
    class = "sasonr_unsupported"
  )
  res <- df |>
    sas_proc_freq(
      tables = sas_freq_tables("x / out=cnt"),
      options = sas_freq_options(noprint = TRUE, page = TRUE)
    )
  expect_equal(nrow(res@out$cnt), 2L)
})

test_that("statistics tables handed out at full precision are gated by strict mode; the listing and HTML are not", {
  ae <- data.frame(
    arm = c("A", "A", "A", "B", "B", "B", "B"),
    sev = c("MILD", "MILD", "SEVERE", "MILD", "MODERATE", "SEVERE", "SEVERE")
  )
  res <- ae |> sas_proc_freq(tables = sas_freq_tables("arm*sev / chisq"))
  expect_true(any(grepl("Likelihood Ratio Chi-Square", sas_ods_listing(res))))
  expect_match(sas_ods_html(res), "Chi-Square", fixed = TRUE)
  expect_error(res@ods@output, "TABLE_CHISQ", class = "sasonr_strict_error")
  # the first table (CrossTabFreqs) holds frequencies and percentages only
  expect_identical(nrow(sasonr.ods::ods_table_data(res$tables[[1]])), 12L)
  # the statistics table first: as_tibble() is gated as well
  np <- ae |> sas_proc_freq(tables = sas_freq_tables("arm*sev / chisq noprint"))
  expect_error(tibble::as_tibble(np), class = "sasonr_strict_error")
  withr::local_options(sasonr.strict = FALSE)
  tb_np <- suppressWarnings(tibble::as_tibble(np))
  expect_s3_class(tb_np, "tbl_df")
  chi <- np$tables[[1]]
  expect_identical(
    sasonr.ods::ods_table_data(chi)$Statistic[1:2],
    c("Chi-Square", "Likelihood Ratio Chi-Square")
  )
  expect_identical(
    vapply(res$tables, function(tb) sasonr.ods::ods_table_get(tb, "name"), ""),
    c("CrossTabFreqs", "ChiSq")
  )
})

test_that("the CMH tables of stratified 2x2 tables are gated by strict mode", {
  d <- data.frame(
    s = rep(1:2, each = 4),
    trt = rep(c("A", "A", "B", "B"), 2),
    resp = rep(c("No", "Yes"), 4),
    w = c(5, 2, 12, 2, 2, 2, 19, 14)
  )
  res <- d |> sas_proc_freq(tables = sas_freq_tables("s*trt*resp / cmh noprint"), weight = w)
  expect_true(any(grepl("Breslow-Day", sas_ods_listing(res))))
  expect_error(res@ods@output, "TABLE_CMH", class = "sasonr_strict_error")
  withr::local_options(sasonr.strict = FALSE)
  nm <- vapply(res$tables, function(tb) sasonr.ods::ods_table_get(tb, "name"), "")
  expect_true(all(c("CMH", "CommonRelRisks", "BreslowDayTest") %in% nm))
})

test_that("the ChiSq table holds the statistics exactly as computed (no text round trip)", {
  withr::local_options(sasonr.strict = FALSE)
  prog <- paste0(
    "data t;\n  input r c w;\n  datalines;\n",
    "0.3 0.7 15\n0.3 1.9 9\n0.3 3.2 6\n0.3 4.4 10\n1.1 0.7 5\n1.1 1.9 5\n1.1 3.2 13\n1.1 4.4 9\n",
    "2.6 0.7 10\n2.6 1.9 15\n2.6 3.2 10\n2.6 4.4 9\n;\nrun;\n",
    "proc freq data=t;\n  weight w;\n  tables r*c / chisq;\n  output out=o1 chisq;\nrun;\n"
  )
  res <- suppressWarnings(sas_run(prog))
  chi <- Filter(
    function(tb) identical(sasonr.ods::ods_table_get(tb, "name"), "ChiSq"),
    res$ods@tables
  )[[
    1
  ]]
  o1 <- res$work$o1
  expect_identical(
    sasonr.ods::ods_table_data(chi)$Value[1:3],
    unname(unlist(o1[1, c("_PCHI_", "_LRCHI_", "_MHCHI_")]))
  )
  expect_identical(
    sasonr.ods::ods_table_data(chi)$Prob[1:3],
    unname(unlist(o1[1, c("P_PCHI", "P_LRCHI", "P_MHCHI")]))
  )
  expect_identical(
    sasonr.ods::ods_table_data(chi)$Value[4:6],
    unname(unlist(o1[1, c("_PHI_", "_CONTGY_", "_CRAMV_")]))
  )
  # a value with more than 15 significant digits keeps them
  expect_false(identical(
    sasonr.ods::ods_table_data(chi)$Value[1],
    as.numeric(format(sasonr.ods::ods_table_data(chi)$Value[1], digits = 15))
  ))
})

test_that("the cell statistics a crosstab does not request are missing in its table", {
  d <- data.frame(a = c("x", "x", "y", "y", "y"), b = c("p", "q", "p", "q", "q"))
  tb <- (d |> sas_proc_freq(tables = sas_freq_tables("a*b")))$tables[[1]]
  df <- sasonr.ods::ods_table_data(tb)
  expect_true(all(is.na(df$Expected)) && all(is.na(df$Deviation)) && all(is.na(df$CellChiSquare)))
  ex <- d |> sas_proc_freq(tables = sas_freq_tables("a*b / expected"))
  expect_error(
    tibble::as_tibble(ex),
    "TABLE_CROSSTABFREQS_CELLSTATS",
    class = "sasonr_strict_error"
  )
  expect_true(any(grepl("^Expected", trimws(sas_ods_listing(ex)))))
})

test_that("$ods of a program result leaves out the gated FREQ tables in strict mode", {
  prog <- "data d; input a $ b $; datalines;\nx u\nx v\ny u\ny u\nx v\n;\nrun;\nproc freq data=d; tables a*b / chisq; run;"
  res <- withr::with_options(list(sasonr.strict = TRUE), sas_run(prog))
  nm <- vapply(res$ods@tables, function(tb) sasonr.ods::ods_table_get(tb, "name"), "")
  expect_false("ChiSq" %in% nm)
  expect_true("ChiSq" %in% attr(res$ods, "sasonr_left_out"))
  res2 <- withr::with_options(list(sasonr.strict = FALSE), suppressWarnings(sas_run(prog)))
  expect_true(
    "ChiSq" %in% vapply(res2$ods@tables, function(tb) sasonr.ods::ods_table_get(tb, "name"), "")
  )
})
