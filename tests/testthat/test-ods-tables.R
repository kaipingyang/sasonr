# `res@ods`: the tables of a procedure result as the ODS OUTPUT data sets
# (one per table name, objects of the same name merged; MATCH_ALL: one per
# output object).

ot_have <- data.frame(
  grp = c("a", "a", "b", "b", "b"),
  arm = c("P", "Q", "P", "Q", "Q"),
  x = c(1, 2, 4, 5, NA)
)

# The data set that `ods_stmt` (an ODS OUTPUT statement) followed by `step`
# writes to WORK as `member`, with its metadata as column attributes.
ot_ods_data <- function(ods_stmt, step, member) {
  s <- sas_session(work = list(have = ot_have))
  on.exit(sas_session_close(s))
  sas_run(paste0("proc sort data=have; by grp; run;\n", ods_stmt, "\n", step), session = s)
  sasonr:::meta_to_columns(tibble::as_tibble(get(member, envir = s$work)), s$meta[[member]])
}

ot_sorted <- ot_have[order(ot_have$grp), ]

test_that("one tibble per table name: the ODS OUTPUT data set of PROC MEANS", {
  res <- ot_sorted |> sas_proc_means(stats = c(n, mean), class = arm, var = x)
  tabs <- res@ods@output
  expect_named(tabs, "Summary")
  ref <- ot_ods_data(
    "ods output Summary=s;",
    "proc means data=have n mean; class arm; var x; run;",
    "s"
  )
  expect_identical(tabs$Summary, ref)
  # the table name is the request of the ODS OUTPUT statement
  expect_identical(attr(tabs$Summary$x_Mean, "format.sas"), attr(ref$x_Mean, "format.sas"))
})

test_that("the objects of a name are merged: BY variables in front, one data set", {
  res <- ot_sorted |> sas_proc_means(stats = c(mean), by = grp, var = x)
  expect_length(res$tables, 2L)
  tabs <- res@ods@output
  expect_named(tabs, "Summary")
  expect_named(tabs$Summary, c("grp", "x_Mean"))
  ref <- ot_ods_data("ods output Summary=s;", "proc means data=have mean; by grp; var x; run;", "s")
  expect_identical(tabs$Summary, ref)
})

test_that("as_tibble() and tidy() give the first table of `res@ods`", {
  res <- ot_sorted |> sas_proc_means(stats = c(mean), by = grp, var = x)
  expect_identical(tibble::as_tibble(res), res@ods@output[[1]])
  skip_if_not_installed("generics")
  expect_identical(generics::tidy(res), res@ods@output[[1]])
})

test_that("MATCH_ALL (internal): one tibble per output object, named Summary, Summary1, ...", {
  res <- ot_sorted |> sas_proc_means(stats = c(mean), by = grp, var = x)
  tabs <- sasonr:::proc_ods_data(res, match_all = TRUE)
  expect_named(tabs, c("Summary", "Summary1"))
  expect_identical(as.vector(tabs$Summary$grp), "a")
  expect_identical(as.vector(tabs$Summary1$x_Mean), 4.5)
  expect_identical(attr(tabs$Summary, "path"), "Means.ByGroup1.Summary")
  expect_identical(attr(tabs$Summary1, "path"), "Means.ByGroup2.Summary")
  expect_identical(attr(tabs$Summary1, "by"), list(grp = "b"))
  # each data set holds the rows of its object only, laid out as the merged one
  merged <- res@ods@output$Summary
  expect_identical(names(tabs$Summary1), names(merged))
  # a single object: the same data set in both forms, without a BY group
  one <- ot_sorted |> sas_proc_means(stats = c(mean), var = x)
  m1 <- sasonr:::proc_ods_data(one, match_all = TRUE)
  expect_named(m1, "Summary")
  expect_identical(attr(m1$Summary, "path"), "Means.Summary")
  expect_null(attr(m1$Summary, "by"))
  attr(m1$Summary, "path") <- NULL
  expect_identical(m1$Summary, one@ods@output$Summary)
})

test_that("a MATCH_ALL data set of a BY group has the layout of ODS OUTPUT Summary(MATCH_ALL)", {
  s <- sas_session()
  on.exit(sas_session_close(s))
  # the rows are in BY order already
  sas_run(
    paste0(
      "data have; input grp $ sub $ x y; datalines;\n",
      "a s1 1 10\na s2 2 20\na s1 3 30\nb s1 4 40\nb s2 5 50\nb s2 . 60\n;\nrun;"
    ),
    session = s
  )
  sorted <- sasonr:::meta_to_columns(
    tibble::as_tibble(get("have", envir = s$work)),
    s$meta$have
  )
  res <- sorted |> sas_proc_means(stats = c(mean), by = grp, var = x)
  tabs <- sasonr:::proc_ods_data(res, match_all = TRUE)
  expect_named(tabs, c("Summary", "Summary1"))
  for (d in tabs) {
    m <- sasonr:::meta_from_columns(d)
    expect_identical(m@names, c("grp", "x_mean"))
    expect_identical(names(d), c("grp", "x_Mean"))
    expect_identical(m@types, c("char", "num"))
    expect_identical(m@lengths, c(8L, 8L))
    expect_null(m@formats[[1L]])
    expect_null(m@labels[[1L]])
    expect_identical(toupper(m@formats[[2L]]$text), "BEST12.")
    expect_identical(m@labels[[2L]], "Mean")
    expect_identical(nrow(d), 1L)
  }
  expect_identical(as.vector(tabs$Summary$x_Mean), 2)
  expect_identical(as.vector(tabs$Summary1$x_Mean), 4.5)
})

test_that("the MATCH_ALL names count on from a trailing number", {
  expect_identical(
    sasonr:::ods_match_all_names("Summary", 3L),
    c("Summary", "Summary1", "Summary2")
  )
  expect_identical(sasonr:::ods_match_all_names("May5", 3L), c("May5", "May6", "May7"))
})

test_that("layouts outside the ODS OUTPUT rules sasonr has fail loud", {
  # MATCH_ALL of several objects with CLASS variables or counts
  bc <- ot_sorted |> sas_proc_means(stats = c(n, mean), by = grp, class = arm, var = x)
  expect_error(sasonr:::proc_ods_data(bc, match_all = TRUE), class = "sasonr_unsupported")
  expect_s3_class(bc@ods@output$Summary, "tbl_df")
  # MATCH_ALL with other statistics or two BY variables
  ms <- ot_sorted |> sas_proc_means(stats = c(mean, std), by = grp, var = x)
  expect_error(
    sasonr:::proc_ods_data(ms, match_all = TRUE),
    "MEAN alone",
    class = "sasonr_unsupported"
  )
  two <- ot_have[order(ot_have$grp, ot_have$arm), ] |>
    sas_proc_means(stats = c(mean), by = c(grp, arm), var = x)
  expect_error(
    sasonr:::proc_ods_data(two, match_all = TRUE),
    "BY variable",
    class = "sasonr_unsupported"
  )
  # STACKODSOUTPUT: the stacked data set is not built (both forms)
  st <- ot_sorted |>
    sas_proc_means(options = sas_means_options(stackodsoutput = TRUE), stats = c(mean), var = x)
  expect_error(st@ods@output, "STACKODSOUTPUT", class = "sasonr_unsupported")
  plain <- ot_sorted |> sas_proc_means(stats = c(mean), var = x)
  expect_identical(sas_ods_listing(st), sas_ods_listing(plain))
  expect_error(
    sas_run(
      "data a; x = 1; run;\nods output Summary=s;\nproc means data=a mean stackodsoutput; var x; run;"
    ),
    "STACKODSOUTPUT",
    class = "sasonr_unsupported"
  )
  # an option of the Summary table that ODS OUTPUT does not support; the
  # error names the printed output that is still there
  md <- ot_sorted |>
    sas_proc_means(options = sas_means_options(maxdec = 2), stats = c(mean), var = x)
  expect_error(md@ods@output, "MAXDEC", class = "sasonr_unsupported")
  expect_error(tibble::as_tibble(md), "sas_ods_html()", fixed = TRUE)
  # PROC TABULATE with BY groups
  tb <- ot_sorted |>
    sas_proc_tabulate(by = grp, class = arm, table = sas_tabulate_table("arm, n"))
  expect_error(tb@ods@output, "BY", class = "sasonr_unsupported")
  expect_error(
    sasonr:::proc_ods_data(tb, match_all = TRUE),
    "with BY groups",
    class = "sasonr_unsupported"
  )
  expect_match(sas_ods_html(tb), "<table", fixed = TRUE)
  # PROC FREQ's ODS OUTPUT data sets are built by WP-9
  fr <- ot_have |> sas_proc_freq(tables = sas_freq_tables("grp"))
  expect_named(fr@ods@output, "OneWayFreqs")
  expect_identical(fr@ods@output$OneWayFreqs, tibble::as_tibble(fr))
  expect_match(sas_ods_html(fr), "<table", fixed = TRUE)
})

test_that("strict mode still gates the full-precision FREQ tables first", {
  d <- data.frame(g = c("a", "a", "b"), h = c("x", "y", "y"))
  res <- d |> sas_proc_freq(tables = sas_freq_tables("g*h / chisq"))
  expect_error(res@ods@output, "TABLE_CHISQ", class = "sasonr_strict_error")
  withr::local_options(sasonr.strict = FALSE)
  expect_error(suppressWarnings(res@ods@output), class = "sasonr_unsupported")
})

test_that("PROC TABULATE: the Table data set of ODS OUTPUT", {
  res <- ot_have |>
    sas_proc_tabulate(class = arm, var = x, table = sas_tabulate_table("arm, x*(n sum)"))
  tabs <- res@ods@output
  expect_named(tabs, "Table")
  ref <- ot_ods_data(
    "ods output Table=t;",
    "proc tabulate data=have; class arm; var x; table arm, x*(n sum); run;",
    "t"
  )
  expect_identical(tabs$Table, ref)
  expect_identical(tibble::as_tibble(res), ref)
})

test_that("the result keeps the messages of the computation", {
  t <- ot_have |> sas_proc_tabulate(class = grp, table = sas_tabulate_table("grp*grp"))
  expect_error(t@ods@output, class = "sasonr_unsupported")
  expect_match(as.character(sas_log(t)), "crossed with itself", fixed = TRUE)
  m <- ot_sorted |> sas_proc_means(stats = c(mean), var = x)
  expect_error(sas_log(m@ods), class = "sasonr_error")
  expect_match(sas_ods_html(m@ods), "<table", fixed = TRUE)
  expect_length(m@ods@tables, 1L)
})

test_that("a procedure result is an S7 value with @out and @ods", {
  res <- ot_sorted |> sas_proc_means(stats = c(mean), by = grp, var = x)
  expect_true(S7::S7_inherits(res))
  expect_s3_class(res, "sasonr_proc_result")
  expect_identical(names(res@ods@output), "Summary")
  # the tables of the BY groups stacked into one data set
  expect_identical(nrow(res@ods@output$Summary), 2L)
  expect_identical(res@out, list())
  expect_error(res@nothing)
  expect_error(res@out <- list())
})

test_that("a procedure result is self-contained (saved and read back)", {
  res <- data.frame(x = c(2, 1, 3)) |> sas_proc_means(var = x, stats = c(mean))
  back <- unserialize(serialize(res, NULL))
  # S7 class references are not identical after an RDS round trip; compare output and props
  expect_identical(back@ods@output, res@ods@output)
  expect_identical(
    lapply(back@ods@tables, function(tb) tb@data),
    lapply(res@ods@tables, function(tb) tb@data)
  )
  expect_identical(as.vector(back@ods@output$Summary$x_Mean), 2)
})

test_that("ODS OUTPUT table names match in any case", {
  s <- sas_session(work = list(a = data.frame(x = c(2, 1, 3))))
  on.exit(sas_session_close(s))
  s |> sas_ods_output(summary = "m")
  s |> sas_proc_step(sas_proc_means(data = "a", var = x))
  expect_true("x_Mean" %in% names(sas_work(s)$m))
})

test_that("res@ods and each run's $ods are per-result sas_ods values, not a session store", {
  res <- ot_sorted |> sas_proc_means(stats = c(mean), by = grp, var = x)
  expect_true(S7::S7_inherits(res@ods, sasonr.ods::sas_ods))
  expect_length(res@ods@tables, 2L)
  expect_identical(res@ods@names, c("Summary", "Summary"))
  expect_identical(res@ods@paths, c("Means.ByGroup1.Summary", "Means.ByGroup2.Summary"))
  expect_identical(res@ods@output, sasonr:::proc_ods_data(res))
  expect_error(res@ods@names <- "x", "read-only")

  # Session has only its two ODS value fields and no cumulative ODS table store
  s <- sas_session(work = list(have = ot_have))
  on.exit(sas_session_close(s))
  expect_true(S7::S7_inherits(s$ods_settings, sas_ods_settings))
  expect_true(S7::S7_inherits(s$ods_dest, sas_ods_dest))
  expect_false("ods" %in% names(s))
  expect_false("ods_append" %in% names(s))
  expect_null(s$ods)

  # Each submission returns its own sas_ods value on $ods of the run result
  r1 <- sas_run("proc means data=have mean; by grp; var x; run;", session = s)
  expect_true(S7::S7_inherits(r1$ods, sasonr.ods::sas_ods))
  expect_length(r1$ods@tables, 2L)
  expect_identical(r1$ods@names, c("Summary", "Summary"))
  expect_identical(r1$ods@paths, c("Means.ByGroup1.Summary", "Means.ByGroup2.Summary"))
  expect_true("Summary" %in% names(r1$ods@output))
  expect_true(is.data.frame(r1$ods@output$Summary))
  expect_error(r1$ods@names <- "x", "read-only")
  tabs1 <- r1$ods@tables

  r2 <- sas_run("proc freq data=have; tables grp; run;", session = s)
  expect_true(S7::S7_inherits(r2$ods, sasonr.ods::sas_ods))
  expect_true(length(r2$ods@tables) >= 1L)
  expect_true("OneWayFreqs" %in% r2$ods@names)
  expect_identical(r2$ods@tables[[length(r2$ods@tables)]]@name, "OneWayFreqs")

  # Successive submissions neither accumulate into a session store nor mutate r1
  expect_identical(r1$ods@tables, tabs1)
  expect_length(r1$ods@tables, 2L)
  expect_false("OneWayFreqs" %in% r1$ods@names)
  expect_false("Summary" %in% r2$ods@names)
  expect_true(length(sas_ods_listing(s)) > 0L)
})
