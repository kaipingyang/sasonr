# The two forms of PROC PRINT (spec 12 step 4): the procedure on a data frame
# and the step in a session; the HTML view of its table.

pr_prog <- paste0(
  "options nocenter;\n",
  "data vitals;\n  input subj $ arm $ visit sbp;\n",
  "  label sbp = 'Systolic*BP';\n  datalines;\n",
  "S01 A 1 128.5\nS01 A 2 124\nS02 A 1 135\nS03 B 1 118.25\nS03 B 2 121\n;\nrun;\n"
)

pr_session <- function(extra = "") {
  s <- sas_session()
  invisible(sas_run(paste0(pr_prog, extra), session = s))
  s
}

pr_snapshot <- function(s, member) {
  sasonr:::meta_to_columns(tibble::as_tibble(get(member, envir = s$work)), s$meta[[member]])
}

# The step form against the same step of a program: WORK, listing, log, the
# ODS tables and the automatic macro variables.
pr_expect_same_step <- function(call, text, extra = "") {
  s1 <- pr_session(extra)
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
  s2 <- pr_session(extra)
  invisible(sas_run(text, session = s2))
  expect_identical(sas_work(s1, trim = FALSE), sas_work(s2, trim = FALSE))
  expect_identical(sas_ods_listing(s1), sas_ods_listing(s2))
  l1 <- as.character(sas_log(s1, echo = FALSE))
  expect_identical(l1, tail(as.character(sas_log(s2, echo = FALSE)), length(l1)))
  expect_identical(
    sas_macro_vars(s1, "automatic")[c("syslast", "syserr")],
    sas_macro_vars(s2, "automatic")[c("syslast", "syserr")]
  )
  invisible(list(s1 = s1, s2 = s2))
}

test_that("the step's products equal the program's: listing, log, options and statements", {
  withr::local_options(sasonr.step_notes = TRUE)
  r <- pr_expect_same_step(quote(sas_proc_print(data = "vitals")), "proc print data=vitals; run;")
  log <- as.character(sas_log(r$s1, echo = FALSE))
  expect_true(any(grepl("There were 5 observations read from the data set WORK.VITALS", log)))
  pr_expect_same_step(
    quote(sas_proc_print(
      data = "vitals",
      options = sas_print_options(noobs = TRUE, split = "*"),
      var = c(subj, sbp)
    )),
    "proc print data=vitals noobs split='*'; var subj sbp; run;"
  )
  pr_expect_same_step(
    quote(sas_proc_print(
      data = "vitals",
      options = list(obs = "Row", label = TRUE),
      by = arm,
      var = c(subj, sbp),
      sum = sbp
    )),
    "proc print data=vitals obs='Row' label; by arm; var subj sbp; sum sbp; run;"
  )
  pr_expect_same_step(
    quote(sas_proc_print(data = "vitals", options = list(n = TRUE), by = arm, var = sbp)),
    "proc print data=vitals n; by arm; var sbp; run;"
  )
  pr_expect_same_step(
    quote(sas_proc_print(data = "vitals", id = subj, var = c(visit, sbp), format = c(sbp = "6.2"))),
    "proc print data=vitals; id subj; var visit sbp; format sbp 6.2; run;"
  )
  # _LAST_ when `data` is left out
  pr_expect_same_step(quote(sas_proc_print()), "proc print; run;")
})

test_that("WHERE and data set options keep the observation numbers of the data set", {
  r <- pr_expect_same_step(
    quote(sas_proc_print(
      data = sas_dataset("vitals", firstobs = 2),
      where = sas_expr("sbp > 125")
    )),
    "proc print data=vitals(firstobs=2); where sbp > 125; run;"
  )
  lst <- trimws(as.character(sas_ods_listing(r$s1)))
  expect_true(any(startsWith(lst, "3 ")))
  expect_false(any(startsWith(lst, "1 ")))
  # on a data frame the Obs column numbers its rows (before WHERE)
  df <- data.frame(id = c("a", "b", "c"), x = c(1, 5, 9))
  res <- df |> sas_proc_print(where = sas_expr("x > 2"))
  expect_identical(sasonr.ods::ods_table_data(res$tables[[1]])$Obs, c(2L, 3L))
  expect_identical(res$obs, list(read = 3L, used = 2L, excluded = 1L))
})

test_that("each BY group lines up its own decimals, with SUM over its subtotal and the grand total", {
  prog <- paste0(
    "options nocenter;\ndata a;\n  input g $ x;\n  datalines;\nA 1\nA 2\nB 3.5\nC 4\nC 5\n;\nrun;\n"
  )
  r <- sas_run(paste0(prog, "proc print data=a; by g; run;"))
  lst <- trimws(r$listing)
  expect_true(all(c("1     1", "2     2", "3     3.5", "4     4") %in% lst))
  r <- sas_run(paste0(prog, "proc print data=a; by g; sum x; run;"))
  lst <- trimws(r$listing)
  # group A: integers; group C: one decimal, as the grand total 15.5 below it
  expect_true(all(
    c("1     1", "2     2", "g     3", "4      4.0", "5      5.0", "g      9.0", "15.5") %in% lst
  ))
  # a group of one observation has no subtotal line
  expect_identical(sum(lst == "g     3.5"), 0L)
  expect_identical(sum(startsWith(lst, "g ")), 2L)
})

test_that("the procedure on a data frame: the listing, the table, titles from the settings", {
  s <- pr_session()
  snap <- pr_snapshot(s, "vitals")
  res <- snap |>
    sas_proc_print(var = c(subj, sbp), .settings = session_settings(s))
  expect_s3_class(res, "sasonr_proc_result")
  r <- sas_run("proc print data=vitals; var subj sbp; run;", session = s)
  expect_identical(as.character(sas_ods_listing(res)), r$listing)
  # PROC PRINT has no output tables
  expect_error(tibble::as_tibble(res), class = "sasonr_unsupported")
  expect_error(res@ods@output, class = "sasonr_unsupported")
  expect_error(sasonr:::tidy.sasonr_proc_result(res), class = "sasonr_unsupported")
  expect_match(sas_ods_html(res), "Procedure Print", fixed = TRUE)
  # BY groups: one table each
  res <- snap |> sas_proc_print(by = arm, var = sbp)
  expect_length(res$tables, 2L)
  # titles from the settings head the listing
  res <- snap |> sas_proc_print(var = subj, .settings = sas_settings(titles = "Vitals"))
  expect_identical(as.character(sas_ods_listing(res))[1:2], c("Vitals", ""))
  # an empty data frame prints nothing
  res <- snap[0, ] |> sas_proc_print()
  expect_length(sas_ods_listing(res), 0L)
  expect_length(res$tables, 0L)
})

test_that("sas_print_options() has the options of the PROC PRINT option parser; errors name the arguments", {
  expect_identical(names(formals(sas_print_options)), names(sasonr:::proc_option_types$print))
  o <- sas_print_options(noobs = TRUE, split = "*", n = FALSE)
  expect_identical(unclass(o)[c("noobs", "split")], list(noobs = TRUE, split = "*"))
  expect_error(sas_print_options(noobs = "yes"), "TRUE or FALSE")
  expect_error(sas_print_options(width = "full"))
  df <- data.frame(a = 1)
  expect_error(sas_proc_print(df, options = list(double = TRUE)), "Unknown option of PROC PRINT")
  expect_error(sas_proc_print(df, noobs = TRUE), "`noobs` is an option of the PROC statement")
  expect_error(sas_proc_print(df, table = a), "Unknown argument of `sas_proc_print\\(\\)`: `table`")
  expect_error(sas_proc_print(df, where = "a > 1"), class = "sasonr_error")
  expect_error(sas_proc_print("a"), "must be a data frame")
  s <- pr_session()
  expect_error(sas_proc_step(s, sas_proc_print(data = df)), "names a data set of the session")
  # WIDTH= is not implemented: it fails loud
  expect_error(
    sas_run(paste0(pr_prog, "proc print data=vitals width=full; run;"), on_error = "abort"),
    class = "sasonr_unsupported"
  )
})

test_that("the script writes sas_proc_step(sas_proc_print()), which replays the program", {
  prog <- paste0(
    pr_prog,
    "proc print data=vitals noobs label split='*' obs='Row';\n  var subj sbp;\n  sum sbp;\n",
    "  format sbp 6.1;\nrun;\n"
  )
  r <- sas_run(prog)
  sc <- sas_script(r)
  verbs <- vapply(sc, `[[`, "", "verb")
  nd <- sc[[which(verbs == "sas_proc_print")]]
  expect_identical(nd$lang[[1]], as.name("sas_proc_step"))
  txt <- paste(nd$text, collapse = "\n")
  expect_match(txt, "sas_print_options(", fixed = TRUE)
  expect_match(txt, "obs = \"Row\"", fixed = TRUE)
  s <- sas_session()
  for (x in sc) {
    s <- eval(x$lang, list(s = s), asNamespace("sasonr"))
  }
  expect_identical(sas_ods_listing(s), r$listing)
})

# The cells of the HTML tables: tag, classes, text and the attributes.
pr_cells <- function(doc) {
  m <- regmatches(doc, gregexpr('<(th|td) class="([^"]*)"([^>]*)>([^<]*)', doc, perl = TRUE))[[1]]
  data.frame(
    tag = sub("^<(th|td).*", "\\1", m),
    class = sub('^<(th|td) class="([^"]*)".*', "\\2", m),
    attrs = trimws(sub('^<(th|td) class="[^"]*"([^>]*)>.*', "\\2", m)),
    text = sub("^[^>]*>", "", m)
  )
}

test_that("the HTML table: Obs as row heading, numbers on the right, the summary names the data set", {
  r <- sas_run(paste0(pr_prog, "proc print data=vitals; var subj sbp; run;"))
  doc <- sas_ods_html(r)
  expect_match(doc, 'summary="Procedure Print: Data Set WORK.VITALS"', fixed = TRUE)
  expect_false(grepl("The PRINT Procedure", doc, fixed = TRUE))
  cl <- pr_cells(doc)
  expect_identical(cl$class[cl$text == "Obs"], "sas-header sas-r")
  expect_identical(cl$attrs[cl$text == "Obs"], 'scope="col"')
  expect_identical(cl$class[cl$text == "subj"], "sas-header sas-l")
  expect_identical(cl$class[cl$text == "sbp"], "sas-header sas-r")
  expect_identical(cl$class[cl$text == "1"], "sas-rowheader sas-r")
  expect_identical(cl$attrs[cl$text == "1"], 'scope="row"')
  expect_identical(cl$class[cl$text == "S02"], "sas-data sas-l")
  # the values as the listing writes them, without the padding
  expect_identical(
    cl$text[cl$class == "sas-data sas-r"],
    c("128.50", "124.00", "135.00", "118.25", "121.00")
  )
})

test_that("the HTML table: SPLIT= headings, ID row headings, sums, N line, blanks and negatives", {
  prog <- paste0(
    "data a;\n  input id $ g $ x y;\n  label y = 'Change*from base';\n  datalines;\n",
    "S1 A 1 -2.5\nS2 A . 3\nS3 B 4 1\n;\nrun;\n"
  )
  r <- sas_run(paste0(prog, "proc print data=a split='*'; id id; var g x y; sum y; run;"))
  doc <- sas_ods_html(r)
  expect_match(
    doc,
    '<th class="sas-header sas-r" scope="col">Change<br/>from base</th>',
    fixed = TRUE
  )
  cl <- pr_cells(doc)
  expect_identical(cl$class[cl$text == "S1"], "sas-rowheader sas-l")
  expect_identical(cl$class[cl$text == "."], "sas-data sas-r")
  expect_identical(cl$attrs[cl$text == "-2.5"], "nowrap")
  # the grand total: header cells, the empty ones in the alignment of their column
  expect_identical(cl$class[cl$text == "1.5"], "sas-header sas-r")
  tot <- tail(cl, 4L)
  expect_identical(
    tot$class,
    c("sas-header sas-l", "sas-header sas-l", "sas-header sas-r", "sas-header sas-r")
  )
  expect_identical(tot$text, c("&nbsp;", "&nbsp;", "&nbsp;", "1.5"))
  # BY groups: a BY line and a table each, the subtotal row names the BY variable, N
  r <- sas_run(paste0(prog, "proc print data=a; by g; var x y; sum y; run;"))
  doc <- sas_ods_html(r)
  expect_identical(lengths(regmatches(doc, gregexpr('<table class="sas-table"', doc))), 2L)
  expect_match(doc, '<div class="sas-byline">g=A</div>', fixed = TRUE)
  cl <- pr_cells(doc)
  # (group B has one observation: no subtotal row)
  expect_identical(cl$class[cl$text == "g"], "sas-header sas-r")
  r <- sas_run(paste0(prog, "proc print data=a n; by g; var x y; run;"))
  cl <- pr_cells(sas_ods_html(r))
  expect_identical(cl$class[cl$text == "N = 2"], "sas-linecontent sas-l")
  expect_identical(cl$attrs[cl$text == "N = 2"], 'colspan="3"')
  # NOOBS: no row headings
  r <- sas_run(paste0(prog, "proc print data=a noobs; var id x; run;"))
  cl <- pr_cells(sas_ods_html(r))
  expect_false(any(grepl("rowheader", cl$class)))
})

test_that("the HTML table fails loud where its layout is not covered", {
  prog <- "data a;\n  input k ToadName;\n  datalines;\n1 2\n;\nrun;\n"
  # a variable name the listing writes on two lines
  r <- sas_run(paste0(prog, "proc print data=a; run;"))
  expect_error(sas_ods_html(r), class = "sasonr_unsupported")
  # a numeric ID variable
  r <- sas_run(paste0(prog, "proc print data=a; id k; run;"))
  expect_error(sas_ods_html(r), class = "sasonr_unsupported")
  # character values that start with a minus sign: minus and digits, minus
  # and letters are covered, other values are not
  df <- data.frame(c = c("-5", "-a"), x = c(1, -1))
  cl <- pr_cells(sas_ods_html(sas_proc_print(df)))
  expect_identical(cl$attrs[cl$text %in% c("-5", "-a", "-1")], c("nowrap", "", "nowrap"))
  expect_error(sas_ods_html(sas_proc_print(data.frame(c = "-1.5"))), class = "sasonr_unsupported")
  expect_error(
    sas_ods_html(sas_proc_print(data.frame(c = "-x"), id = c)),
    class = "sasonr_unsupported"
  )
})

test_that("negative sums are wrapped in the HTML table", {
  df <- data.frame(g = c("A", "A"), y = c(-1, -2))
  cl <- pr_cells(sas_ods_html(sas_proc_print(df, by = g, sum = y)))
  expect_identical(cl$attrs[cl$text == "-3"], c('scope="col"', 'scope="col"'))
  expect_identical(cl$attrs[cl$text == "-1"], "nowrap")
})

test_that("ODS OUTPUT of the table Print fails loud", {
  expect_error(
    sas_run(
      "data a; x = 1; run; ods output print = p; proc print data = a; run;",
      on_error = "abort"
    ),
    "not supported",
    class = "sasonr_unsupported"
  )
})

test_that("a procedure result of PROC PRINT has its HTML view", {
  df <- data.frame(id = c("a", "b"), x = c(1, 22))
  res <- df |> sas_proc_print()
  expect_true(sasonr:::proc_result_html_ok(res))
  expect_match(sas_ods_html(res), 'summary="Procedure Print: Data Set WORK.DF"', fixed = TRUE)
})
