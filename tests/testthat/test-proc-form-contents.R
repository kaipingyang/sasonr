# The two forms of PROC CONTENTS (spec 12 step 4): the procedure on a data
# frame and the step in a session.

ct_prog <- paste0(
  "options nocenter;\n",
  "data adsl (label='Subjects');\n  length usubjid $ 6;\n  input usubjid $ age trt $;\n",
  "  label age = 'Age (years)';\n  format age 3.;\n  informat trt $8.;\n  datalines;\n",
  "S01 34 A\nS02 41 B\n;\nrun;\n"
)

ct_session <- function(extra = "") {
  s <- sas_session()
  invisible(sas_run(paste0(ct_prog, extra), session = s))
  s
}

ct_snapshot <- function(s, member) {
  sasonr:::meta_to_columns(tibble::as_tibble(get(member, envir = s$work)), s$meta[[member]])
}

# The listing without the times (Created, Last Modified).
ct_lst <- function(x) {
  x <- as.character(x)
  sub("[0-9]{2}/[0-9]{2}/[0-9]{4} [0-9]{2}:[0-9]{2}:[0-9]{2}", "<time>", x)
}

# A data set without the times of an OUT= data set (CRDATE, MODATE).
ct_out <- function(d) {
  for (v in intersect(names(d), c("CRDATE", "MODATE", "crdate", "modate"))) {
    d[[v]] <- NULL
  }
  d
}

# The step form against the same step of a program: WORK, metadata, listing,
# log and the automatic macro variables.
ct_expect_same_step <- function(call, text, extra = "") {
  s1 <- ct_session(extra)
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
  s2 <- ct_session(extra)
  invisible(sas_run(text, session = s2))
  w1 <- lapply(sas_work(s1, trim = FALSE), ct_out)
  w2 <- lapply(sas_work(s2, trim = FALSE), ct_out)
  expect_identical(w1, w2)
  expect_identical(sas_meta(s1), sas_meta(s2))
  expect_identical(ct_lst(sas_ods_listing(s1)), ct_lst(sas_ods_listing(s2)))
  l1 <- as.character(sas_log(s1, echo = FALSE))
  expect_identical(l1, tail(as.character(sas_log(s2, echo = FALSE)), length(l1)))
  expect_identical(
    sas_macro_vars(s1, "automatic")[c("syslast", "syserr")],
    sas_macro_vars(s2, "automatic")[c("syslast", "syserr")]
  )
  invisible(list(s1 = s1, s2 = s2))
}

test_that("the step's products equal the program's: listing, OUT=, log, no read NOTE", {
  withr::local_options(sasonr.step_notes = TRUE)
  r <- ct_expect_same_step(
    quote(sas_proc_contents(data = "adsl", out = "meta")),
    "proc contents data=adsl out=meta; run;"
  )
  lst <- as.character(sas_ods_listing(r$s1))
  expect_true("The CONTENTS Procedure" %in% lst)
  expect_true(any(grepl("Label +Subjects", lst)))
  # PROC CONTENTS reads no observations: no read NOTE
  log <- as.character(sas_log(r$s1, echo = FALSE))
  expect_false(any(grepl("observations read", log)))
  expect_true(any(grepl("WORK.META has 3 observations and 41 variables", log, fixed = TRUE)))
  expect_identical(trimws(sas_macro_vars(r$s1, "automatic")$syslast), "WORK.META")
  # the options of the PROC statement
  ct_expect_same_step(
    quote(sas_proc_contents(data = "adsl", options = sas_contents_options(varnum = TRUE))),
    "proc contents data=adsl varnum; run;"
  )
  ct_expect_same_step(
    quote(sas_proc_contents(data = "adsl", options = list(short = TRUE, order = "ignorecase"))),
    "proc contents data=adsl short order=ignorecase; run;"
  )
  ct_expect_same_step(
    quote(sas_proc_contents(data = "adsl", options = sas_contents_options(position = TRUE))),
    "proc contents data=adsl position; run;"
  )
  r <- ct_expect_same_step(
    quote(sas_proc_contents(
      data = "adsl",
      out = "meta",
      options = sas_contents_options(noprint = TRUE)
    )),
    "proc contents data=adsl out=meta noprint; run;"
  )
  expect_length(sas_ods_listing(r$s1), 0L)
  # _LAST_ when `data` is left out
  ct_expect_same_step(quote(sas_proc_contents()), "proc contents; run;")
})

test_that("a sorted data set: the step shows its sort information, as the program", {
  withr::local_options(sasonr.step_notes = TRUE)
  sorted <- "proc sort data=adsl out=bysubj nodupkey; by descending age; run;\n"
  r <- ct_expect_same_step(
    quote(sas_proc_contents(data = "bysubj", out = "m")),
    "proc contents data=bysubj out=m; run;",
    extra = sorted
  )
  lst <- as.character(sas_ods_listing(r$s1))
  expect_true(any(grepl("Sorted +YES", lst)))
  expect_true("Sortedby       DESCENDING age" %in% lst)
  expect_true("Sort Option    NODUPKEY" %in% lst)
  expect_identical(as.vector(sas_work(r$s1)$m$SORTEDBY), c(1, NA, NA))
  # the snapshot of a sorted member as a data frame: its sort information is
  # not checked, so the procedure form refuses it
  expect_error(
    ct_snapshot(r$s1, "bysubj") |> sas_proc_contents(),
    class = "sasonr_unsupported"
  )
})

test_that("the procedure on a data frame: column attributes become the variable attributes", {
  s <- ct_session()
  snap <- ct_snapshot(s, "adsl")
  res <- snap |> sas_proc_contents(out = "meta", .settings = sas_settings(s))
  expect_s3_class(res, "sasonr_proc_result")
  # the member is named after the variable: the snapshot is WORK.SNAP
  r <- sas_run("proc contents data=adsl out=meta; run;", session = s)
  want <- sub("WORK.ADSL", "WORK.SNAP", ct_lst(r$listing), fixed = TRUE)
  expect_identical(ct_lst(sas_ods_listing(res)), want)
  m <- ct_out(res@out$meta)
  w <- ct_out(sas_work(s)$meta)
  w$MEMNAME <- "SNAP"
  expect_identical(lapply(m, as.vector), lapply(w, as.vector))
  expect_identical(res$obs, list(read = 2L, used = 2L, excluded = 0L))
  expect_length(sas_log(res), 0L)
  # a plain data frame: the defaults (character length the longest value in
  # bytes, numbers 8, no format), with the attributes it carries
  df <- data.frame(id = c("A1", "B22"), x = c(1.5, 2), d = as.Date(c("2024-01-02", "2024-03-04")))
  attr(df$x, "label") <- "The X"
  attr(df$id, "sasonr.length") <- 8L
  attr(df, "label") <- "My data"
  o <- sas_proc_contents(df, out = "o", options = list(noprint = TRUE))@out[[1]]
  expect_identical(as.vector(o$NAME), c("d", "id", "x"))
  expect_identical(as.vector(o$TYPE), c(1, 2, 1))
  expect_identical(as.vector(o$LENGTH), c(8, 8, 8))
  expect_identical(as.vector(o$LABEL), c("", "", "The X"))
  expect_identical(as.vector(o$FORMAT), c("DATE", "", ""))
  expect_identical(as.vector(o$MEMNAME), rep("DF", 3))
  expect_identical(as.vector(o$MEMLABEL), rep("My data", 3))
  expect_equal(as.vector(o$NOBS), rep(2, 3))
  # a data frame that is not a variable: WORK.DATA
  l <- sas_ods_listing(sas_proc_contents(data.frame(a = 1)))
  expect_true(any(grepl("^Data Set Name +WORK.DATA ", l)))
})

test_that("titles come from the settings, in both forms and in PROC DATASETS", {
  s <- ct_session("title 'Table 1';\n")
  s |> sas_proc_step(sas_proc_contents(data = "adsl"))
  expect_identical(sas_ods_listing(s)[1:3], c("Table 1", "", "The CONTENTS Procedure"))
  res <- ct_snapshot(s, "adsl") |>
    sas_proc_contents(.settings = sas_settings(titles = c("T1", "T2")))
  expect_identical(
    as.character(sas_ods_listing(res))[1:4],
    c("T1", "T2", "", "The CONTENTS Procedure")
  )
  # without printed output no titles
  res <- ct_snapshot(s, "adsl") |>
    sas_proc_contents(options = list(noprint = TRUE), .settings = sas_settings(titles = "T1"))
  expect_length(sas_ods_listing(res), 0L)
  r <- sas_run(paste0(
    ct_prog,
    "title 'Meta';\nproc datasets lib=work nolist; contents data=adsl varnum; run; quit;"
  ))
  expect_identical(r$listing[1:3], c("Meta", "", "The DATASETS Procedure"))
  expect_true("Variables in Creation Order" %in% trimws(r$listing))
})

test_that("printing a result: the listing and the OUT= data set; no ODS tables", {
  df <- data.frame(id = c("A1", "B2"), x = c(1, 2))
  res <- df |> sas_proc_contents(out = "meta")
  expect_output(print(res), "The CONTENTS Procedure")
  expect_output(print(res), "META: 2 obs, 41 vars")
  # the ODS tables of CONTENTS are not built: asking for them fails loud
  expect_error(tibble::as_tibble(res), class = "sasonr_unsupported")
  expect_error(sas_ods_output(res), class = "sasonr_unsupported")
  expect_error(res$html, class = "sasonr_unsupported")
  g <- generics::glance(res)
  expect_identical(g$procedure, "CONTENTS")
  expect_identical(g$output_data_sets, 1L)
  withr::local_options(sasonr.print = "listing")
  quiet <- df |> sas_proc_contents(out = "m", options = list(noprint = TRUE))
  expect_output(print(quiet), "0 ODS tables, 1 output data set \\(M\\)")
})

test_that("sas_contents_options() has the options of the PROC CONTENTS option parser; errors name the procedure's arguments", {
  expect_identical(names(formals(sas_contents_options)), names(sasonr:::proc_option_types$contents))
  expect_null(formals(sas_proc_contents)$options)
  expect_null(formals(sas_proc_contents)$out)
  o <- sas_contents_options(varnum = TRUE, order = "varnum", noprint = FALSE)
  expect_s3_class(o, "sasonr_proc_options")
  expect_identical(unclass(o)[c("varnum", "order")], list(varnum = TRUE, order = "varnum"))
  expect_error(sas_contents_options(short = "yes"), "TRUE or FALSE")
  expect_error(sas_contents_options(centiles = TRUE))
  df <- data.frame(a = 1)
  expect_error(
    sas_proc_contents(df, options = list(centiles = TRUE)),
    "Unknown option of PROC CONTENTS"
  )
  expect_error(
    sas_proc_contents(df, options = sas_means_options(nway = TRUE)),
    "sas_contents_options"
  )
  expect_error(sas_proc_contents(df, options = list(order = "sideways")), "ORDER=")
  expect_error(
    sas_proc_contents(df, options = list(memtype = "catalog")),
    class = "sasonr_unsupported"
  )
  expect_error(sas_proc_contents(df, varnum = TRUE), "`varnum` is an option of the PROC statement")
  expect_error(
    sas_proc_contents(df, var = a),
    "Unknown argument of `sas_proc_contents\\(\\)`: `var`"
  )
  expect_error(sas_proc_contents("adsl"), "must be a data frame")
  expect_error(sas_proc_contents(df, out = df), "names an output data set")
  # in a session: names, not data frames; data set options on DATA= fail loud
  s <- ct_session()
  expect_error(
    sas_proc_step(s, sas_proc_contents(data = df)),
    "names a data set of the session"
  )
  expect_error(
    sas_proc_step(s, sas_proc_contents(data = sas_dataset("adsl", keep = "age"))),
    class = "sasonr_unsupported"
  )
  expect_error(
    sas_proc_step(s, sas_proc_contents(data = "nosuch")),
    "WORK.NOSUCH.DATA does not exist"
  )
})
