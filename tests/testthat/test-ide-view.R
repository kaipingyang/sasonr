# The table viewer (spec 13, step 5): the display copy of sas_view() (values
# written with their formats, labels as column labels) and its adapter on
# View(), which is mocked (helper-ide.R for the capabilities).

vw_prog <- "
proc format;
  value $armf 'A' = 'Placebo' 'B' = 'Active';
  value dosef low -< 20 = 'Low' 20 - high = 'High';
run;
data trial;
  length arm $ 6 note $ 8;
  input id arm $ dose visit wt note $;
  label dose = 'Dose (mg)' visit = 'Visit date';
  format arm $armf. visit date9. wt 6.1 note $char8.;
  if id = 3 then dose = .a;
  datalines;
1 A 10 22000 70.25 x
2 B 20 22001 . .
3 A 30 . 80 y
;
run;
"

vw_session <- function(env = parent.frame()) {
  s <- sas_session()
  withr::defer(sas_session_close(s), envir = env)
  sas_run(vw_prog, session = s)
  s
}

# An interactive session in an IDE with a data viewer: the mocked View()
# records its calls in `calls$args`.
vw_local_ide <- function(fail = FALSE, env = parent.frame()) {
  local_ide_clean(env)
  calls <- new.env()
  calls$args <- list()
  local_mocked_bindings(
    ide_interactive = function() TRUE,
    ide_caps = function(refresh = FALSE) fake_caps(),
    ide_view_call = function(df, title) {
      if (fail) {
        stop("no viewer here")
      }
      calls$args[[length(calls$args) + 1L]] <- list(df = df, title = title)
      invisible()
    },
    .env = env
  )
  withr::local_options(
    viewer = function(url, ...) invisible(),
    connectionObserver = NULL,
    knitr.in.progress = NULL,
    sasonr.results_page = FALSE,
    sasonr.markers = FALSE,
    sasonr.connections = FALSE,
    .local_envir = env
  )
  calls
}

test_that("values are written with their formats, as PUT() writes them", {
  s <- vw_session()
  v <- sas_view(s, "trial")
  expect_s3_class(v, "data.frame")
  expect_identical(names(v), c("arm", "note", "id", "dose", "visit", "wt"))
  expect_true(all(vapply(v, is.character, TRUE)))
  # user VALUE formats from the session's catalog
  expect_identical(v$arm, c("Placebo", "Active", "Placebo"))
  # DATE9., w.d, $CHAR8.
  expect_identical(as.vector(v$visit), c("26MAR2020", "27MAR2020", "."))
  expect_identical(v$wt, c("70.3", ".", "80.0"))
  expect_identical(v$note, c("x", "", "y"))
  # no format: BEST12.; missing and special missing as PUT() writes them
  expect_identical(as.vector(v$dose), c("10", "20", "A"))
  expect_identical(v$id, c("1", "2", "3"))
  got <- vapply(
    c("visit", "wt"),
    function(n) {
      x <- sas_work(s)$trial[[n]]
      paste(
        trimws(sas_fmt_apply(x, descriptor_value(sas_meta(s)$trial, "formats", n))),
        collapse = "|"
      )
    },
    ""
  )
  expect_identical(unname(got), c(paste(v$visit, collapse = "|"), paste(v$wt, collapse = "|")))
})

test_that("labels are the label attribute of their columns", {
  s <- vw_session()
  v <- sas_view(s, "work.trial")
  expect_identical(attr(v$dose, "label"), "Dose (mg)")
  expect_identical(attr(v$visit, "label"), "Visit date")
  expect_null(attr(v$id, "label"))
})

test_that("the data set is not changed", {
  s <- vw_session()
  before <- list(work = sas_work(s, trim = FALSE), meta = sas_meta(s))
  sas_view(s, "trial")
  expect_identical(list(work = sas_work(s, trim = FALSE), meta = sas_meta(s)), before)
})

test_that("a session that is not interactive gets the copy and no viewer call", {
  local_ide_clean()
  called <- FALSE
  local_mocked_bindings(ide_view_call = function(df, title) called <<- TRUE)
  s <- vw_session()
  expect_invisible(sas_view(s, "trial"))
  expect_false(called)
})

test_that("an interactive session opens the viewer with the title LIB.MEMBER", {
  calls <- vw_local_ide()
  s <- vw_session()
  v <- sas_view(s, "trial")
  expect_length(calls$args, 1L)
  expect_identical(calls$args[[1]]$title, "WORK.TRIAL")
  expect_identical(calls$args[[1]]$df, v)
})

test_that("sasonr.ide = FALSE and knitr give no viewer call", {
  calls <- vw_local_ide()
  s <- vw_session()
  withr::with_options(list(sasonr.ide = FALSE), sas_view(s, "trial"))
  withr::with_options(list(knitr.in.progress = TRUE), {
    local_mocked_bindings(ide_caps = function(refresh = FALSE) fake_caps(knitr = TRUE))
    sas_view(s, "trial")
  })
  expect_length(calls$args, 0L)
})

test_that("a failing viewer gives a warning and the copy", {
  vw_local_ide(fail = TRUE)
  s <- vw_session()
  expect_warning(v <- sas_view(s, "trial"), class = "sasonr_ide_warning")
  expect_identical(v$arm[1], "Placebo")
})

test_that("a program result, a procedure result and a data frame can be viewed", {
  res <- sas_run(
    "data a; x = 21915; y = 'p'; format x date9.; label y = 'Why'; run;"
  )
  v <- sas_view(res)
  expect_identical(v$x, "01JAN2020")
  expect_identical(attr(v$y, "label"), "Why")
  expect_identical(sas_view(res, "a"), v)
  expect_error(sas_view(res, "b"), class = "sasonr_error")
  # a data frame with the column attributes of sas_work() / haven
  df <- data.frame(d = c(21915, NA), sex = c("F", "M"))
  attr(df$d, "format.sas") <- "DATE9."
  attr(df$sex, "format.sas") <- "$SEXF."
  attr(df$sex, "label") <- "Sex"
  fmts <- sas_proc_format(value = "$sexf 'F' = 'Female' 'M' = 'Male'")
  v <- sas_view(df, .settings = sas_settings(formats = fmts))
  expect_identical(v$d, c("01JAN2020", "."))
  expect_identical(as.vector(v$sex), c("Female", "Male"))
  expect_identical(attr(v$sex, "label"), "Sex")
  # a procedure result's output data set
  pr <- data.frame(arm = c("A", "B"), aval = c(1, 3)) |>
    sas_proc_means(var = aval, output = sas_means_output(out = "m", mean = m))
  expect_identical(sas_view(pr, "m")$m, "2")
})

test_that("a user format missing from the catalog and a strict-gated format fail loud", {
  df <- data.frame(sex = "F")
  attr(df$sex, "format.sas") <- "$SEXF."
  expect_error(sas_view(df), class = "sasonr_unsupported")
  # a format whose registry status is "unsupported" (inst/registry/formats.csv)
  reg <- utils::read.csv(system.file("registry", "formats.csv", package = "sasonr.functions"))
  expect_identical(reg$status[reg$name == "MMDDYYB" & reg$kind == "format"], "unsupported")
  df <- data.frame(x = 21915)
  attr(df$x, "format.sas") <- "MMDDYYB10."
  withr::local_options(sasonr.strict = TRUE)
  expect_error(sas_view(df), class = "sasonr_unsupported")
})

test_that("bad arguments stop", {
  s <- vw_session()
  expect_error(sas_view(s), class = "sasonr_error")
  expect_error(sas_view(s, "a.b.c"), class = "sasonr_error")
  expect_error(sas_view(s, "nope"))
  expect_error(sas_view(1), class = "sasonr_error")
  expect_error(sas_view(s, "trial", .settings = list()), class = "sasonr_error")
})

test_that("the adapter calls the View() of the search path, where an IDE puts its viewer", {
  got <- NULL
  ide <- new.env()
  ide$View <- function(x, title) got <<- list(x = x, title = title)
  attach_fun <- get("attach", envir = baseenv())
  attach_fun(ide, name = "tools:sasonr_test_ide", warn.conflicts = FALSE)
  withr::defer(detach("tools:sasonr_test_ide", character.only = TRUE))
  ide_view_call(data.frame(a = "1"), "WORK.A")
  expect_identical(got$title, "WORK.A")
  expect_identical(got$x, data.frame(a = "1"))
})

test_that("a View() that calls sas_view() again is not followed", {
  local_ide_clean()
  local_mocked_bindings(
    ide_interactive = function() TRUE,
    ide_caps = function(refresh = FALSE) fake_caps()
  )
  withr::local_options(knitr.in.progress = NULL)
  depth <- 0L
  ide <- new.env()
  ide$View <- function(x, title) {
    depth <<- depth + 1L
    sas_view(x)
  }
  attach_fun <- get("attach", envir = baseenv())
  attach_fun(ide, name = "tools:sasonr_test_ide", warn.conflicts = FALSE)
  withr::defer(detach("tools:sasonr_test_ide", character.only = TRUE))
  expect_warning(v <- sas_view(data.frame(a = "1")), class = "sasonr_ide_warning")
  expect_identical(depth, 1L)
  expect_identical(v$a, "1")
  expect_false(isTRUE(ide_env$viewing))
})

test_that("a View() of the workspace is passed over", {
  got <- NULL
  ide <- new.env()
  ide$View <- function(x, title) got <<- title
  attach_fun <- get("attach", envir = baseenv())
  attach_fun(ide, name = "tools:sasonr_test_ide", warn.conflicts = FALSE)
  withr::defer(detach("tools:sasonr_test_ide", character.only = TRUE))
  assign("View", function(x, title) stop("the workspace View"), envir = globalenv())
  withr::defer(rm("View", envir = globalenv()))
  ide_view_call(data.frame(a = "1"), "WORK.A")
  expect_identical(got, "WORK.A")
})

test_that("only the first n observations are written, with a message and the title", {
  calls <- vw_local_ide()
  s <- vw_session()
  withr::local_options(sasonr.view_rows = 2)
  expect_message(v <- sas_view(s, "trial"), class = "sasonr_view_rows")
  expect_identical(nrow(v), 2L)
  expect_identical(as.vector(v$visit), c("26MAR2020", "27MAR2020"))
  expect_identical(calls$args[[1]]$title, "WORK.TRIAL (first 2 of 3)")
  expect_no_message(v <- sas_view(s, "trial", n = Inf))
  expect_identical(nrow(v), 3L)
  expect_identical(calls$args[[2]]$title, "WORK.TRIAL")
  expect_no_message(sas_view(s, "trial", n = 3))
  expect_identical(nrow(suppressMessages(sas_view(s, "trial", n = 0))), 0L)
  expect_error(sas_view(s, "trial", n = 1.5), class = "sasonr_error")
  expect_error(sas_view(s, "trial", n = -1), class = "sasonr_error")
})

test_that("each distinct value is written once, with the values PUT() writes one by one", {
  x <- c(0, -0, 1.5, 1.5, NA, sas_na(".A"), sas_na(".B"), sas_na("._"), 1e15, -2.25)
  for (f in list(NULL, sas_fmt("8.2"), sas_fmt("BEST12."), sas_fmt("DATE9."))) {
    one <- vapply(x, function(v) sas_fmt_apply(v, f), "")
    expect_identical(ide_view_text(x, "num", f), sub("^ +", "", sasonr.functions:::chr_rtrim(one)))
  }
  expect_identical(ide_view_text(x, "num", NULL)[5:8], c(".", "A", "B", "_"))
})

test_that("a user VALUE format with OTHER and $CHAR. with leading blanks", {
  s <- sas_session()
  withr::defer(sas_session_close(s))
  sas_run(
    "
proc format;
  value grp 1 = 'One' other = 'Many';
run;
data b;
  length c $ 6;
  g = 1; c = '  ab'; output;
  g = 7; c = ' x'; output;
  g = .; c = ''; output;
  format g grp. c $char6.;
run;
",
    session = s
  )
  v <- sas_view(s, "b")
  expect_identical(v$g, c("One", "Many", "Many"))
  expect_identical(v$c, c("  ab", " x", ""))
})

test_that("a member without variables gives a data frame without columns", {
  s <- sas_session()
  withr::defer(sas_session_close(s))
  sas_run("data z; run;", session = s)
  v <- sas_view(s, "z")
  expect_identical(ncol(v), 0L)
  expect_identical(nrow(v), nrow(sas_work(s)$z))
})

test_that("the user formats of a program without a session come with its result", {
  res <- sas_run(
    "proc format; value $f 'a' = 'Alpha'; run; data a; y = 'a'; format y $f.; run;"
  )
  expect_identical(sas_view(res)$y, "Alpha")
  # a data frame without the catalog: the error says where formats come from
  df <- data.frame(y = "a")
  attr(df$y, "format.sas") <- "$F."
  expect_error(sas_view(df), "sas_settings\\(formats = \\)", class = "sasonr_unsupported")
})

test_that("an unknown member or library is a sasonr_error", {
  s <- vw_session()
  expect_error(sas_view(s, "nope"), class = "sasonr_error")
  expect_error(sas_view(s, "nolib.nope"), class = "sasonr_error")
})

test_that("special missing values of a transport file show as PUT() writes them", {
  skip_if_not_installed("haven")
  dir <- withr::local_tempdir()
  df <- data.frame(ID = c("01", "02", "03"), AVAL = c(1, haven::tagged_na("a"), NA))
  haven::write_xpt(df, file.path(dir, "adx.xpt"), version = 5, name = "ADX")
  back <- haven::read_xpt(file.path(dir, "adx.xpt"))
  skip_if(is.na(haven::na_tag(back$AVAL[2])), "haven does not keep the tag in this file")
  s <- sas_session()
  withr::defer(sas_session_close(s))
  sas_run(paste0("libname tr xport '", file.path(dir, "adx.xpt"), "';"), session = s)
  expect_identical(sas_view(s, "tr.adx")$AVAL, c("1", "A", "."))
  # the DATA step reads it the same way
  sas_run("data w; set tr.adx; run;", session = s)
  expect_identical(sas_view(s, "w")$AVAL, c("1", "A", "."))
})

test_that("special missing values of .sas7bdat members show as PUT() writes them", {
  skip_if_not_installed("haven")
  dir <- withr::local_tempdir()
  df <- data.frame(NAME = c("a", "b"), V = c(haven::tagged_na("b"), 2))
  suppressWarnings(haven::write_sas(df, file.path(dir, "sm.sas7bdat")))
  back <- haven::read_sas(file.path(dir, "sm.sas7bdat"))
  skip_if(is.na(haven::na_tag(back$V[1])), "haven does not write the tag to .sas7bdat")
  utils::write.csv(
    data.frame(
      memname = "SM",
      varnum = 1:2,
      name = c("NAME", "V"),
      type = c("char", "num"),
      length = c(1, 8),
      format = c("", ""),
      informat = c("", ""),
      label = c("", "")
    ),
    file.path(dir, "sm_meta.csv"),
    row.names = FALSE
  )
  withr::local_options(sasonr.sashelp_dir = dir)
  s <- sas_session()
  withr::defer(sas_session_close(s))
  # SASHELP and a LIBNAME library of .sas7bdat files
  expect_identical(sas_view(s, "sashelp.sm")$V, c("B", "2"))
  sas_run(paste0("libname lb '", dir, "';"), session = s)
  expect_identical(sas_view(s, "lb.sm")$V, c("B", "2"))
})
