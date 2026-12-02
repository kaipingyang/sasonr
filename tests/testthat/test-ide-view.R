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
      paste(trimws(sas_format(x, s$meta$trial$formats[[n]])), collapse = "|")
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
    sas_proc_means(var = aval, output = sas_stats_output(out = "m", mean = m))
  expect_identical(sas_view(pr, "m")$m, "2")
})

test_that("a user format missing from the catalog and a strict-gated format fail loud", {
  df <- data.frame(sex = "F")
  attr(df$sex, "format.sas") <- "$SEXF."
  expect_error(sas_view(df), class = "sasonr_unsupported")
  # a format whose registry status is "unsupported" (inst/registry/formats.csv)
  reg <- utils::read.csv(system.file("registry", "formats.csv", package = "sasonr"))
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
