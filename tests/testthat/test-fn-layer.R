# Calls of the function layer (R/zzz_fn_layer.R), direct or inside a submission, pass the same gates as
# the functions in a SAS program: the feature registry (strict mode), the
# format registry for PUT()/INPUT(), the argument domain of the policy table,
# and data errors as warnings of class sasonr_data_error.

fn_layer_exports <- function() {
  fn <- grep("^sas_fn_", getNamespaceExports("sasonr.functions"), value = TRUE)
  # a replacement function (`sas_fn_substr<-`) is the left-hand SUBSTR
  # assignment, not a SAS function call
  fn[!endsWith(fn, "<-")]
}


test_that("calls inside a submission are not checked twice", {
  res <- sas_run("data a; y = sqrt(-1); z = put(3.14159, 8.2); w = round(2.5); run;")
  expect_true(is.na(res$work$a$y))
  expect_identical(res$work$a$z, "    3.14")
  expect_identical(sum(grepl("Invalid argument to function SQRT", msgs(res))), 1L)
  # options(sasonr.strict = FALSE): the analyzer and the run-time gate of the
  # same call give one warning and one feature in the end-of-submission NOTE
  withr::local_options(sasonr.strict = FALSE)
  w <- character()
  res <- withCallingHandlers(
    sas_run("data a; do i = 1 to 3; y = exp(i); end; run;"),
    sasonr_strict_warning = function(c) {
      w <<- c(w, conditionMessage(c))
      invokeRestart("muffleWarning")
    }
  )
  expect_length(w, 1L)
  expect_identical(sum(grepl("function EXP", msgs(res))), 1L)
})

test_that("a sas_fn_* call in an argument is checked as a call of its own", {
  # strict mode: the inner approximate function fails loud
  expect_error(sas_fn_sqrt(sas_fn_exp(1)), class = "sasonr_strict_error")
  # plain R: the data error of the inner call is one warning
  w <- character()
  v <- withCallingHandlers(
    sas_fn_sqrt(sas_fn_log(-1)),
    sasonr_data_error = function(c) {
      w <<- c(w, conditionMessage(c))
      invokeRestart("muffleWarning")
    }
  )
  expect_true(is.na(v))
  expect_identical(w, "Invalid argument to function LOG(-1).")
  # a hand-written step: the NOTE of the inner call in the log, once
  s <- sas_session()
  sas_data_step(
    s,
    "b",
    \(work) {
      work$b <- tibble::tibble(y = sas_fn_sqrt(sas_fn_log(c(1, -1))))
    },
    .sas_src = sas_src(1L, "data b; y = 1; run;"),
    level = "L3"
  )
  expect_identical(sum(grepl("Invalid argument to function LOG", sas_log(s))), 1L)
  # translated code: as before, one NOTE with its place
  res <- sas_run("data a; y = sqrt(log(-1)); run;")
  expect_identical(
    sum(grepl("Invalid argument to function LOG(-1) at line 1 column 18", msgs(res), fixed = TRUE)),
    1L
  )
})

test_that("%SYSFUNC and PROC SQL calls write their NOTE once", {
  withr::local_options(sasonr.step_notes = TRUE)
  res <- sas_run("%put %sysfunc(mdy(13, 1, 2020));")
  expect_identical(sum(grepl("during %SYSFUNC function execution", msgs(res), fixed = TRUE)), 1L)
  expect_false(any(grepl("Invalid argument to function MDY", msgs(res), fixed = TRUE)))
  # (a call with a NOTE on a row of a PROC SQL query fails loud)
  expect_error(
    sas_run(
      "data a; x = -1; output; x = 4; output; run;
       proc sql; create table b as select mdy(x, 1, 2020) as y from a; quit;",
      on_error = "abort"
    ),
    class = "sasonr_unsupported"
  )
  res <- sas_run(
    "data a; x = 1; run;
     proc sql; create table b as select mdy(13, 1, 2020) as y from a; quit;"
  )
  expect_identical(sum(grepl("Invalid argument to function MDY", msgs(res), fixed = TRUE)), 1L)
  expect_identical(res$work$b$y, NA_real_)
})


test_that("calls of a hand-written step pass the checker; messages go to the log", {
  s <- sas_session()
  # strict mode: an approximate function fails loud in a step form too
  expect_error(
    sas_data_step(
      s,
      "b",
      \(work) {
        work$b <- tibble::tibble(y = sas_fn_exp(1))
      },
      .sas_src = sas_src(1L, "data b; y = 1; run;"),
      level = "L3"
    ),
    class = "sasonr_strict_error"
  )
  # a data error is a log event of the step, not an R warning
  s <- sas_session()
  expect_no_warning(
    sas_data_step(
      s,
      "b",
      \(work) {
        work$b <- tibble::tibble(y = sas_fn_sqrt(c(4, -1)))
      },
      .sas_src = sas_src(1L, "data b; y = 1; run;"),
      level = "L3"
    )
  )
  expect_identical(sas_work(s)$b$y, c(2, NA))
  expect_identical(sum(grepl("Invalid argument to function SQRT", sas_log(s))), 1L)
})
