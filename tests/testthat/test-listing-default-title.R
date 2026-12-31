# The default title: TITLE1 "The sasonr System", sasonr's counterpart of the
# default title of SAS; TITLE; clears it, TITLE2 keeps it.

dt_lst <- function(code) {
  withr::local_options(sasonr.default_title = NULL)
  withr::local_envvar(SASONR_DEFAULT_TITLE = NA)
  sas_run(paste("options nocenter;", code))$listing
}

dt_print <- "data a; x = 1; run; proc print data=a noobs; run;"

test_that("a new session heads its listing with TITLE1 The sasonr System", {
  x <- dt_lst(dt_print)
  expect_identical(x[1:4], c("The sasonr System", "", "x", ""))
  expect_identical(sum(grepl("System", x, fixed = TRUE)), 1L)
})

test_that("TITLE; without text clears the default title", {
  x <- dt_lst(paste("title;", dt_print))
  expect_identical(x[1:2], c("x", ""))
  expect_false(any(grepl("sasonr System", x, fixed = TRUE)))
})

test_that("TITLE2 keeps the default TITLE1, TITLE1 replaces it", {
  x <- dt_lst(paste("title2 'Second';", dt_print))
  expect_identical(x[1:3], c("The sasonr System", "Second", ""))
  x <- dt_lst(paste("title 'First';", dt_print))
  expect_identical(x[1:2], c("First", ""))
})

test_that("the default title also heads PROC MEANS and PROC FREQ pages", {
  for (p in c("proc means data=a n; var x; run;", "proc freq data=a; tables x; run;")) {
    x <- dt_lst(paste("data a; x = 1; run;", p))
    expect_identical(x[1:2], c("The sasonr System", ""))
  }
})

test_that("sasonr.default_title and SASONR_DEFAULT_TITLE set or remove the default title", {
  withr::local_envvar(SASONR_DEFAULT_TITLE = NA)
  withr::local_options(sasonr.default_title = NULL)
  expect_identical(sas_settings()@titles, "The sasonr System")
  s <- sas_session()
  on.exit(sas_session_close(s), add = TRUE)
  expect_identical(session_settings(s)@titles, "The sasonr System")
  withr::with_options(list(sasonr.default_title = "Study X"), {
    expect_identical(sas_settings()@titles, "Study X")
  })
  withr::with_options(list(sasonr.default_title = ""), {
    expect_identical(sas_settings()@titles, character())
  })
  withr::with_envvar(c(SASONR_DEFAULT_TITLE = ""), {
    expect_identical(sas_settings()@titles, character())
  })
})
