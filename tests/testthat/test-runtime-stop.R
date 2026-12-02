# A DATA step stopped at run time (SYMGET of a blank name, an exception)
# and the steps after it: syntax-check mode (OBS=0), its NOTE, NONOTES,
# SYSERR and SYSCC.

rs_run <- function(code) {
  withr::local_options(sasonr.step_notes = TRUE)
  suppressWarnings(sas_run(code, on_error = "sas"))
}

rs_prog <- function(opt, stop_step) {
  c(
    opt,
    "data have; x = 1; run;",
    stop_step,
    "%put @@ e1 syserr=&syserr syscc=&syscc;",
    "data d; set have; z = x + 1; put 'anchor d ' z=; run;",
    "%put @@ e2 syserr=&syserr syscc=&syscc;",
    "proc print data=have; run;",
    "%put @@ end syserr=&syserr syscc=&syscc;"
  )
}

symget_step <- "data c; length y $8; y = symget(' '); run;"

test_that("an execution-time ERROR that stops a DATA step starts syntax-check mode", {
  r <- rs_run(rs_prog("options notes;", symget_step))
  m <- msgs(r)
  k <- which(m == "NOTE: sasonr stopped processing this step because of errors.")
  expect_length(k, 1L)
  expect_equal(
    m[k + 1:3],
    c(
      "NOTE: Due to ERROR(s) above, sasonr set option OBS=0, enabling syntax check mode.",
      "      This prevents execution of subsequent data modification statements.",
      "WARNING: The data set WORK.C may be incomplete.  When this step was stopped there were 1 observations and 1 variables."
    )
  )
  # the DATA step after it is not run: D has no observations, nothing is put
  expect_equal(nrow(r$work$d), 0L)
  expect_true("NOTE: The data set WORK.D has 0 observations and 2 variables." %in% m)
  expect_false(any(grepl("anchor d", m)))
  expect_false(any(grepl("observations read from the data set WORK.HAVE", m)))
  expect_true("@@ e1 syserr=1012 syscc=1012" %in% m)
  expect_true("@@ e2 syserr=3 syscc=1012" %in% m)
  expect_true("@@ end syserr=3 syscc=1012" %in% m)
  expect_identical(r$status, "error")
})

test_that("NONOTES leaves out the NOTEs of a stopped step, not syntax-check mode", {
  for (stop_step in c(symget_step, "data c; z = 2; x = (1 + ; w = 3; run;")) {
    r <- rs_run(rs_prog("options nonotes;", stop_step))
    m <- msgs(r)
    expect_false(any(startsWith(m, "NOTE")))
    expect_true(any(startsWith(m, "WARNING: The data set WORK.C may be incomplete.")))
    expect_equal(nrow(r$work$d), 0L)
    expect_false(any(grepl("anchor d", m)))
    expect_true("@@ e1 syserr=1012 syscc=1012" %in% m)
    expect_true("@@ end syserr=3 syscc=1012" %in% m)
  }
})

test_that("a stopped DATA step under NOSYNTAXCHECK leaves later steps running", {
  r <- rs_run(c(
    "options nosyntaxcheck;",
    "data have; x = 1; run;",
    symget_step,
    "data d; set have; run;"
  ))
  expect_equal(nrow(r$work$d), 1L)
  expect_false(any(grepl("OBS=0", msgs(r))))
  # SYSERR there is not implemented
  expect_error(
    rs_run(c("options nosyntaxcheck;", symget_step, "%put &syserr;")),
    "SYSERR",
    class = "sasonr_unsupported"
  )
})

test_that("a stopped DATA _NULL_ step does not start syntax-check mode", {
  r <- rs_run(c(
    "data have; x = 1; run;",
    "data _null_; y = symget(' '); run;",
    "data d; set have; run;"
  ))
  expect_equal(nrow(r$work$d), 1L)
  expect_false(any(grepl("OBS=0", msgs(r))))
  expect_error(
    rs_run(c("data _null_; y = symget(' '); run;", "%put &syserr;")),
    "SYSERR",
    class = "sasonr_unsupported"
  )
})

test_that("on_error = 'abort' stops at an execution-time ERROR that stops a step", {
  expect_error(sas_run(symget_step, on_error = "abort"), class = "sasonr_runtime_error")
})

test_that("an ERROR that does not stop the step leaves syntax-check mode off", {
  r <- rs_run(c(
    "data have; x = 1; run;",
    "data k; length r $8; r = ksubstr('abcdef', 2, 0); run;",
    "%put @@ e1 syserr=&syserr syscc=&syscc;",
    "data k2; set have; run;"
  ))
  expect_equal(nrow(r$work$k2), 1L)
  expect_true("@@ e1 syserr=0 syscc=0" %in% msgs(r))
})

test_that("a DATA step that ends with an exception starts syntax-check mode at the next step", {
  exc <- "data e; r = constant('EXACTINT', 1e300); run;"
  r <- rs_run(c(
    "data have; x = 1; run;",
    exc,
    "%put @@ e2 syserr=&syserr syscc=&syscc;",
    "data e2; set have; put 'anchor e2 ' x=; run;",
    "proc print data=have; run;",
    "%put @@ end syserr=&syserr syscc=&syscc;"
  ))
  m <- msgs(r)
  expect_true("@@ e2 syserr=20002 syscc=20002" %in% m)
  k <- which(
    m == "NOTE: Due to ERROR(s) above, sasonr set option OBS=0, enabling syntax check mode."
  )
  expect_length(k, 1L)
  expect_equal(m[k + 2L], "NOTE: The data set WORK.E2 has 0 observations and 1 variables.")
  expect_equal(nrow(r$work$e2), 0L)
  expect_false(any(grepl("anchor e2", m)))
  expect_true("@@ end syserr=3 syscc=20002" %in% m)
  # what comes next other than a DATA step that creates a data set fails loud
  expect_error(rs_run(c(exc, "proc print data=e; run;")), "exception", class = "sasonr_unsupported")
  expect_error(rs_run(c(exc, "data _null_; run;")), "exception", class = "sasonr_unsupported")
  expect_error(
    rs_run(c("data _null_; r = constant('EXACTINT', 1e300); run;", "data a; x = 1; run;")),
    "exception",
    class = "sasonr_unsupported"
  )
  # under NONOTES no NOTE, the same data
  r <- rs_run(c("options nonotes;", "data have; x = 1; run;", exc, "data e2; set have; run;"))
  expect_false(any(startsWith(msgs(r), "NOTE")))
  expect_equal(nrow(r$work$e2), 0L)
})

test_that("a program may end with a DATA step exception (no next step)", {
  r <- rs_run("data e; r = constant('EXACTINT', 1e300); run;")
  expect_identical(r$status, "error")
  r2 <- rs_run("data e; r = constant('EXACTINT', 1e300); run;\n%put done;")
  expect_identical(r2$status, "error")
})

test_that("on_error = 'abort' stops at a DATA step exception", {
  expect_error(
    sas_run(
      "data e; r = constant('EXACTINT', 1e300); run;\ndata f; x = 1; run;",
      on_error = "abort"
    ),
    class = "sasonr_runtime_error"
  )
})
