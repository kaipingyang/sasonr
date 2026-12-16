# Printing a result (sasonr_print): the parts by options(sasonr.print = ),
# the HTML document in the viewer only when R runs interactively.

pr_means <- function(...) {
  data.frame(arm = c("A", "A", "B"), aval = c(1, 2, 3)) |>
    sas_proc_means(stats = c(n, mean), class = arm, var = aval, ...)
}

pr_run <- function() {
  sas_run("data a;\n  x = 1;\nrun;\nproc means data=a n mean;\n  var x;\nrun;")
}

# a viewer that records the files it is given, in an interactive session
pr_local_viewer <- function(env = parent.frame()) {
  seen <- new.env()
  seen$files <- character()
  local_mocked_bindings(print_interactive = function() TRUE, .env = env)
  withr::local_options(viewer = function(f) seen$files <- c(seen$files, f), .local_envir = env)
  seen
}

test_that("a procedure result prints the log, the listing and the output data sets by default", {
  withr::local_options(sasonr.print = NULL, sasonr.log_style = "plain")
  m <- pr_means(output = sas_means_output(out = "stats", mean = m))
  expect_snapshot(print(m))
  out <- capture.output(v <- withVisible(print(m)))
  expect_false(v$visible)
  expect_identical(sum(out %in% format(m)) >= length(sas_ods_listing(m)), TRUE)
  withr::local_options(sasonr.print = "all")
  expect_identical(capture.output(print(m)), out)
})

test_that("the log of a procedure result counts its WARNINGs and shows its messages", {
  r <- sasonr:::new_sasonr_proc_result(
    listing = "The MEANS Procedure",
    messages = c("WARNING: a", "NOTE: b")
  )
  withr::local_options(sasonr.print = NULL, sasonr.log_style = "plain")
  out <- capture.output(print(r))
  expect_true(all(c("1 WARNING", "WARNING: a", "NOTE: b", "The MEANS Procedure") %in% out))
  # colours in a terminal with colours, none with sasonr.log_style = "plain"
  withr::local_options(cli.num_colors = 256, sasonr.log_style = NULL)
  expect_true(any(grepl("\033[", capture.output(print(r)), fixed = TRUE)))
})

test_that("\"listing\", \"html\" and \"both\" print the listing alone in a session that is not interactive", {
  m <- pr_means()
  for (mode in c("listing", "html", "both")) {
    withr::local_options(sasonr.print = mode)
    expect_identical(capture.output(print(m)), format(m))
  }
  # a result without printed output: one line
  m2 <- pr_means(
    options = sas_means_options(noprint = TRUE),
    output = sas_means_output(out = "s", mean = m)
  )
  withr::local_options(sasonr.print = "listing")
  expect_identical(capture.output(print(m2)), format(m2))
  withr::local_options(sasonr.print = NULL)
  out <- capture.output(print(m2))
  expect_true(any(grepl("Output data sets", out, fixed = TRUE)))
  expect_true("S: 3 obs, 4 vars" %in% out)
  expect_false(any(grepl("Listing", out, fixed = TRUE)))
})

test_that("the HTML document goes to the viewer only when R runs interactively", {
  m <- pr_means()
  called <- FALSE
  withr::local_options(sasonr.print = NULL, viewer = function(f) called <<- TRUE)
  invisible(capture.output(print(m)))
  expect_false(called)
  seen <- pr_local_viewer()
  # "all": the console parts and the viewer
  out <- capture.output(print(m))
  expect_true(any(grepl("Listing", out, fixed = TRUE)))
  expect_length(seen$files, 1L)
  expect_match(paste(readLines(seen$files[1]), collapse = "\n"), "<table", fixed = TRUE)
  # "html": the viewer only
  withr::local_options(sasonr.print = "html")
  expect_identical(capture.output(print(m)), character())
  expect_length(seen$files, 2L)
  # "both": the listing and the viewer
  withr::local_options(sasonr.print = "both")
  expect_identical(capture.output(print(m)), format(m))
  expect_length(seen$files, 3L)
  # "listing": no viewer
  withr::local_options(sasonr.print = "listing")
  expect_identical(capture.output(print(m)), format(m))
  expect_length(seen$files, 3L)
})

test_that("output without an HTML view prints a note instead of failing", {
  seen <- pr_local_viewer()
  withr::local_options(sasonr.print = NULL)
  r <- sas_run("data a; x = 1; run; proc compare base=a compare=a; run;")
  expect_error(sas_ods_html(r), class = "sasonr_unsupported")
  out <- capture.output(print(r))
  expect_true("HTML view not available for PROC COMPARE" %in% out)
  expect_length(seen$files, 0L)
  withr::local_options(sasonr.print = "html")
  out <- capture.output(print(r))
  expect_true(any(grepl("The COMPARE Procedure", out, fixed = TRUE)))
  expect_true("HTML view not available for PROC COMPARE" %in% out)
  expect_length(seen$files, 0L)
  expect_no_warning(capture.output(print(r)))
})

test_that("a result of sas_run() prints the log, the listing and the WORK data sets by default", {
  withr::local_options(sasonr.print = NULL, sasonr.log_style = "plain")
  r <- pr_run()
  expect_snapshot(print(r))
  seen <- pr_local_viewer()
  out <- capture.output(print(r))
  expect_true(all(
    c("WORK.A: 1 obs, 1 vars", "DATA step (line 1): L1 vectorised", "PROC MEANS (line 4)") %in% out
  ))
  expect_length(seen$files, 1L)
})

test_that("a result of sas_run() follows sasonr.print", {
  r <- pr_run()
  withr::local_options(sasonr.print = "listing")
  expect_identical(capture.output(print(r)), r$listing)
  withr::local_options(sasonr.print = "both")
  expect_identical(capture.output(print(r)), r$listing)
  withr::local_options(sasonr.print = "html")
  expect_identical(capture.output(print(r)), r$listing)
  seen <- pr_local_viewer()
  expect_identical(capture.output(print(r)), character())
  expect_length(seen$files, 1L)
  # a program without procedure output has no HTML document
  r2 <- sas_run("data a; x = 1; run;")
  expect_identical(capture.output(print(r2)), "(no listing)")
  expect_length(seen$files, 1L)
  withr::local_options(sasonr.print = "nonsense")
  expect_error(print(r), "sasonr.print", class = "sasonr_error")
})

test_that("knitr embeds the HTML document; the listing for \"listing\" and without printed output", {
  skip_if_not_installed("knitr")
  m <- pr_means()
  for (mode in list(NULL, "all", "html")) {
    withr::local_options(sasonr.print = mode)
    expect_match(as.character(knitr::knit_print(m)), "<iframe srcdoc=", fixed = TRUE)
  }
  withr::local_options(sasonr.print = "listing")
  expect_identical(capture.output(knitr::knit_print(m)), format(m))
  m2 <- pr_means(options = sas_means_options(noprint = TRUE))
  withr::local_options(sasonr.print = NULL)
  expect_identical(capture.output(knitr::knit_print(m2)), format(m2))
})

test_that("sas_ods_listing() and $html work for program and procedure results", {
  res <- sas_run(
    "data t; input x; datalines;\n1\n2\n;\nrun;\nproc means data=t n; var x; run;",
    on_error = "sas"
  )
  expect_identical(sas_ods_listing(res), res$listing)
  expect_identical(res$html, sas_ods_html(res))
  expect_identical(res$status, "ok")
  m <- sas_proc_means(data.frame(x = 1:3), var = x)
  expect_identical(m$html, sas_ods_html(m))
})

test_that("sections are separated by exactly one blank line", {
  withr::local_options(sasonr.print = "all", cli.num_colors = 1)
  res <- sas_run(
    "data t; input x; datalines;\n1\n2\n;\nrun;\nproc means data=t n; var x; run;",
    on_error = "sas"
  )
  out <- capture.output(print(res))
  blank <- !nzchar(trimws(out))
  expect_false(any(blank[-1] & blank[-length(blank)]))
})
