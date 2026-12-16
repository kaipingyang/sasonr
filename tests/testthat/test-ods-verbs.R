# The ODS statements as step verbs (sas_ods_open(), sas_ods_close(),
# sas_ods_output_to(), sas_ods_proclabel()), ODS RESULTS as a no-op and ODS
# PROCLABEL on the results page.

ov_data <- "
data have;
  input x g $;
  datalines;
1 a
2 b
3 a
;
run;
"

ov_listing <- function(prog) {
  r <- sas_run(prog)
  expect_identical(r$status, "ok")
  list(listing = sas_ods_listing(r), log = sas_log(r, echo = FALSE))
}

test_that("ODS RESULTS in every spelling changes neither the log nor the listing", {
  base <- ov_listing(paste0(ov_data, "proc print data=have; run;\nproc print data=have; run;"))
  for (st in c(
    "ods results off;",
    "ods results on;",
    "ods noresults;",
    "ods results;",
    "ods results=off;",
    "ods RESULTS = ON;"
  )) {
    got <- ov_listing(paste0(
      ov_data,
      "proc print data=have; run;\n",
      st,
      "\nproc print data=have; run;"
    ))
    expect_identical(got, base, label = st)
  }
  expect_error(sas_run("ods results maybe;"), class = "sasonr_unsupported")
})

test_that("ODS RESULTS has no call in the script", {
  prog <- paste0(ov_data, "ods results off;\nproc print data=have; run;\nods noresults;")
  for (x in list(sas_translate(prog), sas_run(prog))) {
    txt <- paste(as.character(sas_script(x)), collapse = "\n")
    expect_no_match(txt, "results", ignore.case = TRUE)
    expect_no_match(txt, "sas_global", fixed = TRUE)
  }
})

test_that("ODS PROCLABEL changes neither the log nor the listing", {
  base <- ov_listing(paste0(ov_data, "proc print data=have; run;\nproc print data=have; run;"))
  got <- ov_listing(paste0(
    ov_data,
    "ods proclabel 'Listing of HAVE';\nproc print data=have; run;\nproc print data=have; run;"
  ))
  expect_identical(got, base)
  expect_error(sas_run("ods proclabel;"), class = "sasonr_unsupported")
})

test_that("ODS PROCLABEL names the next procedure step on the results page", {
  local_ide_clean()
  local_mocked_bindings(
    ide_interactive = function() TRUE,
    ide_caps = function(refresh = FALSE) fake_caps()
  )
  withr::local_options(viewer = function(url, ...) NULL, knitr.in.progress = NULL)
  s <- sas_session()
  withr::defer(sas_session_close(s))
  sas_run(
    paste0(
      ov_data,
      "ods proclabel 'Listing of HAVE';\n",
      "proc means data=have; var x; run;\n",
      "proc means data=have; var x; run;\n",
      "ods proclabel 'Query';\n",
      "proc sql; select x from have; quit;"
    ),
    session = s
  )
  m <- ide_results_model(s)
  expect_identical(
    vapply(m, `[[`, "", "label"),
    c("Listing of HAVE", "PROC MEANS", "Query")
  )
  doc <- ide_results_html(m)
  expect_match(doc, ">Listing of HAVE</a>", fixed = TRUE)
  expect_match(doc, ">PROC MEANS</a>", fixed = TRUE)
})

test_that("the ODS verbs run the statements they stand for", {
  d <- withr::local_tempdir()
  f <- file.path(d, "o.html")
  s <- sas_session(work = list(a = data.frame(x = c(2, 1, 3))))
  s |> sas_ods_close("listing")
  s |> sas_ods_open("html", file = f, style = "HTMLBlue")
  s |> sas_ods_output_to(Summary = "m", Means.Summary = "work.m2")
  s |> sas_proc_step(sas_proc_means(data = "a", var = x))
  expect_false(file.exists(f))
  s |> sas_ods_close("html")
  expect_true(file.exists(f))
  w <- sas_work(s)
  expect_identical(w$m, w$m2)
  expect_identical(w$m$x_N, 3)
  # LISTING closed: no listing
  expect_identical(sas_ods_listing(s), character())
  s |> sas_ods_open("listing")
  s |> sas_proc_step(sas_proc_means(data = "a", var = x))
  expect_match(paste(sas_ods_listing(s), collapse = "\n"), "The MEANS Procedure", fixed = TRUE)
  s |> sas_ods_close("_all_")
  expect_false(s$ods_listing)
})

test_that("an ODS verb with .sas_src submits that text when it is the same statement", {
  d <- withr::local_tempdir()
  f <- file.path(d, "o.html")
  s <- sas_session(work = list(a = data.frame(x = 1)))
  src <- sas_src(3L, paste0("ODS HTML  body=\"", f, "\" STYLE=htmlblue ;"))
  s |> sas_ods_open("html", file = f, style = "HTMLBlue", .sas_src = src)
  expect_identical(s$ods_html_file$file, f)
  expect_error(
    s |> sas_ods_close("rtf", .sas_src = sas_src(4L, "ods html close;")),
    "not the ODS statement",
    class = "sasonr_error"
  )
  expect_error(
    s |> sas_ods_output_to(Summary = "m", .sas_src = sas_src(4L, "ods output Summary=n;")),
    "not the ODS statement",
    class = "sasonr_error"
  )
  s |> sas_ods_close("html", .sas_src = sas_src(4L, "ods html close;"))
  expect_true(file.exists(f))
})

test_that("ODS options the verbs do not take fail loud", {
  s <- sas_session()
  expect_error(
    sas_ods_open(s, "html", file = "x.html", style = "Journal"),
    class = "sasonr_unsupported"
  )
  expect_error(sas_ods_open(s, "html", style = "HTMLBlue"), class = "sasonr_unsupported")
  expect_error(sas_ods_open(s, "rtf"), class = "sasonr_unsupported")
  expect_error(
    sas_ods_open(s, "rtf", file = "x.rtf", style = "HTMLBlue"),
    class = "sasonr_unsupported"
  )
  expect_error(sas_ods_open(s, "listing", file = "x.lst"), class = "sasonr_unsupported")
  expect_error(sas_ods_open(s, "html", bodytitle = TRUE), class = "sasonr_unsupported")
  expect_error(sas_ods_open(s, "pdf"), class = "rlang_error")
  expect_error(sas_ods_output_to(s, Summary = "m; data x"), class = "sasonr_unsupported")
  expect_error(sas_ods_output_to(s, "m"), class = "sasonr_error")
  expect_error(sas_ods_output_to(s), class = "sasonr_error")
  expect_error(sas_ods_output_to(s, Summary = "lib.m"), class = "sasonr_unsupported")
  expect_error(sas_ods_proclabel(s, 1), class = "sasonr_error")
})

test_that("a script writes ODS statements as verbs and runs like the program", {
  d <- withr::local_tempdir()
  withr::local_dir(d)
  prog <- paste0(
    ov_data,
    "ods listing close;\n",
    "ods html file='o.html' style=HTMLBlue;\n",
    "ods proclabel 'Summary';\n",
    "ods output Summary=m;\n",
    "proc means data=have; var x; run;\n",
    "ods html close;\n",
    "ods listing;\n",
    "proc means data=have; var x; run;\n",
    "ods _all_ close;\n"
  )
  r <- sas_run(prog)
  html <- readLines("o.html")
  unlink("o.html")
  for (lg in c("sas", "none")) {
    txt <- as.character(sas_script(sas_translate(prog), log = lg))
    one <- gsub("( ", "(", gsub("\n *", " ", paste(txt, collapse = "\n")), fixed = TRUE)
    expect_no_match(one, "sas_global", fixed = TRUE)
    expect_match(one, "sas_ods_close(\"listing\"", fixed = TRUE)
    expect_match(
      one,
      "sas_ods_open(\"html\", file = \"o.html\", style = \"HTMLBlue\"",
      fixed = TRUE
    )
    expect_match(one, "sas_ods_proclabel(\"Summary\"", fixed = TRUE)
    expect_match(one, "sas_ods_output_to(Summary = \"m\"", fixed = TRUE)
    expect_match(one, "sas_ods_close(\"_all_\"", fixed = TRUE)
    env <- new.env()
    eval(parse(text = txt[!grepl("^library\\(", txt)]), env)
    expect_identical(readLines("o.html"), html)
    expect_identical(sas_work(env$s)$m, r$work$m)
    expect_identical(sas_ods_listing(env$s), sas_ods_listing(r))
    unlink("o.html")
  }
  # a translation writes no file
  sas_translate(prog)
  expect_false(file.exists("o.html"))
})

test_that("an ODS statement a macro reference resolves gets the resolved value", {
  d <- withr::local_tempdir()
  withr::local_dir(d)
  prog <- paste0(
    ov_data,
    "%let f = o.html;\nods html file=\"&f\";\nproc print data=have; run;\nods html close;"
  )
  txt <- as.character(sas_script(sas_translate(prog)))
  one <- gsub("( ", "(", gsub("\n *", " ", paste(txt, collapse = "\n")), fixed = TRUE)
  expect_match(one, "sas_ods_open(\"html\", file = \"o.html\"", fixed = TRUE)
  env <- new.env()
  eval(parse(text = txt[!grepl("^library\\(", txt)]), env)
  expect_true(file.exists("o.html"))
})
