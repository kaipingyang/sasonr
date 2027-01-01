test_that("OPTIONS, TITLE, FOOTNOTE and LIBNAME translate to verbs with R arguments", {
  prog <- paste(
    "options nocenter ls=100 ps=60 nodate missing='-';",
    "title2 'Single &x';",
    "footnote j=left \"Left\" j=right \"Right\";",
    "title3 bold \"styled\";",
    "libname sdtm \"/tmp\" access=readonly;",
    "title;",
    sep = "\n"
  )
  tr <- sas_translate(prog)
  txt <- paste(as.character(sas_script(tr)), collapse = "\n")
  expect_match(txt, "center = FALSE,", fixed = TRUE)
  expect_match(txt, "linesize = 100,", fixed = TRUE)
  expect_match(txt, "missing = \"-\",", fixed = TRUE)
  expect_match(txt, "\"Single &x\",\n    n = 2L,\n    .resolve = FALSE,", fixed = TRUE)
  expect_match(txt, "c(left = \"Left\", right = \"Right\")", fixed = TRUE)
  expect_match(txt, "sas_global(.sas_src = sas_src(4L, r\"(title3 bold", fixed = TRUE)
  expect_match(txt, "access = \"readonly\"", fixed = TRUE)
  expect_match(txt, "s |> sas_title(.sas_src = sas_src(6L, r\"(title;)\"))", fixed = TRUE)
  # the gap table: the statement kept as SAS text
  gaps <- attr(sas_script(tr), "gaps")
  expect_identical(gaps$kind, "statement option")
  expect_identical(gaps$line, 4L)
})

test_that("a string with a quote or a backslash is written as a raw string", {
  tr <- sas_translate("title 'a \"b\" \\ c';")
  txt <- paste(as.character(sas_script(tr, log = "none")), collapse = "\n")
  expect_match(txt, "r\"(a \"b\" \\ c)\",\n    .resolve = FALSE", fixed = TRUE)
})

test_that("the verbs set what the statements set", {
  s <- sas_session()
  on.exit(sas_session_close(s), add = TRUE)
  s |>
    sas_options(center = FALSE, linesize = 100, missing = "-") |>
    sas_title(c(left = "A", right = "B"), n = 2) |>
    sas_footnote("F")
  expect_identical(s$ods_settings@titles[2], "AB")
  expect_identical(s$options$linesize, 100L)
  expect_false(s$options$center)
  s |> sas_title(n = 2)
  expect_true(is.na(s$ods_settings@titles[2]) || !nzchar(s$ods_settings@titles[2]))
})

test_that("R strings resolve macro references unless .resolve = FALSE", {
  s <- sas_session()
  on.exit(sas_session_close(s), add = TRUE)
  sas_deferred(s, sas_src(1L, "%let trt = Placebo;"))
  s |> sas_title("Arm &trt") |> sas_title("Arm &trt", n = 2, .resolve = FALSE)
  expect_identical(s$ods_settings@titles[1:2], c("Arm Placebo", "Arm &trt"))
})

test_that("arguments that differ from .sas_src stop the verb", {
  s <- sas_session()
  on.exit(sas_session_close(s), add = TRUE)
  expect_error(
    sas_options(s, linesize = 90, .sas_src = sas_src(1L, "options ls=100;")),
    "differ from its `.sas_src`",
    class = "sasonr_error"
  )
  expect_no_error(sas_options(s, linesize = 100, .sas_src = sas_src(1L, "options ls=100;")))
  expect_error(sas_options(s, frobnicate = TRUE), class = "sasonr_error")
  expect_error(sas_options(s, center = 1), class = "sasonr_error")
  expect_error(sas_title(s, "x", n = 11), class = "sasonr_error")
})

test_that("a TITLE inside a PROC step runs before the PROC verb", {
  prog <- paste(
    "data d; g = 'A'; run;",
    "proc freq data=d;",
    "  tables g;",
    "  title 'inner';",
    "run;",
    sep = "\n"
  )
  txt <- paste(as.character(sas_script(sas_translate(prog))), collapse = "\n")
  expect_match(txt, "sas_title(text = \"inner\"", fixed = TRUE)
  expect_lt(
    regexpr("sas_title", txt, fixed = TRUE)[1],
    regexpr("sas_proc_step", txt, fixed = TRUE)[1]
  )
})

test_that("a PROC step that keeps its SAS text keeps its TITLE with it", {
  prog <- paste(
    "data d; g = 'A'; x = 1; run;",
    "proc freq data=d;",
    "  tables g*x;",
    "  title 'T';",
    "  exact;",
    "run;",
    sep = "\n"
  )
  tr <- sas_translate(prog)
  txt <- paste(as.character(sas_script(tr)), collapse = "\n")
  expect_match(txt, "sas_deferred", fixed = TRUE)
  expect_false(grepl("sas_title", txt, fixed = TRUE))
  expect_match(txt, "title 'T';", fixed = TRUE)
})

test_that("an empty quoted TITLE is a title line, an unquoted TITLE cancels it", {
  s <- sas_session()
  on.exit(sas_session_close(s), add = TRUE)
  s |> sas_title("A") |> sas_title("")
  expect_identical(s$ods_settings@titles[1], "'")
  s |> sas_title()
  expect_true(is.na(s$ods_settings@titles[1]) || !nzchar(s$ods_settings@titles[1]))
})
