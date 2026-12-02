# The two forms of PROC FORMAT (spec 12 step 4): the procedure returns a
# format catalog; the step adds the formats to the catalog of a session.

fm_prog <- paste0(
  "proc format;\n",
  "  value agegrp low -< 18 = 'Child' 18 -< 65 = 'Adult' 65 - high = 'Senior';\n",
  "  value $sexf 'F' = 'Female' 'M' = 'Male';\n",
  "  invalue yn 'Y' = 1 'N' = 0;\n",
  "  picture pct low - high = '009.9%';\n",
  "run;\n"
)

fm_catalog <- function() {
  sas_proc_format(
    value = "agegrp low -< 18 = 'Child' 18 -< 65 = 'Adult' 65 - high = 'Senior'",
    value = "$sexf 'F' = 'Female' 'M' = 'Male'",
    invalue = "yn 'Y' = 1 'N' = 0",
    picture = "pct low - high = '009.9%'"
  )
}

# The catalog of a session, keyed as a settings object holds it.
fm_session_catalog <- function(s) sas_settings(s)$formats

test_that("the procedure form returns the catalog the program defines", {
  cat1 <- fm_catalog()
  expect_s3_class(cat1, "sasonr_format_catalog")
  expect_setequal(names(cat1), c("value:agegrp", "value:$sexf", "invalue:yn", "value:pct"))
  s <- sas_session()
  invisible(sas_run(fm_prog, session = s))
  ref <- fm_session_catalog(s)
  expect_identical(unclass(cat1)[names(ref)], ref)
  sas_session_close(s)
})

test_that("printing a catalog shows its formats, types and ranges", {
  out <- capture.output(print(fm_catalog()))
  expect_match(out[1], "4 formats", fixed = TRUE)
  expect_true(any(grepl("AGEGRP +VALUE +numeric +3 ranges", out)))
  expect_true(any(grepl("\\$SEXF +VALUE +character +2 ranges", out)))
  expect_true(any(grepl("YN +INVALUE +numeric +2 ranges", out)))
  expect_true(any(grepl("PCT +PICTURE +numeric +1 range$", out)))
  expect_match(capture.output(print(sas_proc_format()))[1], "no formats", fixed = TRUE)
})

test_that("catalogs combine with c(), a later definition replacing an earlier one", {
  a <- sas_proc_format(value = "yn 1 = 'Yes' 0 = 'No'", value = "$sexf 'F' = 'Female'")
  b <- sas_proc_format(value = "yn 1 = 'Y' 0 = 'N'")
  ab <- c(a, b)
  expect_s3_class(ab, "sasonr_format_catalog")
  expect_setequal(names(ab), c("value:yn", "value:$sexf"))
  expect_identical(ab[["value:yn"]], b[["value:yn"]])
  expect_identical(c(a, NULL), a)
  expect_error(c(a, list(x = 1)), class = "sasonr_error")
})

test_that("a catalog in sas_settings() reaches the procedure forms", {
  cat1 <- fm_catalog()
  st <- sas_settings(formats = cat1)
  expect_true(is.list(st$formats))
  expect_false(is.object(st$formats))
  pts <- data.frame(sex = c("F", "M", "F"), age = c(12, 40, 71))
  res <- pts |>
    sas_proc_print(
      options = sas_print_options(noobs = TRUE),
      format = c(sex = "$sexf.", age = "agegrp."),
      .settings = sas_settings(formats = cat1, center = FALSE)
    )
  s <- sas_session(work = list(pts = pts))
  invisible(sas_run(
    paste0(
      "options nocenter;\n",
      fm_prog,
      "proc print data=pts noobs; format sex $sexf. age agegrp.; run;\n"
    ),
    session = s
  ))
  lst <- as.character(sas_listing(res))
  expect_true(any(grepl("Female +Child", lst)))
  ref <- as.character(sas_listing(s))
  expect_identical(trimws(lst[nzchar(trimws(lst))]), trimws(ref[grepl("Female|Male|sex", ref)]))
  sas_session_close(s)
})

test_that("the step form adds the formats to the session as the program does", {
  s1 <- sas_session()
  s1 |>
    sas_proc_step(
      sas_proc_format(
        value = "agegrp low -< 18 = 'Child' 18 -< 65 = 'Adult' 65 - high = 'Senior'",
        value = "$sexf 'F' = 'Female' 'M' = 'Male'",
        invalue = "yn 'Y' = 1 'N' = 0",
        picture = "pct low - high = '009.9%'"
      ),
      .sas_src = sas_src(1:6, fm_prog)
    )
  s2 <- sas_session()
  invisible(sas_run(fm_prog, session = s2))
  expect_identical(fm_session_catalog(s1), fm_session_catalog(s2))
  expect_identical(
    as.character(sas_log(s1, echo = FALSE)),
    as.character(sas_log(s2, echo = FALSE))
  )
  r <- sas_run(
    "data a; length t $ 6; t = put(30, agegrp.); y = input('Y', yn.); run;",
    session = s1
  )
  expect_identical(sas_work(s1)$a$t, "Adult")
  expect_identical(sas_work(s1)$a$y, 1)
  # without .sas_src: the log echoes the statements of the call
  s3 <- sas_session()
  s3 |> sas_proc_step(sas_proc_format(value = "yn 1 = 'Yes' 0 = 'No'"))
  expect_identical(names(fm_session_catalog(s3)), "value:yn")
  expect_true(any(grepl("value yn 1 = 'Yes' 0 = 'No';", sas_log(s3), fixed = TRUE)))
  # a later step replaces a format of the same name
  s3 |> sas_proc_step(sas_proc_format(value = "yn 1 = 'Y' 0 = 'N'"))
  invisible(sas_run("data b; length t $ 3; t = put(1, yn.); run;", session = s3))
  expect_identical(sas_work(s3)$b$t, "Y")
  for (s in list(s1, s2, s3)) {
    sas_session_close(s)
  }
})

test_that("sas_script() writes the step form and the script gives the program's session", {
  prog <- paste0(
    fm_prog,
    "data a;\n  length s $ 6 g $ 6;\n  s = put('F', $sexf.);\n  g = put(30, agegrp.);\n",
    "  y = input('Y', yn.);\nrun;\n"
  )
  r <- sas_run(prog)
  sc <- sas_script(r)
  txt <- paste(script_flat(sc), collapse = "\n")
  expect_match(
    txt,
    "s |> sas_proc_step(sas_proc_format(value = \"agegrp low -< 18 = 'Child'",
    fixed = TRUE
  )
  env <- new.env(parent = globalenv())
  suppressMessages(eval(parse(text = as.character(sc)), env))
  expect_identical(sas_work(env$s), r$work)
  expect_identical(sas_log(env$s, echo = FALSE), sas_log(r, echo = FALSE))
})

test_that("options and statements without an implementation fail loud in both forms", {
  expect_error(
    sas_proc_format(options = sas_format_options(fmtlib = TRUE), value = "yn 1 = 'Yes'"),
    class = "sasonr_unsupported"
  )
  expect_error(
    sas_run("proc format fmtlib; value yn 1 = 'Yes'; run;"),
    class = "sasonr_unsupported"
  )
  expect_error(
    sas_proc_format(options = list(library = "mylib"), value = "yn 1 = 'Yes'"),
    class = "sasonr_unsupported"
  )
  expect_error(sas_proc_format(cntlin = "ctl"), class = "sasonr_unsupported")
  expect_error(sas_proc_format(cntlout = "ctl"), class = "sasonr_unsupported")
  expect_error(sas_proc_format(select = "yn"), class = "sasonr_error")
  expect_error(sas_proc_format(options = list(nosuch = TRUE)), class = "sasonr_error")
  expect_error(sas_proc_format("yn 1 = 'Yes'"), class = "sasonr_error")
  expect_error(
    sas_proc_format(value = "yn (multilabel) 1 = 'Yes'"),
    class = "sasonr_unsupported"
  )
  expect_error(
    sas_proc_format(value = "yn (notsorted) 1 = 'Yes'"),
    class = "sasonr_unsupported"
  )
  expect_error(
    sas_run("proc format; value yn (multilabel) 1 = 'Yes'; run;"),
    class = "sasonr_unsupported"
  )
  s <- sas_session()
  # the session argument moved to the step form
  expect_error(
    s |> sas_proc_format(value = "yn 1 = 'Yes'"),
    "sas_proc_step",
    class = "sasonr_error"
  )
  expect_error(
    s |> sas_proc_step(sas_proc_format(value = "yn 1 = 'Yes'", .settings = sas_settings())),
    class = "sasonr_error"
  )
  expect_error(
    s |>
      sas_proc_step(sas_proc_format(options = list(fmtlib = TRUE), value = "yn 1 = 'Yes'")),
    class = "sasonr_unsupported"
  )
  expect_error(s |> sas_proc_step(sas_proc_format(cntlin = "ctl")), class = "sasonr_unsupported")
  sas_session_close(s)
})

test_that("sas_format_options() takes the implemented options", {
  o <- sas_format_options(library = "work", maxlablen = 8)
  expect_s3_class(o, "sasonr_proc_options")
  expect_s3_class(sas_proc_format(options = o, value = "yn 1 = 'Yes'"), "sasonr_format_catalog")
  expect_error(sas_format_options(maxlablen = "8"), class = "sasonr_error")
})
