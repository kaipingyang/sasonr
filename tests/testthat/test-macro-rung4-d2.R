test_that("accepted rung-4 DATA macros become pure R session-verb functions", {
  p1 <- paste(
    "%macro mkds(dsname, factor);",
    "data &dsname; a = &factor * 2; b = 'x'; run;",
    "%mend mkds;",
    "%mkds(out_d2, 21);",
    sep = "\n"
  )
  sc_obj <- sas_script(sas_translate(p1))
  sc <- as.character(sc_obj)

  verbs <- vapply(sc_obj, function(z) z$verb, character(1L))
  expect_false("deferred" %in% verbs)
  details <- vapply(sc_obj, function(z) z$macro_rung_reason %||% "", character(1L))
  expect_true("translated-session-verbs" %in% details)
  fn_i <- which(vapply(
    sc_obj,
    function(z) grepl(" <- function(", z$text, fixed = TRUE),
    logical(1L)
  ))
  expect_length(fn_i, 1L)
  fn_lang <- sc_obj[[fn_i]]$lang
  expect_true("sas_data_step" %in% all.names(fn_lang, functions = TRUE, unique = TRUE))
  expect_false("sas_deferred" %in% all.names(fn_lang, functions = TRUE, unique = TRUE))

  # air layout check at project settings
  air <- Sys.getenv("AIR", path.expand("~/.local/bin/air"))
  skip_if_not(file.exists(air), "air is not installed")
  d <- withr::local_tempdir()
  writeLines(
    c("[format]", "line-width = 80", "indent-width = 2", "persistent-line-breaks = true"),
    file.path(d, "air.toml")
  )
  f <- file.path(d, "script.R")
  writeLines(sc, f)
  expect_identical(system2(air, c("format", shQuote(f))), 0L)
  expect_identical(readLines(f), sc)
})

test_that("pure rung-4 script runs to the same data, attributes and non-echo log as sas_run", {
  p1 <- paste(
    "%macro mkds(dsname, factor);",
    "data &dsname; a = &factor * 2; b = 'x'; run;",
    "%mend mkds;",
    "%mkds(out_d2, 21);",
    sep = "\n"
  )
  sc <- as.character(sas_script(sas_translate(p1)))
  lines <- sc[!grepl("^#", sc)]
  env_s <- new.env(parent = globalenv())
  eval(parse(text = paste(lines, collapse = "\n")), envir = env_s)
  rr <- sas_run(p1)
  ws <- sasonr::sas_work(env_s$s)
  expect_identical(names(ws), names(rr$work))
  expect_equal(ws[["out_d2"]], rr$work[["out_d2"]])
  lf <- as.character(sasonr::sas_log(env_s$s))
  lr <- as.character(rr$log)
  ne <- function(x) x[!grepl("^[0-9]+[[:space:]]", x)]
  expect_identical(ne(lf), ne(lr))
})

test_that("unproven macro parameters fall back with reason on metadata only", {
  p2 <- paste(
    "%macro suf(ds);",
    "data &ds._t; x = 1; run;",
    "%mend suf;",
    "%suf(alpha1);",
    sep = "\n"
  )
  sc_obj <- sas_script(sas_translate(p2))
  sc <- as.character(sc_obj)
  r4s <- Filter(function(z) identical(z$macro_rung, "rung4"), sc_obj)
  reasons <- vapply(r4s, function(z) (z$r4_proof_reason %||% ""), character(1L))
  expect_true(any(nzchar(reasons)))
  for (z in r4s) {
    if (nzchar(z$r4_proof_reason %||% "")) {
      expect_false(grepl(z$r4_proof_reason, z$text, fixed = TRUE))
    }
  }
})

test_that("sas_macro_symval reads session symbol values without .active", {
  s <- sas_session()
  s <- sas_macro_let(s, d2v = "77")
  expect_identical(sas_macro_symval(s, "d2v"), "77")
  expect_error(sas_macro_symval(s, "no_such_var"), "not set in the session")
  expect_false(".active" %in% all.names(body(sas_macro_symval), functions = TRUE))
})
