test_that("rung-4 procedure templates with dataset-name parameters translate to sas_proc_step", {
  p <- paste(
    "%macro stat1(in_d);",
    "proc means data=&in_d n mean; var height; run;",
    "%mend stat1;",
    "data hts; height = 170; run;",
    "%stat1(hts);",
    sep = "\n"
  )
  sc_obj <- sas_script(sas_translate(p))
  verbs <- vapply(sc_obj, function(z) z$verb, character(1L))
  expect_false("deferred" %in% verbs)
  fn_i <- which(grepl(
    "stat1 <- function(",
    vapply(sc_obj, function(z) z$text, character(1L)),
    fixed = TRUE
  ))
  expect_length(fn_i, 1L)
  fn_lang <- sc_obj[[fn_i]]$lang
  expect_true("sas_proc_step" %in% all.names(fn_lang, functions = TRUE, unique = TRUE))
  expect_true("sas_proc_means" %in% all.names(fn_lang, functions = TRUE, unique = TRUE))
  expect_false("sas_deferred" %in% all.names(fn_lang, functions = TRUE, unique = TRUE))

  air <- Sys.getenv("AIR", path.expand("~/.local/bin/air"))
  skip_if_not(file.exists(air), "air is not installed")
  d <- withr::local_tempdir()
  writeLines(
    c("[format]", "line-width = 80", "indent-width = 2", "persistent-line-breaks = true"),
    file.path(d, "air.toml")
  )
  sc <- as.character(sas_script(sas_translate(p)))
  f <- file.path(d, "script.R")
  writeLines(sc, f)
  expect_identical(system2(air, c("format", shQuote(f))), 0L)
  expect_identical(readLines(f), sc)

  lines <- sc[!grepl("^#", sc)]
  env_s <- new.env(parent = globalenv())
  eval(parse(text = paste(lines, collapse = "\n")), envir = env_s)
  rr <- sas_run(p)
  ws <- sasonr::sas_work(env_s$s)
  expect_identical(sort(names(ws)), sort(names(rr$work)))
  for (nm in names(rr$work)) {
    expect_equal(ws[[nm]], rr$work[[nm]])
  }
  lf <- as.character(sasonr::sas_log(env_s$s))
  lr <- as.character(rr$log)
  ne <- function(x) x[!grepl("^[0-9]+[[:space:]]", x)]
  expect_identical(ne(lf), ne(lr))
})

test_that("rung-4 procedure statement variable parameters use rlang injection by = !!param", {
  p <- paste(
    "%macro srt(in_d, out_d, byv);",
    "proc sort data=&in_d out=&out_d; by &byv; run;",
    "%mend srt;",
    "data raw_a; byv = 2; run;",
    "%srt(raw_a, sorted_a, byv);",
    sep = "\n"
  )
  sc_obj <- sas_script(sas_translate(p))
  verbs <- vapply(sc_obj, function(z) z$verb, character(1L))
  expect_false("deferred" %in% verbs)
  fn_i <- which(grepl(
    "srt <- function(",
    vapply(sc_obj, function(z) z$text, character(1L)),
    fixed = TRUE
  ))
  expect_length(fn_i, 1L)
  fn_lang <- sc_obj[[fn_i]]$lang
  expect_true("sas_proc_sort" %in% all.names(fn_lang, functions = TRUE, unique = TRUE))
  expect_false("sas_deferred" %in% all.names(fn_lang, functions = TRUE, unique = TRUE))

  sc <- as.character(sc_obj)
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

  lines <- sc[!grepl("^#", sc)]
  env_s <- new.env(parent = globalenv())
  eval(parse(text = paste(lines, collapse = "\n")), envir = env_s)
  rr <- sas_run(p)
  ws <- sasonr::sas_work(env_s$s)
  expect_identical(sort(names(ws)), sort(names(rr$work)))
  for (nm in names(rr$work)) {
    expect_equal(ws[[nm]], rr$work[[nm]])
  }
  lf <- as.character(sasonr::sas_log(env_s$s))
  lr <- as.character(rr$log)
  ne <- function(x) x[!grepl("^[0-9]+[[:space:]]", x)]
  expect_identical(ne(lf), ne(lr))
})
