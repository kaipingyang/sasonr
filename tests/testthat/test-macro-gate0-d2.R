test_that("narrow Gate 0 translates value-reading steps and defers only interleave expansion", {
  p <- paste(
    "%let o = 0;",
    "%macro miv;",
    "data _null_; call symputx('iv1', 4); run;",
    "%if &iv1 = 4 %then %let o = 42;",
    "%mend miv;",
    "%miv;",
    "data indep1; x = 11; run;",
    "data dep1; v = &o; run;",
    "data indep2; y = 23; run;",
    sep = "\n"
  )
  sc_obj <- sas_script(sas_translate(p))
  verbs <- vapply(sc_obj, function(z) z$verb, character(1L))
  expect_identical(sum(verbs == "data"), 3L)
  expect_identical(sum(verbs == "deferred"), 1L)
  expect_true("sas_macro_let" %in% verbs)
  expect_true(
    "interleave-session-step" %in%
      vapply(sc_obj, function(z) z$macro_rung_reason %||% "", character(1L))
  )

  def_lines <- sort(unique(unlist(
    lapply(sc_obj[verbs == "deferred"], function(z) z$sas_lines),
    use.names = FALSE
  )))
  expect_false(7L %in% def_lines)
  expect_false(8L %in% def_lines)
  expect_false(9L %in% def_lines)

  sc <- as.character(sas_script(sas_translate(p)))
  expect_true(any(grepl("sas_macro_symval", sc, fixed = TRUE)))
  lines <- sc[!grepl("^#", sc)]
  env_s <- new.env(parent = globalenv())
  eval(parse(text = paste(lines, collapse = "\n")), envir = env_s)
  rr <- sas_run(p)
  ws <- sasonr::sas_work(env_s$s)
  expect_identical(sort(names(ws)), sort(names(rr$work)))
  for (nm in names(rr$work)) {
    expect_equal(ws[[nm]], rr$work[[nm]])
  }
  expect_identical(sas_macro_symval(env_s$s, "o"), "42")
  lf <- as.character(sasonr::sas_log(env_s$s))
  lr <- as.character(rr$log)
  ne <- function(x) x[!grepl("^[0-9]+[[:space:]]", x)]
  expect_identical(ne(lf), ne(lr))
})

test_that("iv1 out_a step translates with run-time macro read and matches sas_run work", {
  p <- paste(
    "%let o = 0;",
    "%macro miv;",
    "data _null_; call symputx('iv1', 4); run;",
    "%if &iv1 = 4 %then %let o = 42;",
    "%mend miv;",
    "%miv;",
    "data out_a; v = &o; run;",
    sep = "\n"
  )
  sc_obj <- sas_script(sas_translate(p))
  verbs <- vapply(sc_obj, function(z) z$verb, character(1L))
  expect_true("data" %in% verbs)
  sc <- as.character(sc_obj)
  expect_true(any(grepl("sas_macro_symval", sc, fixed = TRUE)))
  lines <- sc[!grepl("^#", sc)]
  env_s <- new.env(parent = globalenv())
  eval(parse(text = paste(lines, collapse = "\n")), envir = env_s)
  rr <- sas_run(p)
  ws <- sasonr::sas_work(env_s$s)
  expect_equal(ws[["out_a"]], rr$work[["out_a"]])
  expect_identical(sas_macro_symval(env_s$s, "o"), "42")
})

test_that("nested or macro-logic interleave output stays on safe run-time path and matches run", {
  p_iv2 <- paste(
    "%macro miv2;",
    "data _null_; call symputx('iv2', 7); run;",
    "%if &iv2 = 7 %then %do; data w7; z = 1; run; %end;",
    "%mend miv2;",
    "%miv2;",
    sep = "\n"
  )
  sc <- as.character(sas_script(sas_translate(p_iv2)))
  lines <- sc[!grepl("^#", sc)]
  env_s <- new.env(parent = globalenv())
  eval(parse(text = paste(lines, collapse = "\n")), envir = env_s)
  rr <- sas_run(p_iv2)
  expect_identical(names(sasonr::sas_work(env_s$s)), names(rr$work))
  expect_identical(as.character(sasonr::sas_log(env_s$s)), as.character(rr$log))
})
