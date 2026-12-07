# The fixed cost of a step in sas_run(): each chunk of program text is
# scanned once, wherever it stands in the program; registry lookups of the
# analyzer are hash lookups with the results of a scan of the registry; the
# execution path never lays out code text.

test_that("lex_tokens() from a later line gives the tokens after that many line feeds", {
  texts <- c(
    "data a; x = 1; /* note */ y = 'it''s'; run;",
    "data b;\n  input x y $;\n  datalines;\n1 a\n2 b\n;\nrun;",
    "* a comment statement;\nproc sql;\n  create table c as select * from a;\nquit;",
    "",
    "\n\n  data d; set a; where x > .5; run;\n"
  )
  for (text in texts) {
    for (first in c(1L, 2L, 37L)) {
      expect_identical(
        lex_tokens(text, first),
        sas_lex(paste0(strrep("\n", first - 1L), text))
      )
    }
  }
  # the line numbers of the messages are those of the program
  msg <- function(code) tryCatch(code, error = conditionMessage)
  expect_identical(
    msg(lex_tokens("data a;\n x = 'open;\nrun;", 12L)),
    msg(sas_lex(paste0(strrep("\n", 11L), "data a;\n x = 'open;\nrun;")))
  )
})

test_that("sas_run() scans each chunk of a program once, not the lines before it", {
  skip_on_cran()
  prog <- function(n) {
    paste(
      c(
        "data base; input id x; datalines;",
        "1 2",
        "2 3",
        ";",
        "run;",
        sprintf("data d%d; set base; z = x * %d; run;", seq_len(n), seq_len(n)),
        sprintf(
          "proc sql; create table s%d as select id, x + %d as v from base; quit;",
          seq_len(n),
          seq_len(n)
        )
      ),
      collapse = "\n"
    )
  }
  scanned <- 0
  orig <- lex_tokens
  local_mocked_bindings(lex_tokens = function(text, first_line = 1L) {
    scanned <<- scanned + sum(nchar(text)) + first_line - 1L
    orig(text, first_line)
  })
  code <- prog(30L)
  res <- sas_run(code)
  expect_identical(res$work$s30$v, c(32, 33))
  # once per chunk: about the program's length (a scan of the line feeds
  # before each chunk, or a second scan of it, at least doubles it)
  expect_lt(scanned / nchar(code), 1.5)
})

test_that("the execution path of sas_run() lays out no code text", {
  local_mocked_bindings(
    cg_format = function(...) stop("code laid out"),
    translation_lay_out = function(...) stop("translation laid out")
  )
  res <- sas_run(paste(
    "data a; input x; datalines;",
    "1",
    "2",
    ";",
    "run;",
    "data b; set a; y = x * 2; if y > 2 then z = 1; run;",
    "proc sql; create table c as select x, y from b where z = 1; quit;",
    sep = "\n"
  ))
  expect_identical(res$work$c$y, 4)
})

test_that("registry lookups give the results of a scan of the registry", {
  fns <- sas_feature_registry("functions")
  fmts <- sas_feature_registry("formats")
  scan_status <- function(kind, name) {
    reg <- sas_feature_registry(if (kind == "function") "functions" else "formats")
    hit <- reg$status[toupper(reg$name) == toupper(name) & reg$kind == kind]
    if (length(hit)) hit[1] else NA_character_
  }
  scan_contexts <- function(name) {
    hit <- fns$contexts[toupper(fns$name) == toupper(name) & fns$kind == "function"]
    if (!length(hit) || is.na(hit[1])) {
      return(character())
    }
    strsplit(hit[1], " ", fixed = TRUE)[[1]]
  }
  scan_counts <- function(name) {
    r <- fns[fns$name == toupper(name), , drop = FALSE]
    if (!nrow(r) || is.na(r$sas_minarg[1]) || !nzchar(r$sas_minarg[1])) {
      return(NULL)
    }
    c(as.numeric(r$sas_minarg[1]), suppressWarnings(as.numeric(r$sas_maxarg[1])))
  }
  names_f <- c(fns$name, tolower(fns$name[1:5]), "NOSUCHFN", "")
  for (nm in names_f) {
    expect_identical(feature_status("function", nm), scan_status("function", nm))
    expect_identical(feature_contexts(nm), scan_contexts(nm))
    expect_identical(registry_arg_counts(nm), scan_counts(nm))
  }
  for (kind in c("format", "informat")) {
    for (nm in c(fmts$name, tolower(fmts$name[1:5]), "NOSUCHFMT")) {
      expect_identical(feature_status(kind, nm), scan_status(kind, nm))
    }
  }
})

test_that("a program's run time grows linearly with its steps", {
  skip_on_cran()
  prog <- function(n) {
    paste(
      c(
        "data base; x = 1; run;",
        sprintf("data d%d; set base; y = x + %d; run;", seq_len(n), seq_len(n))
      ),
      collapse = "\n"
    )
  }
  sas_run(prog(2L))
  # linear gives a ratio of about 4, quadratic about 16; the faster of two
  # runs damps a loaded machine
  t5 <- min(replicate(2, system.time(sas_run(prog(5L)))[["elapsed"]]))
  t20 <- min(replicate(2, system.time(sas_run(prog(20L)))[["elapsed"]]))
  expect_lt(t20 / max(t5, 0.05), 10)
})
