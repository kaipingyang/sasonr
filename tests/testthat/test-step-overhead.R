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
  # every name looked up, compared once per lookup function
  each <- function(nms, f) stats::setNames(lapply(nms, f), nms)
  expect_identical(
    each(names_f, function(nm) feature_status("function", nm)),
    each(names_f, function(nm) scan_status("function", nm))
  )
  expect_identical(each(names_f, feature_contexts), each(names_f, scan_contexts))
  expect_identical(each(names_f, registry_arg_counts), each(names_f, scan_counts))
  names_fmt <- c(fmts$name, tolower(fmts$name[1:5]), "NOSUCHFMT")
  for (kind in c("format", "informat")) {
    expect_identical(
      each(names_fmt, function(nm) feature_status(kind, nm)),
      each(names_fmt, function(nm) scan_status(kind, nm)),
      info = kind
    )
  }
})

test_that("a program's run time grows linearly with its steps", {
  skip_if_not_perf()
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

test_that("a view of WORK reads as a member-by-member copy and keeps its writes", {
  w <- new.env(parent = emptyenv())
  assign("a", data.frame(x = 1:3), envir = w)
  assign("b", data.frame(y = c("u", "v")), envir = w)
  assign(".h", data.frame(z = 1), envir = w)
  ref <- function(work, empty) {
    out <- list()
    for (nm in ls(work, all.names = TRUE)) {
      d <- get(nm, envir = work)
      out[[nm]] <- if (nm %in% empty) d[0, , drop = FALSE] else d
    }
    out
  }
  for (empty in list(character(), "b", c("a", "nosuch"), ".h")) {
    s <- work_stage(w, empty)
    r <- ref(w, empty)
    for (nm in names(r)) {
      expect_identical(s[[nm]], r[[nm]])
      expect_identical(eval(call("$", s, as.name(nm))), r[[nm]])
    }
    expect_null(s[["nosuch"]])
    expect_null(s$nosuch)
    expect_identical(sort(work_view_names(s)), sort(names(r)))
  }
  # writes stay in the view; WORK keeps its members
  s <- work_stage(w, "b")
  s$a <- data.frame(x = 9)
  s[["c"]] <- data.frame(q = 2)
  expect_identical(s$a, data.frame(x = 9))
  expect_identical(s[["c"]], data.frame(q = 2))
  expect_identical(w$a, data.frame(x = 1:3))
  expect_false(exists("c", envir = w, inherits = FALSE))
  expect_identical(sort(work_view_names(s)), c(".h", "a", "b", "c"))
  expect_identical(work_view_names(w), ls(w, all.names = TRUE))
  # EXIST() in a step that runs on a view sees the members of WORK and the
  # step's own writes
  expect_identical(sas_fn_exist(c("a", "c", "d"), .work = s), c(1, 1, 0))
})

test_that("a view of WORK holds no member of WORK", {
  # a step that may be re-run works on a view of WORK; a copy of WORK, member
  # by member in R or at once, made each step cost time proportional to the
  # data sets of WORK (n steps that each write a data set: time n^2)
  w <- new.env(parent = emptyenv())
  df <- data.frame(x = 1)
  for (i in seq_len(20000L)) {
    assign(sprintf("d%d", i), df, envir = w)
  }
  s <- work_stage(w, "d7")
  expect_identical(ls(s, all.names = TRUE), "d7")
  expect_identical(parent.env(s), w)
  expect_identical(nrow(s$d7), 0L)
  expect_identical(s$d19999, df)
})

test_that("script_slice() cuts the step as from the lines of the whole program", {
  ref <- function(text, line, span) {
    lines <- strsplit(paste0(strrep("\n", max(0L, line - 1L)), text), "\n", fixed = TRUE)[[1]]
    l2 <- span[["end_line"]]
    c2 <- span[["end_col"]]
    if (is.na(l2)) {
      l2 <- length(lines)
      c2 <- nchar(lines[l2]) + 1L
    }
    sub("[[:space:]]+$", "", script_cut(lines, span[["line"]], span[["col"]], l2, c2))
  }
  text <- "data a;\n  x = 1;\nrun;\nproc print data=a; run;  \n\n"
  for (line in c(1L, 2L, 40L)) {
    off <- line - 1L
    spans <- list(
      c(line = off + 1L, col = 1L, end_line = off + 3L, end_col = 5L),
      c(line = off + 2L, col = 3L, end_line = off + 2L, end_col = 9L),
      c(line = off + 4L, col = 1L, end_line = NA, end_col = NA),
      c(line = off + 1L, col = 1L, end_line = NA, end_col = NA)
    )
    for (sp in spans) {
      expect_identical(script_slice(text, line, sp), ref(text, line, sp))
    }
  }
  sp <- c(line = 5L, col = 1L, end_line = NA, end_col = NA)
  expect_identical(script_slice("", 5L, sp), ref("", 5L, sp))
})

test_that("the library members are flushed in the order of a sorted ls()", {
  # lib_flush() sorts the few library members (sort(method = "shell")), not
  # all of WORK
  w <- new.env(parent = emptyenv())
  for (nm in c("b.x", "a.Y", "A.b", "work1", "a_b.c", "Z.z", "a.b2", "a.b10", ".h.x")) {
    assign(nm, 1, envir = w)
  }
  keys <- ls(w, sorted = FALSE)
  expect_identical(
    sort(keys[grepl(".", keys, fixed = TRUE)], method = "shell"),
    grep(".", ls(w), fixed = TRUE, value = TRUE)
  )
})
