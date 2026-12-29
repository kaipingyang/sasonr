# The translator writes the declared-input form of the DATA step (spec 12
# section 9.1, section 13 step 6): sas_data_step(data =, set = / merge =, by =,
# \(df) ..., .sas_src =). sas_run() runs the same function through the same
# shell; other steps keep the function of `work` with a comment saying why.

tr_prog <- paste(
  "data a; input ID Xv C $; datalines;",
  "1 2 a",
  "1 . b",
  "2 5 c",
  ";",
  "data b; set a; by id; y = xv + 1; if first.id then f = 1; length z $ 4; z = c; label y = 'Y';",
  "  if xv > 1; run;",
  "data t; do until (last.id); set a; by id; tot = sum(tot, xv); end; run;",
  "data m; merge a(in = ina) t(in = inb); by id; if ina; run;",
  "data e; set a end = eof; n + 1; if eof then output; run;",
  "data w; set a; where xv > 1; run;",
  sep = "\n"
)

tr_script_text <- function(r) {
  paste(as.character(sas_script(r)), collapse = "\n")
}

tr_run_script <- function(txt) {
  env <- new.env(parent = globalenv())
  suppressMessages(eval(parse(text = txt, keep.source = FALSE), env))
  env$s
}

test_that("SET, MERGE, END= and DOW steps are written in the declared-input form", {
  r <- sas_run(tr_prog)
  txt <- tr_script_text(r)
  expect_match(txt, 'data = "b",\n    set = "a",\n    by = id,\n    \\(df) {', fixed = TRUE)
  expect_match(txt, "dow = TRUE,", fixed = TRUE)
  expect_match(txt, "merge = list(", fixed = TRUE)
  expect_match(txt, 'sas_dataset("a", in_var = ina)', fixed = TRUE)
  expect_match(txt, 'end = "eof",', fixed = TRUE)
  expect_match(
    txt,
    'attrs = sas_attrs(y = sas_num(label = "Y"), z = sas_char(length = 4L))',
    fixed = TRUE
  )
  expect_match(txt, ".when = sas_true(eof)", fixed = TRUE)
  # every step of the form has its SAS text
  expect_equal(lengths(regmatches(txt, gregexpr("\\(df) {", txt, fixed = TRUE))), 5L)
  # the others keep the function of WORK, with the reason
  expect_match(
    txt,
    "# a function of WORK, not of declared inputs: reading with INPUT",
    fixed = TRUE
  )
})

test_that("the script of the form gives WORK, the log and the listing of sas_run()", {
  r <- sas_run(tr_prog)
  s <- tr_run_script(tr_script_text(r))
  expect_identical(sas_work(s), r$work)
  expect_identical(unclass(sas_log(s)), unclass(sas_log(r)))
})

test_that("SET of several data sets and IN= are written in the declared-input form", {
  prog <- paste(
    "data a; input id xv; datalines;",
    "1 2",
    "2 5",
    ";",
    "data a2; set a; run;",
    "data b; set a a2; y = xv + 1; run;",
    "data c; set a(in=ina) a2(in=ina2); y = xv + 1; run;",
    sep = "\n"
  )
  r <- sas_run(prog)
  txt <- tr_script_text(r)
  expect_match(txt, 'data = "b",\n    set = c("a", "a2"),', fixed = TRUE)
  expect_match(txt, 'set = list(', fixed = TRUE)
  expect_match(txt, 'sas_dataset("a", in_var = ina)', fixed = TRUE)
  expect_match(txt, 'sas_dataset("a2", in_var = ina2)', fixed = TRUE)
  expect_false(grepl("sas_rt_ds", txt, fixed = TRUE))
  s <- tr_run_script(txt)
  expect_identical(sas_work(s), r$work)
  expect_identical(unclass(sas_log(s)), unclass(sas_log(r)))
})

test_that("KEEP=, DROP= and RENAME= are written in the declared-input form", {
  prog <- paste(
    "data a; id = 1; x = 2; z = 3; run;",
    "data b; set a(keep=id x); run;",
    "data c; set a(drop=z); run;",
    "data d; set a(rename=(x=y)); run;",
    "data e; set a(keep=id x rename=(x=y)); run;",
    sep = "\n"
  )
  r <- sas_run(prog)
  txt <- tr_script_text(r)
  expect_match(txt, 'set = sas_dataset("a", keep = c("id", "x"))', fixed = TRUE)
  expect_match(txt, 'set = sas_dataset("a", drop = c("z"))', fixed = TRUE)
  expect_match(txt, 'set = sas_dataset("a", rename = c(y = x))', fixed = TRUE)
  expect_match(
    txt,
    'set = sas_dataset("a", keep = c("id", "x"), rename = c(y = x))',
    fixed = TRUE
  )
  expect_false(grepl("sas_rt_ds", txt, fixed = TRUE))
  s <- tr_run_script(txt)
  expect_identical(sas_work(s), r$work)
  expect_identical(unclass(sas_log(s)), unclass(sas_log(r)))
})

test_that("WHERE=, WHERE statements, FIRSTOBS= and OBS= are written in the declared-input form", {
  prog <- paste(
    "data a; x = 1; s = 'a'; run;",
    "data b; set a(where=(x > 1)); run;",
    "data c; set a; where x > 1; run;",
    "data d; set a(firstobs=1 obs=1); run;",
    sep = "\n"
  )
  r <- sas_run(prog)
  txt <- tr_script_text(r)
  expect_match(txt, 'set = sas_dataset("a", where = sas_expr("x > 1"))', fixed = TRUE)
  expect_match(txt, 'set = sas_dataset("a", firstobs = 1, obs = 1)', fixed = TRUE)
  expect_false(grepl("sas_rt_ds", txt, fixed = TRUE))
  s <- tr_run_script(txt)
  expect_identical(sas_work(s), r$work)
  expect_identical(unclass(sas_log(s)), unclass(sas_log(r)))
})

test_that("WHERE OF lists and IS NOT NULL are written back", {
  e <- sas_parse_expr("sum(of x1-x3) > 1", where = TRUE)
  expect_identical(sasonr:::where_code_text(e), "SUM(of x1-x3) > 1")
  chk <- sasonr:::where_code_checked(e)
  expect_identical(chk$code, "SUM(of x1-x3) > 1")
  expect_identical(chk$norm, "SUM(of)>1")

  prog <- paste(
    "data flags; input id nd; datalines;",
    "1 .",
    "3 1",
    ";",
    "run;",
    "data a; set flags(where=(nd is not null)); run;",
    sep = "\n"
  )
  r <- sas_run(prog)
  txt <- tr_script_text(r)
  expect_match(
    txt,
    'set = sas_dataset("flags", where = sas_expr("nd is not missing"))',
    fixed = TRUE
  )
  expect_false(grepl("sas_rt_ds", txt, fixed = TRUE))
  s <- tr_run_script(txt)
  expect_identical(sas_work(s), r$work)
})

test_that("a WHERE text that does not parse back falls back to the function of WORK", {
  prog <- paste(
    "data a; d = '01JAN2020'd; run;",
    "data b; set a; where d = '01JAN2020'd; run;",
    sep = "\n"
  )
  r <- sas_run(prog)
  txt <- tr_script_text(r)
  expect_match(txt, "a WHERE expression that cannot be written back", fixed = TRUE)
  expect_false(grepl('where = sas_expr("d = ', txt, fixed = TRUE))
  s <- tr_run_script(txt)
  expect_identical(sas_work(s), r$work)
  expect_identical(unclass(sas_log(s)), unclass(sas_log(r)))
})

test_that("a self-named SET step keeps formats through the declared form", {
  prog <- paste(
    "data a; x = 0; format x datetime20.; run;",
    "data a; set a; keep x; rename x=y; run;",
    sep = "\n"
  )
  r <- sas_run(prog)
  expect_identical(toupper(r$meta$a$formats$y$text), "DATETIME20.")
  txt <- tr_script_text(r)
  s <- tr_run_script(txt)
  expect_identical(sas_work(s), r$work)
  expect_identical(unclass(sas_log(s)), unclass(sas_log(r)))
  expect_identical(toupper(sas_meta(s)$a$formats$y$text), "DATETIME20.")
})

test_that("sas_run() runs the declared-input form through the shell", {
  n <- 0L
  real <- ds_form_exec
  local_mocked_bindings(ds_form_exec = function(work, symtab, spec) {
    expect_true(spec$translated)
    n <<- n + 1L
    real(work, symtab, spec)
  })
  sas_run(tr_prog)
  expect_equal(n, 5L)
})

test_that("a data error in the form re-runs the step row by row, as before", {
  prog <- "data a; input x y; datalines;\n1 0\n2 1\n;\ndata b; set a; z = x / y; run;"
  r <- sas_run(prog)
  expect_match(
    paste(sas_log(r), collapse = "\n"),
    "Division by zero detected at line 5 column",
    fixed = TRUE
  )
  expect_identical(r$work$b$z, c(NA, 2))
  s <- tr_run_script(tr_script_text(r))
  expect_identical(sas_work(s), r$work)
  # the step that ran row by row is written as its row-by-row code
  expect_match(tr_script_text(r), "the step ran row by row (a data error)", fixed = TRUE)
  # translated without running, the same step is in the form
  txt <- tr_script_text(sas_translate(prog))
  expect_match(txt, 'data = "b",\n    set = "a",', fixed = TRUE)
  s2 <- tr_run_script(txt)
  expect_identical(sas_work(s2), r$work)
  expect_identical(unclass(sas_log(s2)), unclass(sas_log(r)))
})

test_that("forced row-by-row runs keep the function of WORK", {
  r <- sas_run(tr_prog, level = "L3")
  txt <- tr_script_text(r)
  expect_false(grepl("\\(df) {", txt, fixed = TRUE))
  expect_identical(r$work, sas_run(tr_prog)$work)
})

test_that("an edited function is run as written by hand (display names)", {
  r <- sas_run(tr_prog)
  txt <- tr_script_text(r)
  # the translation reads the stored names; edited, the function sees the
  # display names and `xv` is not found
  txt2 <- sub("y = sas_add(xv, 1", "y = sas_add(xv, 2", txt, fixed = TRUE)
  expect_error(tr_run_script(txt2), "xv")
})

# lower-case names: an edited function reads the same names as its translation
tr_lc <- "data a; input id xv; datalines;\n1 2\n1 .\n2 5\n;\n"

test_that("an edited function runs as written, never re-run from .sas_src", {
  txt <- tr_script_text(sas_translate(paste0(tr_lc, "data b; set a; by id; y = xv + 1; run;")))
  txt2 <- sub("sas_add(xv, 1,", "sas_add(xv, 100,", txt, fixed = TRUE)
  expect_false(identical(txt, txt2))
  s <- tr_run_script(txt2)
  # the edited values, the missing value included (it made the SAS text run)
  expect_identical(sas_work(s)$b$y, c(102, NA, 105))
  txt <- tr_script_text(sas_translate(paste0(tr_lc, "data b; set a; y = xv * 0.1; run;")))
  s <- tr_run_script(sub("sas_mul(xv, 0.1,", "sas_mul(xv, 0.25,", txt, fixed = TRUE))
  expect_identical(sas_work(s)$b$y, c(2, NA, 5) * 0.25)
})

test_that("a data error in an edited function is a placeless NOTE and a warning", {
  txt <- tr_script_text(sas_translate(paste0(tr_lc, "data b; set a; y = xv / 2; run;")))
  expect_match(txt, "sas_div(xv, 2", fixed = TRUE)
  # the edit drops the place of the operator too: a function written by hand
  txt2 <- sub("sas_div\\(xv, 2, .at = [^)]*\\)\\)", "sas_div(xv, 0)", txt)
  expect_false(identical(txt, txt2))
  expect_warning(s <- tr_run_script(txt2), class = "sasonr_data_error")
  expect_identical(sas_work(s)$b$y, c(NA_real_, NA_real_, NA_real_))
  log <- paste(sas_log(s), collapse = "\n")
  expect_match(log, "NOTE: Division by zero detected.", fixed = TRUE)
  expect_false(grepl("Division by zero detected at line", log, fixed = TRUE))
  # no values of the variables (only a row-by-row run writes them)
  expect_false(grepl("_ERROR_=1", log, fixed = TRUE))
})

test_that("the translation check compares constants to the last bit", {
  lang <- cg_fn(alist(df = ), rlang::call2("{", rlang::call2("sas_mul", quote(x), 0.1)))
  same <- eval(parse(text = "function(df) { sas_mul(x, 0.1) }", keep.source = TRUE)[[1]])
  near <- eval(parse(text = "function(df) { sas_mul(x, 0.10000000000000002) }")[[1]])
  expect_true(ds_form_same_fn(same, lang))
  expect_false(ds_form_same_fn(near, lang))
})

test_that("the comment above a function of WORK says why the form does not fit", {
  pre <- paste0(tr_lc, "data a2; set a; run;\n")
  why <- function(step) {
    txt <- tr_script_text(sas_translate(paste0(pre, step)))
    w <- regmatches(txt, gregexpr("# a function of WORK, not of declared inputs: [^\n]*", txt))[[1]]
    sub("^# a function of WORK, not of declared inputs: ", "", w[length(w)])
  }
  expect_equal(why("data b; merge a a2 end = e; by id; run;"), "END= on MERGE")
  expect_equal(why("data b; set a; by descending id; run;"), "BY DESCENDING")
  expect_equal(
    why("data b(label = 'B'); set a; run;"),
    "data set options on the DATA statement"
  )
  expect_equal(
    why("data b; set a; y = symget('m'); run;"),
    "the step uses the session (macro variables, titles or attributes at run time)"
  )
  expect_equal(
    why("data b; do until (last.id); set a; by id; output; end; run;"),
    "a DOW loop that does not write one row per BY group"
  )
  expect_equal(
    why("data b; do until (last.id); set a; by id; t = sum(t, xv); end; if t > 3; run;"),
    "a DOW loop with a subsetting IF or DELETE"
  )
  expect_equal(why("data b; set a; stop; run;"), "a STOP statement ends the step")
  # MERGE without BY runs row by row
  expect_equal(why("data b; merge a a2; run;"), "a row-by-row (L3) step")
})

test_that("a SAS function is called directly with its place, which places its NOTE", {
  expect_true(all(vapply(
    grep("^sas_fn_", getNamespaceExports("sasonr.functions"), value = TRUE),
    function(f) ".at" %in% names(formals(getExportedValue("sasonr.functions", f))),
    NA
  )))
  # LGAMMA had no `.at` before every sas_fn_* took one
  txt <- tr_script_text(sas_translate(paste0(tr_lc, "data b; set a; w = lgamma(-xv); run;")))
  expect_match(
    txt,
    "w = sas_fn_lgamma(sas_neg(xv, .at = c(6L, 28L)), .at = c(6L, 20L))",
    fixed = TRUE
  )
  expect_no_match(txt, "fn_call", fixed = TRUE)
  s <- tr_run_script(txt)
  expect_identical(sas_work(s)$b$w, rep(NA_real_, 3))
  log <- as.character(sas_log(s))
  expect_true(any(grepl(
    "Invalid argument to function LGAMMA(-2) at line 6 column 20.",
    log,
    fixed = TRUE
  )))
  # by hand, without a place
  expect_identical(sas_fn_lgamma(1), 0)
})
