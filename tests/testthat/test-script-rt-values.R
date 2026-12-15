# Values of INTO: macro variables read by the script (script_rt_probe.R,
# macro_value.R; spec 20 D12/Q3) ----------------------------------------------

rtv_run_script <- function(tr, log = "sas") {
  env <- new.env(parent = globalenv())
  txt <- format(sas_script(tr, log = log))
  suppressMessages(eval(parse(text = txt), env))
  sas_work(env$s)
}

rtv_prog <- "
data a; input trtn grp $ x; datalines;
1 A 3
1 B 4
2 C 9
;
proc sql noprint;
  select count(*) into :n1 - :n2 from a group by trtn;
  select x into :lst separated by ' ' from a;
  select max(grp) into :g from a;
quit;
data b;
  set a;
  array bign {2} _temporary_ (&n1 &n2);
  pct = 100 / bign{trtn};
  if x in (&lst, 99) then f = 1;
run;
data c;
  length lab $40;
  set a;
  lab = \"Placebo (N=&n1)\";
  if grp = \"&g\" then h = 1;
run;
"

test_that("INTO: values in ARRAY initial values, IN lists and strings are read by the script", {
  tr <- suppressWarnings(sas_translate(rtv_prog))
  sc <- sas_script(tr)
  txt <- paste(format(sc), collapse = "\n")
  expect_false(grepl("sas_deferred", txt, fixed = TRUE))
  expect_match(txt, 'sas_symget_num("n1", n = 1L)', fixed = TRUE)
  expect_match(txt, 'sas_in(x, c(sas_symget_num("lst"), 99))', fixed = TRUE)
  expect_match(txt, 'paste0("Placebo (N=", sas_symget("n1"), ")")', fixed = TRUE)
  expect_match(txt, "macro = TRUE", fixed = TRUE)
  ref <- sas_run(rtv_prog)$work
  for (log in c("sas", "none")) {
    w <- rtv_run_script(tr, log)
    expect_identical(w[names(ref)], ref)
  }
  expect_identical(ref$b$pct, c(50, 50, 100))
  expect_identical(ref$c$lab, rep("Placebo (N=2)", 3L))
})

test_that("other uses of an INTO: value keep their step as SAS text", {
  code <- "
data a; x = 1; run;
proc sql noprint; select count(*) into :n from a; quit;
data b; set a; y = x * &n; run;
data c; set a; lab = \"N=&n\"; run;
data d; set a; array v {1} _temporary_ (-&n); y = v{1}; run;
data e; set a; z = '&n'; run;
"
  sc <- sas_script(suppressWarnings(sas_translate(code)))
  kind <- vapply(sc, `[[`, "", "kind")
  sas <- vapply(sc, `[[`, "", "sas")
  # an operand of an expression, a new variable's length from the string,
  # a value with a sign
  for (step in c("data b;", "data c;", "data d;")) {
    expect_identical(kind[startsWith(sas, step)], "deferred")
  }
  # no resolution in a single-quoted string: nothing read at run time
  expect_identical(kind[startsWith(sas, "data e;")], "static")
  expect_false(any(grepl("sas_symget", format(sc), fixed = TRUE)))
})

test_that("sas_symget_num() and sas_symget() fail loud on values the step did not assume", {
  s <- sas_session()
  s |>
    sas_deferred(.sas_src = sas_src(1L, "%let a = 1 -2, 3e1; %let b = abc; %let q = %str(x%\"y);"))
  withr::local_options(sasonr.on_error = "abort")
  old <- sasonr:::sas_rt_active(s)
  on.exit(sasonr:::sas_rt_active(old), add = TRUE)
  expect_identical(sas_symget_num("a"), c(1, -2, 30))
  expect_error(sas_symget_num("a", n = 1L), class = "sasonr_unsupported")
  expect_error(sas_symget_num("b"), class = "sasonr_unsupported")
  expect_error(sas_symget_num("nosuch"), class = "sasonr_unsupported")
  expect_identical(sas_symget("b"), "abc")
  expect_error(sas_symget("q"), class = "sasonr_unsupported")
})

test_that("sas_translate() does not page the log", {
  code <- paste(
    "options ps=15;",
    paste(rep("data a; x = 1; run;", 12L), collapse = "\n"),
    sep = "\n"
  )
  expect_no_error(sas_script(sas_translate(code)))
})
