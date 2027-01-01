script_prog <- "
options nonotes;
title 'Ages';
data adsl;
  input usubjid $ age sex $;
  length grp $4;
  if age >= 65 then grp = 'old'; else grp = 'yng';
  datalines;
a 70 F
b 40 M
c 66 M
;
run;
options notes;
proc sort data=adsl out=srt nodupkey; by descending age; run;
proc means data=srt noprint nway; class sex; var age; output out=m mean=mage; run;
proc sql; create table c as select * from srt where age > 50; quit;
data _null_; set srt; put usubjid= age=; run;
"

run_script <- function(sc) {
  env <- new.env(parent = globalenv())
  suppressMessages(eval(parse(text = as.character(sc)), env))
  env
}

test_that("sas_script() returns a list of step nodes with the IR fields", {
  sc <- sas_script(sas_translate(script_prog))
  expect_s3_class(sc, "sasonr_script")
  nd <- sc[[3]]
  expect_true(all(
    c("lang", "text", "sas", "sas_lines", "macro_stack", "include", "kind", "comments") %in%
      names(nd)
  ))
  expect_equal(nd$kind, "static")
  expect_equal(nd$sas_lines[1], 4L)
  expect_null(nd$include)
  expect_equal(nd$macro_stack, list())
  expect_true(is.call(nd$lang))
  expect_equal(
    vapply(sc, `[[`, "", "verb"),
    c(
      "global",
      "global",
      "data",
      "global",
      "sas_proc_sort",
      "sas_proc_means",
      "sas_proc_sql",
      "data"
    )
  )
})

test_that("the script of a translation names it and runs to the same WORK and log", {
  ref <- sas_run(script_prog)
  sc <- sas_script(sas_translate(script_prog))
  txt <- as.character(sc)
  expect_match(txt[1], "Translation of the SAS program", fixed = TRUE)
  expect_true("library(sasonr)" %in% txt)
  env <- run_script(sc)
  expect_identical(sas_work(env$s), ref$work)
  expect_identical(sas_meta(env$s)[names(ref$meta)], ref$meta)
  expect_identical(
    as.character(sas_log(env$s, echo = FALSE)),
    as.character(sas_log(ref, echo = FALSE))
  )
})

test_that("the trace of a run runs to the same WORK and log", {
  ref <- sas_run(script_prog)
  sc <- sas_script(ref)
  expect_match(as.character(sc)[1], "Trace of this run", fixed = TRUE)
  expect_true(all(vapply(sc, `[[`, "", "kind") == "traced"))
  env <- run_script(sc)
  expect_identical(sas_work(env$s), ref$work)
  expect_identical(
    as.character(sas_log(env$s, echo = FALSE)),
    as.character(sas_log(ref, echo = FALSE))
  )
})

test_that("the script of a program under FORMDLIM='-' writes the same listing", {
  prog <- "options nocenter nodate nonumber formdlim='-' pagesize=max linesize=132;
title 'Dash Title';
data d; do i = 1 to 3; x = i * 1.5; output; end; run;
proc print data=d; run;
proc means data=d n mean; var x; run;
"
  ref <- sas_run(prog)
  expect_true(strrep("-", 132) %in% ref$listing)
  for (sc in list(sas_script(ref), sas_script(sas_translate(prog)))) {
    env <- run_script(sc)
    expect_identical(lst_text(env$s$listing), ref$listing)
    expect_identical(sas_ods_listing(env$s), sas_ods_listing(ref))
  }
})

test_that("PROC SORT is an R call; PROC MEANS shows only the options the program gave", {
  txt <- script_flat(sas_script(sas_translate(script_prog)))
  expect_true(any(grepl(
    "sas_proc_step(sas_proc_sort(data = \"adsl\", out = \"srt\", nodupkey = TRUE, by = desc(age)),",
    txt,
    fixed = TRUE
  )))
  expect_true(any(grepl(
    "sas_proc_step(sas_proc_means(data = \"srt\", options = sas_means_options(noprint = TRUE, nway = TRUE), class = sex, var = age, output = sas_means_output(out = \"m\", mean = mage))",
    txt,
    fixed = TRUE
  )))
  # (the SQL text one clause per line)
  expect_match(
    paste(txt, collapse = "\n"),
    "sas_proc_sql(r\"(create table c as\nselect *\nfrom srt\nwhere age > 50;)\")",
    fixed = TRUE
  )
})

test_that("a DATA step verb runs the code of its function", {
  s <- sas_session()
  s |>
    sas_data_step(
      "a",
      \(work) {
        work$a <- tibble::tibble(x = 5)
      },
      .sas_src = sas_src(1L, "data a; x = 1; run;")
    )
  expect_identical(sas_work(s)$a$x, 5)
  expect_error(
    sas_data_step(s, "a", 1, .sas_src = sas_src(1L, "data a; x = 1; run;")),
    class = "sasonr_error"
  )
  expect_error(sas_data_step(s, "a", \(work) NULL), class = "sasonr_error")
})

test_that("the step verbs chain and return the session", {
  s <- sas_session(work = list(a = data.frame(x = c(2, 1, 3))))
  out <- s |> sas_proc_step(sas_proc_sort(data = "a", out = "b", by = desc(x)))
  expect_identical(out, s)
  s |>
    sas_proc_step(sas_proc_means(
      data = "b",
      options = sas_means_options(noprint = TRUE),
      var = x,
      output = sas_means_output(out = "m", mean = xm)
    ))
  expect_identical(sas_work(s)$b$x, c(3, 2, 1))
  expect_identical(sas_work(s)$m$xm, 2)
  s |> sas_options(notes = FALSE) |> sas_title("T", n = 2L, .resolve = FALSE)
  expect_identical(s$ods_settings@titles[2], "T")
  expect_error(
    sas_proc_step(s, sas_proc_sort(data = "a", by = x, frobnicate = TRUE)),
    class = "sasonr_error"
  )
  expect_error(sas_proc_step(s, sas_proc_sort(data = "a")), class = "sasonr_error")
})

test_that("PROC SORT runs as its R call; the call gives back the parsed step", {
  prog <- "data a; input id x; datalines;\n2 5\n1 .\n3 7\n;\nrun;\nproc sort data=a(where=(id > 1)) out=b nodupkeys; by descending id x; run;"
  st <- sas_parse(prog)$steps[[2]]
  call <- proc_call_of_ir(st)
  inner <- rlang::call_args(call)[[2]]
  expect_identical(rlang::call_args(inner)$by, quote(c(desc(id), x)))
  expect_identical(
    rlang::call_args(inner)$data,
    quote(sas_dataset("a", where = sas_expr("id > 1")))
  )
  expect_true(rlang::call_args(inner)$nodupkey)
  w <- st
  w$titles <- list()
  expect_identical(proc_ir_core(proc_ir_of_call(call, st$line)), proc_ir_core(w))
  # the trace runs the call and gives the same WORK and log
  r <- sas_run(prog)
  env <- run_script(sas_script(r))
  expect_identical(sas_work(env$s), r$work)
  # BY items as strings, a vector injected with !!; SAS options as text fail
  s <- sas_session(work = list(a = data.frame(id = c(2, 1, 3))))
  v <- "descending id"
  s |> sas_proc_step(sas_proc_sort(data = "a", out = "b", by = !!v))
  expect_identical(sas_work(s)$b$id, c(3, 2, 1))
  s |> sas_proc_step(sas_proc_sort(data = "a", out = "c", by = c("id")))
  expect_identical(sas_work(s)$c$id, c(1, 2, 3))
  expect_error(
    s |> sas_proc_step(sas_proc_sort("data=a out=d", by = "descending id")),
    class = "sasonr_error"
  )
})

test_that("macro code that depends on run-time values is deferred", {
  prog <- "
data _null_; call symputx('n', 2); run;
%macro m; %if &n = 2 %then %do; data b; y = 2; run; %end; %mend;
%m
"
  ref <- sas_run(prog)
  # the macro processor warns about &n before the run sets it
  sc <- sas_script(suppressWarnings(sas_translate(prog)))
  kinds <- vapply(sc, `[[`, "", "kind")
  expect_true("deferred" %in% kinds)
  expect_true(any(grepl("sas_deferred(", as.character(sc), fixed = TRUE)))
  env <- run_script(sc)
  expect_identical(sas_work(env$s), ref$work)
})

test_that("open-code macro statements stay in the script", {
  prog <- "%let k = 3;\n%put k is &k;\ndata a; x = &k; run;"
  ref <- sas_run(prog)
  env <- run_script(sas_script(sas_translate(prog)))
  expect_identical(sas_work(env$s), ref$work)
  expect_identical(
    as.character(sas_log(env$s, echo = FALSE)),
    as.character(sas_log(ref, echo = FALSE))
  )
})

test_that("sasonr_tidy_log() sets the tidylog display only for the expression", {
  old <- options(tidylog.display = NULL)
  on.exit(options(old))
  inside <- sasonr_tidy_log(getOption("tidylog.display"))
  expect_identical(inside, list(message))
  expect_null(getOption("tidylog.display"))
})

test_that("sas_script() rejects other objects", {
  expect_error(sas_script(list()), class = "sasonr_error")
})

test_that("sas_work(trim = FALSE) keeps the padded values and sas_work_add() adds data sets", {
  s <- sas_session()
  sas_run("data a; length c $4; c = 'x'; run;", session = s)
  expect_identical(sas_work(s, trim = FALSE)$a$c, "x   ")
  sas_work_add(s, list(b = data.frame(y = 1)))
  expect_true("b" %in% names(sas_work(s)))
})

# ---- SAS comments ---------------------------------------------------------------

cm_prog <- "/* derive
   the groups */
data b; /* one row per x */
  set a;
  * double it;
  y = x * 2;
  z = y + 1; /* plus one */
run;
* between the steps;
data c;
  set b;
  do i = 1 to x;
    /* scaled */
    k = i * x;
    output;
  end;
run;
%* a macro comment;
"

cm_places <- function(nd) vapply(nd$comments, function(c) c$place, "")

test_that("script_comment_attach() gives leading, trailing and step comments", {
  tok <- sas_tokens("/* a */ data b; * s;\n  x = 1; /* t */\n  y = 2 * x;\nrun; /* r */\n")
  recs <- script_comment_attach(tok, data.frame(line = 1L, col = 9L))
  expect_equal(vapply(recs, `[[`, "", "text"), c("/* a */", "* s;", "/* t */", "/* r */"))
  expect_equal(vapply(recs, `[[`, "", "position"), c("leading", "trailing", "trailing", "trailing"))
  expect_equal(vapply(recs, `[[`, TRUE, "first"), c(TRUE, TRUE, FALSE, FALSE))
  # `* x` after `2` is an operator, not a comment
  expect_length(recs, 4L)
})

test_that("a `*` operator and a macro comment are not comments of the script", {
  sc <- sas_script(sas_translate(cm_prog, work = list(a = data.frame(x = c(1, 2)))))
  all_lines <- unlist(lapply(sc, function(nd) unlist(lapply(nd$comments, `[[`, "lines"))))
  expect_false(any(grepl("macro comment", all_lines)))
  expect_false(any(grepl("^# 2", all_lines)))
})

test_that("SAS comments become R comment lines above the step or the statement", {
  a <- data.frame(x = c(1, 2))
  sc <- sas_script(sas_translate(cm_prog, work = list(a = a)))
  txt <- as.character(sc)
  # a multi-line block comment and a trailing comment of the DATA statement
  i <- match("# derive", txt)
  expect_equal(txt[i + 1:2], c("# the groups", "# one row per x"))
  expect_equal(txt[i + 3:4], c("s |>", "  sas_data_step("))
  expect_equal(txt[i + 5], "    data = \"b\",")
  # a statement comment next to an assignment, a trailing comment
  j <- grep("^ +# double it$", txt)
  expect_match(txt[j + 1L], "^ +y = sas_mul[(]x, 2")
  expect_match(txt[grep("^ +# plus one$", txt) + 1L], "^ +z = sas_add[(]y, 1")
  # a comment between steps goes above the next step
  k <- match("# between the steps", txt)
  expect_equal(
    txt[k + 1:4],
    c(
      "# a function of WORK, not of declared inputs: a row-by-row (L3) step",
      "s |>",
      "  sas_data_step(",
      "    \"c\","
    )
  )
  # inside a row-by-row step
  expect_match(txt[grep("^ +# scaled$", txt) + 1L], "pdv\\$k <- ")
  expect_equal(cm_places(sc[[1]]), c("step", "step", "body", "body"))
  # the script still runs to the same WORK
  env <- new.env(parent = globalenv())
  env$a <- a
  suppressMessages(eval(parse(text = txt), env))
  expect_identical(sas_work(env$s), sas_run(cm_prog, work = list(a = a))$work)
  # the executed objects do not change
  # the code parses to the same objects as without the comment lines
  for (nd in sc) {
    tl <- strsplit(nd$text, "\n", fixed = TRUE)[[1]]
    expect_identical(
      as.list(parse(text = tl, keep.source = FALSE)),
      as.list(parse(text = tl[!grepl("^ *#", tl)], keep.source = FALSE))
    )
  }
})

test_that("comments are kept in a translation and in a trace", {
  a <- data.frame(x = c(1, 2))
  txt <- as.character(sas_script(sas_translate(cm_prog, work = list(a = a))))
  expect_true(all(c("# derive", "# between the steps") %in% txt))
  expect_true(any(grepl("^ +# double it$", txt)))
  expect_true(any(grepl("^ +# scaled$", txt)))
  expect_no_error(parse(text = txt))
  tr <- as.character(sas_script(sas_run(cm_prog, work = list(a = a))))
  expect_true(any(grepl("^ +# double it$", tr)))
})

test_that("a comment after the last step follows it; a statement without code puts it above the step", {
  sc <- sas_script(sas_translate(
    "data b; x = 1;\n  /* no code */\n  length c $ 2;\nrun;\n/* the end */\n"
  ))
  cms <- sc[[1]]$comments
  expect_equal(vapply(cms, `[[`, "", "place"), c("step", "after"))
  expect_false(is.null(cms[[1]]$why))
  txt <- as.character(sc)
  expect_equal(txt[length(txt)], "# the end")
})

test_that("a variable assigned before it is read starts without its missing value", {
  txt <- as.character(sas_script(sas_translate(
    "data a; x = 1; y = y + x; if x then z = 2; w = 3; w = w + 1; run;"
  )))
  expect_false("          x = NA_real_," %in% txt)
  expect_true(all(c("          y = NA_real_,", "          z = NA_real_,") %in% txt))
  expect_false("          w = NA_real_," %in% txt)
  ref <- sas_run("data a; x = 1; y = y + x; if x then z = 2; w = 3; w = w + 1; run;")
  expect_identical(sas_work(run_script(sas_script(ref))$s), ref$work)
})

test_that("PROC FREQ and PROC TRANSPOSE become sas_proc_step() in the script", {
  code <- "data a; input g $ x; datalines;\na 1\nb 2\na 3\n;\nrun;
proc freq data=a; tables g; run;
proc transpose data=a out=t; var x; run;"
  sc <- sas_script(sas_translate(code))
  verbs <- vapply(sc, `[[`, "", "verb")
  expect_true(all(c("sas_proc_freq", "sas_proc_transpose") %in% verbs))
  expect_identical(sc[[which(verbs == "sas_proc_freq")]]$lang[[1]], as.name("sas_proc_step"))
  expect_identical(sc[[which(verbs == "sas_proc_transpose")]]$lang[[1]], as.name("sas_proc_step"))
  s <- sas_session()
  for (nd in sc) {
    s <- eval(nd$lang, list(s = s), asNamespace("sasonr"))
  }
  r <- sas_run(code)
  expect_identical(sas_ods_listing(s), sas_ods_listing(r))
  expect_identical(sas_work(s)$t, r$work$t)
})

test_that("PROC PRINT and PROC TABULATE become sas_proc_step() calls in the script", {
  code <- "data a; input g $ h $ x; datalines;\na u 1\nb u 2\na v 3\n;\nrun;
proc print data=a noobs; var g x; sum x; run;
proc tabulate data=a; class g; class h; var x; table g all, x*(sum mean); table h, x*n; run;"
  sc <- sas_script(sas_translate(code))
  verbs <- vapply(sc, `[[`, "", "verb")
  expect_true(all(c("sas_proc_print", "sas_proc_tabulate") %in% verbs))
  expect_identical(sc[[which(verbs == "sas_proc_tabulate")]]$lang[[1]], as.name("sas_proc_step"))
  expect_identical(sc[[which(verbs == "sas_proc_print")]]$lang[[1]], as.name("sas_proc_step"))
  s <- sas_session()
  for (nd in sc) {
    s <- eval(nd$lang, list(s = s), asNamespace("sasonr"))
  }
  r <- sas_run(code)
  expect_identical(sas_ods_listing(s), sas_ods_listing(r))
})

test_that("a script node's lang runs a step whose vectorised code falls back row by row", {
  # CATS into a short variable with bytes outside ASCII is decided row by row
  code <- "data _null_; length c4 $4; c4 = cats('a', 'é', 'é'); put c4= $hex8.; run;"
  sc <- sas_script(sas_translate(code))
  s <- sas_session()
  for (nd in sc) {
    s <- eval(nd$lang, list(s = s), asNamespace("sasonr"))
  }
  expect_identical(
    as.character(sas_log(s, echo = FALSE)),
    as.character(sas_log(sas_run(code), echo = FALSE))
  )
})

test_that("a translation without a run applies KEEP= of a PROC MEANS OUTPUT data set", {
  code <- "data ex; input id $ d; datalines;\na 1\na 2\nb 3\n;\nrun;
proc means data=ex noprint nway; class id; var d; output out=tot(keep=id total) sum=total; run;
data pct; merge ex tot; by id; p = d / total; run;"
  sc <- sas_script(sas_translate(code))
  s <- sas_session()
  for (nd in sc) {
    s <- eval(nd$lang, list(s = s), asNamespace("sasonr"))
  }
  expect_identical(sas_work(s)$pct, sas_run(code)$work$pct)
})

test_that("a step with a macro-time WARNING is kept as SAS text in the trace, so the WARNING comes again", {
  withr::local_options(sasonr.step_notes = TRUE)
  r <- suppressWarnings(sas_run("data a; x=\"&nosuch\"; run;"))
  s <- sas_script(r)
  expect_true(any(grepl("a macro WARNING inside the step", as.character(s), fixed = TRUE)))
  f <- withr::local_tempfile(fileext = ".R")
  writeLines(as.character(s), f)
  e <- new.env()
  suppressWarnings(sys.source(f, envir = e))
  expect_true(
    "WARNING: Apparent symbolic reference NOSUCH not resolved." %in% as.character(sas_log(e$s))
  )
})

test_that("the script of a program with %INCLUDE runs the included steps once, without the statement", {
  d <- withr::local_tempdir()
  inc <- file.path(d, "inc.sas")
  writeLines("data b; set a; y = x + 1; run;", inc)
  r <- sas_run(paste0("data a; x = 1; run;\n%include '", inc, "';\ndata c; set b; run;"))
  s <- sas_script(r)
  expect_false(any(grepl("sas_deferred", format(s), fixed = TRUE)))
  e <- new.env()
  eval(parse(text = format(s)), e)
  expect_identical(e$s$work$c, r$work$c)
})

test_that("PROC PRINT runs as its R call, statements as names or SAS text", {
  prog <- paste0(
    "options nocenter;\ndata a;\n  input id x $ y;\n  label y = 'Why';\n  datalines;\n2 b 5\n1 a .\n3 c 7\n;\nrun;\n",
    "proc sort data=a out=b; where y ne .; by descending id; run;\n",
    "proc print data=b noobs label split='*';\n  var id x y;\n  sum y;\n  format y 5.1;\nrun;\n"
  )
  r <- sas_run(prog)
  txt <- script_flat(sas_script(r))
  expect_true(any(grepl(
    "sas_proc_step(sas_proc_sort(data = \"a\", out = \"b\", where = sas_expr(\"y ne .\"), by = desc(id)),",
    txt,
    fixed = TRUE
  )))
  expect_true(any(grepl(
    "sas_proc_step(sas_proc_print(data = \"b\", options = sas_print_options(noobs = TRUE, label = TRUE, split = \"*\"), var = c(id, x, y), sum = y, format = c(y = \"5.1\")),",
    txt,
    fixed = TRUE
  )))
  env <- run_script(sas_script(r))
  expect_identical(sas_work(env$s), r$work)
  expect_identical(sas_ods_listing(env$s), sas_ods_listing(r))
  # a source that is not the step of the arguments fails
  s <- sas_session(work = list(a = data.frame(id = c(2, 1))))
  expect_error(
    s |>
      sas_proc_step(
        sas_proc_sort(data = "a", out = "b", by = id),
        .sas_src = sas_src(1:3, "proc sort data=a out=c;\n  by id;\nrun;")
      ),
    class = "sasonr_error"
  )
  # a BY string with more than one statement fails; an unknown statement fails
  expect_error(
    s |> sas_proc_step(sas_proc_sort(data = "a", by = "id; x")),
    class = "sasonr_syntax_error"
  )
  expect_error(s |> sas_proc_step(sas_proc_print(data = "a", table = "id")), class = "sasonr_error")
  # the text form of the first release (SAS options in one string) fails
  expect_error(
    s |> sas_proc_step(sas_proc_sort("nodupkey data=a out=d", by = "id")),
    class = "sasonr_error"
  )
  expect_error(
    s |> sas_proc_step(sas_proc_print(data = "a", where = "id > 1")),
    class = "sasonr_error"
  )
})

test_that("PROC MEANS and SUMMARY steps are sas_proc_step() calls; options in `options`, statistics as stats", {
  prog <- paste0(
    "options nocenter;\ndata trial;\n  input arm $ week aval;\n  datalines;\nA 0 10.2\nA 4 11.8\nB 0 10.9\nB 4 9.8\n;\nrun;\n",
    "proc means data=trial n mean std maxdec=2 nway;\n  class arm;\n  var aval;\n  output out=m mean=mval;\nrun;\n",
    "proc summary data=trial(where=(week > 0)) print;\n  var aval;\nrun;\n"
  )
  r <- sas_run(prog)
  txt <- script_flat(sas_script(r))
  expect_true(any(grepl(
    "s |> sas_proc_step(sas_proc_means(data = \"trial\", options = sas_means_options(maxdec = 2, nway = TRUE), stats = c(n, mean, std), class = arm, var = aval,",
    txt,
    fixed = TRUE
  )))
  expect_true(any(grepl(
    "sas_proc_step(sas_proc_summary(data = sas_dataset(\"trial\", where = sas_expr(\"week > 0\")), options = sas_summary_options(print = TRUE), var = aval)",
    txt,
    fixed = TRUE
  )))
  env <- run_script(sas_script(r))
  expect_identical(sas_work(env$s), r$work)
  expect_identical(sas_ods_listing(env$s), sas_ods_listing(r))
  call <- proc_call_of_ir(sas_parse(prog)$steps[[3]])
  expect_identical(
    proc_ir_core(proc_ir_of_call(call, 1L)),
    proc_ir_core(sas_parse(prog)$steps[[3]])
  )
  s <- sas_session()
  invisible(sas_run(prog, session = s))
  s |>
    sas_proc_step(sas_proc_means(
      data = "trial",
      options = list(maxdec = 1),
      stats = c(n, mean),
      class = arm,
      var = aval
    ))
  expect_true(any(grepl("^A +2 +2 +11\\.0$", sas_ods_listing(s))))
  expect_error(
    s |> sas_proc_step(sas_proc_means(data = "trial", frobnicate = TRUE, var = aval)),
    class = "sasonr_error"
  )
  expect_error(
    s |> sas_proc_step(sas_proc_means(data = "trial", nway = TRUE, var = aval)),
    "is an option of the PROC statement"
  )
  expect_error(
    s |>
      sas_proc_step(sas_proc_means(data = "trial", options = list(frobnicate = TRUE), var = aval)),
    "Unknown option of PROC MEANS"
  )
})

test_that("sas_means_output() builds the OUTPUT statement; the trace writes it so", {
  expect_identical(
    unclass(sas_means_output(
      out = "st",
      mean = c(m_x, m_y),
      std = c(sd_x = x),
      n = TRUE,
      autoname = TRUE
    )),
    "out=st mean=m_x m_y std(x)=sd_x n= / autoname"
  )
  expect_error(sas_means_output(mean = c(a, b = x)), class = "sasonr_error")
  prog <- "data t;\n  input arm $ x y;\n  datalines;\nA 1 2\nA 3 5\nB 2 2\n;\nrun;\nproc means data=t noprint nway;\n  class arm;\n  var x y;\n  output out=m(drop=_type_) mean=mx my std(x)=sx n= / autoname;\nrun;\n"
  r <- sas_run(prog)
  txt <- paste(script_flat(sas_script(r)), collapse = "\n")
  expect_match(
    txt,
    "output = sas_means_output(out = sas_dataset(\"m\", drop = `_type_`), mean = c(mx, my), std = c(sx = x), n = TRUE, autoname = TRUE)",
    fixed = TRUE
  )
  env <- run_script(sas_script(r))
  expect_identical(sas_work(env$s), r$work)
  # a statement value held in a variable is injected
  s <- sas_session(work = list(t = r$work$t))
  o <- sas_means_output(out = "st", mean = c(m_x, m_y))
  s |>
    sas_proc_step(sas_proc_means(
      data = "t",
      options = sas_means_options(noprint = TRUE),
      var = c(x, y),
      output = !!o
    ))
  expect_identical(sas_work(s)$st$m_x, 2)
})

test_that("sas_expr(), sas_vars() and sas_dataset() mark SAS syntax; the trace uses them", {
  expect_s3_class(sas_expr("x > 1 and y = 'a'"), "sas_expr")
  expect_error(sas_expr("x > "), class = "sasonr_syntax_error")
  expect_error(sas_vars("x1- ;"), class = "sasonr_error")
  expect_identical(
    unclass(sas_dataset(
      "t",
      where = sas_expr("w > 0"),
      keep = c(a, b),
      rename = c(bb = b),
      obs = 5
    )),
    "t(keep=a b rename=(b=bb) where=(w > 0) obs=5)"
  )
  expect_error(sas_dataset("t", where = "w > 0"), class = "sasonr_error")
  prog <- paste0(
    "options nocenter;\ndata t;\n  input arm $ x1 x2 y;\n  datalines;\nA 1 2 3\nA 3 5 1\nB 2 2 .\n;\nrun;\n",
    "proc sort data=t(where=(yy ne .) keep=arm x1 x2 y rename=(y=yy)) out=s2(drop=x2); by arm; run;\n",
    "proc print data=t; var x1-x2 y; where x1 > 1 and arm = 'A'; run;\n"
  )
  r <- sas_run(prog)
  txt <- paste(script_flat(sas_script(r)), collapse = "\n")
  expect_match(
    txt,
    "data = sas_dataset(\"t\", where = sas_expr(\"yy ne .\"), keep = c(arm, x1, x2, y), rename = c(yy = y))",
    fixed = TRUE
  )
  expect_match(
    txt,
    "var = sas_vars(\"x1-x2 y\"), where = sas_expr(\"x1 > 1 and arm = 'A'\")",
    fixed = TRUE
  )
  env <- run_script(sas_script(r))
  expect_identical(sas_work(env$s), r$work)
  expect_identical(sas_ods_listing(env$s), sas_ods_listing(r))
})

test_that("PROC TRANSPOSE runs as its R call; the procedure form takes the same arguments", {
  prog <- paste0(
    "data l;\n  input subj $ visit param $ aval;\n  datalines;\nS01 1 ALT 25\nS01 1 AST 22\nS02 1 ALT 31\n;\nrun;\n",
    "proc transpose data=l out=w prefix=v_ name=src;\n  by subj visit;\n  id param;\n  var aval;\nrun;\n"
  )
  r <- sas_run(prog)
  txt <- paste(script_flat(sas_script(r)), collapse = "\n")
  expect_match(
    txt,
    paste0(
      "s |> sas_proc_step(sas_proc_transpose(data = \"l\", out = \"w\", ",
      "options = sas_transpose_options(prefix = \"v_\", name = \"src\"), ",
      "by = c(subj, visit), id = param, var = aval)"
    ),
    fixed = TRUE
  )
  env <- run_script(sas_script(r))
  expect_identical(sas_work(env$s), r$work)
  df <- data.frame(
    subj = c("S01", "S01", "S02"),
    param = c("ALT", "AST", "ALT"),
    aval = c(25, 22, 31)
  )
  t1 <- sas_proc_transpose(df, out = "t", var = aval, by = subj, id = param)@out[[1]]
  expect_identical(names(t1), c("subj", "_NAME_", "ALT", "AST"))
  expect_identical(as.vector(t1$ALT), c(25, 31))
})

test_that("PROC TABULATE runs as its R call; the TABLE statement through sas_tabulate_table()", {
  prog <- paste0(
    "options nocenter;\ndata t;\n  input arm $ sex $ age;\n  datalines;\nA F 34\nA M 41\nB M 52\n;\nrun;\n",
    "proc tabulate data=t missing;\n  class arm sex;\n  var age;\n  table sex all, arm*age*(n mean);\nrun;\n"
  )
  r <- sas_run(prog)
  txt <- paste(script_flat(sas_script(r)), collapse = "\n")
  expect_match(
    txt,
    paste0(
      "s |> sas_proc_step(sas_proc_tabulate(data = \"t\", options = sas_tabulate_options(missing = TRUE), ",
      "class = c(arm, sex), var = age, table = sas_tabulate_table(\"sex all, arm*age*(n mean)\")),"
    ),
    fixed = TRUE
  )
  env <- run_script(sas_script(r))
  expect_identical(sas_ods_listing(env$s), sas_ods_listing(r))
  expect_error(sas_tabulate_table("sex all, ("), class = "sasonr_error")
  # a step with a feature outside the scope still fails loud as before
  expect_error(
    sas_run(paste0(prog, "proc tabulate data=t; class arm; table arm; frobnicate x; run;")),
    class = "sasonr_unsupported"
  )
})

test_that("an option named like a statement: TABULATE FORMAT= and TRANSPOSE LABEL= in the options", {
  prog <- "options nocenter;\ndata t;\n  input g $ v;\n  datalines;\na 1\nb 2\n;\nrun;\nproc tabulate data=t format=8.2;\n  class g;\n  var v;\n  format v 5.1;\n  table g, v*sum;\nrun;\n"
  r <- sas_run(prog)
  txt <- paste(script_flat(sas_script(r)), collapse = "\n")
  expect_match(
    txt,
    paste0(
      "sas_proc_tabulate(data = \"t\", options = sas_tabulate_options(format = \"8.2\"), class = g, var = v, ",
      "format = c(v = \"5.1\")"
    ),
    fixed = TRUE
  )
  env <- run_script(sas_script(r))
  expect_identical(sas_ods_listing(env$s), sas_ods_listing(r))
  # TRANSPOSE: the LABEL= option and the LABEL statement in one step
  prog <- "data t;\n  input g $ v;\n  datalines;\na 1\nb 2\n;\nrun;\nproc transpose data=t out=w label=lab;\n  var v;\n  label v = 'Value';\nrun;\n"
  r <- sas_run(prog)
  txt <- paste(script_flat(sas_script(r)), collapse = "\n")
  expect_match(
    txt,
    paste0(
      "sas_proc_transpose(data = \"t\", out = \"w\", options = sas_transpose_options(label = \"lab\"), ",
      "var = v, label = c(v = \"Value\"))"
    ),
    fixed = TRUE
  )
  expect_identical(r$work$w$lab, "Value")
  env <- run_script(sas_script(r))
  expect_identical(sas_work(env$s), r$work)
})

test_that("PROC CONTENTS runs as its R call; sas_proc_contents() describes a data frame", {
  prog <- "data adsl;\n  length usubjid $ 6;\n  input usubjid $ age;\n  label age = 'Age (years)';\n  datalines;\nS01 34\nS02 41\n;\nrun;\nproc contents data=adsl varnum out=meta noprint; run;\n"
  r <- sas_run(prog)
  txt <- paste(script_flat(sas_script(r)), collapse = "\n")
  expect_match(
    txt,
    "sas_proc_contents(data = \"adsl\", out = \"meta\", options = sas_contents_options(varnum = TRUE, noprint = TRUE)",
    fixed = TRUE
  )
  env <- run_script(sas_script(r))
  expect_identical(sas_work(env$s)$meta$NAME, r$work$meta$NAME)
  expect_length(r$work$meta$NAME, 2L)
  adsl <- data.frame(usubjid = c("S01", "S02"), age = c(34, 41))
  x <- sas_proc_contents(adsl, out = "contents", options = list(noprint = TRUE))@out[[1]]
  expect_identical(as.vector(x$MEMNAME), c("ADSL", "ADSL"))
  expect_identical(sort(as.vector(x$NAME)), c("age", "usubjid"))
  expect_identical(as.vector(x$LENGTH[x$NAME == "age"]), 8)
})

test_that("PROC APPEND and PROC DELETE run as their R calls", {
  prog <- paste0(
    "data a;\n  x = 1;\nrun;\ndata b;\n  x = 2;\nrun;\ndata c;\n  x = 3;\nrun;\n",
    "proc append base=a data=b force; run;\nproc delete data=b c; run;\n"
  )
  r <- sas_run(prog)
  txt <- paste(script_flat(sas_script(r)), collapse = "\n")
  expect_match(txt, "sas_proc_append(base = \"a\", data = \"b\", force = TRUE", fixed = TRUE)
  expect_match(txt, "sas_proc_delete(data = c(\"b\", \"c\")", fixed = TRUE)
  expect_identical(r$work$a$x, c(1, 2))
  expect_false(any(c("b", "c") %in% names(r$work)))
  env <- run_script(sas_script(r))
  expect_identical(sas_work(env$s)$a$x, c(1, 2))
  s <- sas_session()
  invisible(sas_run("data a; x = 1; run; data b; x = 2; run;", session = s))
  s |> sas_proc_append(base = "a", data = "b")
  s |> sas_proc_delete(data = "b")
  expect_identical(sas_work(s)$a$x, c(1, 2))
  expect_false("b" %in% names(sas_work(s)))
  expect_error(
    s |> sas_proc_append(base = "a", data = "a", bogus = TRUE),
    class = "sasonr_unsupported"
  )
})

test_that("sas_means_output() keeps a statistic keyword given twice", {
  x <- sas_means_output(out = "o", probt = pb, prt = pr, prt = pr2)
  expect_identical(unclass(x), "out=o probt=pb prt=pr prt=pr2")
})

test_that("PROC DATASETS runs as its R call, RUN groups as `run = TRUE`", {
  prog <- paste0(
    "data a;\n  x = 1;\nrun;\ndata b;\n  y = 2;\nrun;\ndata c;\n  z = 3;\nrun;\n",
    "proc datasets library=work nolist;\n  delete c;\n  change b = bb;\n  modify a;\n",
    "    rename x = x2;\n    label x2 = 'New';\n    format x2 8.2;\nrun;\nquit;\n"
  )
  r <- sas_run(prog)
  txt <- paste(script_flat(sas_script(r)), collapse = "\n")
  expect_match(
    txt,
    "sas_proc_datasets(library = \"work\", nolist = TRUE, delete = c, change = \"b = bb\", modify = \"a\"",
    fixed = TRUE
  )
  expect_identical(sort(names(r$work)), c("a", "bb"))
  env <- run_script(sas_script(r))
  expect_identical(sort(names(sas_work(env$s))), c("a", "bb"))
  expect_identical(names(sas_work(env$s)$a), "x2")
  s <- sas_session()
  invisible(sas_run("data a; x = 1; run; data b; y = 2; run;", session = s))
  s |> sas_proc_datasets(nolist = TRUE, modify = "a", rename = "x = x3", run = TRUE, delete = b)
  expect_identical(names(sas_work(s)), "a")
  expect_identical(names(sas_work(s)$a), "x3")
  # the directory listing is not implemented
  expect_error(s |> sas_proc_datasets(delete = a), class = "sasonr_unsupported")
})

test_that("a PROC DATASETS statement after RUN starts a RUN group, one verb call per group", {
  prog <- "data a; x = 1; run;\ndata b; y = 2; run;\nproc datasets nolist;\n  modify a;\nrun;\n  delete b;\nrun;\nquit;\n"
  r <- sas_run(prog)
  sc <- sas_script(r)
  expect_identical(
    vapply(sc, `[[`, "", "verb"),
    c("data", "data", "sas_proc_datasets", "sas_proc_datasets")
  )
  txt <- paste(script_flat(sc), collapse = "\n")
  expect_match(txt, "sas_proc_datasets(nolist = TRUE, delete = b,", fixed = TRUE)
  env <- run_script(sc)
  expect_identical(sas_work(env$s), r$work)
  expect_identical(sas_log(env$s, echo = FALSE), sas_log(r, echo = FALSE))
})

test_that("PROC FORMAT runs as its R call (VALUE, INVALUE and PICTURE as text)", {
  prog <- paste0(
    "proc format;\n  value $sexf \"M\" = \"Male\" \"F\" = \"Female\";\n",
    "  value agef low -< 18 = \"Child\" 18 - high = \"Adult\";\n  invalue yn \"Y\" = 1 \"N\" = 0;\nrun;\n",
    "data a;\n  length s $ 6;\n  s = put(\"F\", $sexf.);\n  g = put(30, agef.);\n  y = input(\"Y\", yn.);\nrun;\n"
  )
  r <- sas_run(prog)
  txt <- paste(script_flat(sas_script(r)), collapse = "\n")
  expect_match(
    txt,
    "s |> sas_proc_step(sas_proc_format(value = \"$sexf 'M' = 'Male' 'F' = 'Female'\"",
    fixed = TRUE
  )
  expect_identical(r$work$a$s, "Female")
  env <- run_script(sas_script(r))
  expect_identical(sas_work(env$s)$a$g, "Adult")
  s <- sas_session()
  s |> sas_proc_step(sas_proc_format(value = "yn 1 = 'Yes' 0 = 'No'"))
  r2 <- sas_run("data b; length t $ 3; t = put(1, yn.); run;", session = s)
  expect_identical(sas_work(s)$b$t, "Yes")
  # FMTLIB (the listing of the catalog) is not implemented
  expect_error(
    s |> sas_proc_step(sas_proc_format(options = list(fmtlib = TRUE))),
    class = "sasonr_error"
  )
  expect_error(s |> sas_proc_step(sas_proc_format(select = "yn")), class = "sasonr_error")
})

# Run `prog`, check the verbs of its script, re-run the script (under
# `on_error`) and compare WORK, the log (with and without the source echo, as
# it is), the listing; the program ends with a %PUT of SYSERR, SYSCC and
# SYSLAST, so the log holds them.
expect_error_replay <- function(prog, verbs, on_error = "sas") {
  prog <- paste0(prog, "%put &syserr &syscc &syslast;\n")
  r <- suppressWarnings(sas_run(prog))
  sc <- sas_script(r)
  expect_identical(vapply(sc, `[[`, "", "verb"), verbs)
  env <- withr::with_options(list(sasonr.on_error = on_error), suppressWarnings(run_script(sc)))
  expect_identical(sas_work(env$s), r$work)
  expect_identical(
    as.character(sas_log(env$s, echo = FALSE)),
    as.character(sas_log(r, echo = FALSE))
  )
  expect_identical(as.character(sas_log(env$s)), as.character(sas_log(r)))
  expect_identical(as.character(sas_ods_listing(env$s)), as.character(r$listing))
  invisible(list(r = r, sc = sc, env = env))
}

test_that("a step that stops with an ERROR is sas_step_error() and the script re-runs to the same WORK and log", {
  withr::local_options(sasonr.on_error = "sas", sasonr.step_notes = TRUE)
  prog <- "data a; x = 1; run;\ndata b; set a; y = ; run;\nproc sort data=a out=c; by x y z; run;\ndata d; set a; z = x + 1; run;\n"
  x <- expect_error_replay(prog, c("data", "step_error", "step_error", "data", "sas_macro_put"))
  sc <- x$sc
  expect_equal(sc[[2]]$outputs, "b")
  expect_match(script_flat(sc[[2]]$text), "sas_step_error(outputs = \"b\"", fixed = TRUE)
  # syntax-check mode carried over: D has 0 observations, and the printed
  # script says that its step is only checked
  expect_equal(nrow(sas_work(x$env$s)$d), 0L)
  expect_true(any(grepl("syntax check mode", as.character(sas_log(x$env$s)))))
  expect_match(
    sc[[4]]$text,
    "^# syntax-check mode: the step is checked, not run\ns [|]>\n  sas_data_step[(]"
  )
  expect_false(grepl("syntax-check mode", sc[[1]]$text, fixed = TRUE))
  expect_match(sas_log(x$r, echo = FALSE), "^[0-9]+ [0-9]+ WORK[.]D$", all = FALSE)
})

test_that("ERRORs in global statements, PROCs, PROC SQL and the first step replay from the script", {
  withr::local_options(sasonr.on_error = "sas", sasonr.step_notes = TRUE)
  a <- "data a; x = 1; run;\n"
  # a global statement that does not parse
  expect_error_replay(
    "options ls=abc;\ndata a; x = 1; run;\n",
    c("step_error", "data", "sas_macro_put")
  )
  expect_error_replay(
    paste0(a, "proc print data=a; var y; run;\nproc print data=a; run;\n"),
    c("data", "step_error", "sas_proc_print", "sas_macro_put")
  )
  expect_error_replay(
    paste0(a, "data b; set a; if x then do; y = 2; run;\ndata c; set a; run;\n"),
    c("data", "step_error", "data", "sas_macro_put")
  )
  # an ERROR in the first step
  expect_error_replay(
    "data b; x = 1; y = ; run;\ndata a; x = 1; run;\n",
    c("step_error", "data", "sas_macro_put")
  )
  # two ERROR steps in a row: the second is checked in syntax-check mode
  x <- expect_error_replay(
    paste0(a, "data b; set a; y = ; run;\ndata c; set a; z = ; run;\ndata d; set a; run;\n"),
    c("data", "step_error", "step_error", "data", "sas_macro_put")
  )
  expect_equal(x$sc[[3]]$outputs, "c")
  # an ERROR, then DATA _NULL_ (checked, its PUT does not run)
  x <- expect_error_replay(
    paste0(a, "data b; set a; y = ; run;\ndata _null_; set a; put x=; run;\n"),
    c("data", "step_error", "data", "sas_macro_put")
  )
  expect_match(x$sc[[3]]$text, "^# syntax-check mode", all = FALSE)
  # PROC SQL: a statement that stops; and one after a statement that ran
  expect_error_replay(
    paste0(a, "proc sql;\ncreate table d as select nosuch from a;\nquit;\ndata c; set a; run;\n"),
    c("data", "sas_proc_sql", "data", "sas_macro_put")
  )
  x <- expect_error_replay(
    paste0(
      a,
      "proc sql;\ncreate table d as select x from a;\ncreate table e as select nosuch from a;\nquit;\ndata c; set a; run;\n"
    ),
    c("data", "sas_proc_sql", "data", "sas_macro_put")
  )
  expect_equal(nrow(sas_work(x$env$s)$d), 1L)
  expect_null(sas_work(x$env$s)$e)
  # an unresolved macro call is no ERROR: the program runs on
  expect_error_replay(
    paste0(a, "%nosuch;\ndata b; y = 2; run;\n"),
    c("data", "deferred", "data", "sas_macro_put")
  )
})

test_that("a script with ERROR steps replays the same under options(sasonr.on_error = \"abort\")", {
  withr::local_options(sasonr.on_error = "sas", sasonr.step_notes = TRUE)
  a <- "data a; x = 1; run;\n"
  expect_error_replay(
    paste0(
      a,
      "data b; set a; y = ; run;\nproc sort data=a out=c; by x y z; run;\ndata d; set a; run;\n"
    ),
    c("data", "step_error", "step_error", "data", "sas_macro_put"),
    on_error = "abort"
  )
  expect_error_replay(
    paste0(a, "data b; set a; y = ; run;\ndata _null_; set a; put x=; run;\n"),
    c("data", "step_error", "data", "sas_macro_put"),
    on_error = "abort"
  )
})

test_that("sas_run() on a session is a program of its own: syntax-check mode neither enters nor leaves it", {
  withr::local_options(sasonr.on_error = "sas")
  src <- sas_src(1L, "data b; set a; y = ; run;")
  # a script in syntax-check mode, then a run: the run and the verbs after it run
  s <- sas_session(work = list(a = data.frame(x = 1)))
  s |> sas_step_error(outputs = "b", .sas_src = src)
  s |> sas_proc_step(sas_proc_sort(data = "a", out = "c", by = x))
  expect_equal(nrow(sas_work(s)$c), 0L)
  sas_run("data d; set a; run;", session = s)
  expect_equal(nrow(sas_work(s)$d), 1L)
  s |> sas_proc_step(sas_proc_sort(data = "a", out = "e", by = x))
  expect_equal(nrow(sas_work(s)$e), 1L)
  # a run that ends in syntax-check mode: the verbs after it run
  s <- sas_session(work = list(a = data.frame(x = 1)))
  sas_run(src$text, session = s)
  s |> sas_proc_step(sas_proc_sort(data = "a", out = "e", by = x))
  expect_equal(nrow(sas_work(s)$e), 1L)
})

test_that("sas_step_error() fails when the source does not stop as `outputs` says", {
  s <- sas_session(work = list(a = data.frame(x = 1)))
  expect_error(
    sas_step_error(s, .sas_src = sas_src(1L, "data b; set a; run;")),
    "did not stop with an ERROR",
    class = "sasonr_error"
  )
  s <- sas_session(work = list(a = data.frame(x = 1)))
  expect_error(
    sas_step_error(s, outputs = "c", .sas_src = sas_src(1L, "data b; set a; y = ; run;")),
    "`outputs` are not",
    class = "sasonr_error"
  )
  expect_error(
    sas_step_error(s, outputs = 1, .sas_src = sas_src(1L, "data b; run;")),
    class = "sasonr_error"
  )
  expect_error(
    sas_step_error(s, outputs = NA_character_, .sas_src = sas_src(1L, "data b; run;")),
    "distinct data set names",
    class = "sasonr_error"
  )
  expect_error(
    sas_step_error(s, outputs = c("b", "B"), .sas_src = sas_src(1L, "data b; run;")),
    "distinct data set names",
    class = "sasonr_error"
  )
  # a data set that already exists is kept as it was
  s <- sas_session(work = list(a = data.frame(x = 1), b = data.frame(z = 5)))
  s |> sas_step_error(outputs = "b", .sas_src = sas_src(1L, "data b; set a; y = ; run;"))
  expect_equal(sas_work(s)$b$z, 5)
  # a PROC SQL step is not a step that stops
  s <- sas_session(work = list(a = data.frame(x = 1)))
  expect_error(
    sas_step_error(
      s,
      .sas_src = sas_src(1L, "proc sql; create table d as select nosuch from a; quit;")
    ),
    "PROC SQL",
    class = "sasonr_error"
  )
})

test_that("sas_step_error() under options(sasonr.on_error = \"abort\") still runs with the batch error handling", {
  withr::local_options(sasonr.on_error = "abort")
  s <- sas_session(work = list(a = data.frame(x = 1)))
  s |> sas_step_error(outputs = "b", .sas_src = sas_src(1L, "data b; set a; y = ; run;"))
  expect_equal(nrow(sas_work(s)$b), 0L)
})

test_that("a step that CALL EXECUTE generates does not count as the step of sas_step_error()", {
  withr::local_options(sasonr.on_error = "sas")
  s <- sas_session(work = list(a = data.frame(x = 1)))
  src <- sas_src(1L, "data _null_; call execute('proc print data=work.nosuch; run;'); run;")
  r <- sas_run(src$text, work = list(a = data.frame(x = 1)))
  expect_match(sas_log(r, echo = FALSE), "^ERROR", all = FALSE)
  expect_error(
    sas_step_error(s, .sas_src = src),
    "did not stop with an ERROR",
    class = "sasonr_error"
  )
})

test_that("an ERROR step the script cannot represent fails loud in sas_script()", {
  withr::local_options(sasonr.on_error = "sas", sasonr.step_notes = TRUE)
  r <- sas_run("%macro m; data b; set a; y = ; run; %mend;\ndata a; x = 1; run;\n%m\n")
  expect_error(sas_script(r), "macro generated", class = "sasonr_unsupported")
})

test_that("a step call that fits on the line stays on it; a longer one has an argument per line", {
  txt <- as.character(sas_script(sas_translate(script_prog)))
  expect_true(
    "s |> sas_options(notes = FALSE, .sas_src = sas_src(2L, r\"(options nonotes;)\"))" %in% txt
  )
  k <- match("  sas_proc_step(", txt)
  expect_identical(txt[k - 1L], "s |>")
  expect_identical(
    txt[k + 1:2],
    c(
      "    sas_proc_sort(data = \"adsl\", out = \"srt\", nodupkey = TRUE, by = desc(age)),",
      "    .sas_src = sas_src("
    )
  )
  # the SAS text of a step keeps its lines as they are
  k <- match("  sas_data_step(", txt)
  expect_identical(txt[k + 1:2], c("    \"adsl\",", "    \\(work) {"))
  expect_true("a 70 F" %in% txt)
})

test_that("the layout of a script is the layout air gives it at line width 80", {
  prog <- paste0(
    script_prog,
    "title2 'A title long enough that the call of its step does not fit on one line';\n",
    "proc sql noprint;\n  create table d as\n    select sex, count(*) as n\n    from srt\n",
    "    group by sex;\nquit;\n",
    "proc datasets library=work nolist;\n  change d = d2;\nrun;\nquit;\n"
  )
  txt <- as.character(sas_script(sas_translate(prog)))
  air <- Sys.getenv("AIR", path.expand("~/.local/bin/air"))
  skip_if_not(file.exists(air), "air is not installed")
  d <- withr::local_tempdir()
  writeLines(
    c("[format]", "line-width = 80", "indent-width = 2", "persistent-line-breaks = true"),
    file.path(d, "air.toml")
  )
  f <- file.path(d, "script.R")
  writeLines(txt, f)
  expect_identical(system2(air, c("format", shQuote(f))), 0L)
  expect_identical(readLines(f), txt)
})

test_that("a script writes the NOTE places of sas_run() (program columns)", {
  withr::local_options(sasonr.step_notes = TRUE)
  progs <- c(
    # a step after another one on its line, and an indented step
    "data b; x = 1; run; data a; a = .; x = 1 + a; run;\ndata i; x = 1; run;\n   data j; a = .; x = a + 1;\nrun;\n",
    # compile-time and run-time places there
    "data g; x = 1; run; data h; n = -1; y = log(n); z = 1 / 0; w = n / 0; run;\n",
    # macro variable references in open code
    "%let k = 1;\n%let long = 1000000000000000000000;\ndata a;\n  a = .;\n  x1 = &k + a;\n  x3 = &long + &long + a + 1;\n  x5 = a / 2; x6 = &k * 3 - a;\nrun;\n",
    "%let k = 100000000;\ndata a;\n  a = .; z = 0;\n  y0 = &k; y2 = 1 / 0; y5 = &k + a / z;\nrun;\n",
    # an open-code %IF block (the step is run again by the engine)
    "%let k = 100000000;\n%let flag = 1;\ndata a;\n  a = .;\n%if &flag = 1 %then %do;\n  x1 = &k + a;\n%end;\n%if &flag = 1 %then %do; x4 = &k + a; x5 = a - 1; %end;\nrun;\n"
  )
  for (prog in progs) {
    r <- suppressWarnings(sas_run(prog))
    env <- suppressWarnings(run_script(sas_script(r)))
    expect_identical(
      as.character(sas_log(env$s, echo = FALSE)),
      as.character(sas_log(r, echo = FALSE)),
      label = prog
    )
  }
  # the script says where the columns come from
  sc <- as.character(sas_script(sas_run(progs[[1]])))
  expect_match(paste(sc, collapse = "\n"), "sas_src(1L, col = 21L, ", fixed = TRUE)
})

test_that("sas_src() checks the program columns", {
  expect_identical(sas_src(4L, "data a; run;", col = 21L)$col, 21L)
  expect_identical(sas_src(4L, "x", places = c(4, 1, 1, 2))$places, c(4L, 1L, 1L, 2L))
  expect_error(sas_src(4L, "x", col = 0L), class = "sasonr_error")
  expect_error(sas_src(4L, "x", places = 1:3), class = "sasonr_error")
})

test_that("a script step without the program columns of its NOTE places fails loud", {
  withr::local_options(sasonr.step_notes = TRUE)
  # a PROC SQL step after another step on its line is written from its
  # statements: its lines carry no program columns
  r <- sas_run("data b; x = 1; run; proc sql; create table c as select x from b; quit;\n")
  sc <- paste(as.character(sas_script(r)), collapse = "\n")
  expect_match(sc, "places = c(1L, 0L, 0L, 2L)", fixed = TRUE)
  # several lines in one group
  expect_identical(
    script_src_unknown(sas_src(3:5, "a;\nb;\nc;"), TRUE)$places,
    c(3L, 0L, 0L, 2L)
  )
  env <- run_script(sas_script(r))
  expect_identical(sas_work(env$s)$c, r$work$c)
  # a NOTE place on such a line stops instead of taking the text's column
  s <- sas_session()
  expect_error(
    sas_data_step(
      s,
      "a",
      \(work) {
        work$a <- tibble::tibble(x = sas_add(NA_real_, 1, .at = c(4L, 22L)))
      },
      .sas_src = sas_src(4L, places = c(4L, 0L, 0L, 0L), "data a; a = .; x = a + 1; run;")
    ),
    class = "sasonr_unsupported"
  )
})

test_that("sas_script(tidy =) is removed and names log = \"none\"", {
  tr <- sas_translate("data a; x = 1; run;")
  expect_error(sas_script(tr, tidy = TRUE), 'log = "none"', class = "sasonr_error")
  expect_error(sas_script(tr, tidy = FALSE), 'log = "none"', class = "sasonr_error")
})

test_that("log = \"none\" is the same code without the log bookkeeping", {
  withr::local_options(sasonr.step_notes = TRUE)
  ref <- sas_run(script_prog)
  sas_txt <- script_flat(sas_script(ref))
  txt <- script_flat(sas_script(ref, log = "none"))
  expect_true("s <- sas_session(log = \"none\")" %in% txt)
  # the verbs whose SAS text only the log reads: no `.sas_src`, a comment
  # with their program lines
  for (v in c("sas_options", "sas_title", "sas_proc_step")) {
    expect_true(any(grepl(paste0(v, "[(].*[.]sas_src = "), sas_txt)), info = v)
    expect_false(any(grepl(paste0(v, "[(].*[.]sas_src = "), txt)), info = v)
  }
  expect_true(all(c("# SAS line 2", "# SAS line 15", "# SAS line 17") %in% txt))
  # a DATA step keeps its SAS text (the attributes of its outputs)
  expect_match(paste(txt, collapse = "\n"), ".sas_src = sas_src(", fixed = TRUE)
  env <- run_script(sas_script(ref, log = "none"))
  expect_identical(sas_work(env$s), ref$work)
  expect_false(any(grepl("^NOTE: The data set", sas_log(env$s, echo = FALSE))))
})

test_that("log = \"none\" leaves out the NOTE places and the read NOTE calls", {
  withr::local_options(sasonr.step_notes = TRUE)
  prog <- "
data a; input x y $; datalines;
1 a
. b
3 c
;
data b; set a(where=(x > 0)); z = x / 0; w = x + 1; run;
data c; set a; where y ne 'b'; v = x + 1; run;
"
  ref <- sas_run(prog)
  sas_txt <- paste(as.character(sas_script(ref)), collapse = "\n")
  txt <- paste(as.character(sas_script(ref, log = "none")), collapse = "\n")
  expect_match(sas_txt, ".at = c(7L, 37L)", fixed = TRUE)
  expect_no_match(txt, ".at = ", fixed = TRUE)
  # the read NOTE comes from the reading code and the step's translation
  expect_no_match(sas_txt, "sas_rt_note_read", fixed = TRUE)
  expect_no_match(sas_txt, "where = \"", fixed = TRUE)
  log <- sas_log(ref, echo = FALSE)
  flat <- paste(as.character(log), collapse = "\n")
  for (x in c(
    "NOTE: There were 2 observations read from the data set WORK.A.\n      WHERE x>0;",
    "NOTE: There were 2 observations read from the data set WORK.A.\n      WHERE y not = 'b';"
  )) {
    expect_match(flat, x, fixed = TRUE)
  }
  env <- run_script(sas_script(ref, log = "none"))
  expect_identical(sas_work(env$s), ref$work)
  env2 <- run_script(sas_script(ref))
  expect_identical(sas_work(env2$s), ref$work)
  expect_identical(sas_log(env2$s, echo = FALSE), log)
})

test_that("a LIBNAME member is read through the session, never as an R symbol", {
  dir <- withr::local_tempdir()
  prog <- paste0(
    "libname sd '",
    dir,
    "';\n",
    "data sd.ex; x = 1; run;\n",
    "data b; set sd.ex; y = x + 1; run;\n"
  )
  withr::local_dir(dir)
  ref <- sas_run(prog)
  txt <- as.character(sas_script(sas_translate(prog)))
  expect_false(any(grepl("sd\\.ex *[|]>|<- *sd\\.ex\\b", txt)))
  env <- run_script(sas_script(sas_translate(prog)))
  expect_identical(sas_work(env$s), ref$work)
})

# D13: the steps a macro generates, translated in both forms
mc_prog <- paste(
  "%macro dt(v); &v._n = input(&v, yymmdd10.); %mend;",
  "%macro mk(out); data &out; set a; z = 2; run; %mend;",
  "data a; x = '2020-01-02'; run;",
  "data b;",
  "  set a;",
  "  %dt(x)",
  "  y = 1;",
  "run;",
  "%mk(c)",
  sep = "\n"
)

script_body <- function(x) {
  txt <- as.character(sas_script(x))
  txt[-seq_len(match("library(sasonr)", txt) - 1L)]
}

test_that("a translation and a trace write the same script for macro-generated steps", {
  ref <- sas_run(mc_prog)
  expect_identical(script_body(ref), script_body(sas_translate(mc_prog)))
  sc <- sas_script(ref)
  verbs <- vapply(sc, `[[`, "", "verb")
  expect_identical(sum(verbs == "data"), 3L)
  txt <- as.character(sc)
  # the step's `.sas_src` shows %dt(x) itself: no comment names it
  expect_false("# macro call, SAS line 6: %dt(x)" %in% txt)
  expect_true("# macro call, SAS line 9: %mk(c)" %in% txt)
  env <- run_script(sc)
  expect_identical(sas_work(env$s), ref$work)
})

test_that("an open-code macro call that generates an empty statement runs in the script", {
  withr::local_options(sasonr.step_notes = TRUE)
  prog <- paste(
    "%macro inner; %let v = fromInner; %mend;",
    "%macro outer; %global outv; %local v; %let v = fromOuter; %inner; %let outv = &v; %mend;",
    "%outer",
    "data _null_;",
    "  put \"SCOPE=&outv\";",
    "run;",
    sep = "\n"
  )
  s0 <- sas_session()
  sas_run(prog, session = s0)
  for (x in list(sas_translate(prog), sas_run(prog))) {
    sc <- sas_script(x)
    # %outer is run by exactly one node, the one before the step
    has <- vapply(sc, function(n) any(n$sas_lines == 3L), TRUE)
    expect_identical(sum(has), 1L)
    expect_identical(sc[[which(has)]]$verb, "deferred")
    env <- run_script(sc)
    expect_identical(
      as.character(sas_log(env$s, echo = FALSE)),
      as.character(sas_log(s0, echo = FALSE))
    )
  }
})

test_that("a step after open code that shares a line with a step keeps the expanded text", {
  withr::local_options(sasonr.step_notes = TRUE)
  prog <- paste(
    "%macro outer; %global outv; %let outv = y;; %mend;",
    "%macro one; 1 %mend;",
    "%outer data _null_;",
    "  put \"S=&outv\";",
    "run;",
    "data _null_;",
    "  f = %one;",
    "  put \"S=&outv\" f=;",
    "run;",
    sep = "\n"
  )
  s0 <- sas_session()
  sas_run(prog, session = s0)
  sc <- sas_script(sas_translate(prog))
  # no node runs %outer again: the last step cannot read &outv when it runs
  nd <- sc[[length(sc)]]
  expect_false(isTRUE(eval(nd$lang$.sas_src, asNamespace("sasonr"))$macro))
  env <- run_script(sc)
  expect_identical(
    as.character(sas_log(env$s, echo = FALSE)),
    as.character(sas_log(s0, echo = FALSE))
  )
})

test_that("a macro call that spans lines is written as one comment line", {
  prog <- paste(
    "%macro dt(v, w=); &v._n = input(&v, yymmdd10.); %mend;",
    # (data b shares its first line: its `.sas_src` is the expanded text)
    "data a; x = '2020-01-02'; run; data b;",
    "  set a;",
    "  %dt(x,",
    "      w = %str(1, 2))",
    "run;",
    sep = "\n"
  )
  txt <- as.character(sas_script(sas_run(prog)))
  expect_true("# macro call, SAS line 4: %dt(x, w = %str(1, 2))" %in% txt)
  expect_identical(sum(grepl("sas_deferred", txt)), 1L)
})

test_that("a trace sets the global variable that a macro call inside a step sets", {
  prog <- paste(
    "%let g = 0;",
    "%macro dt(v); %let g = 1; &v._n = 1; %mend;",
    "data b;",
    "  %dt(x)",
    "run;",
    "data c; y = &g; run;",
    sep = "\n"
  )
  ref <- sas_run(prog)
  sc <- sas_script(ref)
  # the step keeps its translation, its `.sas_src` the call: running it sets
  # &g again (no sas_macro_let() for it)
  expect_false(any(vapply(sc, function(n) any(n$sas_lines == 4L) && n$verb == "deferred", TRUE)))
  expect_false(any(vapply(sc, function(n) n$verb == "sas_macro_let", TRUE)))
  env <- run_script(sc)
  expect_identical(sas_work(env$s), ref$work)
})

test_that("a trace keeps a step with a macro statement on its lines as SAS text", {
  prog <- "data b;\n  %let q = 2;\n  x = &q;\nrun;"
  sc <- sas_script(sas_run(prog))
  expect_identical(sc[[1]]$verb, "deferred")
})

test_that("the %PUT lines of a macro call inside a step come from the call", {
  withr::local_options(sasonr.step_notes = TRUE)
  prog <- paste(
    "%macro dt(v); %put calling dt; &v._n = 1; %mend;",
    "data b;",
    "  %dt(x)",
    "run;",
    sep = "\n"
  )
  s0 <- sas_session()
  sas_run(prog, session = s0)
  ref <- sas_run(prog)
  sc <- sas_script(ref)
  # the step's source holds the call, which the macro processor expands
  # (and writes its %PUT lines) when the script runs
  expect_identical(vapply(sc, `[[`, "", "verb")[-1], "data")
  env <- run_script(sc)
  expect_identical(sas_work(env$s), ref$work)
  expect_identical(
    as.character(sas_log(env$s, echo = FALSE)),
    as.character(sas_log(s0, echo = FALSE))
  )
})

test_that("a translated step shows the macro calls on its lines, not their expansion", {
  withr::local_options(sasonr.step_notes = TRUE)
  prog <- paste(
    "options mprint;",
    "%macro dt(v); if length(&v) >= 10 then &v._n = input(substr(&v, 1, 10), yymmdd10.); %mend;",
    "data a; x = '2020-01-02'; y = '2021-03-04'; run;",
    "data b;",
    "  set a;",
    "  %dt(x)",
    "  %dt(y)",
    "run;",
    sep = "\n"
  )
  ref <- sas_run(prog)
  for (sc in list(sas_script(ref), sas_script(sas_translate(prog)))) {
    nd <- sc[[length(sc)]]
    expect_identical(nd$verb, "data")
    src <- eval(nd$lang$.sas_src, asNamespace("sasonr"))
    expect_true(isTRUE(src$macro))
    expect_match(src$text, "  %dt(x)\n  %dt(y)", fixed = TRUE)
    expect_false(grepl("yymmdd10", src$text, fixed = TRUE))
    env <- run_script(sc)
    expect_identical(sas_work(env$s), ref$work)
    expect_identical(
      as.character(sas_log(env$s, echo = FALSE)),
      as.character(sas_log(ref, echo = FALSE))
    )
  }
})

test_that("a step after a call that generated an empty statement shows its macro calls", {
  withr::local_options(sasonr.step_notes = TRUE)
  prog <- paste(
    "%macro one;1%mend;",
    "%macro inner;%let v=x;%mend;",
    "%macro outer;%global outv;%inner;%let outv=y;%mend;",
    "%outer",
    "data _null_;",
    "  f = %one;",
    "  put \"S=&outv\" f=;",
    "run;",
    sep = "\n"
  )
  ref <- sas_run(prog)
  sc <- sas_script(ref)
  # %outer (line 4) runs in its own node; the step's `.sas_src` holds %one
  expect_identical(sum(vapply(sc, function(n) any(n$sas_lines == 4L), TRUE)), 1L)
  nd <- sc[[length(sc)]]
  expect_true(isTRUE(eval(nd$lang$.sas_src, asNamespace("sasonr"))$macro))
  expect_false(any(startsWith(as.character(sc), "# macro call")))
  env <- run_script(sc)
  expect_identical(
    as.character(sas_log(env$s, echo = FALSE)),
    as.character(sas_log(ref, echo = FALSE))
  )
})

test_that("a procedure-form step whose source calls a macro checks the expanded text", {
  prog <- paste(
    "%macro bump(v); &v = &v + 1; %mend;",
    "data a; do k = 1 to 3; x = k; output; end; run;",
    "data b;",
    "  set a;",
    "  by k;",
    "  %bump(x)",
    "run;",
    sep = "\n"
  )
  ref <- sas_run(prog)
  sc <- sas_script(sas_translate(prog))
  nd <- sc[[length(sc)]]
  expect_true("set" %in% names(nd$lang))
  expect_true(isTRUE(eval(nd$lang$.sas_src, asNamespace("sasonr"))$macro))
  env <- run_script(sc)
  expect_identical(sas_work(env$s), ref$work)
})

test_that("a session with log = \"none\" writes no page headers and the same data", {
  withr::local_options(sasonr.step_notes = TRUE)
  long <- paste(rep("data _null_; x = 1; run;", 30), collapse = "\n")
  prog <- paste("options nodate nonumber ps=20;", long, "data a; x = 1; run;", sep = "\n")
  s <- sas_session(log = "none")
  r <- sas_run(prog, session = s)
  expect_identical(r$status, "ok")
  expect_false(any(startsWith(unclass(sas_log(s, echo = FALSE)), "\f")))
  expect_identical(sas_work(s), sas_run(prog)$work)
})

test_that("each macro invocation's call comment names its own call", {
  # a second invocation of the same macro: the comment had the first call's
  # line (script_inv was kept from the first invocation)
  prog <- paste(
    "%macro mk(ds); data &ds; x = 1; run; %mend;",
    "%mk(a);",
    "%mk(b);",
    sep = "\n"
  )
  txt <- as.character(sas_script(sas_translate(prog)))
  expect_true("# macro call, SAS line 2: %mk(a)" %in% txt)
  expect_true("# macro call, SAS line 3: %mk(b)" %in% txt)
  # two calls on one line: the column tells them apart
  prog2 <- paste(
    "%macro mk(ds); data &ds; x = 1; run; %mend;",
    "%mk(a); %mk(b);",
    sep = "\n"
  )
  txt2 <- as.character(sas_script(sas_translate(prog2)))
  expect_true("# macro call, SAS line 2: %mk(a)" %in% txt2)
  expect_true("# macro call, SAS line 2: %mk(b)" %in% txt2)
  # the trace form writes the same comments (the same script body)
  expect_identical(script_body(sas_translate(prog2)), script_body(sas_run(prog2)))
})


test_that("a second macro invocation that defers starts at its own call line", {
  # the deferral of the second call's chunk must use its own line, not the
  # line of the first invocation (script_defer_rest(), eng$script_inv)
  prog <- paste(
    "%macro mk(ds, v);",
    "  data &ds;",
    "    %if &v > 0 %then %let k = 1;",
    "    x = 1;",
    "  run;",
    "%mend;",
    "%mk(a, 1);",
    "proc sql; select count(*) into :n from a; quit;",
    "%mk(b, &n);",
    sep = "\n"
  )
  sc <- suppressWarnings(sas_script(sas_translate(prog)))
  nd <- sc[[length(sc)]]
  expect_identical(nd$verb, "deferred")
  expect_true(grepl("values known only at run time", nd$why))
  expect_identical(nd$sas_lines, 9L)
})


test_that("global macro variables set on a translated line reach later nodes", {
  withr::local_options(sasonr.step_notes = TRUE)
  progs <- list(
    # a macro call inside a PROC step
    c(
      "%macro setg; %global g; %let g = hello; a %mend;",
      "data a; x = 2; output; x = 1; output; run;",
      "proc sort data=%setg; by x; run;",
      "%put G=&g;"
    ),
    # a step that shares its line with another step
    c(
      "%macro setg; %global g; %let g = hello; 1 %mend;",
      "data a; x = %setg; run; data c; y = 2; run;",
      "%put G=&g;"
    ),
    # open code after a step on its line
    c("data a; x = 1; run; %let g = hi;", "%put G=&g;"),
    # a macro that generates a step and sets a global variable
    c(
      "%macro m; data a; x = 1; run; %global g; %let g = v1; %mend;",
      "%m",
      "%put G=&g;"
    ),
    # %SYMDEL inside a step's macro call
    c(
      "data a; x = 1; run; %let g = 1;",
      "%macro del; %symdel g; a %mend;",
      "proc sort data=%del; by x; run;",
      "%put G=&g;"
    ),
    # a call run again by its step is not applied twice
    c(
      "%let n = 0;",
      "%macro bump; %let n = %eval(&n + 1); %mend;",
      "data a;",
      "  x = 1 %bump;",
      "run;",
      "proc sort data=a %bump; by x; run;",
      "%put N=&n;"
    )
  )
  for (p in progs) {
    prog <- paste(p, collapse = "\n")
    s0 <- sas_session()
    suppressWarnings(sas_run(prog, session = s0))
    for (x in list(suppressWarnings(sas_translate(prog)), suppressWarnings(sas_run(prog)))) {
      env <- suppressWarnings(run_script(sas_script(x)))
      expect_identical(
        as.character(sas_log(env$s, echo = FALSE)),
        as.character(sas_log(s0, echo = FALSE))
      )
      expect_identical(sas_macro_vars(env$s), sas_macro_vars(s0))
      expect_identical(sas_work(env$s), sas_work(s0))
    }
  }
})

test_that("the script sets global macro variables with sas_macro_let()", {
  prog <- paste(
    "%macro setg; %global g; %let g = hello; a %mend;",
    "data a; x = 1; run;",
    "proc sort data=%setg; by x; run;",
    "%put G=&g;",
    sep = "\n"
  )
  txt <- as.character(sas_script(sas_translate(prog)))
  expect_true(any(grepl('sas_macro_let(g = "hello")', txt, fixed = TRUE)), info = txt)
  s <- sas_session()
  sas_macro_let(s, g = "x", h = "y")
  sas_macro_let(s, h = NULL)
  expect_identical(sas_macro_vars(s)$g, "x")
  expect_false("h" %in% names(sas_macro_vars(s)))
  expect_error(sas_macro_let(s, "x"), class = "sasonr_error")
})

test_that("an unresolved macro call defers in sas_translate(); the script log equals the run", {
  withr::local_options(sasonr.step_notes = TRUE)
  run_script <- function(sc) {
    env <- new.env(parent = globalenv())
    suppressMessages(eval(parse(text = as.character(sc)), env))
    env
  }
  chk <- function(prog) {
    r <- suppressWarnings(sas_run(prog, on_error = "sas"))
    lg <- as.character(sas_log(r, echo = FALSE))
    tr <- suppressWarnings(sas_translate(prog))
    env <- withr::with_options(list(sasonr.on_error = "sas"), run_script(sas_script(tr)))
    expect_identical(as.character(sas_log(env$s, echo = FALSE)), lg)
    expect_identical(sas_work(env$s), r$work)
    # the trace script too: it must exist and run to the same WORK and log
    env2 <- withr::with_options(list(sasonr.on_error = "sas"), run_script(sas_script(r)))
    expect_identical(as.character(sas_log(env2$s, echo = FALSE)), lg)
    expect_identical(sas_work(env2$s), r$work)
  }
  # 1. unresolved call, then %put
  chk("data a; x = 1; run;\n%nosuchmacro\n%put after;")
  # 2. compile-failing macro, then a call
  chk("%macro bad;\n  %goto nowhere;\n%mend;\n%bad\n%put after;")
  # 3. %SYSMACDELETE then an invocation of the deleted macro
  chk(paste(
    "%macro m; %put hi; %mend;",
    "data a; x = 1; run;",
    "%sysmacdelete m;",
    "%m",
    "%put after;",
    sep = "\n"
  ))
  # a compile-failing macro called at the start of a line with more code
  chk("%macro bad;\n  %goto nowhere;\n%mend;\n%bad %put after;")
  # 4. %SYSMACDELETE on the line of a step: the line runs through the macro
  #    processor again
  chk("%macro m; %put hi; %mend;\ndata a; x = 1; run; %sysmacdelete m;")
})

test_that("an unresolved macro call does not hide a later syntax error", {
  withr::local_options(sasonr.step_notes = TRUE)
  # the unresolved call is a property of the chunk's own text (its prov), not
  # a session state: a later translation with a real syntax error still fails
  expect_no_error(
    suppressWarnings(sas_translate("data a; x = 1; run;\n%nosuchmacro\n%put after;"))
  )
  expect_error(sas_translate("data a; x = (1 + ; run;"))
})


test_that("a macro error while a chunk is built leaves the next translation unaffected", {
  withr::local_options(sasonr.step_notes = TRUE)
  # a macro-time error in the middle of a chunk: the sink's unresolved mark
  # goes with that sink, not the session
  bad <- "%macro m;\n  %let x = %eval(1 +);\n%mend;\n%m"
  try(suppressWarnings(sas_run(bad, on_error = "sas")), silent = TRUE)
  # a later translation with a real syntax error still fails
  expect_error(sas_translate("data a; x = (1 + ; run;"))
  expect_no_error(suppressWarnings(sas_translate("data a; x = 1; run;")))
})

test_that("script_coverage_check() names a program line no script node covers", {
  src <- c("data a; x = 1; run;", "%put hi;")
  nodes <- list(list(type = "data", line = 1L, sas = "data a; x = 1; run;"))
  gap <- script_coverage_check(src, nodes, c(1L, 2L))
  expect_identical(gap$lines, 2L)
  # every line covered by one node
  nodes <- list(list(type = "deferred", line = 1L, sas = "data a; x = 1; run;\n%put hi;"))
  expect_null(script_coverage_check(src, nodes, c(1L, 2L)))
  # a comment line and a terminator line hold no code; a statement comment in
  # front of code on the same line is no comment line
  src2 <- c(
    "data a;",
    "/* comment",
    "  more */",
    "  x = 1;",
    "run;",
    "* c; data b; y = 2; run;"
  )
  nodes2 <- list(
    list(type = "data", line = 1L, sas = "data a;"),
    list(type = "data", line = 4L, sas = "  x = 1;"),
    list(type = "data", line = 6L, sas = "* c; data b; y = 2; run;")
  )
  expect_null(script_coverage_check(src2, nodes2, 1:6))
  # a whole-line node sharing its line with another node would run twice
  nodes3 <- list(
    list(type = "deferred", line = 1L, sas = "data a;"),
    list(type = "data", line = 1L, sas = "data a;")
  )
  gap3 <- script_coverage_check("data a;", nodes3, 1L)
  expect_identical(gap3$lines, 1L)
})

test_that("%nosuchmacro before a DATA step: a translation defers, the trace stays fail loud", {
  withr::local_options(sasonr.step_notes = TRUE)
  prog <- "data a; x = 1; run;\n%nosuchmacro\ndata b; y = 2; run;"
  r <- suppressWarnings(sas_run(prog, on_error = "sas"))
  lg <- as.character(sas_log(r, echo = FALSE))
  tr <- suppressWarnings(sas_translate(prog))
  env <- new.env(parent = globalenv())
  withr::with_options(
    list(sasonr.on_error = "sas"),
    suppressMessages(eval(parse(text = as.character(sas_script(tr))), env))
  )
  expect_identical(as.character(sas_log(env$s, echo = FALSE)), lg)
  expect_identical(sas_work(env$s), r$work)
  expect_error(suppressWarnings(sas_script(r)), class = "sasonr_unsupported")
})

test_that("%SYSMACDELETE on a line with two steps runs the line once", {
  withr::local_options(sasonr.step_notes = TRUE)
  run_script <- function(sc) {
    env <- new.env(parent = globalenv())
    suppressMessages(eval(parse(text = as.character(sc)), env))
    env
  }
  chk <- function(prog) {
    r <- suppressWarnings(sas_run(prog, on_error = "sas"))
    lg <- as.character(sas_log(r, echo = FALSE))
    for (st in list(sas_script(r), sas_script(suppressWarnings(sas_translate(prog))))) {
      env <- withr::with_options(list(sasonr.on_error = "sas"), run_script(st))
      expect_identical(as.character(sas_log(env$s, echo = FALSE)), lg)
      expect_identical(sas_work(env$s), r$work)
    }
  }
  # two steps on the line of the %SYSMACDELETE: one deferred node for the line
  chk("%macro m; %mend;\ndata a; x = 1; run; data b; y = 2; run; %sysmacdelete m;")
  # a step a macro call generates and the %SYSMACDELETE on the call's line
  chk("%macro m; data a; x = 1; run; %mend;\n%m; %sysmacdelete m;")
})

test_that("a macro error before a flush leaves no unresolved mark in the same session", {
  withr::local_options(sasonr.step_notes = TRUE)
  s <- sas_session()
  on.exit(s$close(), add = TRUE)
  # a macro-time error inside a chunk (the sink's mark goes with that sink)
  bad <- "data a;\n  x = 1;\n  %let y = %eval(1 +);\nrun;"
  try(suppressWarnings(sas_run(bad, session = s, on_error = "sas")), silent = TRUE)
  # the same session: a program with a real syntax error still fails
  expect_error(sas_run("data a; x = (1 + ; run;", session = s, on_error = "abort"))
  # and a good program still runs
  r <- suppressWarnings(sas_run("data a; x = 1; run;", session = s))
  expect_true("a" %in% names(r$work))
})

test_that("script_coverage_check() reports a gap when the program cannot be lexed", {
  local_mocked_bindings(sas_lex = function(...) stop("boom"))
  gap <- script_coverage_check(
    c("data a;"),
    list(list(type = "data", line = 1L, sas = "data a;")),
    1L
  )
  expect_identical(gap$lines, 1L)
  expect_match(gap$why, "could not be lexed")
})

test_that("a macro error in the middle of a DATA step fails loud", {
  # %DO %TO with an unresolved bound inside a macro: the step is not run and
  # the run fails loud (the step stops with errors)
  bad <- paste(
    "%macro bad;",
    "  data b;",
    "    %do i = 1 %to &MAXID.;",
    "      y = &i.;",
    "      output;",
    "    %end;",
    "  run;",
    "%mend;",
    "%bad",
    sep = "\n"
  )
  expect_error(
    suppressWarnings(sas_run(bad, on_error = "sas")),
    class = "sasonr_unsupported"
  )
  expect_error(
    suppressWarnings(sas_translate(bad)),
    class = "sasonr_macro_eval_error"
  )
  # a macro error between steps (open code): the following DATA step runs in
  # syntax-check mode; the data set is created with 0 observations
  ok <- "data a; x = 1; run;\n%let y = %eval(1 +);\ndata c; z = 3; run;"
  r <- suppressWarnings(sas_run(ok, on_error = "sas"))
  expect_identical(sort(names(r$work)), c("a", "c"))
  expect_identical(nrow(r$work$c), 0L)
})

test_that("translation and script fail loud for shapes a script cannot express yet", {
  withr::local_options(sasonr.step_notes = TRUE)
  run_shape <- function(code) suppressWarnings(sas_run(code, on_error = "sas"))
  check_shape <- function(code, pattern) {
    r <- run_shape(code)
    expect_error(sas_translate(code), pattern, class = "sasonr_unsupported")
    expect_error(sas_script(r), pattern, class = "sasonr_unsupported")
  }
  # computed %GOTO with CALL SYMPUT: SYMPUT's scope depends on the %GOTO
  check_shape(
    paste(
      "%let where = done;",
      "%macro cg;",
      "  data _null_;",
      "    call symput('cgvar1', 'a token');",
      "  run;",
      "  %if 1=0 %then %goto &where;",
      "%done:",
      "  %put IN=[&cgvar1];",
      "%mend;",
      "%cg",
      sep = "\n"
    ),
    "computed %GOTO and CALL SYMPUT"
  )
  # an open-code %EVAL with a missing operand changes the following step
  check_shape(
    "%let x = %eval(1 +);\ndata a; x = 1; run;",
    "open-code %EVAL expression with a missing operand"
  )
  # a DATA step generated by a macro whose run writes a NOTE with a place:
  # the script has no macro definition around the step to place the NOTE
  p11 <- paste(
    "options nomprint;",
    "%macro steps;",
    "data one; a = .; x = a + 1; run;",
    "data two; set one; y = a * 2; z = x - 3; run;",
    "%mend steps;",
    "%steps",
    sep = "\n"
  )
  expect_s3_class(sas_translate(p11), "sasonr_translation")
  expect_error(
    sas_script(run_shape(p11)),
    "NOTE place on a line with macro references in a DATA step generated by a macro",
    class = "sasonr_unsupported"
  )
  # a macro-generated DATA step without a NOTE place translates and scripts
  plain <- paste(
    "%macro m;",
    "data a; x1 = 1; x2 = 2; y = x1 + x2; run;",
    "%mend;",
    "%m",
    sep = "\n"
  )
  expect_s3_class(sas_translate(plain), "sasonr_translation")
  expect_s3_class(sas_script(run_shape(plain)), "sasonr_script")
  # the same words in comments and strings are not the shapes
  harmless <- paste(
    "/* %eval(1 +) */",
    "%macro h; /* %goto &x; */ data a; call symput('x','y'); run; %mend;",
    "%h",
    "data b; y = '%eval(1 +)'; run;",
    sep = "\n"
  )
  expect_s3_class(sas_translate(harmless), "sasonr_translation")
  # DATALINES in a macro-generated DATA step: the macro ERROR and the
  # syntax-check mode it starts cannot be expressed by the script
  check_shape(
    paste(
      "%macro m;",
      "data a; input x; datalines;",
      "1",
      ";",
      "run;",
      "%mend;",
      "%m",
      "data b; y = 1; run;",
      sep = "\n"
    ),
    "DATALINES in a DATA step generated by a macro"
  )
})

test_that("a * comment statement is not scanned for macro triggers", {
  # a macro call at the start of a star comment is not expanded
  prog <- paste(
    "%macro xptlike;",
    "  %do i = 1 %to &nb.;",
    "    %put ITER=&i;",
    "  %end;",
    "%mend;",
    "*%xptlike;",
    "data a;",
    "  x = 42;",
    "run;",
    sep = "\n"
  )
  r <- suppressWarnings(sas_run(prog, on_error = "sas"))
  expect_identical(r$work$a$x, 42)
  # macro statements in a star comment are not executed
  p2 <- paste("*%let x=1;", "%put X=[&x];", "data a; x = 1; run;", sep = "\n")
  r2 <- suppressWarnings(sas_run(p2, on_error = "sas"))
  lg <- paste(as.character(sas_log(r2, echo = FALSE)), collapse = "\n")
  expect_match(lg, "X=[&x]", fixed = TRUE)
  # boundaries unchanged: a %* comment, a /* */ comment and * as multiplication
  p3 <- paste(
    "%* %put NOPE;",
    "data a; x = 2 * 3; /* %put NOPE; */ y = 1; run;",
    sep = "\n"
  )
  r3 <- suppressWarnings(sas_run(p3, on_error = "sas"))
  expect_identical(r3$work$a$x, 6)
  expect_identical(r3$work$a$y, 1)
  lg3 <- paste(as.character(sas_log(r3, echo = FALSE)), collapse = "\n")
  expect_false(grepl("NOPE", lg3, fixed = TRUE))
})

test_that("a macro-time ERROR inside a DATA step fails loud and the step does not run", {
  # %SYSEVALF with no expression, in the text of a DATA step: the step
  # stops with errors (no data set is made); fail loud
  prog <- "data x; s = \"%sysevalf(,boolean)\"; run;"
  expect_error(
    suppressWarnings(sas_run(prog, on_error = "sas")),
    class = "sasonr_unsupported"
  )
})

test_that("a macro error in a step does not leak into the next submission of the same session", {
  s <- sas_session()
  on.exit(s$close(), add = TRUE)
  bad <- paste(
    "data x;",
    "  s = \"%sysevalf(,boolean)\";",
    "run;",
    sep = "\n"
  )
  expect_error(
    suppressWarnings(sas_run(bad, session = s, on_error = "sas")),
    class = "sasonr_unsupported"
  )
  # the same session: a good program runs normally (no macro_error mark left)
  r <- suppressWarnings(sas_run("data y; z = 1; run;", session = s))
  expect_true("y" %in% names(r$work))
})

test_that("CALL SYMPUT in a macro with a computed %GOTO goes to that macro's local table", {
  cg <- paste(
    "%let where = done;",
    "%macro cg;",
    "  data _null_;",
    "    call symput('cgvar1', 'a token');",
    "  run;",
    "  %if 1=0 %then %goto &where;",
    "  %done:",
    "  %put IN=[&cgvar1];",
    "%mend;",
    "%cg",
    sep = "\n"
  )
  r <- suppressWarnings(sas_run(
    paste(cg, "%put EX=[%symexist(cgvar1)];", sep = "\n"),
    on_error = "sas"
  ))
  lg <- paste(as.character(sas_log(r, echo = FALSE)), collapse = "\n")
  expect_true(grepl("IN=[a token]", lg, fixed = TRUE))
  expect_true(grepl("EX=[0]", lg, fixed = TRUE))
  # a macro without a computed %GOTO keeps its SYMPUT variable global
  plain <- paste(
    "%macro plain;",
    "  data _null_;",
    "    call symput('plvar1', 'p token');",
    "  run;",
    "  %put IN2=[&plvar1];",
    "%mend;",
    "%plain",
    "data _null_;",
    '  put "OPEN2=[&plvar1]";',
    "run;",
    sep = "\n"
  )
  r <- suppressWarnings(sas_run(plain, on_error = "sas"))
  lg <- paste(as.character(sas_log(r, echo = FALSE)), collapse = "\n")
  expect_true(grepl("OPEN2=[p token]", lg, fixed = TRUE))
})

test_that("a TITLE inside a PROC step: the script log equals sas_run()", {
  prog <- paste(
    "data d; g = 'A'; run;",
    "proc freq data=d;",
    "  tables g;",
    "  title 'inner';",
    "run;",
    "proc freq data=d;",
    "  tables g;",
    "run;",
    sep = "\n"
  )
  r <- sas_run(prog)
  env <- run_script(sas_script(sas_translate(prog)))
  expect_identical(sas_work(env$s), r$work)
  expect_identical(as.character(sas_log(env$s)), as.character(sas_log(r)))
  expect_identical(
    as.character(sas_log(env$s, echo = FALSE)),
    as.character(sas_log(r, echo = FALSE))
  )
})

test_that("sas_data_step() checks the columns a partial layout expects", {
  s <- sas_session()
  on.exit(sas_session_close(s), add = TRUE)
  sas_deferred(s, sas_src(1L, "data a; x = 1; run;"))
  expect_error(
    sas_data_step(
      s,
      data = "b",
      set = "a",
      fn = function(work) {
        work$b <- work$a
        work$b
      },
      .sas_src = sas_src(2L, "data b; set a; run;"),
      .expect_cols = c("col4")
    ),
    "COL4",
    class = "sasonr_unsupported"
  )
  expect_error(
    sas_proc_step(s, sas_proc_sort(data = "a", by = x), .expect_cols = "col4"),
    "COL4",
    class = "sasonr_unsupported"
  )
})

test_that("sas_macro_put() resolves macro references known at run time", {
  s <- sas_session()
  on.exit(sas_session_close(s), add = TRUE)
  sas_macro_let(s, n1 = "3")
  sas_macro_put(s, "N=&n1 X=&missing")
  lg <- sas_log(s)
  i <- grep("WARNING: Apparent symbolic reference MISSING not resolved.", lg, fixed = TRUE)
  j <- grep("N=3 X=&missing", lg, fixed = TRUE)
  expect_length(i, 1L)
  expect_length(j, 1L)
  expect_true(i < j)
})

test_that("sas_macro_put() uses the macro resolver for &&, delimiters and % calls", {
  s <- sas_session()
  on.exit(sas_session_close(s), add = TRUE)
  sas_macro_let(s, var1 = "OK", i = "1", x = "b")
  sas_macro_put(s, "A=&&var&i B=&x.suffix C=%upcase(&x)")
  lg <- as.character(sas_log(s))
  expect_true(any(grepl("A=OK B=bsuffix C=B", lg, fixed = TRUE)))
})

test_that("open-code %let, %if %symexist and %put become visible script nodes", {
  prog <- paste(
    "%let x = 4;",
    "%if %symexist(y) = 0 %then %do;",
    "  %let y = 5;",
    "%end;",
    "%put v: &x &y;",
    "data a; x = 1; run;",
    sep = "\n"
  )
  txt <- as.character(sas_script(sas_translate(prog)))
  expect_true(any(grepl("sas_macro_let(x = \"4\")", txt, fixed = TRUE)))
  expect_true(any(grepl("if (sas_macro_symexist(s, \"y\") == 0L)", txt, fixed = TRUE)))
  expect_true(any(grepl("sas_macro_put(\"v: &x &y\"", txt, fixed = TRUE)))
  expect_false(any(grepl("sas_deferred(", txt, fixed = TRUE)))
  r <- sas_run(prog)
  expect_true(any(grepl("v: 4 5", r$log, fixed = TRUE)))
  s <- sas_session()
  on.exit(sas_session_close(s), add = TRUE)
  expect_identical(sas_macro_symexist(s, "y"), 0L)
  sas_macro_let(s, y = "5")
  expect_identical(sas_macro_symexist(s, "y"), 1L)
  sas_macro_symdel(s, "y")
  expect_identical(sas_macro_symexist(s, "y"), 0L)
  expect_warning(sas_macro_symdel(s, "absent"), "Variable not found")
  expect_silent(sas_macro_symdel(s, "absent", nowarn = TRUE))
})

test_that("numbered ranges in DATA data set options do not raise an R error", {
  prog <- paste(
    "data have; c1=1; c2=2; c3=3; d=9; run;",
    "data inp; set have(keep=c1-c3); run;",
    "data outp(keep=c1-c2); set have; run;",
    "data dr; set have(drop=c1-c2); run;",
    sep = "\n"
  )
  r <- sas_run(prog)
  expect_identical(names(r$work$inp), c("c1", "c2", "c3"))
  expect_identical(names(r$work$outp), c("c1", "c2"))
  expect_identical(names(r$work$dr), c("c3", "d"))
})

test_that("the NOT sign in a macro expression: the operator sign in a UTF-8 session, refused in a wlatin1 session", {
  prog <- paste(
    "%macro t1;",
    "  %if 1 \u00ac= 2 %then %put Y; %else %put N;",
    "%mend;",
    "%t1",
    sep = "\n"
  )
  r <- suppressWarnings(sas_run(prog, on_error = "sas"))
  lg <- paste(as.character(sas_log(r, echo = FALSE)), collapse = "\n")
  expect_true(grepl("Y", lg, fixed = TRUE))
  # %SYSEVALF goes through mac_eval() too
  r2 <- suppressWarnings(sas_run("%let x = %sysevalf(1 \u00ac= 2); %put x=[&x];", on_error = "sas"))
  lg2 <- paste(as.character(sas_log(r2, echo = FALSE)), collapse = "\n")
  expect_true(grepl("x=[1]", lg2, fixed = TRUE))
  # a wlatin1 session refuses it
  withr::local_options(sasonr.encoding = "wlatin1")
  expect_error(
    suppressWarnings(sas_run(prog, on_error = "sas")),
    class = "sasonr_unsupported"
  )
  expect_error(
    suppressWarnings(sas_run("%let x = %sysevalf(1 \u00ac= 2);", on_error = "sas")),
    class = "sasonr_unsupported"
  )
})
