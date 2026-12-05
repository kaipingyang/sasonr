# Environment statements of batch programs: DM, ODS LISTING / ODS _ALL_
# CLOSE, the macro options (MLOGIC, MINOPERATOR), MISSING=, FOOTNOTE and the
# TITLE / FOOTNOTE options in the listing.

env_lines <- function(r) strsplit(paste(r$log, collapse = "\n"), "\n")[[1]]
env_msgs <- function(r) grep("^(NOTE|WARNING|ERROR)", env_lines(r), value = TRUE)

env_data <- "data a;\n  do i = 1 to 3; x = i * 2; output; end;\nrun;\n"

test_that("the DM statement changes nothing in a batch run", {
  withr::local_options(sasonr.step_notes = TRUE)
  r0 <- sas_run(paste0(env_data, "proc print data=a; run;"))
  for (dm in c("dm 'log; clear; output; clear;';", "dm log 'clear' continue;")) {
    r <- sas_run(paste0(dm, "\n", env_data, "proc print data=a; run;"))
    expect_identical(r$listing, r0$listing)
    expect_identical(env_msgs(r), env_msgs(r0))
  }
  expect_error(sas_run("dm log = 1;"), class = "sasonr_unsupported")
})

test_that("ODS LISTING CLOSE keeps procedure output out of the listing", {
  r <- sas_run(paste0(
    env_data,
    "ods listing close;\nproc print data=a; run;\nods listing;\nproc print data=a(obs=1); run;"
  ))
  expect_identical(r$listing, c("Obs    i    x", "", " 1     1    2"))
  # the HTML destination is still open: no WARNING
  expect_false(any(grepl("No output destinations", env_lines(r))))
})

test_that("ODS _ALL_ CLOSE: a WARNING before the NOTEs of each procedure with output", {
  withr::local_options(sasonr.step_notes = TRUE)
  r <- sas_run(paste0(
    env_data,
    "ods _all_ close;\nproc print data=a; run;\nproc sql; select * from a; quit;\n",
    "proc sort data=a; by x; run;\nods listing;\nproc print data=a(obs=1); run;"
  ))
  m <- env_msgs(r)
  w <- which(m == "WARNING: No output destinations active.")
  expect_length(w, 2L)
  expect_identical(m[w[1] + 1L], "NOTE: There were 3 observations read from the data set WORK.A.")
  expect_identical(r$listing, c("Obs    i    x", "", " 1     1    2"))
})

test_that("FOOTNOTE lines close each page at PAGESIZE (MAX: 32767) lines", {
  r <- sas_run(paste0(
    env_data,
    "title 'T';\nfootnote 'F1';\nfootnote3 'F3';\nproc print data=a; run;\n",
    "footnote;\nproc print data=a(obs=1); run;"
  ))
  l <- r$listing
  expect_identical(
    l[1:7],
    c("T", "", "Obs    i    x", "", " 1     1    2", " 2     2    4", " 3     3    6")
  )
  expect_identical(l[32765:32767], c("F1", "", "F3"))
  expect_true(all(l[8:32764] == ""))
  expect_identical(l[32768:length(l)], c("\fT", "", "Obs    i    x", "", " 1     1    2"))
})

test_that("FOOTNOTE under PAGESIZE=MAX fills the page to 32767 lines", {
  r <- sas_run(paste0(env_data, "footnote 'F';\nproc print data=a(obs=1); run;"))
  expect_length(r$listing, 32767L)
  expect_identical(r$listing[32767L], "F")
})

test_that("TITLE strings are joined without a blank; the options change nothing in the listing", {
  r <- sas_run(paste0(
    env_data,
    "title 'a' 'b';\ntitle2 j=r 'c' h=2 'd';\ntitle3 bold color=red f='Courier New' height=12pt 'e';\n",
    "proc print data=a(obs=1); run;"
  ))
  expect_identical(r$listing[1:3], c("ab", "cd", "e"))
  expect_error(sas_html(r), class = "sasonr_unsupported")
  expect_error(sas_run("title j=x 'a';"), class = "sasonr_unsupported")
  expect_error(sas_run("title Plain words;"), class = "sasonr_unsupported")
})

test_that("a FOOTNOTE statement inside a PROC step applies to its output", {
  r <- sas_run(paste0(
    env_data,
    "proc print data=a(obs=1);\n  footnote 'In';\nrun;"
  ))
  expect_identical(r$listing[32767], "In")
})

test_that("the macro IN operator under MINOPERATOR", {
  put_of <- function(code) {
    l <- env_lines(sas_run(code))
    l[!grepl("^[0-9]+ ", l) & nzchar(l)]
  }
  p <- put_of(paste(
    "options minoperator;",
    "%let x = B;",
    "%put r1=%eval(&x in A B C);",
    "%put r2=%eval(&x # A C);",
    "%put r3=%eval(&x in (A B C));",
    "%put r4=%eval(2 in 1 02 3);",
    "%put r5=%eval(b in A B C);",
    "%put r6=%eval(1 + 1 in 2 3);",
    "%put r7=%eval((&x in A B) + 1);",
    "%put r8=%eval(&x in A B C and 0);",
    sep = "\n"
  ))
  expect_identical(p, c("r1=1", "r2=0", "r3=1", "r4=1", "r5=0", "r6=1", "r7=2", "r8=0"))
  # MINDELIMITER= is fixed when a macro is compiled; MINOPERATOR is read when it runs
  p <- put_of(paste(
    "%macro early(v); %if &v in A B %then %put early yes; %mend;",
    "options minoperator mindelimiter=',';",
    "%macro late(v); %if &v in A,B %then %put late yes; %else %put late no; %mend;",
    "options mindelimiter=' ';",
    "%late(A)",
    "%early(A)",
    "%macro own(v) / minoperator mindelimiter=':'; %if &v in X:Y %then %put own yes; %mend;",
    "options nominoperator;",
    "%own(Y)",
    sep = "\n"
  ))
  expect_identical(p, c("late yes", "early yes", "own yes"))
  # without MINOPERATOR IN is text: an ERROR (a list that is not plain text fails loud)
  expect_error(sas_run("%put %eval(B in A B);"), class = "sasonr_error")
  expect_error(
    sas_run("options minoperator; %put %eval(-1 in -1 0);"),
    class = "sasonr_error"
  )
})

test_that("OPTIONS MLOGIC traces macro execution in the log", {
  r <- sas_run(paste(
    "options mlogic;",
    "%macro m(a, b=2);",
    "%local i;",
    "%let c = &a.x;",
    "%if &a = 1 %then %put one;",
    "%do i = 1 %to 2; %end;",
    "%do %while(&b > 5); %end;",
    "%mend m;",
    "%m(1)",
    sep = "\n"
  ))
  ml <- grep("^MLOGIC", env_lines(r), value = TRUE)
  expect_identical(
    ml,
    c(
      "MLOGIC(M):  Beginning execution.",
      "MLOGIC(M):  Parameter A has value 1",
      "MLOGIC(M):  Parameter B has value 2",
      "MLOGIC(M):  %LOCAL  I",
      "MLOGIC(M):  %LET (variable name is C)",
      "MLOGIC(M):  %IF condition &a = 1 is TRUE",
      "MLOGIC(M):  %PUT one",
      "MLOGIC(M):  %DO loop beginning; index variable I; start value is 1; stop value is 2; by value is 1.",
      "MLOGIC(M):  %DO loop index variable I is now 2; loop will iterate again.",
      "MLOGIC(M):  %DO loop index variable I is now 3; loop will not iterate again.",
      "MLOGIC(M):  %DO %WHILE(&b > 5) loop beginning; condition is FALSE.  Loop will not be executed.",
      "MLOGIC(M):  Ending execution."
    )
  )
  # MLOGICNEST names the nested macros
  r <- sas_run(paste(
    "options mlogic mlogicnest;",
    "%macro in(x); %mend in;",
    "%macro out; %in(1) %mend out;",
    "%out",
    sep = "\n"
  ))
  expect_true("MLOGIC(OUT.IN):  Parameter X has value 1" %in% env_lines(r))
  # statements whose trace is not implemented fail loud
  expect_error(
    sas_run("options mlogic; %macro m; %symdel x; %mend; %m"),
    class = "sasonr_unsupported"
  )
})

test_that("OPTIONS MISSING= is the text of the ordinary missing value", {
  r <- sas_run(paste(
    "options missing='*';",
    "data a;",
    "  x = .; y = .A; c = put(x, 5.); d = cats('<', x, '>');",
    "  put x= y= c=;",
    "run;",
    "options missing='';",
    "data b; set a; e = put(x, 4.); f = cats('<', x, '>'); run;",
    sep = "\n"
  ))
  expect_true("x=* y=A c=*" %in% env_lines(r))
  expect_identical(r$work$a$c, "    *")
  expect_identical(r$work$a$d, "<*>")
  expect_identical(r$work$b$e, "")
  expect_identical(r$work$b$f, "<>")
  # procedures that write missing values themselves fail loud
  expect_error(
    sas_run("options missing=' '; data a; x = .; run; proc univariate data=a; var x; run;"),
    class = "sasonr_unsupported"
  )
})

test_that("VVALUE of a numeric variable keeps the blanks of its format", {
  r <- sas_run("data a; x = 3.5; c = vvalue(x); run;")
  expect_identical(r$work$a$c, "         3.5")
})

test_that("options without an effect on batch output run; the others fail loud", {
  withr::local_options(sasonr.step_notes = TRUE)
  prog <- paste0(env_data, "proc print data=a; run;")
  r0 <- sas_run(prog)
  for (o in c(
    "options orientation=landscape topmargin=1in leftmargin=0.5in;",
    "options mautosource mrecall sasautos=(sasautos) noquotelenmax msglevel=n mergenoby=nowarn;"
  )) {
    r <- sas_run(paste0(o, "\n", prog))
    expect_identical(r$listing, r0$listing)
    expect_identical(env_msgs(r), env_msgs(r0))
  }
  for (o in c(
    "options mergenoby=warn;",
    "options noxwait;",
    "options nofmterr;",
    "options missing='ab';",
    "options orientation=sideways;",
    "options msglevel=i;",
    "options missing='0';",
    "options mindelimiter='#';",
    "title0 'x';"
  )) {
    expect_error(sas_run(o), class = "sasonr_unsupported")
  }
  expect_error(
    sas_run(paste0("options nobyline;\n", env_data, "proc print data=a; by i; run;")),
    class = "sasonr_unsupported"
  )
  # the SAS autocall macros are not there without the SASAUTOS library
  expect_error(
    sas_run("options sasautos=('/no/such/dir'); %put %left(  a);"),
    class = "sasonr_unsupported"
  )
})

test_that("OPTIONS SYMBOLGEN writes each resolved macro variable reference", {
  r <- sas_run("options symbolgen;\n%let a = 1;\n%let b = &a&a;\n%put b=&b;")
  expect_identical(
    grep("^SYMBOLGEN", env_lines(r), value = TRUE),
    c(
      "SYMBOLGEN:  Macro variable A resolves to 1",
      "SYMBOLGEN:  Macro variable A resolves to 1",
      "SYMBOLGEN:  Macro variable B resolves to 11"
    )
  )
  expect_error(
    sas_run("options symbolgen; %let e = ; %put x&e.y;"),
    class = "sasonr_unsupported"
  )
  expect_error(
    sas_run("options symbolgen; %let a1 = 1; %let i = 1; %put &&a&i;"),
    class = "sasonr_unsupported"
  )
})

test_that("an ODS OUTPUT request is an open destination; ODS _ALL_ CLOSE ends it", {
  withr::local_options(sasonr.step_notes = TRUE)
  means <- "proc means data=a n mean;\n  var x;\nrun;\n"
  r <- sas_run(paste0(
    env_data,
    "ods _all_ close;\nods output Summary=s;\n",
    means,
    "%put syserr=&syserr syscc=&syscc;"
  ))
  expect_false("WARNING: No output destinations active." %in% env_lines(r))
  expect_true("s" %in% names(r$work))
  expect_true("syserr=0 syscc=0" %in% env_lines(r))
  r <- sas_run(paste0(env_data, "ods output Summary=s;\nods _all_ close;\n", means))
  expect_true("WARNING: No output destinations active." %in% env_lines(r))
  expect_false("s" %in% names(r$work))
})

test_that("a quoted item of a macro IN list keeps its delimiters", {
  l <- env_lines(sas_run(paste(
    "options minoperator;",
    "%put r1=%eval('a b' in 'a b' c);",
    "%put r2=%eval(b in 'a b' c);",
    sep = "\n"
  )))
  expect_true(all(c("r1=1", "r2=0") %in% l))
})

test_that("OPTIONS MISSING= reaches %SYSFUNC and the steps of a script", {
  l <- env_lines(sas_run("options missing='*'; %put r=%sysfunc(sum(.));"))
  expect_true("r=*" %in% l)
  # (%SYSEVALF of an operation on missing values: its NOTE is not written)
  expect_error(sas_run("%put %sysevalf(.+1);"), class = "sasonr_unsupported")
  prog <- "options missing='*';\ndata a; x = .; c = put(x, 4.); d = cats(x); run;\n"
  for (td in c(FALSE, TRUE)) {
    txt <- paste(as.character(sas_script(sas_translate(prog), tidy = td)), collapse = "\n")
    env <- new.env()
    suppressMessages(eval(parse(text = txt), envir = env))
    a <- if (exists(".s", env)) {
      sas_work(env$.s)$a
    } else if (exists("s", env)) {
      sas_work(env$s)$a
    } else {
      env$a
    }
    expect_identical(a$c, "   *")
    expect_identical(a$d, "*")
  }
})

test_that("the script of a run writes the macro trace lines in their place", {
  prog <- paste(
    "options mprint mlogic;",
    "%macro m(n);",
    "  data d&n; x = &n; run;",
    "%mend m;",
    "%m(1)",
    sep = "\n"
  )
  trace <- function(x) grep("^(MLOGIC|MPRINT)", env_lines(list(log = x)), value = TRUE)
  s0 <- sas_session()
  r <- sas_run(prog, session = s0)
  ref <- trace(sas_log(s0, echo = FALSE))
  expect_length(ref, 6L)
  for (td in c(FALSE, TRUE)) {
    txt <- paste(as.character(sas_script(r, tidy = td)), collapse = "\n")
    env <- new.env()
    suppressMessages(eval(parse(text = txt), envir = env))
    ss <- if (exists(".s", env)) env$.s else env$s
    expect_identical(trace(sas_log(ss, echo = FALSE)), ref)
  }
})

# Run `prog` and its script (tidy = FALSE): WORK and the whole log agree; with
# tidy = TRUE the macro trace and %PUT lines agree.
env_script_same <- function(prog) {
  withr::local_options(sasonr.step_notes = TRUE)
  s0 <- sas_session()
  r <- sas_run(prog, session = s0)
  run_script <- function(td) {
    txt <- paste(as.character(sas_script(r, tidy = td)), collapse = "\n")
    env <- new.env()
    suppressMessages(eval(parse(text = txt), envir = env))
    if (exists(".s", env)) env$.s else env$s
  }
  s1 <- run_script(FALSE)
  expect_identical(sas_work(s1), sas_work(s0))
  expect_identical(
    as.character(sas_log(s1, echo = FALSE)),
    as.character(sas_log(s0, echo = FALSE))
  )
  trace <- function(s) {
    l <- env_lines(list(log = sas_log(s, echo = FALSE)))
    grep("^(MLOGIC|MPRINT|SYMBOLGEN|p=|after)", l, value = TRUE)
  }
  expect_identical(trace(run_script(TRUE)), trace(s0))
}

test_that("the script repeats open-code SYMBOLGEN, toggled options and nested macros", {
  env_script_same(paste(
    "options symbolgen;",
    "%let n = 3;",
    "data a;",
    "  x = &n;",
    "run;",
    "options nosymbolgen mlogic mprint;",
    "%macro in(p);",
    "  %put p=&p;",
    "  data b&p; y = &p; run;",
    "%mend in;",
    "%macro out;",
    "  %do i = 1 %to 2;",
    "    %in(&i)",
    "  %end;",
    "%mend out;",
    "%out",
    "%put after;",
    "options nomlogic nomprint symbolgen;",
    "%out",
    sep = "\n"
  ))
})

test_that("a step with macro text that shares its lines with other code has no script", {
  pre <- "options symbolgen;\n%let n = 3;\n%macro v; 5 %mend;\n"
  for (p in c(
    "data one; x = 1; run;\ndata acc; x = 0; run;\nproc append base=acc data=one; run; data q; y = &n; run;",
    "data a; x = &n; run; data b; y = 1; run;",
    "data a; x = 1; run; data b;\n y = &n; run;",
    "data a; x = %v; run; data b; y = 1; run;"
  )) {
    r <- sas_run(paste0(pre, p))
    expect_error(sas_script(r), class = "sasonr_unsupported")
  }
})
