mlog <- function(code, ...) msgs(suppressWarnings(sas_run(code, ...)))

test_that("macro variables resolve with &, &var. and multi-pass &&", {
  expect_equal(mlog("%let a=1; %let b=a; %put R=&&&b;"), "R=1")
  expect_equal(mlog("%let i=2; %let v2=hello; %put R=&&v&i;"), "R=hello")
  expect_equal(mlog("%let x=ab; %put &x.c &x..d;"), "abc ab.d")
  expect_equal(mlog("%let p=v; %let n=3; %let v3=deep; %put &&&p&n;"), "deep")
  expect_equal(mlog("%let x=5; %put &=x;"), "X=5")
})

test_that("%LET strips unquoted blanks; %STR keeps them", {
  expect_equal(mlog("%let x =   a b   ; %put [&x];"), "[a b]")
  expect_equal(mlog("%let x = %str(  a  ); %put [&x];"), "[  a  ]")
  expect_equal(mlog("%let x = %str(a;b); %put &x;"), "a;b")
  expect_equal(mlog("%put %str(it%'s);"), "it's")
})

test_that("double quotes resolve, single quotes do not (compiler text)", {
  code <- "%let x=1; data _null_; a = \"&x\"; b = '&x'; put a= b=; run;"
  expect_equal(mlog(code), "a=1 b=&x")
})

test_that("%NRSTR, %SUPERQ, %BQUOTE and %UNQUOTE", {
  expect_equal(mlog("%put %nrstr(&nothere %nomacro);"), "&nothere %nomacro")
  expect_equal(mlog("%let a = %nrstr(&b); %let b = B; %put %superq(a) &a;"), "&b &b")
  expect_equal(mlog("%let a = %nrstr(&b); %let b = B; %put %unquote(&a);"), "B")
  expect_equal(mlog("%let x = a,b; %put %bquote(&x);"), "a,b")
})

test_that("macro definitions: positional, keyword, PARMBUFF, no-paren calls", {
  expect_equal(
    mlog("%macro p(a, b=2, c=); %put R=&a|&b|&c|; %mend p; %p(1) %p(x, c=z, b=) %p"),
    c("R=1|2||", "R=x||z|", "R=|2||")
  )
  expect_equal(
    mlog("%macro q / parmbuff; %put R=&syspbuff; %mend; %q(1, 2) %q"),
    c("R=(1, 2)", "R=")
  )
  expect_equal(mlog("%macro r(a); %put &a; %mend; %r( spaced  )"), "spaced")
  expect_error(sas_run("%macro r(a); %mend; %r(1, 2)"), class = "sasonr_syntax_error")
  expect_error(sas_run("%macro r(a); %mend; %r(b=1)"), class = "sasonr_syntax_error")
})

test_that("%IF / %ELSE and %DO blocks", {
  code <- "
%macro t(v);
  %if &v > 3 %then %put big; %else %put small;
  %if &v = 1 %then %do; %put one; %put uno; %end;
  %else %do; %put not one; %end;
%mend;
%t(5) %t(1)"
  expect_equal(mlog(code), c("big", "not one", "small", "one", "uno"))
  expect_equal(mlog("%let f=1; %if &f %then %do; %put yes; %end; %else %do; %put no; %end;"), "yes")
  expect_error(sas_run("%if 1 %then %put x;"), class = "sasonr_syntax_error")
})

test_that("%DO loops: iterative (incl. negative %BY), %WHILE, %UNTIL", {
  expect_equal(
    mlog("%macro m; %do i = 5 %to 1 %by -2; %put &i; %end; %put after=&i; %mend; %m"),
    c("5", "3", "1", "after=-1")
  )
  expect_equal(
    mlog("%macro w; %let k=1; %do %while(&k < 4); %put k=&k; %let k=%eval(&k+1); %end; %mend; %w"),
    c("k=1", "k=2", "k=3")
  )
  expect_equal(
    mlog("%macro u; %let k=10; %do %until(&k > 5); %put k=&k; %let k=%eval(&k+1); %end; %mend; %u"),
    "k=10"
  )
  expect_equal(mlog("%macro n; %do i=1 %to 0; %put never; %end; %put i=&i; %mend; %n"), "i=1")
  expect_error(sas_run("%do i=1 %to 2; %end;"), class = "sasonr_syntax_error")
})

test_that("%EVAL is integer arithmetic; comparisons are numeric only for integers", {
  expect_equal(
    mlog("%put %eval(7/2) %eval(-7/2) %eval(2**3) %eval(1+2*3) %eval((1+2)*3);"),
    "3 -3 8 7 9"
  )
  expect_equal(
    mlog("%put %eval(10 > 9) %eval(10.0 > 9) %eval(abc = abc) %eval(1 and 0 or 1);"),
    "1 0 1 1"
  )
  expect_equal(mlog("%put %eval(not 0) %eval(3 ne 3) %eval(a < b);"), "1 0 1")
  expect_error(sas_run("%put %eval(1.5 + 1);"), class = "sasonr_runtime_error")
  expect_error(sas_run("%put %eval(1/0);"), class = "sasonr_runtime_error")
  expect_error(sas_run("%macro m; %if abc %then %put x; %mend; %m"), class = "sasonr_runtime_error")
})

test_that("%SYSEVALF uses floating point and conversion types", {
  expect_equal(
    mlog("%put %sysevalf(7/2) %sysevalf(2.5e2 + 1) %sysevalf(1e10) %sysevalf(10.5 > 9);"),
    "3.5 251 1e10 1"
  )
  expect_equal(
    mlog("%put %sysevalf(2.4, ceil) %sysevalf(-2.6, integer) %sysevalf(0, boolean);"),
    "3 -2 0"
  )
})

test_that("character macro functions", {
  code <- "%let s = Hello World;
%put %upcase(&s)|%lowcase(&s)|%scan(&s, 2)|%scan(&s, -1)|%substr(&s, 1, 5)|%substr(&s, 7)|%index(&s, World)|%length(&s)|%length();"
  expect_equal(mlog(code), "HELLO WORLD|hello world|World|World|Hello|World|7|11|0")
  expect_equal(mlog("%put %scan(a-b-c, 2, -);"), "b")
  expect_equal(mlog("%put %cmpres(  a   b  )|%left(  a)|%trim(a  )|;"), "a b|a|a|")
  # out-of-range arguments: the empty value and a WARNING
  expect_equal(mlog("%put [%substr(abc, 5)];"), "[]")
  expect_warning(
    sas_run("%put [%substr(abc, 5)];"),
    "Argument 2 to macro function %SUBSTR is out of range"
  )
})

test_that("%SYSFUNC supports a small function set and formats", {
  today <- toupper(format(Sys.Date(), "%d%b%Y"))
  # TODAY() is supported in the macro context (function registry)
  expect_identical(mlog("%put %sysfunc(today(), date9.);"), today)
  # a function not yet supported in the macro context is gated
  expect_error(mlog("%put %sysfunc(anyalpha(abc));"), class = "sasonr_strict_error")
  expect_equal(
    mlog("%put %sysfunc(putn(5, z3.)) %sysfunc(compress(a b c)) %sysfunc(sum(1, 2.5));"),
    "005 abc 3.5"
  )
  expect_equal(
    mlog("%put %sysfunc(cats(a, b, c))|%sysfunc(upcase(x))|%sysfunc(strip(  y  ));"),
    "abc|X|y"
  )
  expect_error(sas_run("%put %sysfunc(rand(uniform));"), class = "sasonr_unsupported")
})

test_that("%SYSFUNC EXIST reads session WORK through the supplied member lookup", {
  expect_identical(
    mlog(
      "data a; x = 1; run; %put %sysfunc(exist(a)) %sysfunc(exist(work.a)) %sysfunc(exist(work.zzz));"
    ),
    "1 1 0"
  )
  expect_s3_class(
    sas_translate("%put %sysfunc(exist(a));"),
    "sasonr_translation"
  )
  ses <- new_macro_session()
  ad <- mac_ctx()
  old_ex <- ad$executes
  old_em <- ad$exist_members
  on.exit(
    {
      ad$executes <- old_ex
      ad$exist_members <- old_em
    },
    add = TRUE
  )
  ad$executes <- FALSE
  expect_error(mac_sysfunc("exist(a)", 1L, ses), class = "sasonr_runtime_error")
  ad$executes <- TRUE
  ad$exist_members <- NULL
  expect_error(mac_sysfunc("exist(a)", 1L, ses), class = "sasonr_runtime_error")
})

test_that("macro format checks keep format name and width error classes", {
  expect_error(mac_parse_format("nosuchfmt8."), class = "sasonr_unsupported")
  expect_error(mac_parse_format("percent2."), class = "sasonr_syntax_error")
  expect_identical(mac_parse_format("date9.")$name, "date")
})

test_that("%SYSFUNC OPEN on a libref reads only the header, not rows", {
  s <- sas_session()
  on.exit(sas_session_close(s), add = TRUE)
  old <- sas_rt_active(s)
  on.exit(sas_rt_active(old), add = TRUE)
  s$libs[["rr"]] <- list(engine = "V9", path = ".")
  ses <- MacroProcessor$new(symtab = s$symtab, macros = s$macros)$live
  ad <- mac_ctx()
  old_ex <- ad$executes
  old_dm <- ad$on_ds_meta
  on.exit(
    {
      ad$executes <- old_ex
      ad$on_ds_meta <- old_dm
    },
    add = TRUE
  )
  ad$executes <- TRUE
  ad$on_ds_meta <- function(key, line = NULL) list(vars = c("x", "y"), nobs = 4096)
  testthat::local_mocked_bindings(
    lib_load = function(...) stop("rows read")
  )
  h <- sasonr:::mac_sysfunc_open("rr.a", 1L, ses)
  expect_identical(h, 1L)
  expect_identical(sasonr:::mac_sysfunc_attrn(h, "NOBS", 1L, ses), 4096)
  expect_identical(sasonr:::mac_sysfunc_attrn(h, "NVARS", 1L, ses), 2L)
  expect_identical(sasonr:::mac_sysfunc_varnum(h, "y", 1L, ses), 2L)
  expect_identical(sasonr:::mac_sysfunc_close(h, 1L, ses), 0L)
})

test_that("%LET writes to the nearest table that has the variable; %LOCAL shadows", {
  code <- "
%let x = global;
%macro inner; %let x = inner; %let fresh = f; %mend;
%macro outer; %local x; %let x = outer; %inner %put o=&x; %put s=%symexist(fresh); %mend;
%outer
%put g=&x; %put s=%symexist(fresh);"
  expect_equal(mlog(code), c("o=inner", "s=0", "g=global", "s=0"))
  expect_equal(mlog("%macro m; %global gg; %let gg = 1; %mend; %m %put &gg;"), "1")
  expect_error(sas_run("%local x;"), class = "sasonr_syntax_error")
})

test_that("CALL SYMPUT(X) results are visible after the step, with SAS scoping", {
  expect_equal(mlog("data _null_; call symputx('n', 3); run; %put n=&n;"), "n=3")
  expect_equal(mlog("data _null_; call symput('n', 3); run; %put [&n];"), "[           3]")
  # inside a macro with a nonempty local table -> local
  code <- "%macro m(p); data _null_; call symputx('loc', 'L'); run; %put in=&loc; %mend;
%m(1) %put out=%symexist(loc);"
  expect_equal(mlog(code), c("in=L", "out=0"))
  # empty local table -> global; 'G' forces global
  expect_equal(
    mlog("%macro m2; data _null_; call symputx('g1', 'A'); run; %mend; %m2 %put &g1;"),
    "A"
  )
  expect_equal(
    mlog("%macro m3(p); data _null_; call symputx('g2', 'B', 'G'); run; %mend; %m3(1) %put &g2;"),
    "B"
  )
  # the step before an implicit boundary runs before the next step's text is resolved
  expect_equal(mlog("data _null_; call symputx('a', 7); data _null_; put \"a=&a\"; run;"), "a=7")
  res <- sas_run("data _null_; call symputx('kept', 'yes'); run;")
  expect_equal(res$macro_vars$kept, "yes")
})

test_that("macro-generated steps run in order (t11/t12 pattern)", {
  code <- "%macro m; %do i=1 %to 3; data d&i; x=&i; run; %end; %mend m;
%m
data all; set d1-d3; run;
%macro chk;
  data _null_; set all end=e; s+x; if e then call symputx('tot', s); run;
  %if &tot > 5 %then %put R=BIG; %else %put R=SMALL;
%mend chk;
%chk"
  res <- sas_run(code)
  expect_equal(msgs(res), "R=BIG")
  expect_equal(res$work$all$x, c(1, 2, 3))
})

test_that("DATALINES are not macro-resolved; comments", {
  code <- "%let x=1;\ndata a; input s $; datalines;\n&x\n%put\n;\nrun;\ndata _null_; set a; put s=; run; %* a %put no; ;"
  expect_equal(mlog(code), c("s=&x", "s=%put"))
  expect_equal(mlog("/* %put hidden; */ %put shown;"), "shown")
})

test_that("unresolved references warn and stay as text; unsupported features fail loud", {
  expect_warning(r <- sas_run("%put A=&nope;"), class = "sasonr_macro_warning")
  expect_equal(msgs(r), "A=&nope")
  expect_error(sas_run("%include 'x.sas';"), class = "sasonr_unsupported")
  # an unresolved macro at the start of an open-code statement: the WARNING,
  # then the text goes to the compiler (ERROR 180-322)
  expect_warning(
    r <- sas_run("%undefined_macro", on_error = "sas"),
    class = "sasonr_macro_warning"
  )
  expect_true(any(grepl("^ERROR 180-322:", msgs(r))))
  expect_error(sas_run("%macro m / store; %mend;"), class = "sasonr_unsupported")
})

test_that("sas_translate expands macros without executing", {
  tr <- sas_translate("%macro m(n); data d&n; x = &n; run; %mend; %m(4)")
  expect_equal(tr$steps[[1]]$outputs, "d4")
  expect_match(tr$steps[[1]]$code, "x = 4", fixed = TRUE)
})

test_that("%THEN text drops the terminating semicolon; macro bodies lose line breaks", {
  code <- "%macro c(n);
  %if &n > 0 %then %str(pos; ok);
  %else %str(neg; bad);
%mend;
data _null_; length s $20; s = \"%c(5)\"; put s; s = \"%c(-1)\"; put s; run;
%macro e;
  %do i=1 %to 5;x&i.%if &i = 2 %then %let i = 99;%end;final=&i
%mend;
data _null_; put \"[%e]\"; run;"
  expect_equal(mlog(code), c("pos; ok", "neg; bad", "[x1x2final=100]"))
})

test_that("statement comments do not treat quotes specially", {
  expect_equal(mlog("* it's a comment;\ndata _null_; put 'ok'; run;"), "ok")
})

test_that("SYSINDEX counts macro invocations; %SYSMACEXIST", {
  expect_equal(
    mlog("%macro a; %mend; %a %a %put &sysindex %sysmacexist(a) %sysmacexist(zz);"),
    "2 1 0"
  )
})

test_that("single quotes hide & in %LET; the stored text resolves later in double quotes", {
  code <- "%let t=RESOLVED;
%let q2='AT&t';
data _null_; a = \"&q2\"; b = symget('q2'); put a= / b=; run;
%let t=CHANGED;
data _null_; c = \"&q2\"; put c=; run;"
  expect_equal(mlog(code), c("a='ATRESOLVED'", "b='AT&t'", "c='ATCHANGED'"))
  expect_equal(mlog("%let x=abc; %put %bquote('&x') '&x';"), "'abc' '&x'")
})

test_that("global statements take effect before the macro code that follows them", {
  note <- paste(
    "NOTE: Mathematical operations could not be performed during %SYSFUNC function execution.",
    "The result of the operations have been set to a missing value."
  )
  # a global statement applies to the macro code after it with
  # no step boundary in between, and the %SYSFUNC NOTE written at
  # LINESIZE=MAX is one line
  expect_identical(
    msgs(sas_run("options linesize=max;\n%let d = %sysfunc(mdy(2, 30, 2024));")),
    note
  )
  expect_identical(
    msgs(sas_run("%macro m; options linesize=max; %let d = %sysfunc(mdy(2, 30, 2024)); %mend; %m")),
    note
  )
  # PROC SQL runs its statements one by one
  expect_true(
    note %in%
      msgs(sas_run("proc sql; options linesize=max; %let d = %sysfunc(mdy(2, 30, 2024)); quit;"))
  )
  # the session keeps the option for the next submission
  s <- sas_session()
  sas_run("options linesize=max;", session = s)
  expect_identical(msgs(sas_run("%let d = %sysfunc(mdy(2, 30, 2024));", session = s)), note)
  # an unsupported option fails loud at its own statement, before the macro call after it runs
  expect_error(
    sas_run("options nofmterr; %macro m; %put yes; %mend; %m"),
    class = "sasonr_unsupported",
    regexp = "system option NOFMTERR"
  )
  # an option takes effect at its own statement, before the macro call after it runs
  r <- sas_run("options minoperator; %macro m; %if a in a b %then %put yes; %mend; %m")
  expect_true("yes" %in% strsplit(paste(r$log, collapse = "\n"), "\n")[[1]])
  # the line of an error in an open-code statement after macro code
  e <- tryCatch(
    sas_run("data a; x = 1;\nrun;\n%put y;\n\noptions\n  linesize=abc;\n"),
    error = identity
  )
  expect_s3_class(e, "sasonr_syntax_error")
  expect_equal(e$sas_line, 5)
})

test_that("an OPTIONS statement inside a step applies to the macro code after it in the step", {
  note <- paste(
    "NOTE: Mathematical operations could not be performed during %SYSFUNC function execution.",
    "The result of the operations have been set to a missing value."
  )
  note132 <- c(
    paste(
      "NOTE: Mathematical operations could not be performed during %SYSFUNC function execution.",
      "The result of the operations have been set"
    ),
    "      to a missing value."
  )
  step <- function(body) {
    paste0(
      "data a; x = 1; run;\nproc datasets lib=work nolist;\n",
      body,
      "\nquit;\n%let e = %sysfunc(mdy(2, 30, 2024));\ndata b; x = 1; run;"
    )
  }
  let <- "%let d = %sysfunc(mdy(2, 30, 2024));"
  # the OPTIONS statement applies when it is compiled,
  # before the macro code after it in the step; the session keeps it
  expect_identical(msgs(sas_run(step(paste("options linesize=max;", let)))), c(note, note))
  # macro code before the OPTIONS statement runs under the LINESIZE before it
  expect_identical(msgs(sas_run(step(paste(let, "options linesize=max;")))), c(note132, note))
  # NONOTES suppresses the NOTE, in the step after the statement and after the step
  withr::local_options(sasonr.step_notes = TRUE)
  a_note <- "NOTE: The data set WORK.A has 1 observations and 1 variables."
  expect_identical(msgs(sas_run(step(paste("options nonotes;", let)))), a_note)
  expect_identical(msgs(sas_run(step(paste(let, "options nonotes;")))), c(a_note, note132))
  # ... and in open code (the %SYSFUNC call after the step)
  expect_identical(
    msgs(sas_run("options nonotes; %let d = %sysfunc(mdy(2, 30, 2024));")),
    character()
  )
  withr::local_options(sasonr.step_notes = FALSE)
  # a variable, an array element or a sum statement named OPTIONS is not an OPTIONS statement
  r <- sas_run("data a; options = 1; %let d = %sysfunc(mdy(2, 30, 2024)); run;")
  expect_identical(msgs(r), note132)
  expect_equal(r$work$a$options, 1)
  r <- sas_run(
    "data a; array options{2} o1 o2; options{1} = 5; %let d = %sysfunc(mdy(2, 30, 2024)); run;"
  )
  expect_identical(msgs(r), note132)
  expect_equal(r$work$a$o1, 5)
  r <- sas_run("data a; option + 1; %let d = %sysfunc(mdy(2, 30, 2024)); run;")
  expect_identical(msgs(r), note132)
  expect_equal(r$work$a$option, 1)
})

test_that("the %SYSFUNC NOTE fails loud where the options in effect are not known", {
  in_step <- function(opt) {
    paste(
      "data a; x = 1; run; proc datasets lib=work nolist;",
      opt,
      "%let d = %sysfunc(mdy(2, 30, 2024)); quit;"
    )
  }
  # an OPTIONS statement of the step that does not parse before the step runs
  expect_error(
    sas_run(in_step("options nofmterr;")),
    class = "sasonr_unsupported",
    regexp = "whose effect before the step runs"
  )
  # inside a step only LINESIZE=MAX and NONOTES are supported
  expect_error(
    sas_run(in_step("options linesize=100;")),
    class = "sasonr_unsupported",
    regexp = "whose effect before the step runs"
  )
  expect_error(
    sas_run(in_step("options nonotes notes;")),
    class = "sasonr_unsupported",
    regexp = "whose effect before the step runs"
  )
})

test_that("positive and negative system options apply in the order written", {
  withr::local_options(sasonr.step_notes = TRUE)
  # the last of NOTES / NONOTES wins
  r <- sas_run(
    "options notes nonotes; data a; x = 1; run; options nonotes notes; data b; x = 1; run;"
  )
  expect_identical(msgs(r), "NOTE: The data set WORK.B has 1 observations and 1 variables.")
  # NOSYNTAXCHECK wins, the step after the ERROR runs
  r <- sas_run(
    "options syntaxcheck nosyntaxcheck; data a; x = 1; run; data b; set a y = 2; run;
    data c; x = 1; run;",
    on_error = "sas"
  )
  expect_identical(r$status, "error")
  expect_identical(nrow(r$work$c), 1L)
  # CENTER wins: the listing is centred
  lst <- sas_run("data a; x = 1; run; options nocenter center; proc print data=a; run;")$listing
  expect_true(any(startsWith(lst, "  ")))
  expect_false(any(startsWith(
    sas_run("data a; x = 1; run; options center nocenter; proc print data=a; run;")$listing,
    " Obs"
  )))
  expect_no_error(sas_run(
    "data a; x = 1; run; options center nocenter date nodate number nonumber; proc print data=a; run;"
  ))
})

test_that("%STR(%') in %IF and %DO actions and in macro bodies", {
  code <- "%macro m(x);
  %if &x = 1 %then %let q = %str(%');
  %else %let q = none;
  %put q=&q;   /* q is the quote character; don't change it */
  data a; s = 1; run;
%mend;
%m(2)
%m(1)
"
  r <- sas_run(code)
  expect_true(all(c("q=none", "q='") %in% msgs(r)))
  expect_identical(nrow(r$work$a), 1L)
  r <- sas_run("%macro m;\n  %do;\n    %let q = %str(%');\n  %end;\n  %put q=&q;\n%mend;\n%m\n")
  expect_true("q='" %in% msgs(r))
  r <- sas_run("%macro m;\n  %let q = %str(%');\n  %put q=&q;\n%mend;\n%m\n")
  expect_true("q='" %in% msgs(r))
})

test_that("data lines generated by a macro stop the step and the macro (an ERROR)", {
  r <- sas_run("%macro m;\n  data a; input x; datalines;\n1\n;\n  run;\n%mend;\n%m\n")
  expect_identical(r$status, "error")
  lg <- paste(as.character(sas_log(r, echo = FALSE)), collapse = "\n")
  expect_true(grepl("generated CARDS (data lines)", lg, fixed = TRUE))
  expect_true(grepl("The macro M will stop executing", lg, fixed = TRUE))
})

test_that("%' outside %STR, %NRSTR, %QUOTE and %NRQUOTE fails loud", {
  code <- "%macro m(x);\n  %if &x = 1 %then %let q = %bquote(%');\n  %if &x = 2 %then %let q = %bquote(%');\n  %put q=&q;\n%mend;\n%m(2)\n"
  expect_error(sas_run(code), class = "sasonr_unsupported")
  expect_error(sas_run("%let q = %quote(%'); %put q=&q;"), class = "sasonr_unsupported")
  expect_error(sas_run("%let q = %nrquote(%\"); %put q=&q;"), class = "sasonr_unsupported")
})

test_that("options(sasonr.start_time =) pins SYSDATE9, SYSDAY and SYSTIME", {
  withr::local_options(sasonr.start_time = as.POSIXct("2026-11-24 09:05:00", tz = "UTC"))
  r <- sas_run("%put &sysdate9 &sysday &systime;")
  expect_true(any(grepl("24NOV2026 Tuesday 09:05", as.character(sas_log(r)), fixed = TRUE)))
  withr::local_options(sasonr.start_time = "Tuesday")
  expect_error(sas_run("%put &sysday;"), class = "sasonr_error")
})

test_that("OPTIONS MPRINT writes the statements a macro generates, under the innermost macro", {
  r <- sas_run(
    "options mprint;\n%macro inner;\n  p    =    1;\n%mend;\n%macro outer;\n  %inner\n  q = 2;\n%mend;\ndata a;\n  %outer\nrun;\noptions nomprint;\ndata b;\n  %outer\nrun;"
  )
  l <- as.character(sas_log(r))
  expect_identical(
    l[startsWith(l, "MPRINT")],
    c("MPRINT(INNER):   p = 1;", "MPRINT(OUTER):   q = 2;")
  )
  expect_identical(r$work$a, tibble::tibble(p = 1, q = 2))
  # the text as generated (no blanks added), and the text of each call up to
  # its end when no semicolon ends it
  r <- sas_run(
    "options mprint;\n%macro m;\n  x=1;\n%mend;\n%macro two;\n  2\n%mend;\ndata a;\n  %m\n  y = %two + %two;\nrun;"
  )
  l <- as.character(sas_log(r))
  expect_identical(
    l[startsWith(l, "MPRINT")],
    c("MPRINT(M):   x=1;", "MPRINT(TWO):   2", "MPRINT(TWO):   2")
  )
})

test_that("%INCLUDE reads a file as the lines after the statement, not echoed", {
  d <- withr::local_tempdir()
  writeLines(c("data inc;", "  v = 1;", "run;"), file.path(d, "inc.sas"))
  withr::local_dir(d)
  r <- sas_run("data a; x = 1; run;\n%include 'inc.sas';\ndata b; set inc; run;")
  expect_identical(r$work$b, tibble::tibble(v = 1))
  l <- as.character(sas_log(r))
  expect_true(any(startsWith(l, "6          data b; set inc; run;")))
  expect_false(any(grepl("v = 1", l, fixed = TRUE)))
  expect_error(sas_run("%include 'nosuch.sas';"), class = "sasonr_unsupported")
  expect_error(sas_run("data a; x = 1; %include 'inc.sas'; run;"), class = "sasonr_unsupported")
})

test_that("a numbered ERROR in macro-generated text echoes the generated line under the NOTE", {
  r <- sas_run("%macro bad;\n  this is not valid;\n%mend;\ndata a;\n  %bad\nrun;", on_error = "sas")
  l <- as.character(sas_log(r))
  k <- match("NOTE: Line generated by the invoked macro \"BAD\".", l)
  expect_false(is.na(k))
  expect_identical(
    l[k + 1:3],
    c("5             this is not valid;", "              ____", "              180")
  )
  expect_identical(ncol(r$work$a), 0L)
})

test_that("a numbered ERROR on a line of an included file echoes it with a +", {
  d <- withr::local_tempdir()
  writeLines(c("data bad;", "  this is not valid;", "run;"), file.path(d, "bad.sas"))
  withr::local_dir(d)
  l <- as.character(sas_log(sas_run("data a; x = 1; run;\n%include 'bad.sas';", on_error = "sas")))
  k <- match("4         +  this is not valid;", l)
  expect_false(is.na(k))
  expect_identical(l[k + 1:2], c("             ____", "             180"))
})

test_that("%SYSFUNC(GETOPTION(ENCODING)) is the session encoding; other options fail loud", {
  r <- sas_run("%put E=%sysfunc(getoption(encoding));")
  expect_true("E=UTF-8" %in% as.character(sas_log(r, echo = FALSE)))
  expect_error(sas_run("%put %sysfunc(getoption(linesize));"), class = "sasonr_unsupported")
})

test_that("mq_unmask() restores masked characters and passes other text through", {
  plain <- "x = 'a;b' & %c éî;"
  expect_identical(sasonr:::mq_unmask(plain), plain)
  expect_identical(sasonr:::mq_unmask(sasonr:::mq_mask(plain)), plain)
  expect_identical(sasonr:::mq_unmask(c(a = "x")), "x")
  expect_identical(sasonr:::mq_unmask(NA_character_), NA_character_)
  expect_identical(sasonr:::mq_unmask(character()), character())
})

test_that("the code sink scans statements, quotes and comments of long text", {
  stmts <- vapply(
    seq_len(60),
    function(i) sprintf("x%d = 'a;%d' || \"b'%d\"; * c '%d ;", i, i, i, i),
    ""
  )
  code <- paste0("data a; ", paste(stmts, collapse = "\n"), "\nrun;")
  r <- sasonr::sas_run(code)
  expect_identical(r$work$a$x60, "a;60b'60")
  expect_identical(ncol(r$work$a), 60L)
})

test_that("%PUT _USER_, _LOCAL_, _GLOBAL_, _AUTOMATIC_ and _ALL_ list the symbol tables", {
  code <- paste(
    "%let g1=one;",
    "%let g2=two;",
    "%macro showit;",
    "  %local l1 l2;",
    "  %let l1=alpha;",
    "  %let l2=beta;",
    "  %put _user_;",
    "  %put _local_;",
    "  %put _global_;",
    "%mend;",
    "%showit",
    "%put _user_;",
    "%put _local_;",
    sep = "\n"
  )
  expect_equal(
    mlog(code),
    c(
      "SHOWIT L1 alpha",
      "SHOWIT L2 beta",
      "GLOBAL G1 one",
      "GLOBAL G2 two",
      "SHOWIT L1 alpha",
      "SHOWIT L2 beta",
      "GLOBAL G1 one",
      "GLOBAL G2 two",
      "GLOBAL G1 one",
      "GLOBAL G2 two"
    )
  )
  # local tables from the innermost macro out, each sorted by name
  expect_equal(
    mlog(
      "%macro i; %local v; %let v=1; %put _user_; %mend;\n%macro o; %local w; %let w=2; %i %mend;\n%o"
    ),
    c("I V 1", "O W 2")
  )
  expect_equal(mlog("%let zz=1; %let aa=2; %put _global_;"), c("GLOBAL AA 2", "GLOBAL ZZ 1"))
  expect_identical(mlog("%put _local_;"), character())
  # the upper-case spelling decides the order, not the locale
  expect_equal(
    mlog("%let a_=1; %let a1=1; %let _z=1; %let A2=1; %put _global_;"),
    c("GLOBAL A1 1", "GLOBAL A2 1", "GLOBAL A_ 1", "GLOBAL _Z 1")
  )
  # _ALL_ and _AUTOMATIC_ list the automatic macro variables too: that full
  # list is not listed here, so both fail loud instead of listing a part
  expect_error(sas_run("%let g=1; %put _all_;"), class = "sasonr_unsupported")
  expect_error(sas_run("%put _automatic_;"), class = "sasonr_unsupported")
  # a value that holds macro quoting is printed with its quoting bytes: not
  # listed here, fail loud
  expect_error(
    sas_run("%let q = %str(  x  ); %put _global_;"),
    class = "sasonr_unsupported"
  )
})

test_that("the macro-error mode of a submission does not leak into the session", {
  s <- sas_session()
  code <- "%let x = %eval(1 in 1 0);"
  r <- sas_run(code, session = s, on_error = "sas")
  expect_true(any(grepl("ERROR", msgs(r))))
  expect_null(s$rt$on_error_mode)
  # the next submission of the same session raises the macro error again
  expect_error(sas_run(code, session = s, on_error = "abort"))
})

test_that("%VERIFY with a non-ASCII character fails loud", {
  expect_error(
    sas_run("%put %verify(\u00e9x, x);"),
    class = "sasonr_unsupported"
  )
})

test_that("%VERIFY, %QCMPRES and %SYSGET", {
  expect_equal(
    mlog(
      "%put %verify(abc, abcd) %verify(abc, ab) %verify(a b, ab) %verify(a b, a b) %verify(abc, ABC) %verify(ab, abc) %verify(a1b2, ab);"
    ),
    "0 3 2 0 1 0 2"
  )
  # an empty argument is the autocall macro's ERROR: an empty value
  r <- sas_run("%put %verify(abc, );")
  expect_true(any(grepl("ARGUMENT TO VERIFY FUNCTION MISSING.", r$log, fixed = TRUE)))
  expect_equal(mlog("%let a=  x   y  ; %put [%cmpres(&a)] [%qcmpres(&a)];"), "[x y] [x y]")
  # %QCMPRES keeps the collapsed text masked, %CMPRES does not
  r <- sas_run("%let a=%cmpres(  x   y  ); %let b=%qcmpres(  x   y  );")
  expect_identical(r$macro_vars$a, "x y")
  expect_false(identical(r$macro_vars$b, "x y"))
  expect_identical(sasonr:::mq_unmask(r$macro_vars$b), "x y")
  withr::local_envvar(SASONR_TEST_VAR = "a b")
  expect_equal(mlog("%put [%sysget(SASONR_TEST_VAR)];"), "[a b]")
  expect_warning(
    sas_run("%put [%sysget(SASONR_TEST_VAR_NOPE)];"),
    class = "sasonr_macro_warning",
    regexp = "not defined as a system variable"
  )
})

test_that("open-code %EVAL and %SYSEVALF in %LET are exported script calls", {
  prog <- paste(
    "%let x = %eval(1 + 2);",
    "%let y = %sysevalf(5 / 2);",
    "%let z = %sysevalf(5 / 2, ceil);",
    "data a; v = 1; run;",
    sep = "\n"
  )
  txt <- as.character(sas_script(sas_translate(prog)))
  expect_true(any(grepl("sas_macro_eval(\"1 + 2\")", txt, fixed = TRUE)))
  expect_true(any(grepl("sas_macro_evalf(\"5 / 2\")", txt, fixed = TRUE)))
  expect_true(any(grepl("sas_macro_evalf(\"5 / 2\", \"ceil\")", txt, fixed = TRUE)))
  r <- sas_run(prog)
  env <- new.env(parent = globalenv())
  suppressMessages(eval(parse(text = txt), env))
  expect_identical(
    sas_macro_vars(env$s)[c("x", "y", "z")],
    r$macro_vars[c("x", "y", "z")]
  )
  expect_identical(r$macro_vars$x, "3")
  expect_identical(r$macro_vars$y, "2.5")
  expect_identical(r$macro_vars$z, "3")
})

test_that("sas_macro_eval and sas_macro_evalf are pure without a session", {
  expect_identical(sas_macro_eval("1 + 2 * 3"), "7")
  expect_identical(sas_macro_evalf("5 / 2"), "2.5")
  expect_identical(sas_macro_evalf("5 / 2", "ceil"), "3")
  expect_error(sas_macro_eval(1), class = "sasonr_error")
  expect_error(sas_macro_eval("a + 1"), class = "sasonr_macro_eval_error")

  # %EVAL reading a macro variable expands at run time (script falls back)
  prog <- paste(
    "%let n = 5;",
    "%let x = %eval(&n + 2);",
    "data a; v = 1; run;",
    sep = "\n"
  )
  r <- sas_run(prog)
  expect_identical(r$macro_vars$x, "7")
})

test_that("unmasked results that would be rescanned fail loud", {
  expect_error(
    sas_run("%put %upcase(%nrstr(x&y));"),
    "rescanned macro function result",
    class = "sasonr_unsupported"
  )
  expect_error(
    sas_run("%put %upcase(%str(a,b;c));"),
    "rescanned macro function result",
    class = "sasonr_unsupported"
  )
  expect_error(
    sas_run("%put %datatyp(1,2);"),
    "more than one argument",
    class = "sasonr_unsupported"
  )
})

test_that("%SYSMEXECDEPTH and %SYSMEXECNAME", {
  code <- paste(
    "%put D0=%sysmexecdepth;",
    "%macro inner;",
    "  %put D=%sysmexecdepth N1=%sysmexecname(1) N2=%sysmexecname(2);",
    "%mend;",
    "%macro outer;",
    "  %put D=%sysmexecdepth N0=%sysmexecname(0);",
    "  %inner",
    "%mend;",
    "%outer",
    sep = "\n"
  )
  expect_equal(mlog(code), c("D0=0", "D=1 N0=OPEN CODE", "D=2 N1=OUTER N2=INNER"))
  expect_warning(
    sas_run("%macro m; %put [%sysmexecname(2)]; %mend; %m"),
    class = "sasonr_macro_warning",
    regexp = "Argument 1 to %SYSMEXECNAME function is out of range"
  )
})

test_that("%SYSMACDELETE removes a macro definition", {
  expect_equal(
    mlog("%macro zz; %mend;\n%put %sysmacexist(zz);\n%sysmacdelete zz;\n%put %sysmacexist(zz);"),
    c("1", "0")
  )
  expect_warning(
    sas_run("%sysmacdelete nosuchmacro;"),
    class = "sasonr_macro_warning",
    regexp = "Attempt to delete macro definition for NOSUCHMACRO failed"
  )
})

test_that("a %PUT line longer than LINESIZE is wrapped at the last blank", {
  long <- paste(
    rep(c("111", "222", "333", "444", "555", "666", "777", "888", "999", "000"), 3),
    collapse = " "
  )
  r <- sas_run(paste0("options linesize=80;\n%put ", long, " 111;"))
  expect_identical(
    as.character(sas_log(r, echo = FALSE)),
    c(
      "111 222 333 444 555 666 777 888 999 000 111 222 333 444 555 666 777 888 999 000 ",
      "111 222 333 444 555 666 777 888 999 000 111"
    )
  )
  # a word longer than the line is cut at LINESIZE
  r <- sas_run(paste0("options linesize=80;\n%put ", strrep("a", 100), ";"))
  expect_identical(
    as.character(sas_log(r, echo = FALSE)),
    c(strrep("a", 80), strrep("a", 20))
  )
})

test_that("%GOTO jumps to a %label: inside the macro; %RETURN and %ABORT end it", {
  expect_equal(
    mlog(
      "%macro loop1;\n  %let i = 1;\n%again:\n  %put I=&i;\n  %let i = %eval(&i + 1);\n  %if &i <= 3 %then %goto again;\n  %put done1;\n%mend loop1;\n%loop1"
    ),
    c("I=1", "I=2", "I=3", "done1")
  )
  # forward jump; a label produces no text; computed label
  expect_equal(
    mlog(
      "%macro f;\n  %put before;\n  %goto skip;\n  %put skipped;\n%skip:\n  %put after;\n%mend f;\n%f"
    ),
    c("before", "after")
  )
  expect_equal(
    mlog(
      "%macro c;\n  %let target = here;\n  %goto &target;\n  %put not-here;\n%here:\n  %put computed;\n%mend c;\n%c"
    ),
    "computed"
  )
  # a label followed by a statement on the same line
  expect_equal(
    mlog("%macro s;\n  %goto here;\n  %put no;\n%here: %put same-line;\n%mend s;\n%s"),
    "same-line"
  )
  # %GOTO out of a %DO loop leaves the loop
  expect_equal(
    mlog(
      "%macro d;\n  %do i=1 %to 2;\n    %put in &i;\n    %if &i = 1 %then %goto out;\n  %end;\n%out:\n  %put after-do;\n%mend d;\n%d"
    ),
    c("in 1", "after-do")
  )
  # %RETURN ends the macro (also from inside a %DO loop)
  expect_equal(
    mlog("%macro r;\n  %put r1;\n  %return;\n  %put r2;\n%mend r;\n%r\n%put after-r;"),
    c("r1", "after-r")
  )
  expect_equal(
    mlog(
      "%macro r2;\n  %do i=1 %to 3;\n    %if &i = 2 %then %return;\n    %put iter &i;\n  %end;\n  %put end;\n%mend r2;\n%r2\n%put after-r2;"
    ),
    c("iter 1", "after-r2")
  )
  # a label not found: two ERRORs, the macro stops, the program goes on
  expect_equal(
    mlog(
      "%macro a1;\n  %put before;\n  %goto missing;\n  %put after;\n%exists:\n  %put here;\n%mend a1;\n%a1\n%put after-a1;"
    ),
    c(
      "before",
      "ERROR: In macro A1, the target of the statement %GOTO MISSING, resolved into the label MISSING, which was not found.",
      "ERROR: The macro A1 will stop executing.",
      "after-a1"
    )
  )
  # %ABORT ends the macro with an ERROR
  expect_equal(
    mlog("%macro ab;\n  %put before;\n  %abort;\n  %put after;\n%mend ab;\n%ab\n%put after-ab;"),
    c("before", "ERROR: Execution terminated by an %ABORT statement.", "after-ab")
  )
  expect_error(sas_run("%macro ab; %abort cancel; %mend; %ab"), class = "sasonr_unsupported")
  # %GOTO / %RETURN / %ABORT in open code write an ERROR and go on
  expect_equal(
    mlog("%put before;\n%goto there;\n%return;\n%abort;\n%put after;"),
    c(
      "before",
      "ERROR: The %GOTO statement is not valid in open code.",
      "ERROR: The %RETURN statement is not valid in open code.",
      "ERROR: The %ABORT statement is not valid in open code.",
      "after"
    )
  )
})

test_that("MLOGIC traces %GOTO with its resolved label, %ABORT, and nothing for %RETURN", {
  code <- paste(
    "options mlogic;",
    "%macro m1;",
    "  %let target = far;",
    "  %goto &target;",
    "%far:",
    "  %put reached;",
    "  %return;",
    "%mend m1;",
    "%m1",
    sep = "\n"
  )
  l <- mlog(code)
  expect_identical(
    grep("^MLOGIC\\(M1\\):  %GOTO", l, value = TRUE),
    "MLOGIC(M1):  %GOTO &TARGET (label resolves to FAR)."
  )
  expect_identical(
    grep("^MLOGIC\\(M1\\):  %RETURN", l, value = TRUE),
    character()
  )
  l <- mlog("options mlogic;\n%macro m3;\n  %abort;\n%mend m3;\n%m3")
  # a trailing blank of the trace line is dropped by the log
  expect_true("MLOGIC(M3):  %ABORT" %in% l)
})

test_that("an empty %EVAL expression or %IF condition is an ERROR", {
  msg <- "ERROR: %EVAL function has no expression to evaluate, or %IF statement has no condition."
  expect_equal(
    mlog("%put 1 %eval();\n%put done;", on_error = "sas"),
    c(msg, "1", "done")
  )
  expect_equal(
    mlog(
      "%macro m;\n  %if %then %put yes;\n  %put after;\n%mend m;\n%m\n%put done;",
      on_error = "sas"
    ),
    c(msg, "ERROR: The macro M will stop executing.", "done")
  )
  expect_equal(
    mlog("%let a = %eval(); %put a=[&a];", on_error = "sas"),
    c(msg, "a=[]")
  )
  expect_equal(
    mlog("%let b = %sysevalf(); %put b=[&b];", on_error = "sas"),
    c("ERROR: %SYSEVALF function has no expression to evaluate.", "b=[]")
  )
})

test_that("a macro-time %EVAL / %IF error writes SAS's ERROR and continues", {
  ch <- paste(
    "A character operand was found in the %EVAL function or %IF condition",
    "where a numeric operand is required. The condition was:"
  )
  # open code: the ERROR lines, the %PUT still prints its text, the program goes on
  expect_equal(
    mlog("%let x = B;\n%put 1 %eval(&x in A B C);\n%put done;", on_error = "sas"),
    c(paste("ERROR:", ch), "       B in A B C", "1", "done")
  )
  # the %IF condition text is the raw one; the macro stops after the ERRORs
  expect_equal(
    mlog(
      "%macro m(v);\n  %if &v in A B %then %put yes;\n  %put after;\n%mend m;\n%m(A)\n%put done;",
      on_error = "sas"
    ),
    c(
      paste("ERROR:", ch),
      "       &v in A B",
      "ERROR: The macro M will stop executing.",
      "done"
    )
  )
  # the statement that errored still prints; the stop ERROR comes after it
  expect_equal(
    mlog(
      "%macro n(v);\n  %put n %eval(&v in A B);\n  %put after;\n%mend n;\n%n(A)\n%put done;",
      on_error = "sas"
    ),
    c(
      paste("ERROR:", ch),
      "       A in A B",
      "n",
      "ERROR: The macro N will stop executing.",
      "done"
    )
  )
  # the other two %EVAL ERROR texts
  expect_equal(
    mlog("options minoperator;\n%let e =;\n%put 1 %eval(&e in A B);\n%put done;", on_error = "sas"),
    c("ERROR: Operand missing for IN operator in argument to %EVAL function.", "1", "done")
  )
  expect_equal(
    mlog("%let x = B;\n%put 20 %eval(&x in (A) (B));\n%put done;", on_error = "sas"),
    c(
      "ERROR: Required operator not found in expression: B in (A) (B)",
      "20",
      "done"
    )
  )
})

test_that("data lines a macro generated stop the DATA step and the macro", {
  withr::local_options(sasonr.step_notes = TRUE)
  code <- paste0(
    "%macro m;\n  data a; input x; datalines;\n1\n2\n;\n  run;\n%mend;\n%m\n",
    "data b; y = 1; run;"
  )
  r <- suppressWarnings(sas_run(code, on_error = "sas"))
  expect_equal(
    msgs(r),
    c(
      "ERROR: The macro M generated CARDS (data lines) for the DATA step, which could cause incorrect results. The DATA step and the macro",
      "       will stop executing.",
      "NOTE: The data set WORK.A has 0 observations and 1 variables.",
      "ERROR: The macro M will stop executing.",
      "NOTE: Due to ERROR(s) above, sasonr set option OBS=0, enabling syntax check mode.",
      "      This prevents execution of subsequent data modification statements.",
      "NOTE: The data set WORK.B has 0 observations and 1 variables."
    )
  )
  expect_identical(dim(r$work$a), c(0L, 1L))
  expect_identical(dim(r$work$b), c(0L, 1L))
  expect_identical(r$status, "error")
  # the rest of the macro body is skipped; what follows the call runs
  r2 <- suppressWarnings(sas_run(
    paste0(
      "%macro m;\n  data a; input x; datalines;\n1\n;\n  run;\n  %put after the step;\n",
      "  data c; z = 1; run;\n%mend;\n%m\n%put after the call;\ndata b; y = 1; run;"
    ),
    on_error = "sas"
  ))
  m2 <- msgs(r2)
  expect_true("after the call" %in% m2)
  expect_false("after the step" %in% m2)
  expect_identical(dim(r2$work$b), c(0L, 1L))
  expect_false("c" %in% names(r2$work))
})

test_that("NOTE places in macro-generated text: the call line and the definition columns", {
  withr::local_options(sasonr.step_notes = TRUE)
  places <- function(r) {
    unlist(regmatches(msgs(r), gregexpr("[0-9]+ at [0-9]+:[0-9]+", msgs(r))))
  }
  # a macro call that starts its line gives the base column of its definition
  # text: the call's column (3); the %m2 call on line 8 is not at the line
  # start, so its text starts at column 1
  r <- sas_run(paste(
    "%macro m;",
    "  x1 = a + 1;",
    "%mend m;",
    "%macro m2;   x2 = 2 * a;   x3 = a - 3;   %mend m2;",
    "data a;",
    "  a = .;",
    "  %m",
    "  y = 1; %m2 z = a + 4;",
    "run;",
    sep = "\n"
  ))
  expect_identical(places(r), c("1 at 7:11", "1 at 8:20", "1 at 8:9", "1 at 8:23"))
  # a nested call: the line of the outermost call; the call at column 2 of
  # the outer body (" %inner ") gives the inner text's base column
  r <- sas_run(paste(
    "%macro inner; x = a + 1; %mend inner;",
    "%macro outer; %inner %mend outer;",
    "data a; a = .; %outer run;",
    sep = "\n"
  ))
  expect_identical(places(r), "1 at 3:9")
  # %LET statements and the white space after them are not part of the text;
  # the program text after the call keeps its program column
  r <- sas_run(paste(
    "%macro calc(var=, k=);",
    "  %let fac = 100;",
    "  %let longname = any;",
    "  &var._c = &var + &k;",
    "  &var._d = &var * &k;",
    "%mend calc;",
    "data a;",
    "  a = .; b = .;",
    "  %calc(var=a, k=1) w = a + b;",
    "run;",
    sep = "\n"
  ))
  expect_identical(places(r), c("1 at 9:27", "1 at 9:19", "1 at 9:42"))
})

test_that("an open-code %IF condition ERROR writes ERROR: Skipping to next %END statement.", {
  ch <- paste(
    "A character operand was found in the %EVAL function or %IF condition",
    "where a numeric operand is required. The condition was:"
  )
  # the %THEN block is skipped, the %ELSE action runs, the program goes on
  expect_equal(
    mlog(
      "%if 1 2 %then %do; %put THEN-RAN; %end; %else %do; %put ELSE-RAN; %end;\n%put done;",
      on_error = "sas"
    ),
    c(
      paste("ERROR:", ch),
      paste0("       ", "1 2"),
      "ERROR: Skipping to next %END statement.",
      "ELSE-RAN",
      "done"
    )
  )
  # without a %ELSE the %THEN block is skipped and the text after %END runs
  expect_equal(
    mlog("%if 1 2 %then %do; %put THEN-RAN; %end;\n%put done;", on_error = "sas"),
    c(
      paste("ERROR:", ch),
      paste0("       ", "1 2"),
      "ERROR: Skipping to next %END statement.",
      "done"
    )
  )
  # inside a macro neither action runs and the macro stops (there is
  # no Skipping ERROR inside a macro)
  expect_equal(
    mlog(
      paste(
        "%macro t;",
        "  %if 1 2 %then %do;",
        "    %put M-THEN;",
        "  %end;",
        "  %else %do;",
        "    %put M-ELSE;",
        "  %end;",
        "  %put M-AFTER;",
        "%mend t;",
        "%t",
        "%put done;",
        sep = "\n"
      ),
      on_error = "sas"
    ),
    c(
      paste("ERROR:", ch),
      paste0("       ", "1 2"),
      "ERROR: The macro T will stop executing.",
      "done"
    )
  )
  # a %EVAL error in open code has no Skipping ERROR
  expect_equal(
    mlog("%put 1 %eval(1 2);\n%put done;", on_error = "sas"),
    c(paste("ERROR:", ch), paste0("       ", "1 2"), "1", "done")
  )
})

test_that("%DO condition and bound ERRORs", {
  ch <- paste(
    "A character operand was found in the %EVAL function or %IF condition",
    "where a numeric operand is required. The condition was:"
  )
  empty <- "ERROR: %EVAL function has no expression to evaluate, or %IF statement has no condition."
  # %DO %WHILE() with an empty condition: the second ERROR, then the macro stop
  expect_equal(
    mlog("%macro m;\n  %do %while();\n  %end;\n%mend;\n%m\n%put done;", on_error = "sas"),
    c(
      empty,
      "ERROR: The condition in the %DO %WHILE loop, , yielded an invalid or missing value, .  The macro will stop executing.",
      "ERROR: The macro M will stop executing.",
      "done"
    )
  )
  # %DO %UNTIL() with an empty condition
  expect_equal(
    mlog("%macro m;\n  %do %until();\n  %end;\n%mend;\n%m\n%put done;", on_error = "sas"),
    c(
      empty,
      "ERROR: The condition in the %DO %UNTIL loop, , yielded an invalid or missing value, .  The macro will stop executing.",
      "ERROR: The macro M will stop executing.",
      "done"
    )
  )
  # a character condition: the %EVAL ERROR, then the condition ERROR with the raw condition
  expect_equal(
    mlog("%macro m;\n  %do %while(1 2);\n  %end;\n%mend;\n%m\n%put done;", on_error = "sas"),
    c(
      paste("ERROR:", ch),
      paste0("       ", "1 2"),
      "ERROR: The condition in the %DO %WHILE loop, 1 2, yielded an invalid or missing value, .  The macro will stop executing.",
      "ERROR: The macro M will stop executing.",
      "done"
    )
  )
  # a macro variable holding a character value: the raw condition is printed
  expect_equal(
    mlog(
      "%let x = abc;\n%macro m;\n  %do %while(&x);\n  %end;\n%mend;\n%m\n%put done;",
      on_error = "sas"
    ),
    c(
      paste("ERROR:", ch),
      paste0("       ", "&x"),
      "ERROR: The condition in the %DO %WHILE loop, &x, yielded an invalid or missing value, .  The macro will stop executing.",
      "ERROR: The macro M will stop executing.",
      "done"
    )
  )
  # %DO bounds: %FROM / %TO / %BY invalid (the %EVAL ERROR first)
  expect_equal(
    mlog("%macro m;\n  %do i = 1 %to abc;\n  %end;\n%mend;\n%m\n%put done;", on_error = "sas"),
    c(
      paste("ERROR:", ch),
      paste0("       ", " abc"),
      "ERROR: The %TO value of the %DO I loop is invalid.",
      "ERROR: The macro M will stop executing.",
      "done"
    )
  )
  expect_equal(
    mlog("%macro m;\n  %do i = abc %to 3;\n  %end;\n%mend;\n%m\n%put done;", on_error = "sas"),
    c(
      paste("ERROR:", ch),
      paste0("       ", " abc "),
      "ERROR: The %FROM value of the %DO I loop is invalid.",
      "ERROR: The macro M will stop executing.",
      "done"
    )
  )
  expect_equal(
    mlog(
      "%macro m;\n  %do i = 1 %to 3 %by abc;\n  %end;\n%mend;\n%m\n%put done;",
      on_error = "sas"
    ),
    c(
      paste("ERROR:", ch),
      paste0("       ", " abc"),
      "ERROR: The %BY value of the %DO I loop is invalid.",
      "ERROR: The macro M will stop executing.",
      "done"
    )
  )
  # %BY zero: no %EVAL ERROR, just the ERROR and the macro stop
  expect_equal(
    mlog("%macro m;\n  %do i = 1 %to 3 %by 0;\n  %end;\n%mend;\n%m\n%put done;", on_error = "sas"),
    c(
      "ERROR: The %BY value of the %DO I loop is zero.",
      "ERROR: The macro M will stop executing.",
      "done"
    )
  )
})

test_that("a macro with a %GOTO but no %label: is not compiled", {
  e1 <- "ERROR: The macro M contains at least one %GOTO statement, but no valid labels were defined.  The macro will not be compiled."
  e2 <- "ERROR: A dummy macro will be compiled."
  # a static %GOTO in a branch that would never run still counts
  expect_equal(
    mlog(
      "%macro m;\n  %if 0 %then %goto nowhere;\n  %put x;\n%mend;\n%put after;",
      on_error = "sas"
    ),
    c(e1, e2, "after")
  )
  # a computed %GOTO counts too
  expect_equal(
    mlog("%macro m;\n  %let t = x;\n  %goto &t;\n%mend;\n%put after;", on_error = "sas"),
    c(e1, e2, "after")
  )
  # with a %label: the macro compiles and jumps as before
  expect_equal(
    mlog("%macro m;\n  %goto here;\n%here:\n  %put x;\n%mend;\n%m", on_error = "sas"),
    "x"
  )
})

test_that("macro parameter binding errors are an ERROR and skip the call", {
  expect_equal(
    mlog(
      "%macro m(a, b=2);\n  %put a=&a b=&b;\n%mend;\n%m(1, 2, 3)\n%put A-done;",
      on_error = "sas"
    ),
    c("ERROR: More positional parameters found than defined.", "A-done")
  )
  expect_equal(
    mlog("%macro m2(a);\n  %put a=&a;\n%mend;\n%m2(x=1)\n%put B-done;", on_error = "sas"),
    c("ERROR: The keyword parameter X was not defined with the macro.", "B-done")
  )
  expect_equal(
    mlog(
      "%macro m3(a, b=2);\n  %put a=&a b=&b;\n%mend;\n%m3(a=1, 2)\n%put C-done;",
      on_error = "sas"
    ),
    c("ERROR: All positional parameters must precede keyword parameters.", "C-done")
  )
  # a keyword-defined parameter takes no positional value
  expect_equal(
    mlog("%macro mg(flag=1);\n  %put f=&flag;\n%mend;\n%mg(1)\n%put D-done;", on_error = "sas"),
    c("ERROR: More positional parameters found than defined.", "D-done")
  )
})

test_that("CALL SYMPUT writes to the nearest nonempty symbol table; a computed %GOTO makes the table nonempty", {
  # a macro without parameters or %LOCAL: the variable goes to the global table
  code <- "%macro plain; data _null_; call symputx('p', 1); run; %mend; %plain %put p=&p;"
  expect_equal(mlog(code), "p=1")
  # a %LOCAL variable makes the local table nonempty: the variable stays local
  code <- "%macro m; %local y; %let y = 1; data _null_; call symputx('v', 2); run; %put in=&v; %mend; %m %put out=%symexist(v);"
  expect_equal(mlog(code), c("in=2", "out=0"))
  # a computed %GOTO: the variable is created in that macro's local table even when it is empty
  code <- "%macro cg; %goto &lbl.; %put no; %done: data _null_; call symputx('g', 3); run; %return; %mend; %let lbl = done; %cg %put out=%symexist(g);"
  expect_equal(mlog(code), "out=0")
  # two levels: the inner macro has an empty table, the outer one a %LOCAL -> the outer table
  code <- "%macro inner; data _null_; call symputx('w', 1); run; %mend; %macro outer; %local z; %let z = 1; %inner %put z=&z w=&w; %mend; %outer %put out=%symexist(w);"
  expect_equal(mlog(code), c("z=1 w=1", "out=0"))
  # SYMPUTX scope characters: G global, L local
  code <- "%macro sc; data _null_; call symputx('gg', 1, 'G'); call symputx('ll', 2, 'L'); run; %put g=&gg l=&ll; %mend; %sc %put outg=%symexist(gg) outl=%symexist(ll);"
  expect_equal(mlog(code), c("g=1 l=2", "outg=1 outl=0"))
})

test_that("a macro with a %GOTO and no %label is a dummy macro", {
  withr::local_options(sasonr.step_notes = TRUE)
  prog <- paste(
    "%macro cg1;",
    "  %if 1=0 %then %goto &where;",
    "%mend;",
    "%cg1",
    "data a;",
    "  y = 2;",
    "run;",
    sep = "\n"
  )
  r <- suppressWarnings(sas_run(prog, on_error = "sas"))
  lg <- paste(as.character(sas_log(r, echo = FALSE)), collapse = "\n")
  expect_true(grepl(
    "The macro CG1 contains at least one %GOTO statement, but no valid labels were defined.  The macro will not be compiled.",
    lg,
    fixed = TRUE
  ))
  expect_true(grepl("ERROR: A dummy macro will be compiled.", lg, fixed = TRUE))
  expect_true(grepl("WARNING: Apparent invocation of macro CG1 not resolved.", lg, fixed = TRUE))
  expect_true(grepl("ERROR 180-322", lg, fixed = TRUE))
  expect_false("a" %in% names(r$work))
})

test_that("a %GOTO after %THEN with no label is detected; a later macro's label does not count", {
  withr::local_options(sasonr.step_notes = TRUE)
  prog <- paste(
    "%macro cg1;",
    "  data _null_;",
    "    call symput('cgvar1', 'a token');",
    "  run;",
    "  data _null_;",
    "    put \"IN=[&cgvar1]\";",
    "  run;",
    "  %if 1=0 %then %goto &where;",
    "%mend cg1;",
    "%cg1",
    "data _null_;",
    "  put \"OPEN=[&cgvar1]\";",
    "run;",
    "%macro other;",
    "  %done:",
    "  %put done;",
    "%mend;",
    sep = "\n"
  )
  r <- suppressWarnings(sas_run(prog, on_error = "sas"))
  lg <- as.character(sas_log(r, echo = FALSE))
  expect_true(any(grepl(
    "The macro CG1 contains at least one %GOTO statement, but no valid labels were defined.  The macro will not be compiled.",
    lg,
    fixed = TRUE
  )))
  expect_true(any(grepl("ERROR: A dummy macro will be compiled.", lg, fixed = TRUE)))
  expect_true(any(grepl(
    "WARNING: Apparent invocation of macro CG1 not resolved.",
    lg,
    fixed = TRUE
  )))
  # the invocation's ERROR 180-322 comes before the symbolic-reference WARNING
  i_err <- which(grepl("^ERROR 180-322:", lg))[1]
  i_warn <- which(grepl("^WARNING: Apparent symbolic reference CGVAR1 not resolved.", lg))[1]
  expect_lt(i_err, i_warn)
})
