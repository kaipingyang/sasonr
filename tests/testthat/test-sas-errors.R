# Programs that must not stop with an R error: they run, give an ERROR or
# fail loud with a classed `sasonr_unsupported` condition.  Invented data only.

put_lines <- function(r) msgs(r)[!grepl("^(NOTE|WARNING|ERROR)", msgs(r))]

test_that("DIF of a character value converts it to numeric", {
  old <- options(sasonr.step_notes = TRUE)
  on.exit(options(old))
  r <- sas_run("data _null_; c = 'abc'; d = dif(c); put d= _error_=; run;", on_error = "sas")
  expect_true(any(grepl("Character values have been converted to numeric", msgs(r))))
  expect_true(any(grepl("d=. _ERROR_=1", msgs(r), fixed = TRUE)))
})

test_that("a character user format on a numeric PUT item is ERROR 48-59", {
  r <- sas_run(
    "proc format; value $yn 'Y'='Yes'; run;\ndata _null_; x = 5; put x $yn.; run;",
    on_error = "sas"
  )
  expect_equal(r$status, "error")
  expect_match(r$errors[1], "format YN was not found", fixed = TRUE)
})

test_that("PUT(char, name.) applies the character user format $NAME", {
  r <- sas_run(
    "proc format; value $armf 'A'='Placebo'; run;\ndata _null_; a = put('A', armf.); put a=; run;",
    on_error = "sas"
  )
  expect_true("a=Placebo" %in% msgs(r))
})

test_that("%SYSFUNC keeps blanks quoted with %STR()", {
  r <- sas_run("%let r = %sysfunc(tranwrd(a b c,%str( ),_));\n%put r=&r;", on_error = "sas")
  expect_true("r=a_b_c" %in% msgs(r))
})

test_that("FILE into a directory that does not exist is an ERROR, not an R error", {
  expect_error(
    sas_rt_file_write(file.path(tempfile(), "no", "x.txt"), "a"),
    class = "sasonr_runtime_error"
  )
})

test_that("%SUBSTR with a length past the end warns and returns the rest", {
  old <- options(sasonr.step_notes = TRUE)
  on.exit(options(old))
  r <- suppressWarnings(sas_run(
    "%put [%substr(HELLO,2,%length(HELLO))] [%substr(ABCDEFG,2,5-2)];",
    on_error = "sas"
  ))
  expect_true("[ELLO] [BCD]" %in% msgs(r))
  expect_true(any(grepl(
    "Argument 3 to macro function %SUBSTR is out of range",
    msgs(r),
    fixed = TRUE
  )))
})

test_that("date, time and datetime literals in %SYSEVALF and %SYSFUNC", {
  r <- sas_run(
    "%let a = %sysevalf('15JAN2020'd + 1);\n%let b = %sysfunc(day('15JAN2020'd));\n%let c = %sysevalf('12:00't);\n%let d = %sysevalf('15JAN2020:12:00:00'dt);\n%put &a &b &c &d;",
    on_error = "sas"
  )
  expect_true("21930 15 43200 1894708800" %in% msgs(r))
})

test_that("a very long %DO loop fails loud", {
  local_mocked_bindings(mac_max_iter = 50)
  expect_error(
    sas_run("%macro m; %do i = 1 %to 200; %end; %mend; %m", on_error = "sas"),
    class = "sasonr_unsupported"
  )
})

test_that("macro-time errors fail loud instead of escaping as R errors", {
  expect_error(
    sas_run("%let a = %eval(9999999999 * 9999999999);", on_error = "sas"),
    class = "sasonr_unsupported"
  )
  # %eval(1 +): the character-operand ERROR (measured: probe13) and the
  # statement goes on with an empty value
  r <- sas_run("%let a = %eval(1 +); %put a=[&a];", on_error = "sas")
  m <- msgs(r)
  expect_true(any(grepl("^ERROR: A character operand was found in the %EVAL", m)))
  expect_true("a=[]" %in% m)
})

test_that("hexadecimal numeric constants", {
  r <- sas_run(
    "data _null_; a = 0fx; b = 1Fx; c = 9x; d = 0b0ax; max = 100; xx = max + 1; put a= b= c= d= xx=; run;",
    on_error = "sas"
  )
  expect_true("a=15 b=31 c=9 d=2826 xx=101" %in% msgs(r))
})

test_that("colon modifiers on mnemonic operators and IN:", {
  r <- sas_run(
    "data _null_; x = 'TUMOR'; q = (x ge: 'TU'); e = (x eq: 'TUX'); y1 = x in: ('TU', 'ZZ'); y2 = x not in: ('TU'); put q= e= y1= y2=; run;",
    on_error = "sas"
  )
  expect_true("q=1 e=0 y1=1 y2=0" %in% msgs(r))
  expect_error(
    sas_run("data _null_; array a{2} (1 2); f = 1 in a; run;", on_error = "sas"),
    class = "sasonr_unsupported"
  )
})

test_that("negative array bounds", {
  r <- sas_run(
    "data _null_; array b{-2:2} b1-b5 (10 20 30 40 50); x = b{-2}; y = b{2}; l = lbound(b); put x= y= l=; run;",
    on_error = "sas"
  )
  expect_true("x=10 y=50 l=-2" %in% msgs(r))
})

test_that("an array of existing character variables without $ is a character array", {
  r <- sas_run(
    "data _null_; length a $4 b $4; array ch{*} a b; a = 'x'; b = 'y'; n = vname(ch{2}); put n=; run;",
    on_error = "sas"
  )
  expect_true(any(grepl("n=b", msgs(r), fixed = TRUE)))
})

test_that("OBS= / FIRSTOBS= values with K suffix, MIN and MAX", {
  r <- sas_run(
    "data f; do i = 1 to 5; output; end; run;
data a; set f(obs=2k); run; data b; set f(firstobs=max); run; data c; set f(obs=min); run;"
  )
  expect_equal(nrow(r$work$a), 5L)
  expect_equal(nrow(r$work$b), 0L)
  expect_equal(nrow(r$work$c), 0L)
})

test_that("a zero-padded numbered data set list keeps the padding", {
  r <- sas_run(
    "data d08; y = 8; run; data d09; y = 9; run; data d10; y = 10; run; data all; set d08-d10; run;",
    on_error = "sas"
  )
  expect_equal(r$work$all$y, c(8, 9, 10))
})

test_that("MIN / MAX word operators in PROC SQL fail loud", {
  expect_error(
    sas_run("data e; a = 1; b = 2; run; proc sql; select * from e where (a min b) = 1; quit;"),
    class = "sasonr_unsupported"
  )
})

test_that("WHERE= on a variable not on the input data set is an ERROR", {
  r <- sas_run("data d; x = 1; run; data b; set d(where=(nope > 1)); run;", on_error = "sas")
  expect_equal(r$status, "error")
  expect_match(r$errors[1], "Variable nope is not on file WORK.D.", fixed = TRUE)
  r <- sas_run("data d; x = 1; run; proc print data=d(where=(nope > 1)); run;", on_error = "sas")
  expect_equal(r$status, "error")
})

test_that("RENAME= onto an existing variable is an ERROR", {
  r <- sas_run(
    "data d; a = 1; b = 2; run; data _null_; set d(rename=(a=b)); run;",
    on_error = "sas"
  )
  expect_equal(r$status, "error")
  expect_match(r$errors[1], "Variable b already exists on file WORK.D.", fixed = TRUE)
})

test_that("an OF list that matches no variable is ERROR 71-185", {
  r <- sas_run("data _null_; y = 1; s = sum(of zz:); run;", on_error = "sas")
  expect_equal(r$status, "error")
  expect_match(r$errors[1], "ERROR 71-185", fixed = TRUE)
})

test_that("an extra argument of a call with too many arguments takes the last argument's type", {
  old <- options(sasonr.step_notes = TRUE)
  on.exit(options(old))
  r <- sas_run(
    "data a;\n  r = scan('a b', 1, ' ', 'm', 2);\n  l = length(r);\nrun;",
    on_error = "sas"
  )
  expect_equal(r$status, "error")
  m <- msgs(r)
  k <- grep("Numeric values have been converted to character values", m, fixed = TRUE)
  expect_length(k, 1L)
  expect_match(m[k + 1L], "^ +2:32 *$")
  expect_lt(k, grep("stopped processing this step", m, fixed = TRUE))
  expect_gt(k, grep("too many arguments", m, fixed = TRUE)[1])
  # a numeric extra argument after a numeric last argument is not converted
  r <- sas_run("data a;\n  r = substr('abc', 1, 2, 3);\nrun;", on_error = "sas")
  expect_false(any(grepl("have been converted", msgs(r), fixed = TRUE)))
})

test_that("a numeric variable operand of || gives a conversion NOTE at its place", {
  withr::local_options(sasonr.step_notes = TRUE)
  code <- c(
    "data out;",
    "  num = 12;",
    "  length c $20;",
    "  c = 'x' || num;",
    "  d = num || 'y' || num;",
    "run;"
  )
  for (lv in c("auto", "L3")) {
    r <- sas_run(code, level = lv)
    m <- msgs(r)
    expect_identical(
      m[1],
      "NOTE: Numeric values have been converted to character values at the places given by: (Line):(Column)."
    )
    expect_match(m[2], "^ +4:14 +5:7 +5:21 *$")
    expect_identical(r$work$out$c, "x          12")
  }
})

test_that("a numeric constant or expression operand of || fails loud", {
  expect_error(sas_run("data out; c = 'x' || 12; run;"), class = "sasonr_unsupported")
  expect_error(sas_run("data out; n = 1; c = 'x' || abs(n); run;"), class = "sasonr_unsupported")
})

test_that("text after DATALINES on its line fails loud instead of swallowing the program", {
  for (oe in c("abort", "sas")) {
    expect_error(
      sas_run(
        "data a; input x; datalines; 3 1 2 ; run; proc rank data=a out=b; run;",
        on_error = oe
      ),
      "text after DATALINES on the same line",
      class = "sasonr_unsupported"
    )
    expect_error(
      sas_run("data a; input x; cards; 3 1 2 ;\nrun;", on_error = oe),
      class = "sasonr_unsupported"
    )
    expect_error(
      sas_run("data a; input x; datalines4; 3 1 2 ;\n;;;;\nrun;", on_error = oe),
      class = "sasonr_unsupported"
    )
  }
  r <- sas_run("data a; input x;\ndatalines; /* the data */\n3\n1\n2\n;\nrun;")
  expect_identical(r$work$a$x, c(3, 1, 2))
  r <- sas_run("data a; input x;\ndatalines;\n3\n1\n2\n;\nrun;")
  expect_identical(r$work$a$x, c(3, 1, 2))
})
