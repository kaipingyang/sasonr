# A step whose input data set does not exist: the ERROR, the data sets the
# stopped step leaves in WORK, syntax-check mode and what later steps write.

run_sas <- function(code) sas_run(code, on_error = "sas")

test_that("a DATA step whose SET data set does not exist stops with its compiled variables", {
  r <- run_sas(paste(
    "data saf;",
    "  set adsl;",
    "  where saffl = 'Y';",
    "  if trt01a = 'Placebo' then trtn = 1;",
    "  output;",
    "  keep usubjid trtn;",
    "run;",
    "data two;",
    "  set saf;",
    "  z = trtn + 1;",
    "run;",
    sep = "\n"
  ))
  m <- msgs(r)
  expect_true("ERROR: File WORK.ADSL.DATA does not exist." %in% m)
  w <- "WARNING: The variable usubjid in the DROP, KEEP, or RENAME list has never been referenced."
  k <- match(w, m)
  expect_false(is.na(k))
  expect_identical(
    m[k + 1L],
    "NOTE: sasonr stopped processing this step because of errors."
  )
  expect_identical(names(r$work$saf), "trtn")
  expect_identical(nrow(r$work$saf), 0L)
  # syntax-check mode: the next DATA step writes no observations
  expect_identical(names(r$work$two), c("trtn", "z"))
  expect_identical(nrow(r$work$two), 0L)
})

test_that("a WHERE statement of a step without input adds no variables", {
  r <- run_sas("data x;\n  set nosuch;\n  where flag = 'Y' and n > 2;\n  y = 1;\nrun;")
  expect_identical(names(r$work$x), "y")
})

test_that("MERGE keeps the variables of the data sets that exist", {
  r <- run_sas(paste(
    "data a; input id x; datalines;",
    "1 10",
    ";",
    "data m;",
    "  merge a (in=ina) nosuch;",
    "  by id;",
    "  if ina;",
    "  y = x * 2;",
    "run;",
    sep = "\n"
  ))
  expect_identical(names(r$work$m), c("id", "x", "y"))
  expect_identical(nrow(r$work$m), 0L)
})

test_that("PROC SQL reading a table that does not exist does not start syntax-check mode", {
  r <- run_sas(paste(
    "data s; x = 1; run;",
    "%let keep = 7;",
    "proc sql noprint;",
    "  select count(*) into :n1 - :n2 from saf group by trtn;",
    "  select count(*) into :keep",
    "    from saf;",
    "quit;",
    "%put NOTE: keep=&keep sqlobs=&sqlobs sqlrc=&sqlrc;",
    "data after; set s; run;",
    sep = "\n"
  ))
  m <- msgs(r)
  expect_identical(sum(m == "ERROR: File WORK.SAF.DATA does not exist."), 2L)
  expect_true("NOTE: keep=7 sqlobs=0 sqlrc=8" %in% m)
  expect_false(any(grepl("OBS=0", m)))
  expect_identical(nrow(r$work$after), 1L)
})

test_that("PROC FREQ and MEANS: one ERROR per variable; OUT= starts syntax-check mode", {
  r <- run_sas(
    "proc freq data=nosuch;\n  tables a b;\n  tables a*b;\nrun;\ndata after; x = 1; run;"
  )
  m <- msgs(r)
  expect_identical(sum(m == "ERROR: No data set open to look up variables."), 4L)
  expect_identical(nrow(r$work$after), 1L)
  r <- run_sas(paste(
    "proc means data=nosuch noprint;",
    "  class trtn;",
    "  var aval;",
    "  output out=stats mean=m;",
    "run;",
    "data after; x = 1; run;",
    sep = "\n"
  ))
  m <- msgs(r)
  expect_identical(sum(m == "ERROR: No data set open to look up variables."), 2L)
  expect_true(any(grepl("OBS=0", m)))
  expect_identical(dim(r$work$stats), c(0L, 0L))
  expect_identical(nrow(r$work$after), 0L)
})

test_that("PROC REPORT of a data set that does not exist leaves syntax-check mode off", {
  r <- run_sas(paste(
    "proc report data=final nowd;",
    "  column label col1;",
    "  define label / display;",
    "run;",
    "data after; x = 1; run;",
    sep = "\n"
  ))
  m <- msgs(r)
  expect_true("ERROR: File WORK.FINAL.DATA does not exist." %in% m)
  expect_false(any(grepl("No data set open", m)))
  expect_identical(nrow(r$work$after), 1L)
})

test_that("PROC SORT BY variables are looked up only in syntax-check mode", {
  r <- run_sas(
    "proc sort data=nosuch out=o;\n  by a b;\nrun;\nproc sort data=nosuch2;\n  by x;\nrun;"
  )
  m <- msgs(r)
  expect_identical(sum(m == "ERROR: No data set open to look up variables."), 1L)
  expect_identical(dim(r$work$o), c(0L, 0L))
})

test_that("the IN= variable of a data set that does not exist is not written", {
  r <- run_sas(paste(
    "data a; x = 1; run;",
    "data c;",
    "  set a (in=ina) nosuch (in=inb);",
    "  if inb then y = 1;",
    "run;",
    sep = "\n"
  ))
  expect_identical(names(r$work$c), c("x", "y"))
})

test_that("LIBNAME with a folder that does not exist assigns the libref without members", {
  dir <- file.path(tempdir(), "no_such_folder_sasonr", "adam")
  r <- run_sas(paste0(
    "libname adam \"",
    dir,
    "\" access=readonly;\n",
    "%put NOTE: SYSLIBRC=&syslibrc;\n",
    "proc sql;\n  select count(*) into :n trimmed from adam.adsl;\nquit;\n",
    "data a;\n  set adam.adsl;\nrun;\n"
  ))
  m <- msgs(r)
  expect_true("NOTE: Library ADAM does not exist." %in% m)
  expect_true("NOTE: SYSLIBRC=-70008" %in% m)
  expect_identical(sum(m == "ERROR: File ADAM.ADSL.DATA does not exist."), 2L)
  expect_true(
    "NOTE: PROC SQL set option NOEXEC and will continue to check the syntax of statements." %in% m
  )
  expect_identical(nrow(r$work$a), 0L)
})

test_that("an unresolved macro variable in an ARRAY initial value list ignores the statement", {
  withr::local_options(sasonr.step_notes = TRUE)
  r <- run_sas(paste(
    "data counts;",
    "  trtn = 1; count = 5; output;",
    "run;",
    "data pct;",
    "  set counts;",
    "  array bign {2} _temporary_ (&n1 &n2);",
    "  pct = count / bign{trtn} * 100;",
    "run;",
    sep = "\n"
  ))
  m <- msgs(r)
  expect_true("WARNING: Apparent symbolic reference N1 not resolved." %in% m)
  expect_identical(sum(startsWith(m, "ERROR 22-322: ")), 1L)
  expect_true("ERROR 200-322: The symbol is not recognized and will be ignored." %in% m)
  expect_true("ERROR 76-322: Syntax error, statement will be ignored." %in% m)
  expect_identical(names(r$work$pct), c("trtn", "count", "pct"))
  expect_identical(nrow(r$work$pct), 0L)
  # the markers: 22 and 200 under the ampersand, 22 and 76 under the name
  lg <- r$log
  k <- grep("array bign", lg, fixed = TRUE)
  amp <- 11L + regexpr("&n1", "  array bign {2} _temporary_ (&n1 &n2);", fixed = TRUE)[[1]] - 1L
  expect_identical(
    lg[k + 1:6],
    paste0(
      strrep(" ", c(amp, amp, amp, amp + 1L, amp + 1L, amp + 1L)),
      c("_", "22", "200", "__", "22", "76")
    )
  )
})

test_that("in syntax-check mode ERRORs follow the line of their statement", {
  r <- run_sas(paste(
    "data saf; set nosuch; run;",
    "proc sort data=teae out=anyae;",
    "  by usubjid trtn;",
    "run;",
    "data cnt;",
    "  set saf",
    "      nosuch2;",
    "run;",
    sep = "\n"
  ))
  lg <- sub("[[:space:]]+$", "", as.character(sas_log(r)))
  k <- grep("proc sort data=teae", lg, fixed = TRUE)
  expect_identical(lg[k + 1L], "ERROR: File WORK.TEAE.DATA does not exist.")
  k <- grep("by usubjid trtn;", lg, fixed = TRUE)
  expect_identical(lg[k + 1:2], rep("ERROR: No data set open to look up variables.", 2L))
  k <- grep("nosuch2;", lg, fixed = TRUE)
  expect_identical(lg[k + 1L], "ERROR: File WORK.NOSUCH2.DATA does not exist.")
})

test_that("PROC SQL under NOEXEC checks the columns of a WORK table", {
  r <- run_sas(paste(
    "data saf;",
    "  set nosuch;",
    "  length trtn 8;",
    "run;",
    "proc sql noprint;",
    "  select count(distinct usubjid) into :n1 - :n2",
    "    from saf",
    "    group by trtn;",
    "quit;",
    sep = "\n"
  ))
  m <- msgs(r)
  expect_true(
    "ERROR: The following columns were not found in the contributing tables: usubjid." %in% m
  )
  expect_false("NOTE: Statement not executed due to NOEXEC option." %in% m)
})

test_that("PROC SORT writes one ERROR per BY variable not found", {
  r <- run_sas("data a; x = 1; run;\nproc sort data=a;\n  by p q x;\nrun;")
  m <- msgs(r)
  expect_identical(
    m[startsWith(m, "ERROR")],
    c("ERROR: Variable P not found.", "ERROR: Variable Q not found.")
  )
})

test_that("PROC TRANSPOSE and PROC REPORT in syntax-check mode", {
  r <- run_sas(paste(
    "data a; x = 1; run;",
    "data b; set nosuch; run;",
    "proc transpose data=a out=wide prefix=col;",
    "  id trtn;",
    "  var cell;",
    "run;",
    "proc report data=a nowd;",
    "  column x y;",
    "run;",
    sep = "\n"
  ))
  lg <- sub("[[:space:]]+$", "", as.character(sas_log(r)))
  k <- grep("  id trtn;", lg, fixed = TRUE)
  expect_identical(lg[k + 1L], "ERROR: Variable TRTN not found.")
  k <- grep("  var cell;", lg, fixed = TRUE)
  expect_identical(lg[k + 1L], "ERROR: Variable CELL not found.")
  expect_identical(ncol(r$work$wide), 0L)
  expect_identical(sum(lg == "NOTE: sasonr stopped processing this step because of errors."), 3L)
})

test_that("an open-code %PUT right after RUN writes its WARNING before its line", {
  withr::local_options(sasonr.step_notes = TRUE)
  r <- run_sas("data one;\n  x = 1;\nrun;\n%put NOTE: a=&u1;\n")
  lg <- sub("[[:space:]]+$", "", as.character(sas_log(r)))
  w <- match("WARNING: Apparent symbolic reference U1 not resolved.", lg)
  p <- grep("%put NOTE: a=&u1;", lg, fixed = TRUE)
  expect_true(w < p)
})
