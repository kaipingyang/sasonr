tr_data <- "
data long; length param $4 pname $12; input usubjid $ param $ pname $ aval; label aval = 'Analysis Value';
datalines;
S01 ALT Alanine 30
S01 AST Aspartate 25
S02 ALT Alanine 40
;
run;
"

test_that("BY + ID + VAR: wide layout, _NAME_ / _LABEL_ and their attributes", {
  res <- sas_run(paste(
    tr_data,
    "proc transpose data=long out=wide; by usubjid; id param; var aval; run;"
  ))
  w <- res$work$wide
  expect_equal(names(w), c("usubjid", "_NAME_", "_LABEL_", "ALT", "AST"))
  expect_equal(w$ALT, c(30, 40))
  expect_equal(w$AST, c(25, NA))
  expect_equal(w$`_LABEL_`, c("Analysis Value", "Analysis Value"))
  m <- res$meta$wide
  expect_equal(descriptor_value(m, "disp", "alt"), "ALT")
  expect_equal(descriptor_value(m, "labels", "_name_"), "NAME OF FORMER VARIABLE")
  expect_equal(descriptor_value(m, "lengths", "_label_"), 40L)
})

test_that("no ID: COLn, PREFIX/SUFFIX, NAME=, IDLABEL", {
  res <- sas_run(paste(
    tr_data,
    "proc transpose data=long out=a prefix=v suffix=_x name=src; by usubjid; var aval; run;
    proc transpose data=long(where=(usubjid='S01')) out=b(drop=_name_ _label_); id param; idlabel pname; var aval; run;"
  ))
  expect_equal(names(res$work$a), c("usubjid", "src", "_LABEL_", "v1_x", "v2_x"))
  expect_equal(descriptor_value(res$meta$b, "labels", "alt"), "Alanine")
})

test_that("ID values become valid names; duplicates need LET; multiple IDs concatenate", {
  res <- sas_run(
    "data d; infile datalines dsd; input id $ g v; datalines;
A B,1,10
x-1,1,20
1a,2,30
;
run;
proc transpose data=d out=o; id id; var v; run;
proc transpose data=d out=m delimiter=_; id id g; var v; run;"
  )
  expect_equal(names(res$work$o), c("_NAME_", "A_B", "x_1", "_1a"))
  expect_equal(descriptor_value(res$meta$o, "disp", "a_b"), "A_B")
  expect_equal(descriptor_value(res$meta$m, "disp", "a_b_1"), "A_B_1")
  dup <- "data d; input g id v; datalines;
1 1 10
1 1 20
;
run;"
  expect_error(
    sas_run(paste(dup, "proc transpose data=d out=o; by g; id id; var v; run;")),
    class = "sasonr_runtime_error"
  )
  res2 <- sas_run(paste(dup, "proc transpose data=d out=o let; by g; id id; var v; run;"))
  expect_equal(res2$work$o$`_1`, 20)
})

test_that("mixed character / numeric variables become character; COPY rows", {
  res <- sas_run(
    "data d; input g $ x c $ k; datalines;
a 1 p 7
a 2 q 8
;
run;
proc transpose data=d out=t; by g; var x c; run;
proc transpose data=d out=cp; by g; var x; copy k; run;"
  )
  t <- res$work$t
  expect_true(is.character(t$COL1))
  expect_equal(trimws(t$COL1), c("1", "p"))
  expect_equal(descriptor_value(res$meta$t, "lengths", "col1"), 12L)
  expect_equal(res$work$cp$k, c(7, 8))
  expect_equal(res$work$cp$`_NAME_`, c("x", ""))
  expect_equal(res$work$cp$COL2, c(2, NA))
})

test_that("unsupported TRANSPOSE surfaces fail loud", {
  d <- "data a; x = 1; run;"
  expect_error(
    sas_run(paste(d, "proc transpose data=a; var x; run;")),
    class = "sasonr_unsupported"
  )
  expect_error(
    sas_run(paste(d, "proc transpose data=a out=b indb=no; var x; run;")),
    class = "sasonr_unsupported"
  )
  expect_error(sas_run(paste(d, "proc transpose data=a out=b; id x; var x; run;")), NA)
  expect_error(
    sas_run("data a; x = -1; y = 2; run; proc transpose data=a out=b; id x; var y; run;"),
    class = "sasonr_unsupported"
  )
})

test_that("an_literal_values() reads the ID values from DATALINES list input", {
  steps <- function(prog) {
    parse_program(lex_tokens(prog, 1L), resolved = TRUE)$steps
  }
  p1 <- paste(
    "data have;",
    "  input trtn q1;",
    "  datalines;",
    "3 30",
    "1 10",
    "2 20",
    ";",
    "run;",
    "proc transpose data=have out=w prefix=v; id trtn; var q1; run;",
    sep = "\n"
  )
  v <- an_literal_values(steps(p1), "have", "trtn", 2L)
  expect_identical(v$text, c("3", "1", "2"))
  expect_true(v$num)
  # character ID values, a PROC SORT by the BY variable in between
  p2 <- paste(
    "data have;",
    "  input grp $ id $ q1;",
    "  datalines;",
    "g1 b 10",
    "g1 a 20",
    "g2 c 30",
    ";",
    "run;",
    "proc sort data=have; by grp; run;",
    "proc transpose data=have out=w prefix=v; by grp; id id; var q1; run;",
    sep = "\n"
  )
  v2 <- an_literal_values(steps(p2), "have", "id", 3L, by = "grp")
  expect_identical(v2$text, c("b", "a", "c"))
  expect_false(v2$num)
  # anything else: NULL
  expect_null(an_literal_values(steps(p2), "have", "id", 3L, by = character()))
  p3 <- paste(
    "data have;",
    "  input trtn q1;",
    "  datalines;",
    "1 10",
    ";",
    "run;",
    "data have2;",
    "  set have;",
    "run;",
    "proc transpose data=have2 out=w prefix=v; id trtn; var q1; run;",
    sep = "\n"
  )
  expect_null(an_literal_values(steps(p3), "have2", "trtn", 3L))
  p4 <- paste(
    "data have;",
    "  input trtn q1;",
    "  trtn = trtn + 1;",
    "  datalines;",
    "1 10",
    ";",
    "run;",
    "proc transpose data=have out=w prefix=v; id trtn; var q1; run;",
    sep = "\n"
  )
  expect_null(an_literal_values(steps(p4), "have", "trtn", 2L))
  p5 <- paste(
    "data have;",
    "  input trtn q1;",
    "  datalines;",
    ". 10",
    "1 20",
    ";",
    "run;",
    "proc transpose data=have out=w prefix=v; id trtn; var q1; run;",
    sep = "\n"
  )
  expect_null(an_literal_values(steps(p5), "have", "trtn", 2L))
})

test_that("a statically planned PROC TRANSPOSE writes the planned columns and guards the ID values", {
  prog <- paste(
    "data have;",
    "  input grp $ trtn q1 q2;",
    "  datalines;",
    "A 1 10 11",
    "A 2 20 21",
    "A 3 30 31",
    ";",
    "run;",
    "proc transpose data=have out=wide prefix=col;",
    "  by grp;",
    "  id trtn;",
    "  var q1 q2;",
    "run;",
    sep = "\n"
  )
  r <- sas_run(prog)
  expect_identical(names(r$work$wide), c("grp", "_NAME_", "col1", "col2", "col3"))
  expect_identical(
    unname(as.list(r$work$wide[c("col1", "col2", "col3")])),
    list(c(10, 11), c(20, 21), c(30, 31))
  )
  # the translation carries the plan: the next step sees the planned columns
  tr <- sas_translate(prog)
  m <- tr$steps[[2]]$meta$wide
  expect_identical(m@names, c("grp", "_name_", "col1", "col2", "col3"))
  # a data set option on the input: no plan at translation time (the runtime
  # path; the rows could change), the result is still the runtime one
  bad <- sub("data=have", "data=have(where=(trtn<3))", prog, fixed = TRUE)
  expect_s3_class(sas_translate(bad)$steps[[2]]$meta$wide, "sas_meta_partial")
  rb <- sas_run(bad)
  expect_identical(names(rb$work$wide), c("grp", "_NAME_", "col1", "col2"))
  # the guard: actual ID values differ from the plan -> fail loud
  info <- list(
    trtn = list(disp = "trtn", char = FALSE, len = 8L, fmt = NULL, informat = NULL, label = NULL),
    q1 = list(disp = "q1", char = FALSE, len = 8L, fmt = NULL, informat = NULL, label = NULL)
  )
  sp <- list(
    line = 9L,
    data = "have",
    vars = "q1",
    by = character(),
    by_desc = FALSE,
    id = "trtn",
    idlabel = character(),
    copy = character(),
    prefix = "v",
    suffix = NULL,
    delimiter = "",
    name = "_NAME_",
    label = "_LABEL_",
    let = FALSE,
    info = info,
    out = "wide",
    out_opts = list(),
    plan = list(cols = "v1", text = "1", num = TRUE)
  )
  df <- data.frame(trtn = c(1, 2), q1 = c(10, 20))
  expect_error(
    transpose_compute(df, sp, sas_settings()),
    class = "sasonr_unsupported"
  )
})

test_that("an_literal_values() returns NULL when the rows can change at run time", {
  st <- function(prog) parse_program(lex_tokens(prog, 1L), resolved = TRUE)$steps
  base <- c(
    "data have;",
    "  input grp $ trtn q1 q2;",
    "  datalines;",
    "A 1 10 11",
    "A 2 20 21",
    "A 3 30 31",
    ";",
    "run;"
  )
  tp <- function(data = "have", extra = character()) {
    c(
      paste0("proc transpose data=", data, " out=wide prefix=col;"),
      extra,
      "  by grp;",
      "  id trtn;",
      "  var q1 q2;",
      "run;"
    )
  }
  # a data set option on the TRANSPOSE input
  s1 <- st(paste(c(base, tp("have(where=(trtn<3))")), collapse = "\n"))
  expect_null(an_literal_values(s1, "have", "trtn", 2L, by = "grp"))
  # a WHERE statement in PROC TRANSPOSE
  s2 <- st(paste(c(base, tp(extra = "  where trtn < 3;")), collapse = "\n"))
  expect_null(an_literal_values(s2, "have", "trtn", 2L, by = "grp"))
  # PROC SORT with NODUPKEY
  s3 <- st(paste(c(base, "proc sort data=have nodupkey; by trtn; run;", tp()), collapse = "\n"))
  expect_null(an_literal_values(s3, "have", "trtn", 3L, by = "grp"))
  # a WHERE statement in PROC SORT
  s4 <- st(paste(c(base, "proc sort data=have; where trtn<3; by grp; run;", tp()), collapse = "\n"))
  expect_null(an_literal_values(s4, "have", "trtn", 3L, by = "grp"))
  # a DATA step that can drop or repeat rows: subsetting IF, DELETE, WHERE, OUTPUT
  for (stmt in c(
    "  if trtn = 2 then delete;",
    "  delete;",
    "  where trtn < 3;",
    "  output;",
    "  if trtn > 1 then output;"
  )) {
    s5 <- st(paste(
      c(
        "data have;",
        "  input grp $ trtn q1 q2;",
        stmt,
        "  datalines;",
        "A 1 10 11",
        ";",
        "run;",
        tp()
      ),
      collapse = "\n"
    ))
    expect_null(an_literal_values(s5, "have", "trtn", 2L, by = "grp"), info = stmt)
  }
})

test_that("duplicate ID values get no static plan; the runtime path handles them", {
  nolet <- paste(
    "data have;",
    "  input trtn q1;",
    "  datalines;",
    "1 10",
    "1 20",
    "2 30",
    ";",
    "run;",
    "proc transpose data=have out=wide prefix=v;",
    "  id trtn;",
    "  var q1;",
    "run;",
    sep = "\n"
  )
  # no plan: the output columns are not known statically
  expect_s3_class(sas_translate(nolet)$steps[[2]]$meta$wide, "sas_meta_partial")
  expect_error(sas_run(nolet))
  # with LET the step completes with a WARNING (keeps the last value) and still
  # has no plan
  let <- sub("out=wide prefix=v;", "out=wide prefix=v let;", nolet, fixed = TRUE)
  expect_s3_class(sas_translate(let)$steps[[2]]$meta$wide, "sas_meta_partial")
  r <- suppressWarnings(sas_run(let))
  expect_identical(names(r$work$wide), c("_NAME_", "v1", "v2"))
  expect_identical(unlist(r$work$wide[c("v1", "v2")], use.names = FALSE), c(20, 30))
})

test_that("an error in an earlier program does not leak the static plan state", {
  err <- tryCatch(sas_run("data a; set nosuch; run;"), error = function(e) e)
  expect_true(inherits(err, "condition"))
  prog <- paste(
    "data have;",
    "  input grp $ trtn q1;",
    "  datalines;",
    "A 1 10",
    "A 2 20",
    ";",
    "run;",
    "proc transpose data=have out=wide prefix=col;",
    "  by grp;",
    "  id trtn;",
    "  var q1;",
    "run;",
    sep = "\n"
  )
  r <- sas_run(prog)
  expect_identical(names(r$work$wide), c("grp", "_NAME_", "col1", "col2"))
  expect_identical(
    sas_translate(prog)$steps[[2]]$meta$wide@names,
    c("grp", "_name_", "col1", "col2")
  )
})

test_that("a no-ID TRANSPOSE translates the following DATA step and guards the columns", {
  prog <- paste(
    "data long; input grp $ v $; datalines;",
    "A x",
    "A y",
    "B x",
    "B y",
    "B z",
    "C x",
    ";",
    "run;",
    "proc transpose data=long out=wide(drop=_name_) prefix=col; by grp; var v; run;",
    "data final; set wide; array c {*} $ col1 - col3;",
    "  do i = 1 to dim(c); if c{i} = '' then c{i} = 'na'; end; drop i; run;",
    sep = "\n"
  )
  r <- sas_run(prog)
  expect_identical(toupper(names(r$work$final)), c("GRP", "COL1", "COL2", "COL3"))
  txt <- as.character(sas_script(sas_translate(prog)))
  expect_true(any(grepl(".expect_cols = c(\"col1\", \"col2\", \"col3\")", txt, fixed = TRUE)))
  bad <- sub("col1 - col3", "col1 - col4", prog, fixed = TRUE)
  expect_error(sas_run(bad), "COL4", class = "sasonr_unsupported")
})

test_that("a partial TRANSPOSE keeps the PREFIX spelling in the column display names", {
  base <- paste(
    "data long; input grp $ v $; datalines;",
    "A x",
    "A y",
    "B x",
    "B y",
    "B z",
    "C x",
    ";",
    "run;",
    "proc transpose data=long out=wide(drop=_name_) %s; by grp; var v; run;",
    "data final; set wide; array c {*} $ col1 - col3; run;",
    sep = "\n"
  )
  cases <- list(
    list(prefix = "", names = c("grp", "COL1", "COL2", "COL3")),
    list(prefix = "prefix=col ", names = c("grp", "col1", "col2", "col3")),
    list(prefix = "prefix=Col ", names = c("grp", "Col1", "Col2", "Col3"))
  )
  for (x in cases) {
    r <- sas_run(sprintf(base, x$prefix))
    expect_identical(names(r$work$final), x$names)
  }
})

test_that("a partial TRANSPOSE OUT= keeps and renames the materialised columns", {
  keep_prog <- paste(
    "data have; input x; datalines;",
    "1",
    "2",
    "3",
    ";",
    "run;",
    "proc transpose data=have out=want(keep=c1 c3) prefix=c; var x; run;",
    sep = "\n"
  )
  r <- sas_run(keep_prog)
  expect_identical(names(r$work$want), c("c1", "c3"))
  rename_prog <- paste(
    "data vs; input usubjid week0 week4 week8; datalines;",
    "1 10 20 30",
    "2 11 21 31",
    ";",
    "run;",
    "proc transpose data=vs out=long(rename=(col1=sbp _name_=visit));",
    "  by usubjid; var week0 week4 week8; run;",
    sep = "\n"
  )
  r2 <- sas_run(rename_prog)
  expect_identical(names(r2$work$long), c("usubjid", "visit", "sbp"))
})
