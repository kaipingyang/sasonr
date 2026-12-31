# PROC SQL CREATE TABLE layouts and INTO: deferral (sql_layout.R, script.R) ------

sql_layout_code <- "
data a;
  length name $12 grp $3;
  input name $ grp $ x y;
  format x 6.2;
  label y = 'Why';
  datalines;
alpha g1 1 2
beta g1 3 4
gamma g2 5 .
;
data b;
  length name $8;
  input name $ z;
  datalines;
alpha 10
gamma 30
;
proc sql;
  create table s1 as
    select grp, name, x + y as tot format=8.2 label='Total', calculated tot * 2 as dbl,
           case when x > 2 then 'big' else 'small' end as size,
           upcase(name) as uname, substr(name, 1, 2) as n2 length=2
      from a order by grp, name;
  create table s2 as
    select grp, max(x) as mx, count(*) as n from a group by grp;
  create table s3 as
    select a.*, b.* from a, b where a.name = b.name order by a.name;
  create table s4 as
    select name from a union select name from b order by 1;
quit;
data after; set s1; w = dbl + 1; run;
"

sql_layout_fields <- c(
  "names",
  "types",
  "lengths",
  "formats",
  "informats",
  "labels",
  "disp",
  "sortedby"
)

sql_planned <- function(tr) {
  out <- list()
  for (st in tr$steps) {
    if (identical(st$level, "SQL")) out[names(st$meta)] <- st$meta
  }
  out
}

test_that("CREATE TABLE layouts planned without rows equal the tables made", {
  withr::local_options(sasonr.strict = FALSE)
  tr <- sas_translate(sql_layout_code)
  plan <- sql_planned(tr)
  expect_setequal(names(plan), c("s1", "s2", "s3", "s4"))
  r <- sas_run(sql_layout_code)
  expect_identical(r$status, "ok")
  for (t in names(plan)) {
    expect_identical(
      S7::props(plan[[t]])[sql_layout_fields],
      S7::props(r$meta[[t]])[sql_layout_fields],
      info = t
    )
  }
  # computed columns, CASE, functions, LENGTH=, CALCULATED, labels, formats
  expect_identical(plan$s1@names, c("grp", "name", "tot", "dbl", "size", "uname", "n2"))
  expect_identical(descriptor_value(plan$s1, "lengths", "size"), 5L)
  expect_identical(descriptor_value(plan$s1, "lengths", "uname"), 12L)
  expect_identical(descriptor_value(plan$s1, "lengths", "n2"), 2L)
  expect_identical(descriptor_value(plan$s1, "labels", "tot"), "Total")
  # same-named columns of a join: the first is kept
  expect_identical(plan$s3@names, c("name", "grp", "x", "y", "z"))
  expect_identical(descriptor_value(plan$s3, "lengths", "name"), 12L)
  # a UNION: the longer of the two lengths
  expect_identical(descriptor_value(plan$s4, "lengths", "name"), 12L)
})

test_that("a step reading a CREATE TABLE result translates before the run", {
  withr::local_options(sasonr.strict = FALSE)
  sc <- sas_script(sas_translate(sql_layout_code))
  kinds <- vapply(sc, `[[`, "", "kind")
  expect_false("deferred" %in% kinds)
  expect_true(any(grepl("sas_data_step", as.character(sc))))
})

test_that("a character length PROC SQL takes from the values is not planned", {
  code <- "
data a; length s $20; input s $; datalines;
ab
abcd
;
proc sql;
  create table t as select tranwrd(s, 'a', 'b') as w from a;
  create table k as select s from a;
quit;
data u; set t; run;
data v; set k; run;
"
  tr <- sas_translate(code)
  plan <- sql_planned(tr)
  expect_null(plan$t)
  expect_identical(descriptor_value(plan$k, "lengths", "s"), 20L)
  sc <- sas_script(tr)
  # only the step that reads T is kept as SAS text
  why <- vapply(sc, function(n) n$why %||% "", "")
  kinds <- vapply(sc, `[[`, "", "kind")
  expect_identical(sum(kinds == "deferred"), 1L)
  expect_match(why[kinds == "deferred"], "layout is known only at run time")
  r <- sas_run(code)
  expect_identical(descriptor_value(r$meta$t, "lengths", "w"), 4L)
})

test_that("proc_plan() of a CREATE TABLE IR is undetermined without input layouts", {
  st <- parse_program(lex_tokens("proc sql; create table t as select x from v; quit;"))
  stmt <- Filter(function(s) identical(s$type, "sql"), st$steps)[[1]]$stmt
  ir <- sql_create_ir(table = "t", query = stmt$query, line = 1)
  p <- proc_plan(ir, list())
  expect_true(S7::S7_inherits(p$t, sas_layout_undetermined))
  lay <- descriptor_from_meta(list(
    vars = "x",
    type = list(x = "num"),
    len = list(x = 8L),
    disp = list(x = "X")
  ))
  p <- proc_plan(ir, list(v = lay))
  expect_true(descriptor_known(p$t))
  expect_identical(p$t@disp, "X")
})

test_that("a CREATE TABLE whose plan differs from the table made fails loud", {
  local_mocked_bindings(
    sql_create_plan = function(q, inputs) {
      list(
        layout = new_descriptor(
          names = "x",
          disp = "x",
          types = "num",
          lengths = 4L,
          formats = list(NULL),
          informats = list(NULL),
          labels = list(NULL),
          sortedby = NULL
        ),
        sort_unknown = FALSE
      )
    }
  )
  code <- "data a; x = 1; run; proc sql; create table b as select x from a; quit;"
  expect_error(sas_run(code, on_error = "abort"), class = "sasonr_layout_mismatch")
})

g8_layout_members <- function(desc, memtype = "DATA", memname = "A") {
  tibble::tibble(
    libname = "WORK",
    memname = memname,
    memtype = memtype,
    nobs = 1,
    memlabel = "",
    typemem = "",
    descriptor = list(desc)
  )
}

g8_layout_stmt <- function(code) {
  prog <- parse_program(code, resolved = TRUE)
  prog$steps[[2]]$stmt
}

test_that("sql_layout_plan_of() is a pure plan over the member metadata", {
  lay <- descriptor_from_meta(list(
    vars = "x",
    type = list(x = "num"),
    len = list(x = 8L),
    disp = list(x = "X")
  ))
  members <- g8_layout_members(lay)
  st <- g8_layout_stmt("proc sql; create table b as select x from a; quit;")
  p <- sasonr:::sql_layout_plan_of(st, members)
  expect_true(S7::S7_inherits(p, sasonr:::sql_layout_plan))
  expect_identical(p@kind, "create_table")
  expect_identical(p@table, "b")
  expect_true(descriptor_known(p@descriptor))
  expect_identical(p@forget, "b")
  expect_identical(p@ordered, "b")
  expect_identical(p@last, list(name = "b", view = FALSE))
  # a VIEW row has no descriptor: the plan is undetermined and the view is
  # never run
  v <- members
  v$memtype <- "VIEW"
  v$descriptor <- list(NULL)
  pv <- sasonr:::sql_layout_plan_of(st, v)
  expect_true(S7::S7_inherits(pv@descriptor, sas_layout_undetermined))
  expect_identical(pv@ordered, character())
  # SELECT ... INTO is data only
  si <- g8_layout_stmt(
    "proc sql; select max(x) into :m trimmed from a; quit;"
  )
  pi <- sasonr:::sql_layout_plan_of(si, members)
  expect_null(pi@descriptor)
  expect_identical(pi@into$rt_vars, "m")
})

test_that("sql_layout_plan validator checks its fields", {
  expect_error(
    sasonr:::sql_layout_plan(
      kind = "create_table",
      table = character(),
      descriptor = NULL,
      sort_unknown = FALSE,
      forget = character(),
      ordered = character(),
      last = list(name = "b", view = FALSE),
      into = NULL
    ),
    "last"
  )
  expect_error(
    sasonr:::sql_layout_plan(
      kind = "create_table",
      table = "b",
      descriptor = NULL,
      sort_unknown = FALSE,
      forget = character(),
      ordered = "c",
      last = NULL,
      into = NULL
    ),
    "ordered"
  )
})

test_that("the adapter applies the plan to the session metadata", {
  s <- sas_session(work = list(a = data.frame(x = 1)))
  withr::defer(sas_session_close(s))
  s$unordered <- "b"
  eng <- new.env(parent = emptyenv())
  eng$session <- s
  eng$lib_written <- character()
  st <- g8_layout_stmt("proc sql; create table b as select x from a; quit;")
  made <- sasonr:::sql_layout_adapter(eng, st)
  expect_true(descriptor_known(s$meta$b))
  expect_false("b" %in% s$unordered)
  expect_identical(names(made), "b")
  expect_identical(s$last, "b")
})

test_that("CREATE TABLE AS forgets its target before planning", {
  s <- sas_session(work = list(a = data.frame(x = 1)))
  withr::defer(sas_session_close(s))
  eng <- new.env(parent = emptyenv())
  eng$session <- s
  eng$lib_written <- character()
  st <- g8_layout_stmt("proc sql; create table a as select * from a; quit;")
  made <- sasonr:::sql_layout_adapter(eng, st)
  expect_null(s$meta$a)
  expect_length(made, 0L)

  st2 <- g8_layout_stmt(
    "proc sql; create table foo.x as select * from foo.x; quit;"
  )
  made2 <- sasonr:::sql_layout_adapter(eng, st2)
  expect_true("foo.x" %in% eng$lib_written)
  expect_length(made2, 0L)
})

test_that("CREATE TABLE LIKE copies the source metadata exactly", {
  s <- sas_session(work = list(a = data.frame(x = 1)))
  withr::defer(sas_session_close(s))
  s$meta$a@memlabel <- "Source label"
  s$meta$a@typemem <- "Source type"
  s$meta$a@sortedby <- list(
    vars = "x",
    descending = FALSE,
    nodupkey = FALSE,
    noduprec = FALSE
  )
  s$meta$a@sort_known <- TRUE
  s$meta$a@sort_validated <- TRUE
  old <- s$meta$a
  eng <- new.env(parent = emptyenv())
  eng$session <- s
  eng$lib_written <- character()
  st <- g8_layout_stmt("proc sql; create table b like a; quit;")
  made <- sasonr:::sql_layout_adapter(eng, st)
  expect_identical(s$meta$b, old)
  expect_length(made, 0L)
})

test_that("INTO: keeps only the steps whose text reads its macro variables", {
  code <- "
data a; input g x; datalines;
1 10
2 20
;
proc sql noprint;
  select count(*) into :n from a;
  select x into :x1 - :x2 from a;
quit;
%put NOTE: n=&n;
data b; set a; y = x * &n; run;
data c; set a; z = x + 1; run;
%let half = %eval(&x1 / 2);
data d; set c; h = &half; run;
"
  tr <- suppressWarnings(sas_translate(code))
  sc <- sas_script(tr)
  kinds <- vapply(sc, `[[`, "", "kind")
  why <- vapply(sc, function(n) n$why %||% "", "")
  # DATA B (reads &n) is kept alone; DATA C translates; %EVAL of &x1 in
  # %LET needs the value: the program from there on is kept
  one <- which(grepl("reads a macro variable", why))
  expect_length(one, 1L)
  expect_match(sc[[one]]$sas, "^data b;")
  rest <- which(grepl("needs values known only at run time", why))
  expect_length(rest, 1L)
  expect_match(sc[[rest]]$sas, "^%let half")
  expect_true(any(grepl("data = \"c\"", script_flat(format(sc)), fixed = TRUE)))
  r <- sas_run(code)
  expect_identical(r$work$b$y, c(20, 40))
  expect_identical(r$work$d$h, c(5, 5))
})

test_that("a run-time macro variable in %IF keeps the program from there on", {
  code <- "
data a; x = 1; run;
proc sql noprint; select count(*) into :n from a; quit;
data b; set a; run;
%if &n > 0 %then %do;
data c; set a; run;
%end;
data e; set a; run;
"
  sc <- sas_script(suppressWarnings(sas_translate(code)))
  why <- vapply(sc, function(n) n$why %||% "", "")
  k <- which(grepl("from here on", why))
  expect_length(k, 1L)
  expect_identical(k, length(sc))
  expect_match(sc[[k]]$sas, "%if &n > 0", fixed = TRUE)
})

test_that("a LIBNAME member read by PROC SQL has the layout of its file's header", {
  skip_if_not(haven_writes_sas(), "haven cannot write formats to .sas7bdat files")
  d <- withr::local_tempdir()
  lib <- paste0("libname src '", d, "';\n")
  sas_run(paste0(
    lib,
    "data src.m; length c $5; input c $ v; format v 8.3; label c = 'Code'; datalines;\nab 1\ncd 2\n;\n"
  ))
  code <- paste0(
    lib,
    "proc sql; create table t as select c, v * 2 as v2 from src.m; quit;\n",
    "data u; set t; run;\n"
  )
  tr <- sas_translate(code)
  plan <- sql_planned(tr)
  r <- sas_run(code)
  expect_identical(S7::props(plan$t)[sql_layout_fields], S7::props(r$meta$t)[sql_layout_fields])
  kinds <- vapply(sas_script(tr), `[[`, "", "kind")
  expect_false("deferred" %in% kinds)
  # the header gives what a full read records
  s <- SasSession$new()
  on.exit(s$close(), add = TRUE)
  s$libs$src <- list(engine = "V9", path = d)
  hm <- lib_header_meta(s, "src.m")
  full <- lib_load(s, "src.m")$meta
  expect_identical(hm, full)
})
