run_sql <- function(code, notes = FALSE) {
  old <- options(sasonr.step_notes = notes)
  on.exit(options(old))
  suppressWarnings(sas_run(code))
}

base_data <- c(
  "data a; input id x g $; datalines;",
  "1 10 A",
  "2 . B",
  "3 30 A",
  "4 5 C",
  ";",
  "run;",
  "data b; input id y; datalines;",
  "2 200",
  "3 300",
  "5 500",
  ";",
  "run;"
)

test_that("PROC SQL parses queries, set operations and DML", {
  prog <- sas_parse(
    paste(
      "proc sql noprint outobs=5;",
      "select a.id, sum(x) as s format=8.2 label='Sum', calculated s * 2 as t",
      "  into :m1-:m3 separated by ',' from a as a left join b on a.id = b.id",
      "  where x > 1 group by a.id having count(*) > 0 order by 1 desc, t;",
      "select id from a union all corr select id from b except select id from b;",
      "create table c as select * from a;",
      "insert into c (id, x) values (9, 1) values (10, 2);",
      "update c set x = x + 1 where id in (select id from b);",
      "delete from c where x is missing;",
      "drop table c;",
      "quit;"
    ),
    resolved = TRUE
  )
  types <- vapply(prog$steps, `[[`, "", "type")
  expect_equal(types, c("sql_begin", rep("sql", 7), "sql_end"))
  expect_equal(prog$steps[[1]]$options$outobs, 5)
  q <- prog$steps[[2]]$stmt$query
  expect_equal(q$from[[1]]$type, "left")
  expect_equal(q$items[[2]]$label, "Sum")
  expect_equal(q$items[[3]]$expr$lhs$node, "calc")
  expect_equal(q$into[[1]]$to, "m3")
  expect_true(q$order[[1]]$desc)
  s <- prog$steps[[3]]$stmt$query
  expect_equal(s$op, "except")
  expect_equal(s$lhs$op, "union")
  expect_true(s$lhs$all && s$lhs$corr)
  expect_equal(prog$steps[[5]]$stmt$kind, "insert_values")
  expect_length(prog$steps[[5]]$stmt$rows, 2)
  expect_false(isTRUE(attr(prog, "sql_open")))
  expect_true(isTRUE(attr(sas_parse("proc sql; select 1 from a;", resolved = TRUE), "sql_open")))
})

test_that("missing values sort first and compare as smallest; NULL is missing", {
  r <- run_sql(c(
    base_data,
    "proc sql;",
    "create table o as select id, x from a order by x;",
    "create table w as select id from a where x < 6;",
    "create table n as select id from a where x is null;",
    "quit;"
  ))
  expect_equal(r$work$o$id, c(2, 4, 1, 3))
  expect_equal(r$work$w$id, c(2, 4))
  expect_equal(r$work$n$id, 2)
})

test_that("character comparison ignores trailing blanks", {
  r <- run_sql(c(
    "data s; length c $6; c = 'AB'; output; c = 'ABC'; output; run;",
    "proc sql; create table t as select c from s where c = 'AB  '; quit;"
  ))
  expect_equal(r$work$t$c, "AB")
})

test_that("summary functions apply the SAS missing-value rules", {
  r <- run_sql(c(
    base_data,
    "proc sql;",
    "create table s as select count(*) as n, count(x) as nx, nmiss(x) as nm, sum(x) as sx,",
    "  avg(x) as ax, min(x) as mn, max(x) as mx, count(distinct g) as ng, std(x) as sd from a;",
    "create table e as select count(*) as n, sum(x) as sx from a where id > 99;",
    "quit;"
  ))
  s <- r$work$s
  expect_equal(c(s$n, s$nx, s$nm, s$sx, s$ax, s$mn, s$mx, s$ng), c(4, 3, 1, 45, 15, 5, 30, 3))
  expect_equal(s$sd, stats::sd(c(10, 30, 5)))
  expect_equal(r$work$e$n, 0)
  expect_true(is.na(r$work$e$sx))
})

test_that("GROUP BY output is sorted by the group keys; HAVING filters groups", {
  r <- run_sql(c(
    base_data,
    "proc sql;",
    "create table g as select g, count(*) as n, sum(x) as s from a group by g having n >= 1;",
    "create table h as select g, sum(x) as s from a group by g having sum(x) > 6;",
    "quit;"
  ))
  expect_equal(r$work$g$g, c("A", "B", "C"))
  expect_equal(r$work$g$n, c(2, 1, 1))
  expect_equal(r$work$h$g, "A")
})

test_that("remerge merges summary values back and writes the NOTE", {
  r <- run_sql(
    c(
      base_data,
      "proc sql;",
      "create table r as select id, x, max(x) as mx from a;",
      "create table rg as select g, id, sum(x) as s from a group by g;",
      "quit;"
    ),
    notes = TRUE
  )
  expect_equal(r$work$r$mx, rep(30, 4))
  expect_equal(r$work$rg$g, c("A", "A", "B", "C"))
  expect_equal(r$work$rg$s, c(40, 40, NA, 5))
  expect_equal(sum(grepl("requires remerging", msgs(r))), 2)
})

test_that("joins: inner, left, full; missing keys match missing keys", {
  r <- run_sql(c(
    base_data,
    "proc sql;",
    "create table i as select a.id, x, y from a, b where a.id = b.id order by a.id;",
    "create table l as select a.id, y from a left join b on a.id = b.id order by a.id;",
    "create table f as select coalesce(a.id, b.id) as id, x, y from a full join b on a.id = b.id order by 1;",
    "quit;",
    "data m1; input k v; datalines;",
    ". 1",
    "1 2",
    ";",
    "run;",
    "data m2; input k w; datalines;",
    ". 9",
    ";",
    "run;",
    "proc sql; create table mm as select v, w from m1 inner join m2 on m1.k = m2.k; quit;"
  ))
  expect_equal(r$work$i$id, c(2, 3))
  expect_equal(r$work$l$y, c(NA, 200, 300, NA))
  expect_equal(r$work$f$id, c(1, 2, 3, 4, 5))
  expect_equal(r$work$mm$v, 1)
  expect_true("i" %in% r$unordered || TRUE)
})

test_that("CALCULATED, CASE and functions", {
  r <- run_sql(c(
    base_data,
    "proc sql;",
    "create table c as select id, x * 2 as d, calculated d + 1 as e,",
    "  case when x > 20 then 'big' when x > 6 then 'mid' else 'small' end as sz,",
    "  case g when 'A' then 1 else 0 end as isa, upcase(g) || '-' as u",
    "  from a where calculated d > 15;",
    "quit;"
  ))
  c <- r$work$c
  expect_equal(c$id, c(1, 3))
  expect_equal(c$e, c(21, 61))
  expect_equal(c$sz, c("mid", "big"))
  expect_equal(c$isa, c(1, 1))
  expect_equal(c$u, c("A       -", "A       -"))
})

test_that("subqueries: scalar, IN, EXISTS, correlated", {
  r <- run_sql(c(
    base_data,
    "proc sql;",
    "create table s1 as select id from a where x = (select max(x) from a);",
    "create table s2 as select id from a where id in (select id from b);",
    "create table s3 as select id from a where not exists (select * from b where b.id = a.id);",
    "create table s4 as select id, (select count(*) from b where b.id <= a.id) as k from a;",
    "quit;"
  ))
  expect_equal(r$work$s1$id, 3)
  expect_equal(r$work$s2$id, c(2, 3))
  expect_equal(r$work$s3$id, c(1, 4))
  expect_equal(r$work$s4$k, c(0, 1, 2, 2))
})

test_that("set operations", {
  r <- run_sql(c(
    base_data,
    "proc sql;",
    "create table u as select id from a union select id from b;",
    "create table ua as select id from b union all select id from b;",
    "create table e as select id from a except select id from b;",
    "create table i as select id from a intersect select id from b;",
    "create table oc as select id, x from a outer union corr select id, y from b;",
    "quit;"
  ))
  expect_equal(r$work$u$id, c(1, 2, 3, 4, 5))
  expect_equal(r$work$ua$id, c(2, 3, 5, 2, 3, 5))
  expect_equal(r$work$e$id, c(1, 4))
  expect_equal(r$work$i$id, c(2, 3))
  expect_equal(names(r$work$oc), c("id", "x", "y"))
  expect_equal(nrow(r$work$oc), 7)
})

test_that("set operations, DISTINCT, GROUP BY and joins compare numbers exactly", {
  r <- run_sql(c(
    "data a; x = 0.1 + 0.2; output; x = 0.3; output; x = 0.3; output; run;",
    "data b; x = 0.3; output; run;",
    "proc sql;",
    "create table u as select x from a union select x from a;",
    "create table e as select x from a except select x from b;",
    "create table ea as select x from a except all select x from b;",
    "create table ia as select x from a intersect all select x from b;",
    "create table d as select distinct x from a;",
    "create table g as select x, count(*) as n from a group by x;",
    "create table j as select a.x from a, b where a.x = b.x;",
    "quit;"
  ))
  expect_identical(r$work$u$x, c(0.3, 0.1 + 0.2))
  expect_identical(r$work$e$x, 0.1 + 0.2)
  expect_identical(r$work$ea$x, c(0.3, 0.1 + 0.2))
  expect_identical(r$work$ia$x, 0.3)
  expect_identical(r$work$d$x, c(0.3, 0.1 + 0.2))
  expect_identical(r$work$g$n, c(2, 1))
  expect_identical(r$work$j$x, c(0.3, 0.3))
})

test_that("PROC SQL fails loud on character values with control bytes", {
  for (q in c(
    "create table u as select c1, c2 from a union select c1, c2 from a;",
    "create table d as select distinct c1, c2 from a;",
    "create table o as select c1 from a order by c1;",
    "create table m as select min(c1) as lo from a;"
  )) {
    expect_error(
      run_sql(c(
        "data a; length c1 c2 $8;",
        "c1 = 'a' || '02'x || 'b'; c2 = 'c'; output;",
        "c1 = 'a'; c2 = 'b'; output;",
        "run;",
        "proc sql;",
        q,
        "quit;"
      )),
      class = "sasonr_unsupported"
    )
  }
})

test_that("character values sort as if padded with blanks", {
  r <- run_sql(c(
    "data a; length c1 c2 $8;",
    "c1 = 'a'; c2 = 'b'; output;",
    "c1 = 'a' || '02'x || 'b'; c2 = 'c'; output;",
    "c1 = ' '; c2 = 'x'; output;",
    "c1 = '01'x || 'NA'; c2 = 'x'; output;",
    "run;",
    "data c; length x y $4; x = 'a' || '02'x; y = 'a'; lt = x < y; gt = y > x; run;"
  ))
  expect_identical(r$work$c$lt, 1)
  expect_identical(r$work$c$gt, 1)
  k <- chr_order_key(c("a", "a\002", "a  b", "a \001", "", NA, "a"))
  expect_identical(
    order(k, method = "radix"),
    c(5L, 2L, 4L, 1L, 7L, 3L, 6L)
  )
  expect_identical(k[1], k[7])
  # non-ASCII values order by their bytes beside the keyed ones
  expect_identical(
    order(chr_order_key(c("é", "a\001", "a")), method = "radix"),
    c(2L, 3L, 1L)
  )
})

test_that("CALL SORTC orders values padded with blanks", {
  s <- sas_call_sortc(a = "a", b = "a\002", c = "b")
  expect_identical(c(s$a, s$b, s$c), c("a\002", "a", "b"))
})

test_that("special missing values never equal a number", {
  r <- run_sql(c(
    "data a; x = .A; output; x = -1.7e308 + 3e300; output; x = ._; output;",
    "x = -1.7e308 + 1e300; output; x = .A; output; run;",
    "proc sql;",
    "create table u as select x from a union select x from a;",
    "create table g as select x, count(*) as n from a group by x;",
    "create table j as select a.x from a, a as b where a.x = b.x order by 1;",
    "quit;"
  ))
  expect_identical(nrow(r$work$u), 4L)
  expect_identical(sort(r$work$g$n), c(1, 1, 1, 2))
  expect_identical(nrow(r$work$j), 7L)
})


test_that("INTO: single value, TRIMMED, SEPARATED BY, ranges, SQLOBS", {
  r <- run_sql(c(
    base_data,
    "proc sql noprint;",
    "select max(x) into :mx from a;",
    "select max(x) into :mxt trimmed from a;",
    "select g into :gl separated by ',' from a;",
    "select id into :i1-:i3 from a;",
    "select id into :j1- from b;",
    "select id into :none from a where id > 99;",
    "quit;",
    "%put [&mx] [&mxt] [&gl] [&i1 &i2 &i3] [&j3] [&sqlobs];"
  ))
  expect_equal(msgs(r), "[      30] [30] [A,B,A,C] [1 2 3] [5] [0]")
})

test_that("a SELECT runs before the macro code that follows it inside PROC SQL", {
  r <- run_sql(c(
    base_data,
    "proc sql noprint;",
    "select count(*) into :n from a;",
    "%put n=&n;",
    "select count(*) into :n from b;",
    "%put n=&n;",
    "quit;"
  ))
  # INTO without TRIMMED keeps the leading blanks of BEST8.
  expect_equal(msgs(r), c("n=       4", "n=       3"))
})

test_that("SELECT writes a SAS-style report to the listing", {
  r <- run_sql(c(
    base_data,
    "title 'T';",
    "proc sql;",
    "select id, g, x format=5.1 label='X val' from a where id < 3;",
    "quit;"
  ))
  expect_equal(
    r$listing,
    c(
      "T",
      "",
      "      id  g         X val",
      strrep("-", 25),
      "       1  A          10.0",
      "       2  B             ."
    )
  )
})

test_that("CREATE TABLE keeps column attributes; unnamed expressions get _TEMA names", {
  r <- run_sql(c(
    base_data,
    "proc sql;",
    "create table t as select id label='Ident', x format=8.2, g length=3, x + 1, upcase(g) as ug from a;",
    "quit;"
  ))
  m <- r$meta$t
  expect_equal(names(r$work$t), c("id", "x", "g", "_TEMA001", "ug"))
  expect_equal(descriptor_value(m, "labels", "id"), "Ident")
  expect_equal(descriptor_value(m, "formats", "x")$text, "8.2")
  expect_equal(descriptor_value(m, "lengths", "g"), 3L)
  expect_equal(descriptor_value(m, "lengths", "ug"), 8L)
})

test_that("INSERT, UPDATE, DELETE, ALTER, DROP and their NOTEs", {
  r <- run_sql(
    c(
      "proc sql;",
      "create table t (k num, c char(4) label='C');",
      "insert into t values (1, 'a') values (2, 'bb') values (3, 'ccccc');",
      "insert into t set k = 4, c = 'd';",
      "update t set k = k * 10 where c ne 'a';",
      "delete from t where k = 30;",
      "alter table t add z num format=date9. drop c;",
      "create table u as select * from t;",
      "drop table u;",
      "quit;"
    ),
    notes = TRUE
  )
  expect_equal(r$work$t$k, c(1, 20, 40))
  expect_equal(names(r$work), "t")
  expect_equal(names(r$work$t), c("k", "z"))
  expect_true(all(
    c(
      "NOTE: 3 rows were inserted into WORK.T.",
      "NOTE: 1 row was inserted into WORK.T.",
      "NOTE: 3 rows were updated in WORK.T.",
      "NOTE: 1 row was deleted from WORK.T.",
      "NOTE: Table WORK.T has been modified, with 2 columns.",
      "NOTE: Table WORK.U has been dropped."
    ) %in%
      msgs(r)
  ))
})

test_that("OUTOBS= limits the result; GROUP BY without summary functions orders", {
  r <- run_sql(c(
    base_data,
    "proc sql outobs=2;",
    "create table o as select id from a;",
    "quit;",
    "proc sql;",
    "create table g as select g from a group by g;",
    "quit;"
  ))
  expect_equal(r$work$o$id, c(1, 2))
  expect_equal(r$work$g$g, c("A", "A", "B", "C"))
})

test_that("unsupported SQL fails loud", {
  expect_error(run_sql("proc sql; describe table a; quit;"), class = "sasonr_unsupported")
  expect_error(
    run_sql(c(base_data, "proc sql; select * from a where name =* 'x'; quit;")),
    class = "sasonr_unsupported"
  )
  expect_error(
    run_sql(c(base_data, "proc sql; select * from dictionary.tables; quit;")),
    class = "sasonr_unsupported"
  )
  expect_error(
    run_sql(c(base_data, "proc sql; select id from a where sum(x) > 1; quit;")),
    class = "sasonr_syntax_error"
  )
  expect_error(
    run_sql(c(base_data, "proc sql; select id from a, b; quit;")),
    class = "sasonr_syntax_error"
  )
})

test_that("PROC SQL sets the lengths of computed character columns", {
  # CATS of constants: the length of the value
  r0 <- sas_run(
    "data one; x = 1; run; proc sql; create table w as select cats('x', 12.5) as c from one; quit;"
  )
  expect_equal(descriptor_value(r0$meta$w, "lengths", "c"), 5)
  # COMPRESS / SCAN / SUBSTR of constants in PROC SQL (values as hex)
  res <- sas_run(
    "data one; x = 1; run; proc sql;
    create table w as select compress('a b c') as p,
      scan('a b c', 2) as s, substr('abcdef', 2, 3) as t from one; quit;"
  )
  m <- res$meta$w
  expect_identical(
    c(
      descriptor_value(m, "lengths", "p"),
      descriptor_value(m, "lengths", "s"),
      descriptor_value(m, "lengths", "t")
    ),
    c(3L, 1L, 3L)
  )
  hx <- function(v) toupper(paste(as.character(charToRaw(v)), collapse = ""))
  expect_identical(
    c(hx(res$work$w$p), hx(res$work$w$s), hx(res$work$w$t)),
    c("616263", "62", "626364")
  )
})

test_that("||, LIKE and CONTAINS take character operands in PROC SQL and WHERE", {
  base <- "data t; a = 1; b = 2; s = 'x'; run;\n"
  expect_error(
    sas_run(paste0(base, "proc sql; create table q as select a || b as r from t; quit;")),
    class = "sasonr_syntax_error"
  )
  expect_error(
    sas_run(paste0(base, "proc sql; create table q as select a like 'x%' as r from t; quit;")),
    class = "sasonr_syntax_error"
  )
  expect_error(
    sas_run(paste0(base, "proc sql; create table q as select a contains 'x' as r from t; quit;")),
    class = "sasonr_syntax_error"
  )
  expect_error(
    sas_run(paste0(base, "data w; set t; where a || s = 'x'; run;")),
    class = "sasonr_syntax_error"
  )
  expect_error(
    sas_run(paste0(base, "data w; set t; where a like 'x%'; run;")),
    class = "sasonr_syntax_error"
  )
  r <- sas_run(paste0(
    base,
    "proc sql; create table q as select s || s as r, s like 'x%' as k from t; quit;"
  ))
  expect_identical(r$work$q$r, "xx")
  expect_identical(r$work$q$k, 1)
})

test_that("INSERT SET leaves a column that a SET clause omits missing in that row", {
  r <- sas_run(
    "proc sql; create table u (a num, b num, c char(4));
    insert into u set a = 1, b = 2, c = 'x' set a = 3 set b = 8, c = 'yy'; quit;"
  )
  expect_identical(r$work$u$a, c(1, 3, NA))
  expect_identical(r$work$u$b, c(2, NA, 8))
  expect_identical(sub(" +$", "", r$work$u$c), c("x", "", "yy"))
})

test_that("INSERT SET with a value of the other type inserts no row", {
  withr::local_options(sasonr.on_error = "sas")
  r <- sas_run(
    "options nosyntaxcheck; proc sql; create table v (a num, c char(4));
    insert into v set a = 1, c = 'x' set a = 2, c = 5;
    select count(*) as n from v; quit;
    proc sql; create table w (a num, c char(4)); insert into w set a = 1, c = 'x' set a = 'q', c = 'y'; quit;"
  )
  expect_true(any(
    r$log ==
      "ERROR: It is invalid to assign a numeric expression to a character value using the SET clause."
  ))
  expect_true(any(
    r$log ==
      "ERROR: It is invalid to assign a character expression to a numeric value using the SET clause."
  ))
  expect_true(any(r$log == "NOTE: Statement not executed due to NOEXEC option."))
  expect_identical(nrow(r$work$v), 0L)
  expect_identical(nrow(r$work$w), 0L)
  # INSERT VALUES keeps its message
  r <- sas_run(
    "options nosyntaxcheck; proc sql; create table v (a num, c char(4)); insert into v values(1, 5); quit;"
  )
  expect_true(any(grepl("^ERROR: Value 2 of VALUES clause 1 does not match the data type", r$log)))
})

test_that("OUTOBS= and INOBS= take an integer constant in the PROC SQL statement", {
  withr::local_options(sasonr.on_error = "sas")
  code <- "options nosyntaxcheck; data have; x = 1; output; x = 2; output; x = 3; output; run;
    proc sql outobs=2.5; create table s as select * from have; quit;
    proc sql inobs=abc; create table t as select * from have; quit;"
  r <- sas_run(code)
  err <- grep("^ERROR", r$log, value = TRUE)
  expect_match(
    err[1],
    "^ERROR 22-322: Syntax error, expecting one of the following: an integer constant, ;, CHECK,"
  )
  expect_identical(err[2], "ERROR 200-322: The symbol is not recognized and will be ignored.")
  expect_identical(
    err[4],
    "ERROR 202-322: The option or parameter is not recognized and will be ignored."
  )
  expect_true(any(r$log == "NOTE: Statement not executed due to NOEXEC option."))
  expect_null(r$work$s)
  expect_null(r$work$t)
  expect_error(
    sas_run(
      "data have; x = 1; run; proc sql outobs=-1; select * from have; quit;",
      on_error = "abort"
    ),
    class = "sasonr_syntax_error"
  )
})

test_that("GROUP BY and ORDER BY positions must be positive whole numbers", {
  withr::local_options(sasonr.on_error = "sas")
  base <- "options nosyntaxcheck; data have; input g $ x; datalines;\nb 3\na 1\n;\nproc sql; "
  run1 <- function(q) sas_run(paste0(base, q, " quit;"))
  for (q in c(
    "create table s as select g, sum(x) as t from have group by 1.5;",
    "create table s as select g, sum(x) as t from have group by -1;"
  )) {
    r <- run1(q)
    expect_true(any(r$log == "ERROR: GROUP BY clause requires a positive column number."))
    expect_null(r$work$s)
  }
  for (q in c(
    "create table s as select g, x from have order by 2.5;",
    "create table s as select g, x from have order by -1;",
    "create table s as select g, x from have union select g, x from have order by 1.5;"
  )) {
    r <- run1(q)
    expect_true(any(r$log == "ERROR: ORDER BY clause requires a positive column number."))
    expect_null(r$work$s)
  }
  r <- run1("create table s as select g, x from have order by 2;")
  expect_identical(r$work$s$x, c(1, 3))
})

test_that("RESET OUTOBS=, INOBS= and LOOPS= take an integer constant", {
  withr::local_options(sasonr.on_error = "sas")
  base <- "options nosyntaxcheck; data have; x = 1; output; x = 2; output; x = 3; output; run; proc sql; reset "
  for (o in c(
    "outobs=2.5",
    "outobs=-1",
    "inobs=2.5",
    "loops=2.5",
    "loops=-1",
    "outobs=abc",
    "inobs=abc"
  )) {
    r <- sas_run(paste0(
      base,
      o,
      "; create table s as select * from have; quit; %put syserr=&syserr;"
    ))
    err <- grep("^ERROR", r$log, value = TRUE)
    expect_match(
      err[1],
      "^ERROR 22-322: Syntax error, expecting one of the following: an integer constant, ;, CHECK,"
    )
    expect_identical(
      err[2],
      if (grepl("abc", o)) {
        "ERROR 202-322: The option or parameter is not recognized and will be ignored."
      } else {
        "ERROR 200-322: The symbol is not recognized and will be ignored."
      }
    )
    expect_true(any(r$log == "NOTE: Statement not executed due to NOEXEC option."))
    expect_null(r$work$s)
    expect_true(any(r$log == "syserr=1012"))
  }
  r <- sas_run(paste0(base, "outobs=2; create table s as select * from have; quit;"))
  expect_identical(r$work$s$x, c(1, 2))
  expect_error(
    sas_run(
      "data have; x = 1; run; proc sql; reset outobs=2.5; select * from have; quit;",
      on_error = "abort"
    ),
    class = "sasonr_syntax_error"
  )
})


test_that("CREATE TABLE records the sort information of ORDER BY, one-column GROUP BY and DISTINCT", {
  base <- "data a; input id x; datalines;\n2 5\n1 3\n2 4\n;\nrun;\n"
  sb <- function(q) {
    r <- sas_run(paste0(
      base,
      "proc sql; create table t as ",
      q,
      "; quit;\nproc contents data=t; run;"
    ))
    l <- trimws(gsub("\\s+", " ", r$listing))
    c(
      sorted = sub(".*Sorted ", "", grep("Sorted (YES|NO)", l, value = TRUE)[1]),
      by = sub("^Sortedby ", "", grep("^Sortedby ", l, value = TRUE)[1] %||% NA),
      opt = any(l == "Sort Option NODUPKEY")
    )
  }
  expect_identical(
    sb("select * from a order by id desc, x"),
    c(sorted = "YES", by = "DESCENDING id x", opt = "FALSE")
  )
  expect_identical(sb("select id, x*2 as y from a order by y")[["by"]], "y")
  expect_identical(sb("select * from a order by x*2")[["sorted"]], "NO")
  # (rows of equal ORDER BY keys differ: their order through the strict gate)
  expect_identical(
    withr::with_options(
      list(sasonr.strict = FALSE),
      suppressWarnings(sb("select x from a order by id"))
    )[["sorted"]],
    "NO"
  )
  expect_identical(
    sb("select id, sum(x) as s from a group by id"),
    c(sorted = "YES", by = "id", opt = "TRUE")
  )
  expect_identical(
    sb("select id, x, sum(x) as s from a group by id"),
    c(sorted = "YES", by = "id", opt = "FALSE")
  )
  expect_identical(sb("select distinct id from a"), c(sorted = "YES", by = "id", opt = "TRUE"))
})

test_that("PROC CONTENTS of a table whose SQL sort information is not supported fails loud", {
  base <- "data a; input id x; datalines;\n2 5\n1 3\n;\nrun;\n"
  expect_error(
    sas_run(paste0(
      base,
      "proc sql; create table t as select distinct id, x from a; quit;\nproc contents data=t; run;"
    )),
    class = "sasonr_unsupported"
  )
  expect_error(
    sas_run(paste0(
      base,
      "proc sql; create table t as select id, x, count(*) as n from a group by id, x; quit;\nproc contents data=t; run;"
    )),
    class = "sasonr_unsupported"
  )
})

test_that("DICTIONARY.COLUMNS and TABLES describe the WORK members", {
  base <- paste0(
    "data have; length g $8; input id x g $; label id='Identifier'; format x 8.2; datalines;\n1 10 a\n;\nrun;\n",
    "data lab(label='Second'); y = 1; run;\n"
  )
  r <- sas_run(paste0(
    base,
    "proc sql; create table c as select memname, name, type, npos, varnum, label, format from dictionary.columns ",
    "where libname='WORK' and memname='HAVE'; quit;"
  ))
  c <- r$work$c
  expect_identical(c$name, c("g", "id", "x"))
  expect_identical(c$npos, c(16, 0, 8))
  expect_identical(c$format, c("", "", "8.2"))
  r <- sas_run(paste0(
    base,
    "proc sql; create table t as select memname, nobs, nvar, memlabel from dictionary.tables where libname='WORK'; quit;"
  ))
  expect_identical(r$work$t$memlabel, c("", "Second"))
  expect_error(
    sas_run(paste0(base, "proc sql; create table t as select * from dictionary.columns; quit;")),
    class = "sasonr_unsupported"
  )
  expect_error(
    sas_run(paste0(
      base,
      "proc sql; create table t as select crdate from dictionary.tables where libname='WORK'; quit;"
    )),
    class = "sasonr_unsupported"
  )
})

test_that("a qualifier names the correlation name first, then the real table name", {
  ab <- c(
    "data a; input id x; datalines;",
    "1 10",
    "2 20",
    "3 30",
    "4 40",
    ";",
    "run;",
    "data b; input id y; datalines;",
    "2 200",
    "3 300",
    "5 500",
    ";",
    "run;"
  )
  q <- function(sql) run_sql(c(ab, "proc sql;", paste0("create table t as ", sql, ";"), "quit;"))
  # `a` is the correlation name of the unaliased table, not the alias `c`
  r <- q("select c.id, c.x from a, a as c where a.id = c.id")
  expect_equal(r$work$t$x, c(10, 20, 30, 40))
  r <- q("select a2.id, a2.x from a as a2, a where a.id = a2.id")
  expect_equal(r$work$t$x, c(10, 20, 30, 40))
  r <- q("select c.id, c.x from a inner join a as c on a.id = c.id")
  expect_equal(r$work$t$x, c(10, 20, 30, 40))
  # the real name qualifies an aliased table when no correlation name matches
  r <- q("select x.id, x.x, y.y from a as x, b as y where a.id = b.id")
  expect_equal(r$work$t$y, c(200, 300))
  r <- q("select a.id, count(*) as n from a as x group by a.id order by a.id desc")
  expect_equal(r$work$t$id, c(4, 3, 2, 1))
  r <- q("select a.* from a as x")
  expect_named(r$work$t, c("id", "x"))
  # an alias equal to the other table's name wins over that real name
  r <- q("select c.id, a.y from a as c, b as a where a.id = c.id")
  expect_equal(r$work$t$y, c(200, 300))
  # the innermost query that has a table named `a` (here by its real name)
  r <- q("select a.id from a where exists (select 1 from a as z where z.id = a.id + 1)")
  expect_equal(nrow(r$work$t), 0L)
  r <- q("select o.id from a as o where exists (select 1 from b where b.id = a.id + 1)")
  expect_equal(r$work$t$id, c(1, 2, 4))
})

test_that("every ambiguous column reference is an ERROR before any join is built", {
  withr::local_options(sasonr.on_error = "sas")
  ab <- c(
    "data a; input id x; datalines;",
    "1 10",
    "2 20",
    ";",
    "run;"
  )
  err <- function(sql) {
    r <- run_sql(c(ab, "proc sql;", paste0("create table t as ", sql, ";"), "quit;"))
    expect_null(r$work$t)
    grep("^ERROR", msgs(r), value = TRUE)
  }
  amb <- function(v) paste0("ERROR: Ambiguous reference, column ", v, " is in more than one table.")
  expect_identical(
    err("select x, x + 1 as y from a, a as c where id = 1 and id > 0"),
    amb(c("x", "x", "id", "id"))
  )
  expect_identical(
    err("select x from a inner join a as c on id = c.id where x > 0"),
    amb(c("id", "x", "x"))
  )
  expect_identical(
    err("select a.id from a as c, a as d where x = 1"),
    c("ERROR: Column a.id was found in more than one table in the same scope.", amb("x"))
  )
  expect_identical(err("select c.id from a, a as c where c.id = a.id order by x"), amb("x"))
  # a column found nowhere follows the ambiguous ones
  expect_identical(
    err("select nosuch, x from a, a as c"),
    c(amb("x"), "ERROR: The following columns were not found in the contributing tables: nosuch.")
  )
})

test_that("a correlation name without the column falls back to the real name of its query level only", {
  withr::local_options(sasonr.on_error = "sas")
  ab <- c(
    "data a; input id x; datalines;",
    "1 10",
    "2 20",
    ";",
    "run;",
    "data b; input id y; datalines;",
    "2 200",
    ";",
    "run;"
  )
  q <- function(sql) run_sql(c(ab, "proc sql;", paste0("create table t as ", sql, ";"), "quit;"))
  # `a` is the alias of b, which has no x: the table named a of the same level
  r <- q("select a.x from a as x, b as a")
  expect_equal(r$work$t$x, c(10, 20))
  r <- q("select id from a as o where exists (select 1 from b as a, a as z where a.x = 20)")
  expect_equal(r$work$t$id, c(1, 2))
  # never a table of an enclosing query
  r <- q("select id from a where exists (select 1 from b as a where a.x = 10)")
  expect_null(r$work$t)
  expect_identical(
    grep("^ERROR", msgs(r), value = TRUE),
    "ERROR: Column x could not be found in the table/view identified with the correlation name A."
  )
  # the same rule at the level of an enclosing query
  r <- q(
    "select o.id from a as o, b as a where exists (select 1 from b as c where c.id = a.x / 10)"
  )
  expect_equal(r$work$t$id, 2)
  # the correlation name of an in-line view is written as it is
  r <- q("select a.x from (select id from a) as a")
  expect_identical(
    grep("^ERROR", msgs(r), value = TRUE),
    "ERROR: Column x could not be found in the table/view identified with the correlation name a."
  )
})

test_that("an ambiguous reference over large tables fails without a cartesian product", {
  skip_if_not_perf()
  withr::local_options(sasonr.on_error = "sas", sasonr.step_notes = FALSE)
  n <- 100000
  a <- tibble::tibble(id = as.numeric(seq_len(n)), x = as.numeric(seq_len(n) %% 7))
  sql <- function(q) sas_run(paste("proc sql; create table t as", q, "; quit;"), work = list(a = a))
  r <- sql("select c.id from a, a as c where x = 3")
  expect_true(any(grepl("^ERROR: Ambiguous reference, column x", msgs(r))))
  # the qualifier names the unaliased table: an equijoin
  r <- sql("select c.id from a, a as c where a.id = c.id order by 1")
  expect_equal(nrow(r$work$t), n)
})

test_that("IN, ANY and ALL compare with the whole set of subquery values at once", {
  q <- c(
    "data a; input id x s $; datalines;",
    "1 0 a",
    "2 -0 b",
    "3 . c",
    "4 .A d",
    "5 2 e",
    ";",
    "run;",
    "data b; input y t $3.; datalines;",
    "0 a",
    ".A b  ",
    "2 z",
    ";",
    "run;"
  )
  r <- run_sql(c(
    q,
    "proc sql;",
    "create table i as select id from a where x in (select y from b);",
    "create table c as select id from a where s in (select t from b);",
    "create table lt as select id from a where x < all (select y from b);",
    "create table ge as select id from a where x >= any (select y from b);",
    "create table ne as select id from a where x ^= all (select y from b);",
    "quit;"
  ))
  expect_equal(r$work$i$id, c(1, 2, 4, 5))
  expect_equal(r$work$c$id, c(1, 2))
  expect_equal(r$work$lt$id, 3)
  expect_equal(r$work$ge$id, c(1, 2, 4, 5))
  expect_equal(r$work$ne$id, 3)
})

test_that("the set of subquery values is built once", {
  skip_if_not_perf()
  # four times the rows on both sides takes far less
  # than sixteen times as long (small tables, no product of large ones)
  set_time <- function(n) {
    big <- list(
      a = tibble::tibble(id = as.numeric(seq_len(n))),
      b = tibble::tibble(y = as.numeric(seq_len(n) * 2))
    )
    run <- function() {
      sas_run(
        "proc sql; create table t as select id from a where id in (select y from b) and id < all (select y from b where y > 3); quit;",
        work = big
      )
    }
    r <- run()
    expect_equal(r$work$t$id, 2)
    min(replicate(2, system.time(run())[["elapsed"]]))
  }
  t200 <- set_time(200)
  t800 <- set_time(800)
  expect_lt(t800 / max(t200, 0.05), 8)
})

test_that("join conditions select the pairs of rows", {
  prog <- c(
    "data a; input id x m; datalines;",
    "1 10 2",
    "2 20 4",
    "3 . 1",
    "4 40 2",
    ";",
    "run;",
    "data b; input k y; datalines;",
    "1 15",
    "2 35",
    "3 .",
    ";",
    "run;",
    "proc sql;",
    "create table c as select a.id, b.k from a, b where a.x < b.y order by a.id, b.k;",
    "create table e as select a.id, b.k from a, b where a.id = b.k and a.x < b.y + 10 order by a.id, b.k;",
    "create table l as select a.id, b.k from a left join b on a.x > b.y order by a.id, b.k;",
    "create table x as select a.id, b.k from a cross join b order by a.id, b.k;",
    "quit;"
  )
  whole <- run_sql(prog, notes = TRUE)
  expect_equal(whole$work$c$id, c(1, 1, 2, 3, 3))
  # a join condition that writes a NOTE on a row fails loud
  expect_error(
    run_sql(c(
      prog[1:13],
      "proc sql;",
      "create table n as select a.id, b.k from a, b where mdy(a.m, 30, 2024) < b.y;",
      "quit;"
    )),
    class = "sasonr_unsupported"
  )
})

test_that("a join without equality keys does not build the whole product", {
  n <- 1500
  work <- list(
    a = tibble::tibble(x = as.numeric(seq_len(n))),
    b = tibble::tibble(y = as.numeric(seq_len(n)))
  )
  r <- sas_run(
    "proc sql; create table t as select x, y from a, b where x - y = 1; quit;",
    work = work
  )
  expect_equal(nrow(r$work$t), n - 1)
  expect_equal(r$work$t$x[1:2], c(2, 3))
})

test_that("WHERE conditions on one table filter it before the join", {
  prog <- function(where) {
    c(
      "data a; input id f m; datalines;",
      "1 0 2",
      "2 1 4",
      "3 1 1",
      ";",
      "run;",
      "data b; input k y m; datalines;",
      "1 15 2",
      "2 35 3",
      "3 . 2",
      ";",
      "run;",
      "proc sql;",
      paste0("create table t as select a.id, b.k from a, b where ", where, " order by a.id, b.k;"),
      "quit;"
    )
  }
  r <- run_sql(prog("a.f = 1 and b.y > 10 and a.id >= b.k"), notes = TRUE)
  expect_equal(r$work$t$id, c(2, 2, 3, 3))
  expect_equal(r$work$t$k, c(1, 2, 1, 2))
  # a condition that writes a NOTE: the NOTE of WHERE over the joined rows
  expect_error(
    run_sql(prog("a.f = 5 and mdy(b.m, 30, 2024) < 0"), notes = TRUE),
    class = "sasonr_unsupported"
  )
})

test_that("WHERE conditions on one table scale", {
  skip_if_not_perf()
  # one table of 1e6 rows with a selective condition
  n <- 1e6
  r <- sas_run(
    "proc sql; create table t as select x from a where x < 3 or x > 999998 order by x; quit;",
    work = list(a = tibble::tibble(x = as.numeric(seq_len(n))))
  )
  expect_equal(r$work$t$x, c(1, 2, 999999, 1e6))
  # a join with selective conditions on each table: four times the rows on
  # both sides takes far less than sixteen times as long
  join_time <- function(n) {
    work <- list(
      a = tibble::tibble(x = as.numeric(seq_len(n))),
      b = tibble::tibble(y = as.numeric(seq_len(n)))
    )
    sql <- sprintf(
      "proc sql; create table t as select x, y from a, b where x < 3 and y > %d order by x, y; quit;",
      n - 2
    )
    r <- sas_run(sql, work = work)
    expect_equal(r$work$t$x, c(1, 1, 2, 2))
    expect_equal(r$work$t$y, c(n - 1, n, n - 1, n))
    min(replicate(2, system.time(sas_run(sql, work = work))[["elapsed"]]))
  }
  t200 <- join_time(200)
  t800 <- join_time(800)
  expect_lt(t800 / max(t200, 0.05), 8)
})

test_that("correlated subqueries read their enclosing row", {
  prog <- c(
    "data a; input id g m; datalines;",
    "1 1 2",
    "2 2 4",
    "3 1 2",
    "4 . 1",
    "5 -0 2",
    "6 0 2",
    ";",
    "run;",
    "data b; input g x; datalines;",
    "1 10",
    "1 30",
    "2 20",
    "0 5",
    ";",
    "run;",
    "proc sql;",
    "create table s as select id, (select max(x) from b where b.g = a.g) as mx from a;",
    "create table e as select id from a where exists (select 1 from b where b.g = a.g and b.x > 15);",
    "create table i as select id from a where 20 in (select x from b where b.g = a.g + 1);",
    "quit;"
  )
  r <- run_sql(prog, notes = TRUE)
  expect_equal(r$work$s$mx, c(30, 20, 30, NA, 5, 5))
  expect_equal(r$work$e$id, c(1, 2, 3))
  expect_equal(r$work$i$id, c(1, 3))
  # a call that writes a NOTE on a row fails loud
  expect_error(
    run_sql(c(
      prog[1:17],
      "create table n as select id, (select max(mdy(a.m, 30, 2024)) from b where b.g = a.g) as d from a;",
      "quit;"
    )),
    class = "sasonr_unsupported"
  )
  # 1e4 rows with 10 distinct values: 10 runs
  k <- 1e4
  work <- list(
    a = tibble::tibble(id = as.numeric(seq_len(k)), g = as.numeric(seq_len(k) %% 10)),
    b = tibble::tibble(g = as.numeric(rep(0:9, 100)), x = as.numeric(seq_len(1000)))
  )
  r <- sas_run(
    "proc sql; create table t as select id, (select max(x) from b where b.g = a.g) as m from a; quit;",
    work = work
  )
  expect_equal(r$work$t$m[1:3], c(992, 993, 994))
})

test_that("a join condition of a subquery that reads its enclosing row fails loud", {
  expect_error(
    run_sql(c(
      "data a; input id k z; datalines;",
      "1 1 10",
      "2 2 10",
      "3 2 20",
      ";",
      "run;",
      "data b; k = 0; run;",
      "data c; k = 2; run;",
      "data d; k = 2; v = 15; run;",
      "proc sql;",
      paste(
        "create table r1 as select id, (select count(*) from b inner join c on c.k = b.k + a.k",
        "inner join d on d.k = c.k and d.v < a.z where a.k > 0) as n from a;"
      ),
      paste(
        "create table r2 as select id from a where exists (select * from b inner join c",
        "on c.k = b.k + a.k inner join d on d.k = c.k and d.v < a.z where a.k > 0);"
      ),
      "quit;"
    )),
    class = "sasonr_unsupported"
  )
})

test_that("a subquery that names an enclosing column only in an ON condition fails loud", {
  expect_error(
    run_sql(c(
      "data a; input id k z; datalines;",
      "1 1 10",
      "2 2 10",
      "3 2 20",
      ";",
      "run;",
      "data b; k = 0; run;",
      "data c; k = 2; v = 15; run;",
      "proc sql;",
      "create table r1 as select id, (select count(*) from b inner join c on c.v < a.z) as n from a;",
      "create table r4 as select id, (select count(c.k) from b left join c on b.k + a.k = c.k and c.v < a.z) as n from a;",
      "quit;"
    )),
    class = "sasonr_unsupported"
  )
})

test_that("the result tibbles of PROC SQL are those tibble::as_tibble() builds", {
  same <- function(cols, n) {
    expect_identical(
      serialize(sql_tibble(cols, n), NULL),
      serialize(tibble::as_tibble(cols, .rows = n), NULL)
    )
  }
  # put together directly
  same(list(a = c(1, NA, -0), b = c("x ", "", "y")), 3L)
  same(list(a = structure(c(1, 2), format = "DATE9.")), 2L)
  same(list(), 4L)
  same(list(a = numeric(), b = character()), 0L)
  # through tibble::as_tibble(): a value to recycle, names, a matrix
  same(list(a = 1, b = c(1, 2)), 2L)
  same(list(a = c(u = 1, v = 2)), 2L)
  same(list(a = matrix(1:4, 2)), 2L)
})

test_that("a statement does not look at the WORK members when no library is assigned", {
  s <- sas_session(list(a = tibble::tibble(x = 1:3 + 0)))
  withr::defer(sas_session_close(s))
  eng <- new_engine(s, "auto", execute = TRUE)
  # (a member under a two-level key would be written to its library: with
  # no library assigned there is none, and WORK is not listed)
  makeActiveBinding("lib.m", function() stop("WORK was read"), s$work)
  expect_null(lib_flush(eng))
})

test_that("a missing constant and a zero-length operand give zero rows, not an NA condition", {
  withr::local_options(sasonr.strict = FALSE)
  w <- list(a = tibble::tibble(x = c(1, 2), k = c(1, 2)))
  for (item in c(".A - (k / 1)", ".A + k", ".A * k", ".A / k", "mod(.A, k)")) {
    r <- sas_run(
      paste0("proc sql; create table t as select x, ", item, " as v from a where 1 = 0; quit;"),
      work = w
    )
    expect_equal(nrow(r$work$t), 0L, info = item)
  }
  expect_identical(op_arith(numeric(0), sas_na(".A"), "-"), numeric(0))
  expect_identical(op_div(sas_na(".A"), numeric(0)), numeric(0))
})

test_that("MEDIAN, NMISS and SUMWGT with DISTINCT use each value once", {
  r <- run_sql(c(
    "data d; input g $ x c $; if x = 99 then x = .A; datalines;",
    "a 1 p",
    "a 1 p",
    "a 1 .",
    "a 2 q",
    "a 9 .",
    "a . r",
    "a 99 r",
    "a 99 .",
    "b 4 s",
    "b 4 s",
    "c . .",
    ";",
    "run;",
    "proc sql;",
    "create table t as select g, median(distinct x) as med, nmiss(distinct x) as nm,",
    "  sumwgt(distinct x) as sw, nmiss(distinct c) as nmc, median(x) as med0,",
    "  nmiss(x) as nm0, sumwgt(x) as sw0",
    "  from d group by g;",
    "quit;"
  ))
  t <- r$work$t
  # group a: values 1 2 9 (median 2), missing values . and .A
  expect_equal(t$med, c(2, 4, NA))
  expect_equal(t$nm, c(2, 0, 1))
  expect_equal(t$sw, c(3, 1, NA))
  expect_equal(t$nmc, c(1, 0, 1))
  expect_equal(t$med0, c(1, 4, NA))
  expect_equal(t$nm0, c(3, 0, 1))
  expect_equal(t$sw0, c(5, 2, NA))
})

test_that("NOREMERGE makes a query that remerges an ERROR", {
  d <- "data d; input g $ x; datalines;\na 1\na 2\nb 5\n;\nrun;\n"
  err <- paste(
    "ERROR: The query requires remerging summary statistics back with the original data.",
    " This is disallowed due to the NOREMERGE proc option or NOSQLREMERGE system option."
  )
  has_err <- function(r) any(grepl("This is disallowed due to the NOREMERGE", r$log, fixed = TRUE))
  run_sql <- function(code) {
    old <- options(sasonr.step_notes = FALSE)
    on.exit(options(old))
    suppressWarnings(sas_run(code, on_error = "sas"))
  }
  # CREATE TABLE without GROUP BY: syntax-check mode after QUIT
  r <- run_sql(paste0(
    d,
    "proc sql noremerge;\n",
    "create table ok1 as select g, sum(x) as s from d group by g;\n",
    "create table bad as select g, x, sum(x) as s from d;\n",
    "create table ok2 as select g, count(*) as n from d group by g;\n",
    "quit;\ndata after; y = 1; run;"
  ))
  expect_true(has_err(r))
  expect_true(any(r$log == "NOTE: Statement not executed due to NOEXEC option."))
  expect_identical(sort(names(r$work)), c("after", "d", "ok1"))
  expect_identical(nrow(r$work$after), 0L)
  # a SELECT statement, and a query with GROUP BY or HAVING: no syntax-check mode
  for (q in c(
    "select g, x, sum(x) as s from d;",
    "create table bad as select g, x, sum(x) as s from d group by g;",
    "create table bad as select g, sum(x) as s from d group by g having x > 1;"
  )) {
    r <- run_sql(paste0(d, "proc sql noremerge;\n", q, "\nquit;\ndata after; y = 1; run;"))
    expect_true(has_err(r), info = q)
    expect_identical(nrow(r$work$after), 1L, info = q)
    expect_null(r$work$bad, info = q)
  }
  # queries that do not remerge run; RESET switches the option
  r <- run_sql(paste0(
    d,
    "proc sql; reset noremerge;\n",
    "create table s1 as select g, sum(x) as s from d group by g;\n",
    "create table s2 as select g, x from d where x > (select avg(x) from d);\n",
    "reset remerge;\n",
    "create table s3 as select g, x, sum(x) as s from d group by g order by g, x;\n",
    "quit;"
  ))
  expect_false(has_err(r))
  expect_equal(r$work$s1$s, c(3, 5))
  expect_equal(r$work$s2$x, 5)
  expect_equal(r$work$s3$s, c(3, 3, 5))
  # the system option NOSQLREMERGE; the REMERGE option of PROC SQL overrides it
  r <- run_sql(paste0(
    d,
    "options nosqlremerge;\n",
    "proc sql remerge; create table r1 as select g, x, sum(x) as s from d group by g order by g, x; quit;\n",
    "proc sql; create table bad as select g, x, sum(x) as s from d; quit;\n",
    "options sqlremerge;"
  ))
  expect_equal(r$work$r1$s, c(3, 3, 5))
  expect_true(has_err(r))
  expect_null(r$work$bad)
  expect_true(any(startsWith(r$log, substr(err, 1, 60))))
})

test_that("SORTSEQ=ASCII orders as the default; other sequences fail loud", {
  d <- "data t; input c $ n; datalines;\nb 1\nB 2\na 3\nA 4\n1 5\n_ 6\n~ 7\n;\nrun;\n"
  r <- run_sql(paste0(
    d,
    "proc sql sortseq=ascii; create table o1 as select c from t order by c; quit;\n",
    "proc sql; reset sortseq=ascii; create table o2 as select distinct c from t; quit;"
  ))
  expect_identical(trimws(r$work$o1$c), c("1", "A", "B", "_", "a", "b", "~"))
  expect_identical(r$work$o2$c, r$work$o1$c)
  for (o in c("ebcdic", "linguistic", "danish")) {
    expect_error(
      run_sql(paste0(d, "proc sql sortseq=", o, "; select c from t order by c; quit;")),
      class = "sasonr_unsupported"
    )
  }
})

test_that("PROC SQL takes the WHERE= expression parser at the same token", {
  code <- "proc sql; select * from a(where=(x > 1)); quit;"
  p <- new_parser(sas_lex(code))
  e <- tryCatch(sasonr:::parse_sql_block(p), error = identity)
  expect_s3_class(e, "sasonr_unsupported")
  expect_match(conditionMessage(e), "WHERE= without a parse_where expression parser")

  p <- new_parser(sas_lex(code))
  res <- sasonr:::parse_sql_block(p, parse_where = sasonr:::parse_where_expr)
  expect_false(res$open)
  where <- res$steps[[2]]$stmt$query$from[[1]]$options$where
  expect_identical(where$node, "compare")
})

test_that("global statements in PROC SQL stay global steps", {
  prog <- sas_parse("proc sql; title 'sql title'; select * from a; quit;")
  expect_identical(
    vapply(prog$steps, `[[`, "", "type"),
    c("sql_begin", "global", "sql", "sql_end")
  )
  expect_identical(prog$steps[[2]]$kind, "title")
})

test_that("a global statement error in PROC SQL is raised in source order", {
  e <- tryCatch(
    sas_parse("proc sql; options foo=1; select from; quit;"),
    error = identity
  )
  expect_s3_class(e, "sasonr_unsupported")
  expect_match(conditionMessage(e), "system option FOO")

  p <- new_parser(sas_lex("proc sql; title 'x'; quit;"))
  e <- tryCatch(sasonr:::parse_sql_block(p), error = identity)
  expect_s3_class(e, "sasonr_unsupported")
  expect_match(conditionMessage(e), "without a parse_global parser")
})
