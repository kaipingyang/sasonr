# PROC SQL crossings R <-> DuckDB: columns copied unchanged are taken from the
# R member (sqt_gather_src()), values fetched without trailing blanks are kept
# (work_out_set()), CREATE TABLE AS returns its row count (sqt_materialise()).

xing_data <- paste0(
  "data a; length c $8 d $3; input id c $ d $ x y;\n",
  "if id = 2 then x = .a; if id = 4 then x = ._; if id = 5 then y = -0;\n",
  "datalines;\n",
  "1 ab x 3 1\n2 abcdefgh yy . 2\n3 a z 5 .\n4 b . 7 4\n5 ab q 1 5\n6 c w 9 6\n",
  ";\nrun;\n"
)

xing_progs <- c(
  plain = "create table t1 as select * from a;",
  where = "create table t1 as select id, c, x, y from a where id ne 3;",
  rename = "create table t1 as select c as c2, d, x as x2, id from a(rename=(y=yy) where=(id > 1));",
  order = "create table t1 as select * from a order by c desc, x;",
  distinct = "create table t1 as select distinct c, d from a;",
  firstobs = "create table t1 as select id, c from a(firstobs=2 obs=5);",
  length = "create table t1 as select c length=3, d length=10, x from a;",
  computed = "create table t1 as select c, trim(c) || 'z' as e, x * 2 as x2 from a;",
  chain = paste(
    "create table t1 as select *, x * 2 as x2 from a where id > 1;",
    "create table t2 as select c, d, x2, y from t1 where c ne 'b';",
    "create table t3 as select * from t2 order by d;"
  ),
  group = "create table t1 as select c, count(*) as n, max(x) as mx from a group by c;",
  view = "create view v as select c, x from a; create table t1 as select * from v;",
  setop = "create table t1 as select c from a union all select d as c from a;",
  join = "create table t1 as select a.c, b.x from a, a as b where a.id = b.id;",
  outobs = "reset outobs=3; create table t1 as select * from a;"
)

xing_run <- function(prog, gather) {
  withr::local_options(sasonr.sql_gather = gather)
  s <- sas_session()
  on.exit(s$close())
  r <- sas_run(paste0(xing_data, "proc sql;\n", prog, "\nquit;\n"), session = s)
  nms <- sort(ls(s$work))
  list(
    errors = r$errors,
    log = r$log,
    work = r$work,
    stored = mget(nms, envir = s$work),
    meta = s$meta[nms],
    stats = sql_crossing_stats(s)
  )
}

test_that("columns copied from R give the same tables, results and log", {
  for (p in names(xing_progs)) {
    on <- xing_run(xing_progs[[p]], TRUE)
    off <- xing_run(xing_progs[[p]], FALSE)
    expect_length(on$errors, 0)
    expect_identical(on$stored, off$stored, label = p)
    expect_identical(on$work, off$work, label = p)
    expect_identical(on$meta, off$meta, label = p)
    expect_identical(on$log, off$log, label = p)
    expect_equal(off$stats$gather_cells, 0, label = p)
  }
})

test_that("a one-table CREATE TABLE takes its copied columns from R", {
  on <- xing_run(xing_progs[["where"]], TRUE)
  # (id, c, x, y of 5 rows; only the row numbers are fetched)
  expect_equal(on$stats$gather_cells, 20)
  expect_true(on$stats$fetch_calls >= 1)
  expect_true(on$stats$reg_cells >= 1)
  g <- xing_run(xing_progs[["group"]], TRUE)
  expect_equal(g$stats$gather_cells, 0)
  j <- xing_run(xing_progs[["join"]], TRUE)
  expect_equal(j$stats$gather_cells, 0)
})

test_that("special missing values and -0 keep their stored values", {
  on <- xing_run(xing_progs[["plain"]], TRUE)
  x <- on$stored$t1$x
  expect_identical(x, on$stored$a$x)
  y <- on$stored$t1$y
  expect_identical(1 / y[5], -Inf)
})

test_that("a member PROC SQL created keeps its values without blanks", {
  s <- sas_session()
  on.exit(s$close())
  sas_run(
    paste0(xing_data, "proc sql; create table t1 as select c, d, x from a; quit;"),
    session = s
  )
  w <- s$work_out[["t1"]]
  expect_false(is.null(w))
  expect_identical(w$cols[[1]], chr_rtrim(s$work$t1$c))
  expect_identical(w$cols[[2]], chr_rtrim(s$work$t1$d))
  expect_null(w$cols[[3]])
  # (a value longer than the column is cut: not kept)
  sas_run("proc sql; create table t2 as select c length=2 from a; quit;", session = s)
  expect_null(s$work_out[["t2"]])
})

test_that("CREATE TABLE AS returns the number of rows it wrote", {
  con <- DBI::dbConnect(duckdb::duckdb())
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  n <- DBI::dbExecute(con, "CREATE TEMP TABLE t AS SELECT * FROM range(7) r(x) WHERE x <> 3")
  expect_identical(as.double(n), 6)
  n0 <- DBI::dbExecute(con, "CREATE TEMP TABLE t0 AS SELECT * FROM range(7) r(x) WHERE x > 9")
  expect_identical(as.double(n0), 0)
})
