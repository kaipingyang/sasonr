# PROC SQL computed WHERE conditions and SELECT items in DuckDB
# (R/sql_duck_expr.R) give the expected results byte for byte: data,
# attributes, row order, log, conditions (helper-sql-expected.R).

expr_run <- function(code, work) {
  withr::local_options(sasonr.step_notes = TRUE)
  r <- suppressWarnings(sas_run(code, work = work))
  r$translation <- NULL
  r
}

# the result and the expected one, compared as serialized bytes (-0, NaN
# payloads, encodings); an error by its class and message
expect_expr_paths <- function(code, work) {
  for (strict in c(TRUE, FALSE)) {
    withr::local_options(sasonr.strict = strict)
    cnd <- function(e) c(class(e)[1], conditionMessage(e))
    r0 <- tryCatch(
      sql_expected("sql-duck-expr", list(code, work, strict), function() expr_run(code, work)),
      error = cnd
    )
    r1 <- tryCatch(expr_run(code, work), error = cnd)
    expect_identical(serialize(unclass(r1), NULL), serialize(unclass(r0), NULL))
  }
}

expr_route <- function(sql, work) {
  s <- sas_session(work)
  withr::defer(sas_session_close(s))
  st <- sas_parse(paste0("proc sql; ", sql, "; quit;"))$steps[[2]]$stmt
  sql_duck_route(new_engine(s, "auto", execute = TRUE), st)
}

expr_table <- function(n, seed = 1) {
  set.seed(seed)
  nums <- c(
    0,
    sql_neg0,
    1,
    -1,
    2.5,
    1e3,
    NA,
    sas_missing(".A"),
    sas_missing(".Z"),
    sas_missing("._"),
    3
  )
  tibble::tibble(
    k = as.double(sample(1:6, n, TRUE)),
    x = sample(nums, n, TRUE),
    y = sample(c(sql_neg0, 0, 1, 2, NA), n, TRUE),
    c = sample(c("", " ", "a", "a ", "ab", "ab  ", "b", "A", "a b", "~"), n, TRUE),
    d = sample(c("u", "v ", "w"), n, TRUE)
  )
}

test_that("computed conditions and SELECT items are routed to DuckDB", {
  a <- list(a = expr_table(10))
  routed <- function(sql) !is.null(expr_route(sql, a))
  expect_true(routed("create table b as select x, x * 2 + y as z from a where x > 1"))
  expect_true(routed("create table b as select * from a where x * y > 1 or c in ('a', 'b')"))
  expect_true(routed(
    "create table b as select case when x > 1 then 'big' else 'small' end as s from a where y = 0"
  ))
  expect_true(routed(
    "create table b as select * from a where case c when 'a' then x else y end > 0"
  ))
  expect_true(routed(
    "create table b as select * from a where x between y and 3 and c is not missing"
  ))
  expect_true(routed(
    "create table b as select * from a where not (x is null) and x not in (1, .A)"
  ))
  expect_true(routed("create table b as select x + 1 as z from a where calculated z > 2"))
  expect_true(routed("create table b as select abs(x) as z, upcase(c) as u from a where x / y > 0"))
  expect_true(routed("create table b as select x ** 2 as p, c || d as cd from a where x > 1"))
  # covered: flat native functions, LIKE, CONTAINS, truncated comparisons, **,
  # hybrid non-SQL SELECT items with WHERE
  expect_true(routed("create table b as select put(x, 8.2) as p from a where x > 1"))
  expect_true(routed("create table b as select round(x, 1) as r from a where x > 1"))
  expect_true(routed("create table b as select * from a where abs(x) > 1"))
  expect_true(routed("create table b as select * from a where c like 'a%' or x > 1"))
  expect_true(routed("create table b as select * from a where c contains 'a' or x > 1"))
  expect_true(routed("create table b as select * from a where c eqt 'a' or x > 1"))
  expect_true(routed("create table b as select * from a where x ** 2 > 1"))
  # not covered: MONOTONIC, character condition, type mismatch, summary
  # functions, unresolved CALCULATED (a WHERE function without a DuckDB form
  # is evaluated in R, sql_duck_rcol())
  expect_false(routed("create table b as select monotonic() as m from a where x > 1"))
  expect_true(routed("create table b as select * from a where put(x, 8.2) = '1'"))
  expect_false(routed("create table b as select * from a where c"))
  expect_false(routed("create table b as select * from a where x > 'a' or y = 1"))
  expect_false(routed("create table b as select sum(x) as s from a where x > 1"))
  expect_false(routed("create table b as select * from a where calculated z > 2"))
})

test_that("computed conditions match the R path: special missings, -0, padded strings", {
  a <- list(a = expr_table(300))
  conds <- c(
    "x * 2 > y",
    "x + y = 1 or x - y ^= .",
    "-x < .A or x = ._",
    "x / 2 >= 0.5 and not (y = -0)",
    "x in (0, ., .Z, 2.5)",
    "x not in (1, ._) and c in ('a', 'ab', ' ')",
    "x between -1 and 3",
    "x not between 3 and ._",
    "c between 'a' and 'b '",
    "c is missing or x is not null",
    "d is not missing and (x > 1) + (y > 0) = 1",
    "case when x > 1 then y else x end > 0",
    "case when x > 1 then 'p' when c = 'a' then c else d end = 'a'",
    "case c when 'a' then x when 'b' then .A end < 1",
    "case when y = 0 then .B end = .B",
    "x > '01jan1960'd and x < '00:00:03't",
    "c = 'a  ' or c < ' a'",
    "(case when 'a ' is not missing then x else 2.5 end) is null and y < 7",
    "y"
  )
  stmts <- sprintf("create table t%d as select * from a where %s;", seq_along(conds), conds)
  expect_expr_paths(paste(c("proc sql;", stmts, "quit;"), collapse = "\n"), a)
})

test_that("computed SELECT items match the R path: types, lengths, attributes, NOTEs", {
  a <- list(a = expr_table(200, seed = 2))
  items <- c(
    "x * 2 + y as z",
    "case when x > 1 then 'big' when x = . then '' else 'small' end as s",
    "case c when 'a' then 1 else x end as v label='V' format=8.2",
    "x in (1, 2) as f, x between 0 and y as g",
    "c is missing as m",
    "upcase(c) as u, abs(x) as ab, coalesce(x, y) as co",
    "c || d as cd, x ** 2 as p",
    "x + 1 as z1, calculated z1 * 2 as z2",
    "mdy(y, 40, 2020) as bad"
  )
  stmts <- sprintf(
    "create table t%d as select k, %s from a where x ^= . or c = 'a';",
    seq_along(items),
    items
  )
  expect_expr_paths(paste(c("proc sql;", stmts, "quit;"), collapse = "\n"), a)
})

test_that("computed SELECT items take their values from the DuckDB query, with or without WHERE", {
  a <- list(a = expr_table(120, seed = 7))
  plan <- function(sql) expr_route(sql, a)
  p <- plan("create table b as select k, x * 2 + y as z, c is missing as m from a")
  expect_identical(p$kind, "where")
  expect_identical(vapply(p$proj, is.null, NA), c(TRUE, FALSE, FALSE))
  # (a statement without WHERE and without computed items stays on the R path)
  expect_null(plan("create table b as select k, x as y from a"))
  # (a flat native SAS function computes in DuckDB; an uncovered function like
  # PUT stays in R while covered items compute in DuckDB)
  p <- plan("create table b as select abs(x) as p, -y as ny from a")
  expect_identical(vapply(p$proj, is.null, NA), c(FALSE, FALSE))
  p2 <- plan("create table b as select put(x, 8.2) as p, -y as ny from a")
  expect_identical(vapply(p2$proj, is.null, NA), c(TRUE, FALSE))
  items <- c(
    "k, x * 2 + y as z",
    "case when x > 1 then 'big' when x = . then '' else 'small' end as s length=3",
    "case c when 'a' then .A when 'b' then ._ else x end as v format=8.2 label='V'",
    "x ** 2 as p, y ** k as q, k ** -1 as r, 2 ** y as s",
    "x + 1 as z1, calculated z1 * 2 as z2, x as w, calculated w - 1 as w1",
    "-x as nx, x in (1, ., .Z) as f, x between y and 3 as g",
    "k / y as d",
    "(-.) as mm"
  )
  stmts <- c(
    sprintf("create table t%d as select %s from a;", seq_along(items), items),
    sprintf("create table u%d as select %s from a where k > 6;", seq_along(items), items)
  )
  expect_expr_paths(paste(c("proc sql;", stmts, "quit;"), collapse = "\n"), a)
})

test_that("rows the R path decides (division by zero, overflow) give its result", {
  a <- list(a = tibble::tibble(x = c(1, 2, 0, NA, 1e308, 3), y = c(1, 0, 0, 1, 10, 3)))
  for (cond in c("x / y > 1", "x * y > 1", "x - y > 0 and x / y < 5", "y > 0 and x * y < 4")) {
    expect_expr_paths(
      sprintf("proc sql; create table b as select * from a where %s; quit;", cond),
      a
    )
  }
  # (no row the R path decides: the query decides)
  expect_expr_paths(
    "proc sql; create table b as select * from a where x / y > 1 and y > 5; quit;",
    a
  )
})

test_that("joins with computed conditions and items match the R path, unmatched rows included", {
  w <- list(
    a = expr_table(30, seed = 3),
    b = dplyr::distinct(expr_table(12, seed = 4), k, .keep_all = TRUE),
    c = dplyr::distinct(expr_table(8, seed = 5), c, .keep_all = TRUE)
  )
  stmts <- c(
    "create table j1 as select a.k, a.x * 2 as x2, b.c from a left join b on a.k = b.k where b.x * 2 > a.y or b.c is missing",
    "create table j2 as select a.k, case when b.d = 'u' then a.x else b.x end as v from a left join b on a.k = b.k where b.y is null or a.x in (1, .)",
    "create table j3 as select * from a join b on a.k = b.k where case when a.c = 'a' then b.x end > 0",
    "create table j4 as select a.k, b.x + c.x as s from a left join b on a.k = b.k left join c on a.c = c.c where c.x between -1 and b.x",
    "create table j5 as select a.k, a.x + b.x as s from a, b where a.k = b.k",
    "create table j6 as select a.k, b.y - a.y as s from a left join b on a.k = b.k"
  )
  expect_expr_paths(paste(c("proc sql;", paste0(stmts, ";"), "quit;"), collapse = "\n"), w)
  expect_false(is.null(expr_route(stmts[1], w)))
  expect_false(is.null(expr_route(stmts[4], w)))
  expect_false(is.null(expr_route(stmts[6], w)))
})

test_that("tables a computed statement creates are read by later statements as the R path reads them", {
  a <- list(a = expr_table(80, seed = 6))
  stmts <- c(
    "create table t1 as select * from a where x * 2 > y",
    "create table t2 as select * from t1 where x > 0",
    "create table t3 as select k, x + 1 as x from t2 where c ^= 'a'",
    "create table t4 as select * from t3 where x > 2",
    "create table t5 as select * from a where y / x > 0",
    "create table t6 as select * from t5 where y > 0"
  )
  expect_expr_paths(paste(c("proc sql;", paste0(stmts, ";"), "quit;"), collapse = "\n"), a)
})

test_that("the SQL of a computed condition is linear in its parts", {
  ref <- function(e) sql_duck_ref_num("c1", "m1")
  mk <- function(n) {
    txt <- paste(sprintf("x > %d", seq_len(n)), collapse = " or ")
    sas_parse(paste0("proc sql; create table b as select * from a where ", txt, "; quit;"))$steps[[
      2
    ]]$stmt$query$where
  }
  e1 <- mk(20)
  e2 <- mk(80)
  s1 <- sql_duck_where_expr(e1, ref, list())$sql
  s2 <- sql_duck_where_expr(e2, ref, list())$sql
  expect_lt(nchar(s2) / nchar(s1), 4 * 1.2)
  # (past the size limit: the R path)
  expect_null(sql_duck_where_expr(mk(400), ref, list()))
})

test_that("operand bounds drop the row check only where results stay finite and normal", {
  b <- sql_duck_bounds(c(0, sql_neg0, 2, -5, NA, sas_missing(".A"), 1e-3))
  expect_identical(unname(b), c(5, 1e-3, 1))
  expect_true(sql_duck_bd_ok(sql_duck_bd_op("*", b, b)))
  expect_true(sql_duck_bd_ok(sql_duck_bd_op("+", b, b)))
  # (a divisor of 0 is checked on its own: the bounds are those of the
  # divisors that are not 0)
  expect_true(sql_duck_bd_ok(sql_duck_bd_op("/", b, b)))
  expect_false(sql_duck_bd_ok(sql_duck_bd_op("/", b, sql_duck_bounds(c(0, 1e-305)))))
  big <- sql_duck_bounds(c(1e200, 1))
  expect_false(sql_duck_bd_ok(sql_duck_bd_op("*", big, big)))
  tiny <- sql_duck_bounds(c(1e-200, 1))
  expect_false(sql_duck_bd_ok(sql_duck_bd_op("*", tiny, tiny)))
  expect_false(sql_duck_bd_ok(sql_duck_bd_any))
  # the two paths on overflow and underflow rows
  w <- list(a = tibble::tibble(x = c(1e200, 1, 1e-200, 0, NA), y = c(1e200, 2, 1e-200, 1, 3)))
  for (cond in c("x * y > 1", "x * y >= 0", "x / y > 0", "x - y < 1")) {
    expect_expr_paths(
      sprintf("proc sql; create table b as select * from a where %s; quit;", cond),
      w
    )
  }
})

test_that("IS MISSING of a value never missing keeps the numbering of the items' query", {
  a <- list(
    a = tibble::tibble(
      k = c(1, 5, 5, 2),
      y = c(1e305, 2, 1e305, 3),
      x = c(1, 2, 3, 4)
    )
  )
  code <- paste(
    "proc sql;",
    "create table b as select k, x + 2 as z from a where (1 / y) is not missing and k = 5;",
    "quit;"
  )
  expect_expr_paths(code, a)
  r <- expr_run(code, a)
  expect_equal(nrow(r$work$b), 2L)
})

test_that("nested BETWEEN and ** stop at the size limit at once", {
  a <- list(a = tibble::tibble(k = c(1, 2, 3), x = c(1, 2, 3)))
  e <- "x"
  for (i in 1:12) {
    e <- paste0("(", e, " between ", i, " and x + 1)")
  }
  code <- paste0("proc sql; create table b as select k from a where ", e, "; quit;")
  t0 <- Sys.time()
  expect_expr_paths(code, a)
  expect_lt(as.numeric(Sys.time() - t0, units = "secs"), 15)
  p <- "x"
  for (i in 1:12) {
    p <- paste0("(", p, " ** 2)")
  }
  expect_expr_paths(
    paste0("proc sql; create table b as select k from a where ", p, " > 1; quit;"),
    a
  )
  t1 <- Sys.time()
  # (the part beyond the limit is evaluated in R, sql_duck_rcol())
  expect_true(
    length(expr_route(paste0("create table b as select k from a where ", e), a)$rcols) > 0L
  )
  # (writing the whole tree at depth 12 takes about 25 s; the margin leaves
  # room for a loaded machine)
  expect_lt(as.numeric(Sys.time() - t1, units = "secs"), 10)
})

test_that("an item with a missing value on a macro line fails loud on both paths", {
  a <- list(a = tibble::tibble(k = c(1, 2, 2), y = c(1, NA, 3)))
  code <- paste(
    "%let n = 2;",
    "proc sql;",
    "create table b as select y*&n as z from a where k=2;",
    "quit;"
  )
  expect_error(expr_run(code, a), class = "sasonr_unsupported")
})

test_that("||, LIKE, CONTAINS and truncated comparisons match the R path", {
  w <- sas_run(
    paste(
      "data a;",
      "  length s $6 t $4;",
      "  s = '  AbC '; t = 'xy  '; x = 12; output;",
      "  s = 'a%b_c';  t = '';     x = -0; output;",
      "  s = '';       t = '  ';   x = .;  output;",
      "  s = 'ABC';    t = 'AB  '; x = 5;  output;",
      "run;"
    )
  )$work
  qs <- c(
    "create table out as select s || t as v1, '' || 'x' as v2, (s || t) || 'z' as v3 from a;",
    "create table out as select s from a where s contains 'bC' or s contains ' ';",
    "create table out as select s from a where s like '%b%' and s not like '  %';",
    "create table out as select s from a where s like 'a/%b/_c' escape '/';",
    "create table out as select s from a where s eqt 'AB' or s eqt 'AB  ' or s eqt '';",
    "create table out as select s from a where s ltt 'B' and 'ABC' eqt 'AB  ';",
    "create table out as select x from a where +x > 0 and x ** 2 > 10;"
  )
  for (q in qs) {
    expect_expr_paths(paste("proc sql;", q, "quit;"), w)
    expect_false(is.null(expr_route(sub(";$", "", q), w)))
  }
})

test_that("flat native DuckDB SAS functions match the R path including edge rows", {
  w <- sas_run(
    paste(
      "data a;",
      "  length s $6 t $4;",
      "  x = 12; y = 3; z = -6; dt = 22000; dtm = 22000*86400 + 3661.5; s = '  AbC '; t = 'xy  '; output;",
      "  x = -0; y = 0; z = 2.5; dt = -0.5; dtm = -1; s = 'hello'; t = ''; output;",
      "  x = .; y = .A; z = .B; dt = .A; dtm = .; s = ''; t = '  '; output;",
      "  x = 1 - 1e-13; y = 4; z = -0.5; dt = -138061; dtm = 86400; s = 'ABC'; t = 'AB'; output;",
      "run;"
    )
  )$work
  qs <- c(
    "create table out as select abs(z) as a1, int(x) as i1, intz(z) as i2, floor(x) as f1, ceil(z) as c1 from a;",
    "create table out as select sqrt(y) as s1, log(y) as l1, log2(y) as l2, missing(x) as m1, missing(s) as m2 from a;",
    "create table out as select mod(z, y) as m1, divide(x, y) as d1 from a;",
    "create table out as select coalesce(x, y, z, 99) as c1, coalescec(t, s, 'Z') as c2, ifn(x, y, z, 42) as i1, ifc(x, s, t, 'M') as i2 from a;",
    "create table out as select min(x, y) as mn, max(x, y, z) as mx, sum(x, y) as sm, mean(x, y, z) as av, n(x, y) as n2, nmiss(x, y) as nm2 from a;",
    "create table out as select upcase(s) as u1, lowcase(s) as l1, strip(s) as st1, trim(t) || 'X' as tr1, trimn(t) || 'X' as tn1, left(s) as lf1 from a;",
    "create table out as select length(s) as ln1, lengthn(s) as ln2, index(s, 'b') as ix1, substr(s, 2, 2) as sb1, reverse(s) as rv1 from a;",
    "create table out as select cats(s, t) as c1, catt(s, t) as c2, catx('-', s, t) as c3, catx('', s, t) as c4 from a;",
    "create table out as select year(dt) as y1, month(dt) as m1, day(dt) as d1, weekday(dt) as w1, qtr(dt) as q1 from a;",
    "create table out as select mdy(1, 15, 2024) as d1, mdy(1, 1, 25) as d2, mdy(1, 1, 40) as d3, mdy(2, 30, 2024) as bad_d from a;",
    "create table out as select datepart(dtm) as dp, timepart(dtm) as tp, hour(dtm) as hr, minute(dtm) as mn, second(dtm) as sc from a;",
    "create table out as select hms(1, 2, 3) as h1, dhms(dt, 1, 2, 3) as dh1, band(15, 6) as b1, bor(8, 3) as b2, bxor(15, 6) as b3, blshift(1, 4) as b4 from a;",
    "create table out as select s, x from a where upcase(strip(s)) = 'ABC' or year(dt) = 2020;"
  )
  for (q in qs) {
    expect_expr_paths(paste("proc sql;", q, "quit;"), w)
  }
  # Assert that every function in sql_duck_flat_fns actually routes to DuckDB
  # as a computed projection item, while data/where-only functions stay in R.
  routed_items <- c(
    "abs(z)",
    "int(x)",
    "floor(x)",
    "ceil(z)",
    "missing(x)",
    "mod(z, y)",
    "coalesce(x, y)",
    "ifn(x, y, z)",
    "min(x, y)",
    "max(x, y)",
    "sum(x, y)",
    "mean(x, y)",
    "n(x, y)",
    "nmiss(x, y)",
    "upcase(s)",
    "lowcase(s)",
    "strip(s)",
    "trim(t)",
    "left(s)",
    "length(s)",
    "lengthn(s)",
    "index(s, 'b')",
    "substr(s, 2, 2)",
    "cats(s, t)",
    "catt(s, t)",
    "catx('-', s, t)",
    "coalescec(s, t)",
    "ifc(x, s, t)",
    "reverse(s)",
    "year(dt)",
    "month(dt)",
    "day(dt)",
    "weekday(dt)",
    "qtr(dt)",
    "mdy(1, 15, 2024)",
    "datepart(dtm)",
    "timepart(dtm)",
    "hms(1, 2, 3)",
    "dhms(dt, 1, 2, 3)",
    "band(15, 6)"
  )
  p_all <- expr_route(
    paste0(
      "create table out as select ",
      paste0(routed_items, " as v", seq_along(routed_items), collapse = ", "),
      " from a"
    ),
    w
  )
  expect_identical(p_all$kind, "where")
  expect_true(all(!vapply(p_all$proj, is.null, logical(1))))
  # data/where-only functions intentionally stay on the R path in PROC SQL
  for (r_only in c("sign(x)", "sqrt(y)", "log(y)", "hour(dtm)", "divide(x, y)", "bor(8, 3)")) {
    expect_null(expr_route(paste0("create table out as select ", r_only, " as v from a"), w))
  }
})

test_that("out-of-range arguments in native DuckDB functions match the R path without aborting", {
  w <- sas_run(
    paste(
      "data a;",
      "  length s $4;",
      "  s = 'abcd';",
      "  do z = 2000, 2147483648, -2147483649, 3e9, 1e10, 1e15, -1e15, 1e300, -1e300;",
      "    output;",
      "  end;",
      "run;"
    )
  )$work
  qs <- c(
    "create table out as select mdy(1, 1, z) as v from a;",
    "create table out as select mdy(z, 1, 2020) as v from a;",
    "create table out as select mdy(1, z, 2020) as v from a;",
    "create table out as select z from a where mdy(1, 1, z) > 0;",
    "create table out as select year(z) as y, month(z) as m, day(z) as d, qtr(z) as q from a;",
    "create table out as select weekday(z) as w from a;",
    "create table out as select datepart(z) as dp, timepart(z) as tp from a;",
    "create table out as select hms(z, 1, 1) as h, dhms(z, 1, 1, 1) as dh from a;",
    "create table out as select substr(s, z, 2) as sb1, substr(s, 1, z) as sb2 from a;",
    "create table out as select band(z, 3) as b1, mod(z, 3) as m1 from a;"
  )
  for (q in qs) {
    expect_expr_paths(paste("proc sql;", q, "quit;"), w)
  }
  # non-default session YEARCUTOFF keeps MDY on the R path
  s <- sas_session(w)
  withr::defer(sas_session_close(s))
  s$options$yearcutoff <- 1950L
  st <- sas_parse("proc sql; create table out as select mdy(1, 1, 25) as v from a; quit;")$steps[[
    2
  ]]$stmt
  expect_null(sql_duck_route(new_engine(s, "auto", execute = TRUE), st))
})

test_that("SELECT listing, INTO and hybrid non-SQL SELECT items route to DuckDB", {
  w <- sas_run(
    paste(
      "data a;",
      "  length s $8;",
      "  id = 1; x = 10.5; y = 2; s = 'a b-c'; output;",
      "  id = 2; x = -3.25; y = 0; s = 'x y-z'; output;",
      "  id = 3; x = .; y = 5; s = 'foo'; output;",
      "run;"
    )
  )$work
  progs <- c(
    "proc sql; select id, x * 2 + y as z, upcase(s) as u from a where y > 0; quit;",
    "proc sql noprint; select id, upcase(s) into :id1-:id3, :s1-:s3 from a where y > 0; quit; %put &id1 &s1 &id2 &s2;",
    "proc sql noprint; select s into :all separated by ',' from a where y > 0; quit; %put &all;",
    "proc sql; create table out as select id, put(x, 8.2) as px, x * 2 as x2, compress(s, ' -') as cs from a where y > 0; quit;"
  )
  for (p in progs) {
    expect_expr_paths(p, w)
  }
})

test_that("single-table ORDER BY without DISTINCT runs in DuckDB with SAS order semantics", {
  w <- sas_run(
    paste(
      "data a;",
      "  length c $5;",
      "  id = 3; x = -0;  c = 'b ';  y = 1; output;",
      "  id = 1; x = .;   c = 'a';   y = 2; output;",
      "  id = 2; x = .A;  c = 'b';   y = 3; output;",
      "  id = 2; x = ._;  c = 'a  '; y = 4; output;",
      "  id = 1; x = 0;   c = 'A';   y = 2; output;",
      "  id = 4; x = .Z;  c = '';    y = 5; output;",
      "  id = 5; x = 10;  c = 'ab';  y = 1; output;",
      "  id = 5; x = 10;  c = 'ab '; y = 1; output;",
      "run;"
    )
  )$work
  qs <- c(
    "create table o as select * from a order by x;",
    "create table o as select * from a order by x desc;",
    "create table o as select * from a order by c, x desc;",
    "create table o as select id, x * 2 as z from a order by 2 desc, 1;",
    "create table o as select id, x * 2 as z from a order by z, id desc;",
    "create table o as select c, y from a order by id;",
    "create table o as select * from a where id >= 2 order by c desc, x;",
    "create table o as select id, x from a where id = 5 order by id;",
    "create table o as select * from a order by upcase(c), x + y desc;"
  )
  for (q in qs) {
    expect_true(isTRUE(expr_route(sub(";$", "", q), w)$ordered), label = q)
    expect_expr_paths(paste("proc sql;", q, "quit;"), w)
  }
  expect_expr_paths(
    "proc sort data=a out=as; by id; run; proc sql; create table o as select * from as order by id; quit;",
    w
  )
})

test_that("single-table SELECT DISTINCT routes to DuckDB with exact -0, blank, and missing parity", {
  w <- list(
    a = tibble::tibble(
      x = c(sql_neg0, 0.0, NA, sas_missing(".A"), sas_missing("._"), NA, 1, 1, 2, sql_neg0),
      c = c("a ", "a", "b", "b ", "b", "b", "x", "x ", "y", "a"),
      k = c(10, 20, 30, 40, 50, 60, 70, 80, 90, 100)
    )
  )
  qs <- c(
    "create table o as select distinct x from a;",
    "create table o as select distinct c from a;",
    "create table o as select distinct x, c from a;",
    "create table o as select distinct x, c from a where k >= 20;",
    "create table o as select distinct x, c from a order by c;",
    "create table o as select distinct x, c from a order by c desc;",
    "create table o as select distinct x, c from a order by 2, 1 desc;",
    "create table o as select distinct x, upcase(c) as u from a;",
    "create table o as select distinct c from a order by k;",
    "select distinct x, c from a order by c;"
  )
  for (q in qs) {
    p <- expr_route(sub(";$", "", q), w)
    expect_true(isTRUE(p$distinct))
    expect_expr_paths(paste("proc sql;", q, "quit;"), w)
  }
})

test_that("FROM dataset options, INOBS and OUTOBS route to DuckDB and match the R path", {
  w <- sas_run(
    paste(
      "data a;",
      "  length c $4;",
      "  do i = 1 to 10;",
      "    x = i * 2; y = mod(i, 3); c = ifc(mod(i, 2) = 0, 'even', 'odd ');",
      "    output;",
      "  end;",
      "run;"
    )
  )$work
  progs <- c(
    "proc sql; create table o as select * from a(obs=3); quit;",
    "proc sql; create table o as select * from a(firstobs=3 obs=6); quit;",
    "proc sql; create table o as select * from a(keep=i x rename=(x=x2)) where x2 > 6; quit;",
    "proc sql; create table o as select * from a(drop=y) where i >= 5 order by x desc; quit;",
    "proc sql; create table o as select * from a(where=(x > 4)) where y > 0; quit;",
    "proc sql; create table o as select * from a(where=(x > 4) firstobs=2 obs=4); quit;",
    "proc sql; create table o as select * from a(where=(v > 4) keep=i x rename=(x=v)) where v < 16; quit;",
    "proc sql inobs=4; create table o as select * from a where x > 2; quit;",
    "proc sql outobs=3; create table o as select * from a where x > 2; quit;",
    "proc sql outobs=0; create table o as select * from a where x > 2; quit;",
    "proc sql outobs=20; create table o as select * from a where x > 2; quit;",
    "proc sql outobs=3; create table o as select distinct y from a; quit;",
    "proc sql outobs=3; create table o as select i, x from a order by x desc; quit;",
    "proc sql inobs=5 outobs=2; create table o as select * from a(where=(i >= 2)) where y > 0; quit;"
  )
  for (p in progs) {
    expect_expr_paths(p, w)
  }
  expect_true(isTRUE(
    expr_route("create table o as select * from a(where=(x > 4) obs=5)", w)$skip_ds_opts
  ))
  # OUTOBS= without ORDER BY relies on DuckDB's single-threaded connection and
  # preserve_insertion_order so LIMIT stops early without sorting all rows
  s_out <- sas_session(w)
  withr::defer(sas_session_close(s_out))
  eng_out <- new_engine(s_out, "auto", execute = TRUE)
  eng_out$sql_opts <- list(outobs = 3L)
  st_out <- sas_parse("proc sql; create table o as select * from a where x > 2; quit;")$steps[[
    2
  ]]$stmt
  p_out <- sql_duck_route(eng_out, st_out)
  expect_true(isTRUE(p_out$has_limit))
  expect_match(p_out$sql, "LIMIT 4$")
  con_out <- sql_duck(eng_out)
  expect_identical(
    as.integer(DBI::dbGetQuery(con_out, "SELECT current_setting('threads')")[[1]]),
    1L
  )
  expect_true(isTRUE(
    DBI::dbGetQuery(con_out, "SELECT current_setting('preserve_insertion_order')")[[1]]
  ))
  w_sp <- list(
    a = tibble::tibble(
      id = as.double(seq_len(1000L)),
      flag = as.double((seq_len(1000L) %% 17L) == 0L)
    )
  )
  expect_expr_paths(
    "proc sql outobs=15; create table o as select id from a where flag = 1; quit;",
    w_sp
  )
})
