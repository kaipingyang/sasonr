# PROC SQL computed WHERE conditions and SELECT items in DuckDB
# (R/sql_duck_expr.R) give the results of the R path byte for byte: data,
# attributes, row order, log, conditions.

expr_run <- function(code, work, duck = TRUE) {
  withr::local_options(sasonr.sql_duck = duck, sasonr.step_notes = TRUE)
  r <- suppressWarnings(sas_run(code, work = work))
  r$translation <- NULL
  r
}

# the two paths, compared as serialized bytes (-0, NaN payloads, encodings);
# an error by its class and message
expect_expr_paths <- function(code, work) {
  run <- function(duck) {
    tryCatch(expr_run(code, work, duck), error = function(e) c(class(e)[1], conditionMessage(e)))
  }
  for (strict in c(TRUE, FALSE)) {
    withr::local_options(sasonr.strict = strict)
    expect_identical(serialize(unclass(run(TRUE)), NULL), serialize(unclass(run(FALSE)), NULL))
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
  nums <- c(0, -0, 1, -1, 2.5, 1e3, NA, sas_missing(".A"), sas_missing(".Z"), sas_missing("._"), 3)
  tibble::tibble(
    k = as.double(sample(1:6, n, TRUE)),
    x = sample(nums, n, TRUE),
    y = sample(c(-0, 0, 1, 2, NA), n, TRUE),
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
  # not covered: functions without a DuckDB macro, LIKE, CONTAINS, truncated
  # comparisons, MONOTONIC, || and ** in a condition, a character condition,
  # summary functions
  expect_false(routed("create table b as select put(x, 8.2) as p from a where x > 1"))
  expect_false(routed("create table b as select round(x, 1) as r from a where x > 1"))
  expect_false(routed("create table b as select * from a where abs(x) > 1"))
  expect_false(routed("create table b as select * from a where c like 'a%' or x > 1"))
  expect_false(routed("create table b as select * from a where c contains 'a' or x > 1"))
  expect_false(routed("create table b as select * from a where c eqt 'a' or x > 1"))
  expect_false(routed("create table b as select monotonic() as m from a where x > 1"))
  expect_false(routed("create table b as select * from a where c || d = 'au'"))
  expect_false(routed("create table b as select * from a where x ** 2 > 1"))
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
  # (a function call is evaluated in R (its DuckDB macro costs more than R
  # at these sizes); the other items in DuckDB)
  p <- plan("create table b as select abs(x) as p, -y as ny from a")
  expect_identical(vapply(p$proj, is.null, NA), c(TRUE, FALSE))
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
  b <- sql_duck_bounds(c(0, -0, 2, -5, NA, sas_missing(".A"), 1e-3))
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
  r <- expr_run(code, a, TRUE)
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
  expect_null(expr_route(paste0("create table b as select k from a where ", e), a))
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
  for (duck in c(TRUE, FALSE)) {
    expect_error(expr_run(code, a, duck), class = "sasonr_unsupported")
  }
})
