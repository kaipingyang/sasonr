# Single-table GROUP BY and exact summary functions in DuckDB (R/sql_duck_group.R)

group_run <- function(code, work, strict = TRUE) {
  withr::local_options(sasonr.strict = strict, sasonr.step_notes = TRUE)
  r <- suppressWarnings(sas_run(code, work = work))
  r$translation <- NULL
  r
}

expect_group_same <- function(code, work) {
  for (strict in c(TRUE, FALSE)) {
    r0 <- tryCatch(
      sql_expected("sql-duck-group", list(code, work, strict), function() {
        group_run(code, work, strict)
      }),
      error = conditionMessage
    )
    r1 <- tryCatch(group_run(code, work, strict), error = conditionMessage)
    expect_identical(serialize(r1, NULL), serialize(r0, NULL))
  }
}

group_route <- function(sql, work) {
  s <- sas_session(work)
  withr::defer(sas_session_close(s))
  st <- sas_parse(paste0("proc sql; ", sql, "; quit;"))$steps[[2]]$stmt
  sql_duck_route(new_engine(s, "auto", execute = TRUE), st)
}

test_that("single-table GROUP BY and exact summary functions route to DuckDB and match R", {
  w <- list(
    a = tibble::tibble(
      g = c(
        1,
        1,
        2,
        2,
        NA,
        sas_missing(".A"),
        sas_missing(".A"),
        sas_missing("._"),
        sql_neg0,
        0.0,
        2,
        1
      ),
      c = c("a", "a ", "b", "b ", "c", "d", "d ", "e", "z", "z ", "", "a"),
      x = c(10, 20, -5, NA, 7, sas_missing(".A"), 3, 4, sql_neg0, 0.0, 10, 10),
      s = c("foo", "bar ", "baz", "", "  ", "AB", "AA", "xy", "m", "M", "baz", "foo")
    )
  )
  routed <- c(
    "create table o as select g, count(*) as n, count(x) as nx, count(distinct x) as ndx, nmiss(x) as nm, min(x) as mn, max(x) as mx from a group by g",
    "create table o as select c, count(*) as n, count(s) as ns, count(distinct s) as nds, nmiss(s) as nms, min(s) as mns, max(s) as mxs from a group by c",
    "create table o as select g, c, count(*) as n, min(x) as mn from a where x > 0 group by g, c having count(*) >= 1 order by n desc, g",
    "create table o as select count(*) as n, count(distinct x) as ndx, min(x) as mn, max(s) as mxs from a",
    "create table o as select count(*) as n, count(distinct x) as ndx, min(x) as mn, max(s) as mxs from a where x > 999",
    "create table o as select g, count(*) as n from a where x > 999 group by g",
    "create table o as select upcase(c) as uc, count(*) as n, max(x) as mx from a where g is not missing group by uc",
    "create table o as select g, count(*) as n from a where x > 0 group by 1 having n >= 2",
    "select g, count(*) as n, min(x) as mn from a where g is not missing group by g having min(x) > 0"
  )
  for (q in routed) {
    p <- group_route(q, w)
    expect_identical(p$kind, "group")
    expect_group_same(paste0("proc sql; ", q, "; quit;"), w)
  }
  expect_group_same(
    "proc sql noprint; select count(distinct c) into :nc from a where g is not missing; quit; %put &nc;",
    w
  )
  # an unfiltered GROUP BY routes too; remerge and floating-point moment
  # summaries stay on the R path
  q <- "create table o as select g, count(*) as n, min(x) as mn from a group by g"
  expect_identical(group_route(q, w)$kind, "group")
  o <- group_run(paste0("proc sql; ", q, "; quit;"), w)$work$o
  # (groups ._ . .A 0 1 2)
  expect_identical(sas_miss_code(o$g[1:3]), c(0L, 1L, 2L))
  expect_identical(o$g[4:6], c(0, 1, 2))
  expect_identical(o$n, c(1, 1, 2, 2, 3, 3))
  expect_equal(o$mn, c(4, 7, 3, 0, 10, -5))
  expect_null(group_route("create table o as select g, x, max(x) as mx from a group by g", w))
  expect_null(group_route("create table o as select g, sum(x) as sx from a group by g", w))
  expect_group_same(
    "proc sql; create table o as select g, x, max(x) as mx from a group by g; quit;",
    w
  )
})

test_that("GROUP BY on an expression with CASE or non-key column remerges on the R path", {
  w <- list(
    d = tibble::tibble(v = c(5, 15, 25, 8, 30), k = c(1, 2, 3, 4, 5)),
    dm = tibble::tibble(
      usubjid = c("01-001", "01-002", "01-003", "01-004"),
      age = c(25, 45, 30, 70)
    )
  )
  q1 <- "create table g as select case when v > 10 then 'hi' else 'lo' end as b, count(*) as n from d group by (v > 10)"
  q2 <- "select case when age < 40 then 'YOUNG' else 'OLD' end as band, count(*) as n from dm group by (age < 40) order by band"
  q3 <- "create table g as select k, count(*) as n from d where k > 0 group by (v > 10)"
  q4 <- "create table g as select case when v > 10 then 'hi' else 'lo' end as b, count(distinct k) as nk from d where k > 0 group by (v > 10)"
  for (q in c(q1, q2, q3, q4)) {
    expect_null(group_route(q, w))
    expect_group_same(paste0("proc sql; ", q, "; quit;"), w)
  }
  r <- group_run(paste0("proc sql; ", q1, "; quit;"), w, strict = TRUE)
  expect_identical(nrow(r$work$g), 5L)
})

test_that("GROUP BY and whole-table summaries with FROM options or INOBS match R without WHERE", {
  w <- list(
    a = tibble::tibble(
      g = c(
        1,
        1,
        2,
        2,
        NA,
        sas_missing(".A"),
        sas_missing(".A"),
        sas_missing("._"),
        sql_neg0,
        0,
        2,
        1
      ),
      c = c("a", "a ", "b", "b ", "c", "d", "d ", "e", "z", "z ", "", "a"),
      x = c(10, 20, -5, NA, 7, sas_missing(".A"), 3, 4, sql_neg0, 0, 10, 10),
      s = c("foo", "bar ", "baz", "", " ", "AB", "AA", "xy", "m", "M", "baz", "foo")
    )
  )
  progs <- c(
    "proc sql; create table o as select g, count(*) as n, min(x) as mn from a(where=(x > 0)) group by g; quit;",
    "proc sql; create table o as select g, count(*) as n from a(firstobs=3 obs=9) group by g; quit;",
    "proc sql; create table o as select count(*) as n, min(s) as ms from a(where=(g ne 1)); quit;",
    "proc sql inobs=5; create table o as select g, count(*) as n from a group by g; quit;",
    "proc sql inobs=7; create table o as select g, count(*) as n from a(where=(x > 0) firstobs=2 obs=6) group by g; quit;"
  )
  for (p in progs) {
    expect_group_same(p, w)
  }
  expect_identical(
    group_route(
      "create table o as select g, count(*) as n from a(where=(x > 0)) group by g",
      w
    )$kind,
    "group"
  )
  expect_identical(
    group_route(
      "create table o as select count(*) as n, min(s) as ms from a(where=(g ne 1))",
      w
    )$kind,
    "group"
  )
})

test_that("HAVING and ORDER BY of a grouped query run in its DuckDB query", {
  w <- list(
    a = tibble::tibble(
      g = c(1, 1, 2, 2, NA, 3, 3, 3, sql_neg0),
      c = c("a", "b", "a", "c", "d", "", "x", "y", "q"),
      x = c(1, 2, 3, NA, 5, 6, 7, 8, 1)
    )
  )
  run <- function(q, having = FALSE, ordered = FALSE) {
    p <- group_route(q, w)
    expect_identical(p$kind, "group", label = q)
    expect_identical(isTRUE(p$having), having, label = q)
    expect_identical(isTRUE(p$ordered), ordered, label = q)
    as.list(group_run(paste0("proc sql; ", q, "; quit;"), w, strict = TRUE)$work$o)
  }
  o <- run("create table o as select g, count(*) as n from a group by g having count(*) >= 2", TRUE)
  expect_identical(o, list(g = c(1, 2, 3), n = c(2, 2, 3)))
  o <- run("create table o as select g, count(*) as n from a group by g having n >= 2", TRUE)
  expect_identical(o$g, c(1, 2, 3))
  o <- run(
    "create table o as select g, count(*) as n from a group by g having calculated n > 2",
    TRUE
  )
  expect_identical(o$g, 3)
  o <- run("create table o as select g, max(c) as mc from a group by g having max(c) > 'b'", TRUE)
  expect_identical(o$mc, c("d", "q", "c", "y"))
  o <- run(
    "create table o as select g, min(x) as mn from a group by g having mn > 1 or g is missing",
    TRUE
  )
  expect_identical(o$mn, c(5, 3, 6))
  o <- run("create table o as select g, count(*) as n from a group by g having g > 1", TRUE)
  expect_identical(o$g, c(2, 3))
  o <- run("create table o as select count(*) as n from a having n > 100", TRUE)
  expect_identical(o$n, numeric())
  o <- run("create table o as select count(*) as n from a where x > 100 having n = 0", TRUE)
  expect_identical(o$n, 0)
  o <- run(
    "create table o as select g, count(*) as n from a group by g order by 2, 1 desc",
    ordered = TRUE
  )
  expect_identical(o$n, c(1, 1, 2, 2, 3))
  expect_identical(o$g[3:5], c(2, 1, 3))
  expect_identical(sas_miss_code(o$g[1:2]), c(NA, 1L))
  o <- run("create table o as select g, max(c) as mc from a group by g order by mc", ordered = TRUE)
  expect_identical(o$mc, c("b", "c", "d", "q", "y"))
  # (groups of equal ORDER BY keys: their order is not known)
  expect_error(
    run(
      "create table o as select g, count(*) as n from a group by g having n >= 1 order by n",
      TRUE,
      TRUE
    ),
    class = "sasonr_unsupported"
  )
})

test_that("parts of the WHERE condition of a grouped query are evaluated in R", {
  w <- list(a = tibble::tibble(g = c(1, 1, 2, 2, 3), x = c(1, 22, NA, 4, 15)))
  q <- "create table o as select g, count(*) as n from a where put(x, 2.) ne '22' group by g"
  p <- group_route(q, w)
  expect_identical(p$kind, "group")
  expect_length(p$rcols, 1L)
  o <- group_run(paste0("proc sql; ", q, "; quit;"), w)$work$o
  expect_identical(as.list(o), list(g = c(1, 2, 3), n = c(1, 2, 1)))
})
