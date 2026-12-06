run_ob <- function(...) {
  old <- options(sasonr.step_notes = FALSE)
  on.exit(options(old))
  suppressWarnings(sas_run(paste(c(...), collapse = "\n")))
}

ob_data <- c(
  "data a50; do i = 1 to 50; k = mod(i * 7, 5); k2 = mod(i, 3); output; end; run;",
  "proc sort data = a50 out = p1; by k; run;",
  "proc sort data = a50 out = p2; by k k2; run;",
  "proc sort data = a50 out = pd; by descending k; run;"
)

test_that("ORDER BY of one table with different rows of equal keys fails loud", {
  for (q in c(
    "create table t as select * from a50 order by k;",
    "create table t as select * from a50 order by k desc;",
    "create table t as select i, k from a50 group by k;",
    "create table t as select * from p1 order by k, k2;",
    "create table t as select * from pd order by k;",
    "select i, k from a50 order by k;",
    "create table t as select i, k from a50 union all select i, k from a50 order by k;"
  )) {
    expect_error(run_ob(ob_data, "proc sql;", q, "quit;"), class = "sasonr_unsupported")
  }
})

test_that("ORDER BY keys that leave only equal rows, or a table sorted by them, run", {
  r <- run_ob(
    ob_data,
    "proc sql;",
    "create table u as select k from a50 order by k;",
    "create table v as select k, k2 from a50 order by k, k2;",
    "create table s1 as select * from p1 order by k;",
    "create table s2 as select * from p2 order by k;",
    "create table sd as select * from pd order by k desc;",
    "create table sw as select * from p1 where i > 10 order by k;",
    "quit;"
  )
  expect_identical(r$work$u$k, sort(r$work$a50$k))
  expect_identical(r$work$s1$i, r$work$p1$i)
  expect_identical(r$work$s2$i, r$work$p2$i)
  expect_identical(r$work$sd$i, r$work$pd$i)
  expect_identical(r$work$sw$i, r$work$p1$i[r$work$p1$i > 10])
})

test_that("DISTINCT with ORDER BY orders rows of equal keys by the selected columns", {
  r <- run_ob(
    ob_data,
    "proc sql;",
    "create table d as select distinct k2, k, i from a50 order by k;",
    "quit;"
  )
  expect_identical(r$work$d$i[1:6], c(15, 30, 45, 10, 25, 40))
  expect_identical(r$work$d$k2[1:6], c(0, 0, 0, 1, 1, 1))
})

test_that("without strict mode ORDER BY ties run with a warning", {
  withr::local_options(sasonr.strict = FALSE, sasonr.step_notes = FALSE)
  expect_warning(
    r <- sas_run(paste(
      c(ob_data, "proc sql; create table t as select * from a50 order by k; quit;"),
      collapse = "\n"
    )),
    "row order may differ",
    class = "sasonr_strict_warning"
  )
  expect_identical(r$work$t$k, sort(r$work$a50$k))
})
