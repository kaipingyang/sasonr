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

# the ORDER BY output column `i`, as one string
ob_i <- function(...) paste(run_ob(...)$work$t$i, collapse = " ")

test_that("ORDER BY of one table with different rows of equal keys takes the order of the sort", {
  heap_k <- "10 40 50 35 30 5 25 20 45 15 28 33 3 48 13 23 38 18 43 8 31 26 46 11 21 41 36 6 1 16 14 29 24 49 44 19 39 9 4 34 7 27 12 47 22 42 37 2 17 32"
  want <- list(
    "create table t as select * from a50 order by k;" = heap_k,
    "create table t as select * from a50 order by k desc;" = "22 37 2 17 12 47 7 27 32 42 44 14 49 29 19 9 34 39 24 4 31 26 6 46 11 21 41 1 36 16 28 13 3 48 23 43 38 18 8 33 15 30 25 50 45 5 10 20 40 35",
    "create table t as select i, k from a50 group by k;" = heap_k,
    "create table t as select * from p1 order by k, k2;" = "45 30 15 40 10 25 20 35 5 50 18 3 48 33 13 43 28 23 8 38 36 21 6 46 31 16 1 41 26 11 39 24 9 4 49 34 19 44 29 14 42 27 12 37 22 7 47 32 17 2",
    "create table t as select * from pd order by k;" = "20 35 5 50 10 45 15 30 40 25 23 3 48 38 33 28 18 43 13 8 46 41 36 31 26 21 16 11 6 1 24 19 14 9 4 49 44 39 34 29 32 12 27 22 47 42 2 7 17 37"
  )
  for (q in names(want)) {
    expect_identical(ob_i(ob_data, "proc sql;", q, "quit;"), want[[q]], label = q)
  }
  expect_no_error(run_ob(ob_data, "proc sql; select i, k from a50 order by k; quit;"))
  # (the rows of a set operation sorted by ORDER BY: not known)
  expect_error(
    run_ob(
      ob_data,
      "proc sql;",
      "create table t as select i, k from a50 union all select i, k from a50 order by k;",
      "quit;"
    ),
    class = "sasonr_unsupported"
  )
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

test_that("without strict mode the ORDER BY of a set operation with ties runs with a warning", {
  withr::local_options(sasonr.strict = FALSE, sasonr.step_notes = FALSE)
  expect_warning(
    r <- sas_run(paste(
      c(
        ob_data,
        "proc sql; create table t as select i, k from a50 union all select i, k from a50 order by k; quit;"
      ),
      collapse = "\n"
    )),
    "row order may differ",
    class = "sasonr_strict_warning"
  )
  expect_identical(r$work$t$k, sort(rep(r$work$a50$k, 2)))
})

test_that("a sorted table changed since its sort, read with data set options or sorted with NODUPKEY is sorted again", {
  p1_k <- "15 5 40 25 35 45 30 50 10 20 23 18 13 3 48 43 38 8 33 28 46 41 36 31 26 21 16 11 6 1 4 49 39 44 34 29 24 19 14 9 47 42 37 32 27 22 17 12 7 2"
  p1_k1 <- "35 25 15 50 10 45 5 40 30 20 23 13 8 3 48 38 18 33 43 28 46 41 36 31 26 21 16 11 6 9 4 44 39 34 49 29 24 19 14 47 42 37 32 27 22 17 12 7 2"
  want <- list(
    "insert into p1 values(99, 1, 1); create table t as select * from p1 order by k;" = "40 45 25 15 50 10 35 30 5 20 18 13 3 99 23 48 43 38 8 33 28 46 41 36 31 26 21 16 11 6 1 4 49 44 39 34 29 24 19 14 9 47 42 37 32 27 22 17 12 7 2",
    "update p1 set k2 = 9 where i = 1; create table t as select * from p1 order by k;" = p1_k,
    "delete from p1 where i = 1; create table t as select * from p1 order by k;" = p1_k1,
    "create table t as select * from p1(where = (i > 1)) order by k;" = p1_k1,
    "create table t as select * from p1(keep = i k) order by k;" = p1_k,
    "create table t as select * from p1(firstobs = 2) order by k;" = "40 45 30 10 15 20 35 50 25 28 13 8 23 3 43 18 38 48 33 46 41 31 26 21 36 16 11 6 1 9 4 44 39 34 49 29 24 19 14 47 42 37 32 27 22 17 12 7 2",
    "create table t as select * from pn order by k;" = "10 5 15 8 13 3 6 11 1 14 4 9 2 7 12"
  )
  for (q in names(want)) {
    got <- ob_i(
      ob_data,
      "proc sort data = a50 out = pn nodupkey; by k k2; run;",
      "proc sql;",
      q,
      "quit;"
    )
    expect_identical(got, want[[q]], label = q)
  }
  expect_identical(
    ob_i(
      ob_data,
      "proc datasets library = work nolist; modify p1(label = 'x'); quit;",
      "proc sql; create table t as select * from p1 order by k; quit;"
    ),
    p1_k
  )
  # (DISTINCT with ORDER BY a column it does not select: not known)
  expect_error(
    run_ob(ob_data, "proc sql; create table t as select distinct i from a50 order by k; quit;"),
    class = "sasonr_unsupported"
  )
})

test_that("sort information of an R data frame does not keep the order of equal keys", {
  df <- tibble::tibble(i = c(1, 2, 3, 4), k = c(1, 1, 2, 2))
  attr(df, "sasonr.sortedby") <- list(vars = "k", descending = FALSE)
  expect_error(
    sas_run("proc sql; create table t as select * from df order by k; quit;", work = list(df = df)),
    class = "sasonr_unsupported"
  )
})
