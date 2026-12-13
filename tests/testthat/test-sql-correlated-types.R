# Correlated subqueries: the columns of the enclosing query keep their types.

corr_data <- paste0(
  "data a; input id $ v n; datalines;\nx 1 10\ny 1 30\nx 2 20\n;\n",
  "data b; input id $ v; datalines;\nx 1\ny 5\n;\n"
)

corr_run <- function(query, on_error = "abort") {
  sas_run(
    paste0(corr_data, "proc sql; create table c as ", query, " quit;\n"),
    on_error = on_error
  )
}

test_that("NOT EXISTS correlated by a character and a numeric column", {
  r <- corr_run(
    "select * from a as p where not exists (select * from b as q where q.id = p.id and q.v = p.v) order by id, v;"
  )
  expect_length(r$errors, 0)
  expect_equal(r$work$c$id, c("x", "y"))
  expect_equal(r$work$c$v, c(2, 1))
})

test_that("EXISTS with a numeric order comparison to the enclosing row", {
  r <- corr_run(
    "select * from a as p where exists (select * from b as q where q.id = p.id and q.v > p.v);"
  )
  expect_length(r$errors, 0)
  expect_equal(r$work$c$id, "y")
})

test_that("IN and scalar subqueries correlated by a numeric column", {
  r <- corr_run(
    "select * from a as p where p.v in (select q.v from b as q where q.id = p.id and q.v >= p.v);"
  )
  expect_length(r$errors, 0)
  expect_equal(r$work$c$n, 10)
  r <- corr_run(
    "select p.id, p.n, (select max(q.v) from b as q where q.id = p.id and q.v <= p.n) as mx from a as p order by id, n;"
  )
  expect_length(r$errors, 0)
  expect_equal(r$work$c$mx, c(1, 1, 5))
})

test_that("a character column equal to an outer numeric column is an ERROR", {
  r <- corr_run(
    "select * from a as p where exists (select * from b as q where q.id = p.v);",
    on_error = "sas"
  )
  expect_true(any(grepl(
    "ERROR: Expression using equals (=) has components that are of different data types.",
    r$log,
    fixed = TRUE
  )))
  expect_null(r$work$c)
})
