# Correlated subqueries whose SELECT item may write a message on a row (an
# overflow of a product): the check runs where the enclosing columns are
# visible.

cchk_run <- function(b_rows, query) {
  sas_run(
    paste0(
      "data a; input id $ v n; datalines;\nx 1 10\ny 1 30\nz 3 30\n;\n",
      "data b; input id $ v; datalines;\n",
      b_rows,
      ";\nproc sql; create table c as ",
      query,
      " quit;\n"
    ),
    on_error = "abort"
  )
}

test_that("IN with a computed item of a correlated subquery", {
  r <- cchk_run(
    "x 1\ny 2\nz 3\n",
    "select * from a as p where p.n in (select q.v*10 from b q where q.id = p.id);"
  )
  expect_equal(r$work$c$id, c("x", "z"))
})

test_that("EXISTS and a scalar subquery with a computed item", {
  r <- cchk_run(
    "x 1\n",
    "select * from a as p where exists (select q.v*10 from b q where q.id = p.id);"
  )
  expect_equal(r$work$c$id, "x")
  r <- cchk_run(
    "x 1\n",
    "select p.id, (select q.v*10 from b q where q.id = p.id) as w from a as p;"
  )
  expect_equal(r$work$c$w, c(10, NA, NA))
})

test_that("a computed item reading the enclosing row", {
  r <- cchk_run(
    "x 1\ny 3\n",
    "select * from a as p where p.n in (select q.v*p.n from b q where q.id = p.id);"
  )
  expect_equal(r$work$c$id, "x")
})

test_that("an overflow on a row the subquery reads fails loud", {
  expect_error(
    cchk_run(
      "x 1e308\n",
      "select * from a as p where p.n in (select q.v*10 from b q where q.id = p.id);"
    ),
    class = "sasonr_unsupported"
  )
})

test_that("an overflow on a row no enclosing row reads is not checked", {
  r <- cchk_run(
    "x 1\nw 1e308\n",
    "select * from a as p where p.n in (select q.v*10 from b q where q.id = p.id);"
  )
  expect_equal(r$work$c$id, "x")
})

test_that("a check in a correlated subquery of a grouped query fails loud", {
  expect_error(
    cchk_run(
      "x 1\n",
      "select id, sum(n) as s from a as p group by id having sum(n) > (select sum(q.v)*10 from b q where q.id = p.id);"
    ),
    class = "sasonr_unsupported"
  )
})
