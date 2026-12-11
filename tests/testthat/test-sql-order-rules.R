# PROC SQL row order rules: the order of rows of equal sort keys, merge and
# hash joins, nested loops, remerged groups, and summary functions of zero
# rows.  The expected rows are fixed.

sql_rows <- function(prog, ...) {
  r <- withr::with_options(list(sasonr.strict = TRUE), sas_run(prog, ...))
  r$work
}

test_that("rows of equal keys take the order of the sort", {
  expect_identical(sort_heap_perm_ranks(rep(1L, 10)), c(6L, 10L, 3L, 7L, 9L, 5L, 1L, 2L, 4L, 8L))
  # (keys in their stable order: no rows of equal keys, no change)
  expect_identical(sort_heap_perm(c(3L, 1L, 2L), data.frame(k = c(2, 3, 1))), c(3L, 1L, 2L))
  w <- sql_rows(
    "data t; do id = 1 to 12; k = mod(id - 1, 3) + 1; output; end; run;
     data one; input k tag $; datalines;
1 z1
2 z2
3 z3
;
     proc sort data=t out=pn noequals; by k; run;
     proc sql;
       create table o as select id, k from t order by k;
       create table g as select id, k, count(*) as c from t group by k;
       create table j as select t.id, t.k, u.tag from t left join one as u on t.k = u.k;
     quit;"
  )
  want <- c(10, 4, 7, 1, 5, 11, 2, 8, 3, 6, 12, 9)
  expect_identical(w$pn$id, want)
  expect_identical(w$o$id, want)
  expect_identical(w$g$id, want)
  expect_identical(w$j$id, want)
  # (EQUALS, the default: the input order within a BY group)
  w <- sql_rows(
    "data t; do id = 1 to 6; k = 1; output; end; run;
     proc sort data=t out=pe; by k; run;"
  )
  expect_identical(w$pe$id, as.double(1:6))
})

test_that("PROC SORT NOEQUALS of larger data and NODUPKEY fail loud", {
  expect_error(
    sql_rows(
      "data t; length pad $200; do id = 1 to 600; k = 1; output; end; run;
       proc sort data=t out=pn noequals; by k; run;"
    ),
    class = "sasonr_unsupported"
  )
  expect_error(
    sql_rows(
      "data t; do id = 1 to 6; k = 1; output; end; run;
       proc sort data=t out=pn noequals nodupkey; by k; run;"
    ),
    class = "sasonr_unsupported"
  )
})

q4_data <- "
data n1; input x t1 $; datalines;
4 a1
1 a2
7 a3
4 a4
. a5
9 a6
;
data n2; input y t2 $; datalines;
5 b1
4 b2
8 b3
2 b4
4 b5
. b6
;
data p; input k v $ idp; datalines;
2 a 1
1 b 2
2 a 3
3 c 4
1 b 5
2 b 6
4 d 7
;
data q; input k v $ idq; datalines;
1 b 1
2 a 2
2 b 3
1 b 4
5 e 5
2 a 6
;
run;
"

test_that("joins without equality keys loop over the smaller table, outer joins over the other one", {
  w <- sql_rows(paste0(
    q4_data,
    "proc sql _method;
       create table a01 as select n1.t1, n2.t2 from n1, n2 where n1.x < n2.y;
       create table a02 as select n1.t1, n2.t2 from n2, n1 where n1.x < n2.y;
       create table b01 as select n1.t1, n2.t2 from n1 left join n2 on n1.x > n2.y;
       create table b03 as select n1.t1, n2.t2 from n1 right join n2 on n1.x > n2.y;
     quit;"
  ))
  pairs <- function(d) paste(trimws(d[[1]]), trimws(d[[2]]), sep = "/")
  expect_identical(
    pairs(w$a01),
    c(
      "a1/b1",
      "a1/b3",
      "a2/b1",
      "a2/b2",
      "a2/b3",
      "a2/b4",
      "a2/b5",
      "a3/b3",
      "a4/b1",
      "a4/b3",
      "a5/b1",
      "a5/b2",
      "a5/b3",
      "a5/b4",
      "a5/b5"
    )
  )
  expect_identical(
    pairs(w$a02),
    c(
      "a1/b1",
      "a2/b1",
      "a4/b1",
      "a5/b1",
      "a2/b2",
      "a5/b2",
      "a1/b3",
      "a2/b3",
      "a3/b3",
      "a4/b3",
      "a5/b3",
      "a2/b4",
      "a5/b4",
      "a2/b5",
      "a5/b5"
    )
  )
  expect_identical(
    pairs(w$b01),
    c(
      "a3/b1",
      "a6/b1",
      "a3/b2",
      "a6/b2",
      "a6/b3",
      "a1/b4",
      "a3/b4",
      "a4/b4",
      "a6/b4",
      "a3/b5",
      "a6/b5",
      "a1/b6",
      "a2/b6",
      "a3/b6",
      "a4/b6",
      "a6/b6",
      "a5/"
    )
  )
  expect_identical(
    pairs(w$b03),
    c(
      "a1/b4",
      "a1/b6",
      "a2/b6",
      "a3/b1",
      "a3/b2",
      "a3/b4",
      "a3/b5",
      "a3/b6",
      "a4/b4",
      "a4/b6",
      "a6/b1",
      "a6/b2",
      "a6/b3",
      "a6/b4",
      "a6/b5",
      "a6/b6"
    )
  )
  # (a FULL JOIN without equality keys: not known)
  expect_error(
    sql_rows(paste0(
      q4_data,
      "proc sql; create table b04 as select n1.t1, n2.t2 from n1 full join n2 on n1.x > n2.y; quit;"
    )),
    class = "sasonr_unsupported"
  )
})

test_that("a join without equality keys of a table the query reads nothing from", {
  ab <- "data a; input id x; datalines;
1 10
2 20
3 30
4 40
;
data b; input id y; datalines;
2 200
3 300
5 500
;
run;
"
  # (no column read from one table: which loop is outer is not known)
  expect_error(
    sql_rows(paste0(ab, "proc sql; create table t as select a.x from a as x, b as a; quit;")),
    class = "sasonr_unsupported"
  )
  # (one row on one side: both loop orders give the same rows)
  w <- sql_rows(paste0(
    ab,
    "proc sql; create table t as select c.id, c.x from a, a as c where c.id = 2; quit;"
  ))
  expect_identical(w$t$x, rep(20, 4))
  # (as many rows of the same record length, no condition: the first table)
  w <- sql_rows(paste0(
    ab,
    "data c; set a; run; proc sql; create table t as select a.x, c.id from a, c; quit;"
  ))
  expect_identical(w$t$x, rep(c(10, 20, 30, 40), each = 4))
})

test_that("hash joins and merge joins with duplicate keys", {
  w <- sql_rows(paste0(
    q4_data,
    "proc sql;
       create table hr as select p.idp, q.idq from p, q where p.k = q.k and p.idp < q.idq;
       create table mr as select p.idp, q.idq from p left join q on p.k = q.k and p.idp < q.idq;
     quit;"
  ))
  expect_identical(w$hr$idp, c(1, 1, 1, 2, 3))
  expect_identical(w$hr$idq, c(2, 6, 3, 4, 6))
  expect_identical(w$mr$idp, c(2, 5, 1, 3, 1, 1, 6, 4, 7))
  expect_identical(w$mr$idq, c(4, NA, 6, 6, 3, 2, NA, NA, NA))
})

test_that("hash order: the first match first, the others in reverse order", {
  expect_identical(sql_hash_order(c(1L, 1L, 1L, 2L), c(1L, 2L, 3L, 4L)), c(1L, 3L, 2L, 4L))
  # (a condition besides the keys removed the first match: the order of the
  # others stays)
  expect_identical(sql_hash_order(c(1L, 1L), c(2L, 3L), c(1L, 1L, 1L), c(1L, 2L, 3L)), c(2L, 1L))
})

test_that("summary functions of zero rows", {
  w <- sql_rows(
    "data full; input g $ x y; datalines;
A 1 2
B 3 4
;
     data empty; set full(obs=0); run;
     proc sql;
       create table h08 as select median(x) as med, median(y) as medy from empty;
       create table z07 as select median(x) as med, count(*) as cnt, sum(x) as s from empty;
       create table z08 as select g, median(x) as med from empty group by g;
       create table z09 as select g, x, median(x) as med from empty;
     quit;"
  )
  expect_identical(as.list(w$h08), list(med = 0, medy = 0))
  expect_identical(as.list(w$z07), list(med = 0, cnt = 0, s = NA_real_))
  expect_identical(nrow(w$z08), 0L)
  expect_identical(nrow(w$z09), 1L)
  expect_identical(w$z09$x, NA_real_)
  expect_identical(w$z09$med, 0)
})

test_that("a comma join reading no column of one table fails loud, a self-join with a key does not", {
  dat <- "data a; input id x; datalines;
1 10
2 20
3 30
4 40
;
     data b; input id y; datalines;
2 200
3 300
5 500
;"
  expect_error(
    sql_rows(paste(dat, "proc sql; create table t as select a.x from a as x, b as a; quit;")),
    class = "sasonr_unsupported"
  )
  w <- sql_rows(paste(
    dat,
    "proc sql; create table t as select c.id, c.x from a, a as c where c.id = 2; quit;"
  ))
  expect_identical(w$t$id, c(2, 2, 2, 2))
  expect_identical(w$t$x, c(20, 20, 20, 20))
})
