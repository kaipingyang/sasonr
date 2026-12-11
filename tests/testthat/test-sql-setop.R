# PROC SQL set operations (sql_setop(), sql_duck_setop.R): rows decided in
# DuckDB, columns from the shape (sql_setop_shape()).

setop_run <- function(sql, work) {
  sas_run(paste0("proc sql; ", sql, " quit;"), work = work)
}

setop_work <- function() {
  list(
    a = tibble::tibble(v = c(3, 1, 9, 5, 3, 2, 9, 1, 3, 5, 9, 9)),
    b = tibble::tibble(v = c(4, 1, 9, 1, 2, 9, 1, 3, 4, 1, 9)),
    p = tibble::tibble(v = c(3, 1, 2)),
    q = tibble::tibble(v = c(2, 4, 1)),
    t2 = tibble::tibble(v = c(2, 1, 2)),
    t3 = tibble::tibble(v = c(1, 2)),
    m1 = tibble::tibble(v = c(1, 1, 2), w = c(9, 3, 5)),
    m2 = tibble::tibble(v = c(1, 0), w = c(3, 7))
  )
}

test_that("UNION, EXCEPT and INTERSECT give sorted distinct rows; UNION ALL concatenates", {
  r <- setop_run(
    paste(
      "create table u as select v from p union select v from q;",
      "create table u2 as select v from q union select v from p;",
      "create table ua as select v from p union all select v from q;",
      "create table e as select v from p except select v from q;",
      "create table i as select v from p intersect select v from q;",
      "create table m as select v, w from m1 union select v, w from m2;"
    ),
    setop_work()
  )
  expect_identical(r$work$u$v, c(1, 2, 3, 4))
  expect_identical(r$work$u2$v, c(1, 2, 3, 4))
  expect_identical(r$work$ua$v, c(3, 1, 2, 2, 4, 1))
  expect_identical(r$work$e$v, 3)
  expect_identical(r$work$i$v, c(1, 2))
  expect_identical(r$work$m$v, c(0, 1, 1, 2))
  expect_identical(r$work$m$w, c(7, 3, 9, 5))
})

test_that("EXCEPT ALL keeps max(c1 - c2, 0) rows, INTERSECT ALL min(c1, c2), sorted", {
  r <- setop_run(
    paste(
      "create table ea as select v from a except all select v from b;",
      "create table ia as select v from a intersect all select v from b;",
      "create table ia2 as select v from t2 intersect all select v from t3;",
      "create table ea2 as select v from p except all select v from m2;"
    ),
    setop_work()
  )
  expect_identical(r$work$ea$v, c(3, 3, 5, 5, 9))
  expect_identical(r$work$ia$v, c(1, 1, 2, 3, 9, 9, 9))
  expect_identical(r$work$ia2$v, c(1, 2))
  expect_identical(r$work$ea2$v, c(2, 3))
})

test_that("INTERSECT binds tighter than UNION", {
  w <- list(
    a = tibble::tibble(v = c(1, 5)),
    b = tibble::tibble(v = c(2, 3)),
    c = tibble::tibble(v = c(3, 4))
  )
  r <- setop_run(
    "create table o as select v from a union select v from b intersect select v from c;",
    w
  )
  expect_identical(r$work$o$v, c(1, 3, 5))
})

test_that("special missing values are distinct values ordered before numbers", {
  x <- c(sas_missing("._"), -1.7e308 + 1e300, sas_missing(".A"), -1.7e308 + 3e300)
  x <- c(x, sas_missing(".B"), -1.7e308 + 4e300, NA, sas_missing(".A"))
  w <- list(
    a = tibble::tibble(x = x),
    b = tibble::tibble(x = c(sas_missing(".A"), -1.7e308 + 4e300))
  )
  r <- setop_run(
    paste(
      "create table u as select x from a union select x from b;",
      "create table e as select x from a except select x from b;",
      "create table i as select x from a intersect select x from b;"
    ),
    w
  )
  expect_identical(sas_miss_code(r$work$u$x), c(0L, 1L, 2L, 3L, NA, NA, NA))
  expect_identical(r$work$u$x[5:7], -1.7e308 + c(1e300, 3e300, 4e300))
  expect_identical(sas_miss_code(r$work$e$x), c(0L, 1L, 3L, NA, NA))
  expect_identical(sas_miss_code(r$work$i$x), c(2L, NA))
})

test_that("character values with control bytes sort as padded with blanks", {
  c1 <- c("a\002b", "a", "\001NA", " ", "a")
  c2 <- c("c", "b\002c", "x", "x", "b\002c")
  w <- list(
    a = tibble::tibble(c1 = c1, c2 = c2),
    b = tibble::tibble(c1 = c("a", " "), c2 = c("b\002c", "x"))
  )
  r <- setop_run(
    paste(
      "create table u as select c1, c2 from a union select c1, c2 from b;",
      "create table e as select c1, c2 from a except select c1, c2 from b;",
      "create table i as select c1, c2 from a intersect select c1, c2 from b;"
    ),
    w
  )
  expect_identical(trimws(r$work$u$c1, "right"), c("\001NA", "", "a\002b", "a"))
  expect_identical(trimws(r$work$u$c2, "right"), c("x", "x", "c", "b\002c"))
  expect_identical(trimws(r$work$e$c1, "right"), c("\001NA", "a\002b"))
  expect_identical(trimws(r$work$i$c1, "right"), c("", "a"))
})

test_that("the first of 0 and -0 is kept; EXCEPT ALL over a mix fails loud", {
  z <- 0 * -1
  w <- list(a = tibble::tibble(x = c(z, 0, z)), b = tibble::tibble(x = 0))
  r <- setop_run(
    paste(
      "create table u as select x from a union select x from a;",
      "create table e as select x from a except select x from b;",
      "create table i as select x from a intersect select x from b;"
    ),
    w
  )
  expect_identical(1 / r$work$u$x, -Inf)
  expect_identical(nrow(r$work$e), 0L)
  expect_identical(1 / r$work$i$x, -Inf)
  expect_error(
    sas_run(
      "proc sql; create table ea as select x from a except all select x from b; quit;",
      work = w,
      on_error = "abort"
    ),
    class = "sasonr_unsupported"
  )
})

test_that("CORR, OUTER UNION CORR and extended contributors take their columns from the shape", {
  w <- list(
    oa = tibble::tibble(id1 = c(1, 2), v = c(10, 20), w = c("a", "b")),
    ob = tibble::tibble(w = c("long1", "c"), id2 = c(3, 4)),
    oc = tibble::tibble(v = 30, id3 = 5),
    one = tibble::tibble(v = 9)
  )
  r <- setop_run(
    paste(
      "create table o4 as select * from oa outer union corr select * from ob",
      "outer union corr select * from oc;",
      "create table g as select w, v from oa union corr select v, id3 from oc;",
      "create table x as select v from one union select v, id1 from oa;"
    ),
    w
  )
  expect_identical(names(r$work$o4), c("id1", "v", "w", "id2", "id3"))
  expect_identical(r$work$o4$v, c(10, 20, NA, NA, 30))
  expect_identical(trimws(r$work$o4$w), c("a", "b", "long1", "c", ""))
  expect_identical(names(r$work$g), "v")
  expect_identical(r$work$g$v, c(10, 20, 30))
  expect_identical(names(r$work$x), c("v", "id1"))
  expect_identical(r$work$x$id1, c(NA, 1, 2))
  expect_true(any(grepl(
    "WARNING: A table has been extended with null columns",
    r$log,
    fixed = TRUE
  )))
})

test_that("contributors of another type are an ERROR", {
  w <- list(a = tibble::tibble(v = 1), b = tibble::tibble(c = "x"))
  expect_error(
    sas_run("proc sql; create table o as select v from a union select c from b; quit;", work = w),
    "Column 1 from the first contributor of UNION is not the same type as its counterpart from the second.",
    fixed = TRUE
  )
})

test_that("DISTINCT over a join keeps one row per set of equal rows, sorted", {
  w <- list(
    a = tibble::tibble(k = c(2, 1, 2, 1), x = c(5, 3, 5, 0 * -1)),
    b = tibble::tibble(k = c(1, 2, 2))
  )
  r <- setop_run(
    paste(
      "create table d as select distinct a.k, a.x from a, b where a.k = b.k;",
      "create table d2 as select distinct a.x from a, b where a.k = b.k order by a.x desc;"
    ),
    w
  )
  expect_identical(r$work$d$k, c(1, 1, 2))
  expect_identical(r$work$d$x, c(0, 3, 5))
  expect_identical(r$work$d2$x, c(5, 3, 0))
})
