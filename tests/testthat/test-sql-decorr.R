# Correlated subqueries evaluated once (sql_decorr_values()) give the values
# of the per-row runs (sql_corr_values()).

decorr_fuzz_tables <- function(seed) {
  set.seed(seed)
  num <- function(n) {
    pool <- c(1, 2, 3, 0, -0, NA, sas_missing("A"), sas_missing("_"), sas_missing("B"))
    sample(pool, n, replace = TRUE)
  }
  chr <- function(n) sample(c("x", "x  ", "y", "", " ", "z"), n, replace = TRUE)
  val <- function(n) {
    v <- sample(c(-1, 0, -0, 1, 2, 2.5, 4, NA, sas_missing("A"), sas_missing("_")), n, TRUE)
    v
  }
  na <- sample(c(0L, 0L, 1L, 5L, 12L, 30L), 1)
  nb <- sample(c(0L, 0L, 1L, 5L, 12L, 30L), 1)
  list(
    a = tibble::tibble(
      id = as.numeric(seq_len(na)),
      k = num(na),
      c = chr(na),
      d = val(na),
      v = val(na)
    ),
    b = tibble::tibble(k = num(nb), c = chr(nb), x = val(nb), y = val(nb))
  )
}

decorr_queries <- c(
  "select id from a where exists (select 1 from b where b.k = a.k)",
  "select id from a where not exists (select * from b where b.k = a.k and b.c = a.c)",
  "select id from a where exists (select x from b where b.k = a.k and b.x <= a.d)",
  "select id from a where exists (select 1 from b where b.k = a.k and b.x > a.d and b.x <= a.v)",
  "select id from a where exists (select 1 from b where a.d < b.x and b.y > 0 and a.k = b.k)",
  "select id from a where exists (select 1 from b where b.x >= a.d and b.x < a.v)",
  "select id from a where exists (select 1 from b where b.c = a.c and b.x = a.d)",
  "select id, a.v in (select x from b where b.k = a.k) as f from a",
  "select id from a where a.v not in (select x from b where b.k = a.k and b.y ne 1)",
  "select id from a where a.c not in (select c from b where b.k = a.k)",
  "select id from a where 2 in (select x from b where b.c = a.c)",
  paste(
    "select id, (select count(*) from b where b.k = a.k and b.c = a.c) as n,",
    "(select max(x) from b where b.k = a.k) as mx,",
    "(select min(x) from b where b.k = a.k and b.y > 0) as mn,",
    "(select count(y) from b where b.c = a.c) as ny,",
    "(select count(c) from b where b.k = a.k) as nc",
    "from a"
  ),
  "select id, (select sum(x) from b where b.k = a.k) as s, (select avg(y) from b where b.c = a.c) as m from a",
  "select id, (select x from b where b.k = a.k and b.c = a.c and b.y = 1) as x from a",
  "select id, (select c from b where b.k = a.k and b.y = 4) as c from a"
)

decorr_run <- function(query, work) {
  r <- tryCatch(
    suppressWarnings(sas_run(
      paste0("proc sql; create table t as ", query, "; quit;"),
      work = work
    )),
    sasonr_error = function(e) e
  )
  if (inherits(r, "sasonr_error")) {
    return(list(error = conditionMessage(r)))
  }
  log <- grep("time|Execution|memory", msgs(r), value = TRUE, invert = TRUE)
  list(t = r$work$t, log = log)
}

test_that("decorrelated subqueries give the values of the per-row runs (fuzzed tables)", {
  for (seed in 1:25) {
    work <- decorr_fuzz_tables(seed)
    for (query in decorr_queries) {
      new <- decorr_run(query, work)
      old <- local({
        local_mocked_bindings(sql_decorr_values = function(...) NULL)
        decorr_run(query, work)
      })
      expect_identical(new, old, info = paste(seed, query))
    }
  }
})

test_that("the shapes handled run no per-row subquery", {
  calls <- 0L
  local_mocked_bindings(sql_corr_values = function(...) {
    calls <<- calls + 1L
    stop("per-row runs")
  })
  work <- decorr_fuzz_tables(9)
  expect_gt(nrow(work$a), 0L)
  for (query in decorr_queries) {
    decorr_run(query, work)
  }
  expect_equal(calls, 0L)
})

test_that("other shapes keep the per-row runs", {
  work <- list(
    a = tibble::tibble(id = c(1, 2, 3), k = c(1, 2, 2), d = c(5, 6, 7)),
    b = tibble::tibble(k = c(1, 2, 2), x = c(4, 6, 8))
  )
  r <- decorr_run(
    "select id from a where exists (select 1 from b where b.k = a.k or b.x > a.d)",
    work
  )
  expect_equal(r$t$id, c(1, 2, 3))
  r <- decorr_run(
    "select id, (select max(x + a.d) from b where b.k = a.k) as m from a",
    work
  )
  expect_equal(r$t$m, c(9, 14, 15))
  r <- decorr_run(
    "select id from a where exists (select 1 from b where b.k = a.k and b.x between a.d and 7)",
    work
  )
  expect_equal(r$t$id, 2)
})

test_that("a scalar subquery of more than one row is an ERROR as per row", {
  work <- list(
    a = tibble::tibble(id = c(1, 2), k = c(1, 2)),
    b = tibble::tibble(k = c(1, 2, 2), x = c(4, 6, 8))
  )
  new <- decorr_run("select id, (select x from b where b.k = a.k) as x from a", work)
  expect_match(new$error, "more than one row")
  old <- local({
    local_mocked_bindings(sql_decorr_values = function(...) NULL)
    decorr_run("select id, (select x from b where b.k = a.k) as x from a", work)
  })
  expect_identical(new, old)
})

test_that("a decorrelated EXISTS takes time linear in the rows", {
  make <- function(k) {
    list(
      a = tibble::tibble(u = as.numeric(rep(seq_len(k / 4), 4)), d = as.numeric(seq_len(k))),
      b = tibble::tibble(u = as.numeric(rep(seq_len(k / 4), 4)), d = as.numeric(rev(seq_len(k))))
    )
  }
  q <- "select u, d from a where exists (select 1 from b where b.u = a.u and b.d <= a.d)"
  time <- function(k) {
    w <- make(k)
    system.time(decorr_run(q, w))[["elapsed"]]
  }
  time(400)
  t1 <- time(2000)
  t2 <- time(8000)
  expect_lt(t2 / max(t1, 0.05), 8)
})
