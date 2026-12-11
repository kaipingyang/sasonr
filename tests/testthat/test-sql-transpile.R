# PROC SQL as one DuckDB query (sql_to_duck()): shapes and linear cost.

sqt_data <- "data a; do i = 1 to 20; x = i; y = mod(i, 3); output; end; run;\n"

sqt_secs <- function(code) {
  gc()
  t0 <- proc.time()[["elapsed"]]
  r <- sas_run(code)
  expect_length(r$errors, 0)
  proc.time()[["elapsed"]] - t0
}

# The time of `make(big)` over that of `make(small)`, after a warm-up run:
# a cost linear in the size gives about big / small (4), a quadratic one 16.
sqt_ratio <- function(make, small, big) {
  sqt_secs(make(small))
  a <- min(sqt_secs(make(small)), sqt_secs(make(small)))
  b <- sqt_secs(make(big))
  b / max(a, 0.05)
}

test_that("a remerge, a left join and a union keep their rows", {
  r <- sas_run(paste0(
    "data a; input id x $ y; datalines;\n1 a 3\n2 b .\n3 a 5\n1 c 2\n;\nrun;\n",
    "proc sql;\n",
    "create table m as select x, y, sum(y) as s from a group by x;\n",
    "create table j as select a1.id, a2.x from a a1 left join a a2 on a1.id = a2.id order by 1;\n",
    "create table u as select x from a union select x from a;\n",
    "quit;\n"
  ))
  expect_length(r$errors, 0)
  expect_equal(r$work$m$s, c(8, 8, NA, 2))
  expect_equal(r$work$j$id, c(1, 1, 1, 1, 2, 3))
  expect_equal(trimws(r$work$u$x), c("a", "b", "c"))
})

test_that("statements, items, nesting, conjuncts, IN lists and columns cost linear time", {
  skip_on_cran()
  stm <- function(n) {
    paste0(
      sqt_data,
      "proc sql;\n",
      paste(
        sprintf(
          "create table t%d as select x, y from a where x > %d;",
          seq_len(n),
          seq_len(n) %% 10
        ),
        collapse = "\n"
      ),
      "\nquit;\n"
    )
  }
  items <- function(n) {
    paste0(
      sqt_data,
      "proc sql; create table b as select ",
      paste(sprintf("x + %d as v%d", seq_len(n), seq_len(n)), collapse = ", "),
      " from a; quit;\n"
    )
  }
  depth <- function(n) {
    e <- "x"
    for (i in seq_len(n)) {
      e <- sprintf("(%s + 1)", e)
    }
    paste0(sqt_data, "proc sql; create table b as select ", e, " as v from a; quit;\n")
  }
  conj <- function(n) {
    paste0(
      sqt_data,
      "proc sql; create table b as select x from a where ",
      paste(sprintf("x <> %d", 100 + seq_len(n)), collapse = " and "),
      "; quit;\n"
    )
  }
  inl <- function(n) {
    paste0(
      sqt_data,
      "proc sql; create table b as select x from a where x in (",
      paste(100 + seq_len(n), collapse = ", "),
      "); quit;\n"
    )
  }
  cols <- function(n) {
    paste0(
      "data w; ",
      paste(sprintf("v%d = %d;", seq_len(n), seq_len(n)), collapse = " "),
      " run;\nproc sql; create table b as select * from w where v1 = 1; quit;\n"
    )
  }
  # (quadratic work would give 16; a loaded machine stays well below 10)
  expect_lt(sqt_ratio(stm, 50, 200), 10)
  expect_lt(sqt_ratio(items, 50, 200), 10)
  expect_lt(sqt_ratio(depth, 10, 40), 10)
  expect_lt(sqt_ratio(conj, 50, 200), 10)
  expect_lt(sqt_ratio(inl, 1000, 4000), 10)
  expect_lt(sqt_ratio(cols, 200, 800), 10)
})
