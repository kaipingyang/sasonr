# Code paths that grew quadratically with the size of a step at the 0.1.2
# complexity audit (deep arithmetic values, many output data sets, nested
# IF-THEN DO blocks): the same results as the forms they replaced, and
# (performance tier, SASONR_PERF_TESTS=true) linear time.

test_that("the constness of each operation is the same with the value's memo", {
  texts <- c(
    "((((a + 1) + 1) + 1) + 1)",
    "1 + 2 * (3 - -4) ** 2",
    "(1 + 2) * a - (3 / (4 + .))",
    "f(1 + 2, (a + 1) * 2) + (3 * 4)",
    "-(1 + 2) + (a <> 3) + (1 >< 2)"
  )
  for (tx in texts) {
    e <- sas_parse_expr(tx)
    ops <- list()
    walk_expr(e, function(x) {
      if (identical(x$node, "binary")) ops[[length(ops) + 1L]] <<- x
    })
    old <- .mvz_memo$m
    .mvz_memo$m <- NULL
    plain <- vapply(ops, mvz_const, NA)
    .mvz_memo$m <- mvz_const_memo(e)
    memo <- vapply(ops, mvz_const, NA)
    .mvz_memo$m <- old
    expect_identical(memo, plain, label = tx)
  }
  expect_null(.mvz_memo$m)
})

test_that("out_meta() keeps the order and the last entry of a repeated name", {
  info <- list(x = list(type = "num", len = 8L), c = list(type = "char", len = 3L))
  o <- function(name, vars) list(name = name, vars = vars, out_names = vars, options = list())
  an <- list(
    info = info,
    dsir = list(slots = list(outputs = list(o("b", "x"), o("a", c("x", "c")), o("b", "c")))),
    hash_outputs = list()
  )
  m <- out_meta(an)
  expect_identical(names(m), c("b", "a"))
  expect_identical(m$b$vars, "c")
  expect_identical(m$a$vars, c("x", "c"))
  an$dsir$slots$outputs <- list()
  expect_identical(out_meta(an), list())
})

test_that("nested IF-THEN DO blocks and many OUTPUT data sets give their rows", {
  a <- data.frame(id = 1:6, x = c(5, 1, 9, 3, 7, 0))
  r <- sas_run(
    paste(
      "data b; set a;",
      "if x > 0 then do; if x > 2 then do; if x > 4 then do; y = 1; end; end; end;",
      "run;",
      "data o1 o2 o3; set a;",
      "if mod(id, 3) = 0 then output o1;",
      "if mod(id, 3) = 1 then output o2;",
      "if mod(id, 3) = 2 then output o3;",
      "run;"
    ),
    work = list(a = a)
  )
  expect_identical(r$work$b$y, c(1, NA, 1, NA, 1, NA))
  expect_identical(r$work$o1$id, c(3, 6))
  expect_identical(r$work$o2$id, c(1, 4))
  expect_identical(r$work$o3$id, c(2, 5))
})

milestone_time <- function(prog, n, work = list()) {
  code <- prog(n)
  min(replicate(2, system.time(sas_translate(code, work = work))[["elapsed"]]))
}

test_that("a deeply nested arithmetic value translates in linear time", {
  skip_if_not_perf()
  prog <- function(n) {
    e <- "a"
    for (i in seq_len(n)) {
      e <- paste0("(", e, " + 1)")
    }
    paste0("data a; a = 1; x = ", e, "; run;")
  }
  milestone_time(prog, 20)
  expect_lt(milestone_time(prog, 400) / max(milestone_time(prog, 100), 0.02), 8)
})

test_that("OUTPUT statements to many data sets translate in linear time", {
  skip_if_not_perf()
  a <- data.frame(id = 1:20, x = 1)
  prog <- function(n) {
    nm <- paste0("o", seq_len(n))
    paste(
      c(
        paste0("data ", paste(nm, collapse = " "), ";"),
        "  set a;",
        sprintf("  if mod(id, %d) = %d then output %s;", n, seq_len(n) - 1L, nm),
        "run;"
      ),
      collapse = "\n"
    )
  }
  milestone_time(prog, 20, list(a = a))
  expect_lt(
    milestone_time(prog, 400, list(a = a)) / max(milestone_time(prog, 100, list(a = a)), 0.02),
    8
  )
})

test_that("nested IF-THEN DO blocks translate in about linear time", {
  skip_if_not_perf()
  a <- data.frame(id = 1:20, x = 1)
  prog <- function(n) {
    paste(
      c(
        "data b;",
        "  set a;",
        sprintf("  if x > %d then do;", seq_len(n) - 1L),
        "  y = 1;",
        rep("  end;", n),
        "run;"
      ),
      collapse = "\n"
    )
  }
  milestone_time(prog, 20, list(a = a))
  expect_lt(
    milestone_time(prog, 400, list(a = a)) / max(milestone_time(prog, 100, list(a = a)), 0.02),
    10
  )
})
