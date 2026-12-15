# The compiled walk of the statement and expression annotation (src/analyze.cpp)

an_of <- function(code) sas_analyze(sas_parse(code)$steps[[1]])

test_that("variables are registered in the order of their first reference", {
  a <- an_of("data a; x = 1; if y > x then z = 'ab'; else w = y + 1; run;")
  expect_identical(a$order, c("x", "y", "z", "w"))
  expect_identical(a$info$z$type, "char")
  expect_identical(a$info$z$len, 2L)
  expect_identical(a$info$w$type, "num")
  expect_true(all(c("y", "x") %in% a$uses))
})

test_that("a numeric argument of a character function is converted", {
  a <- an_of("data a; x = 1; c = upcase(x); run;")
  v <- a$stmts[[2]]$value
  expect_identical(v$args[[1]]$name, "cvt_n2c")
  expect_true(isTRUE(v$args[[1]]$construct))
})

test_that("unchanged nodes come back as they were", {
  p <- sas_parse("data a; x = 1; y = round(x / 3, 0.01) + abs(x); run;")
  a <- sas_analyze(p$steps[[1]])
  v <- a$stmts[[2]]$value
  # (the marks of the arithmetic of an assignment, mv_zone.R, aside)
  v[c("mvz", "mvz_top", "mvz_left")] <- NULL
  expect_identical(v, p$steps[[1]]$stmts[[2]]$value)
})

test_that("DO OVER, DO loops and SELECT keep their blocks", {
  a <- an_of(paste(
    "data a; array v x1-x3; do over v; v = 1; end;",
    "do i = 1 to 3; s = i; end;",
    "select (i); when (1, 2) t = 1; otherwise t = 2; end; run;"
  ))
  do_over <- a$stmts[[2]]
  expect_identical(do_over$kind, "iter")
  expect_identical(do_over$var, "_i_")
  expect_null(do_over[["by"]])
  sel <- a$stmts[[4]]
  expect_length(sel$whens, 1L)
  expect_length(sel$whens[[1]]$values, 2L)
  expect_identical(a$loop_depth, 0L)
})

test_that("a character IF condition fails loud at its statement", {
  expect_error(
    an_of("data a; length c $1;\nif c then x = 1; run;"),
    "character value used as a condition",
    class = "sasonr_unsupported"
  )
})
