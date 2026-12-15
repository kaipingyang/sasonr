# The order in which compilation adds the variables of an expression to the
# program data vector

an_order <- function(code) {
  sas_analyze(sas_parse(paste("data a;", code, "run;"))$steps[[1]])$order
}

test_that("the target of an assignment comes before the variables of its value", {
  expect_identical(an_order("y = x + 1;"), c("y", "x"))
  expect_identical(an_order("w = 2; y = x + w;"), c("w", "y", "x"))
  expect_identical(an_order("y = y + x;"), c("y", "x"))
  expect_identical(an_order("c = substr(d, 1, 2);"), c("c", "d"))
  expect_identical(an_order("do i = 1 to 2; y = x + i; end;"), c("i", "y", "x"))
  expect_identical(an_order("if x > 0 then y = z + 1;"), c("x", "y", "z"))
})

test_that("plain operands of an arithmetic or logical operator come right first", {
  expect_identical(an_order("y = b + a;"), c("y", "a", "b"))
  expect_identical(an_order("y = a + b + c;"), c("y", "b", "a", "c"))
  expect_identical(an_order("y = a + b * c;"), c("y", "c", "b", "a"))
  expect_identical(an_order("y = (a + b) * (c + d);"), c("y", "b", "a", "d", "c"))
  expect_identical(an_order("y = a or b and c;"), c("y", "c", "b", "a"))
  expect_identical(an_order("y = a || b;"), c("y", "b", "a"))
  expect_identical(an_order("y = a min b;"), c("y", "b", "a"))
  expect_identical(an_order("y = a + -b;"), c("y", "b", "a"))
  expect_identical(an_order("y = -a + b;"), c("y", "a", "b"))
})

test_that("plain operands of a comparison come left first", {
  expect_identical(an_order("y = a > b;"), c("y", "a", "b"))
  expect_identical(an_order("y = a > b + c;"), c("y", "c", "b", "a"))
  expect_identical(an_order("y = c + (a > b);"), c("y", "a", "b", "c"))
  expect_identical(an_order("if a > b and c < d then z = 1;"), c("a", "b", "c", "d", "z"))
  expect_identical(an_order("y = a > b > c;"), c("y", "a", "b", "c"))
})

test_that("function arguments and subscripts come from left to right", {
  expect_identical(an_order("y = max(p, q) + abs(r);"), c("y", "p", "q", "r"))
  expect_identical(an_order("y = sum(a, b + c);"), c("y", "a", "c", "b"))
  expect_identical(an_order("y = a + sum(b, c);"), c("y", "b", "c", "a"))
  expect_identical(
    an_order("array r{2} r1 r2; y = b + r{max(i, 1)};"),
    c("r1", "r2", "y", "i", "b")
  )
})

test_that("other expression contexts follow the same order", {
  expect_identical(an_order("if a + b > 0 then z = 1;"), c("b", "a", "z"))
  expect_identical(an_order("do while (a + b > 1); a = 1; end;"), c("b", "a"))
  expect_identical(an_order("select (a + b); when (1) z = 1; otherwise; end;"), c("b", "a", "z"))
  expect_identical(an_order("s + x; t + (u * 2);"), c("s", "x", "t", "u"))
})

test_that("the output data set has the variables in that order", {
  r <- sas_run("data a; w = 2; y = x + w; run;")
  expect_identical(names(r$work$a), c("w", "y", "x"))
})
