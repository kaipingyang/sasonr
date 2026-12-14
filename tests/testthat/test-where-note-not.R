test_that("WHERE note: NOT operands of AND / OR are parenthesised", {
  wt <- function(src) sasonr:::where_text(sas_parse_expr(src))
  expect_identical(wt("a > 0 and not missing(b)"), "(a>0) and (not MISSING(b))")
  expect_identical(wt("not missing(b) and a > 0"), "(not MISSING(b)) and (a>0)")
  expect_identical(wt("a > 0 or not missing(b)"), "(a>0) or (not MISSING(b))")
  expect_identical(wt("not missing(b)"), "not MISSING(b)")
  expect_identical(
    wt("not missing(a) and not missing(b)"),
    "(not MISSING(a)) and (not MISSING(b))"
  )
})

test_that("WHERE note: a chain of one operator is not nested", {
  wt <- function(src) sasonr:::where_text(sas_parse_expr(src))
  expect_identical(
    wt("not missing(b) and a > 0 and c > 0"),
    "(not MISSING(b)) and (a>0) and (c>0)"
  )
  expect_identical(
    wt("not missing(a) and nmiss(b, c) = 0 and c <= b"),
    "(not MISSING(a)) and (NMISS(b, c)=0) and (c<=b)"
  )
  expect_identical(
    wt("g = 'Y' and not missing(a) or c > 2"),
    "((g='Y') and (not MISSING(a))) or (c>2)"
  )
})

test_that("WHERE note: NOT of AND is moved inward", {
  wt <- function(src) sasonr:::where_text(sas_parse_expr(src))
  expect_identical(wt("not (a > 0 and b > 0)"), "(a<=0) or (b<=0)")
})
