# The language pieces the core parsers take from sasonr.lang: the operator
# table, SAS constants and the format argument of PUT / INPUT.

from_lang <- function(f) environmentName(environment(f)) == "sasonr.lang"

test_that("the operator table comes from sasonr.lang with the core's binding powers", {
  for (f in list(sas_infix, sas_op_check, sas_op_after, sas_prefix_op, sas_op_compare)) {
    expect_true(from_lang(f))
  }
  bp <- function(name, ctx) sas_infix("binary", name, name, ctx)$bp
  expect_identical(
    vapply(c("or", "and", "cmp", "in", "||", "+", "*", "**"), bp, integer(1), ctx = "data"),
    c(or = 10L, and = 20L, cmp = 40L, "in" = 50L, "||" = 60L, "+" = 70L, "*" = 80L, "**" = 90L)
  )
  expect_identical(bp("**", "where"), 100L)
  expect_identical(bp("in", "sql"), 40L)
  expect_null(sas_infix("binary", "max", "max", "sql"))
  expect_identical(sas_prefix_op("neg", "where", 1L, NULL)$bp, 110L)
  expect_identical(expr_to_sexpr(sas_parse_expr("a < b < c")), "(chain < < a b c)")
})
