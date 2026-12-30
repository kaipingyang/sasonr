# The language pieces the core parsers take from sasonr.lang: the operator
# table, SAS constants and the format argument of PUT / INPUT.

from_lang <- function(f) environmentName(environment(f)) == "sasonr.lang"

# a node without the class and source span the statement parser adds
bare <- function(e) {
  e <- unclass(e)
  e$span <- NULL
  e
}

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

test_that("SAS constants are read by sasonr.lang and valued by the core", {
  expect_true(from_lang(parse_sas_constant))
  # where = TRUE: the R parser (DATA step expressions go to the C++ parser first)
  px <- function(code) bare(sas_parse_expr(code, where = TRUE))
  expect_identical(
    px("1.5e3"),
    list(node = "num", value = 1500, text = "1.5e3", kind = "num", line = 1L, col = 1L)
  )
  expect_identical(
    px("'01jan1960'd"),
    list(node = "num", value = 0, text = "01jan1960", kind = "date", line = 1L, col = 1L)
  )
  expect_identical(px("'a'"), list(node = "str", value = "a", line = 1L, col = 1L))
  expect_identical(px("'41'x"), list(node = "str", value = "A", line = 1L))
  expect_identical(px(".b"), list(node = "missing", code = ".B", line = 1L, col = 1L))
  e <- px("x in (-1, .a, 'c')")
  expect_identical(
    lapply(e$items, bare),
    list(
      list(node = "num", value = -1, text = "-1", kind = "num", line = 1L),
      list(node = "missing", code = ".A", line = 1L),
      list(node = "str", value = "c", line = 1L)
    )
  )
  expect_error(px("x in ('41'x)"), "expected a IN list value", class = "sasonr_syntax_error")
})
