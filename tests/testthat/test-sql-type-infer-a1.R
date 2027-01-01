test_that("PROC SQL infers column types and lengths from the lowered AST", {
  d <- data.frame(a = c(1, 2), b = c("x", "y"), stringsAsFactors = FALSE)
  r <- sas_run(
    paste0(
      "proc sql; create table o as select ",
      "upcase(b) as u, b || 'ab' as cc, ",
      "case when a > 1 then 'xy' else 'z' end as cs, ",
      "trim(b) as tr, put(a, 8.2) as p, a + 1 as s from d; quit;"
    ),
    work = list(d = d)
  )
  expect_identical(r$status, "ok")
  m <- r$meta$o
  types <- stats::setNames(m@types, m@names)
  lens <- stats::setNames(m@lengths, m@names)
  expect_identical(types[["u"]], "char")
  expect_equal(lens[["u"]], 1L)
  expect_equal(lens[["cc"]], 3L)
  expect_equal(lens[["cs"]], 2L)
  expect_equal(lens[["tr"]], 1L)
  expect_equal(lens[["p"]], 8L)
  expect_identical(types[["s"]], "num")
})

test_that("PROC SQL type inference keeps its type ERROR classes and messages", {
  d <- data.frame(a = 1, b = "x", stringsAsFactors = FALSE)
  expect_error(
    sas_run("proc sql; create table o as select b || a as z from d; quit;", work = list(d = d)),
    "requires character operands",
    class = "sasonr_syntax_error"
  )
  expect_error(
    sas_run("proc sql; create table o as select a = 'x' as z from d; quit;", work = list(d = d)),
    "components that are of different data types",
    class = "sasonr_syntax_error"
  )
  expect_error(
    sas_run("proc sql; create table o as select b < 1 as z from d; quit;", work = list(d = d)),
    "comparison between character and numeric values",
    class = "sasonr_unsupported"
  )
  expect_error(
    sas_run("proc sql; create table o as select b + 1 as z from d; quit;", work = list(d = d)),
    "automatic character-to-numeric conversion",
    class = "sasonr_unsupported"
  )
  expect_error(
    sas_run(
      "proc sql; create table o as select no_such_fn123(a) as z from d; quit;",
      work = list(d = d)
    ),
    "Function NO_SUCH_FN123 could not be located",
    class = "sasonr_syntax_error"
  )
})

test_that("PROC SQL AST pre-evaluation check descends into CASE and checks outer calls first", {
  rel <- list(
    data = data.frame(c1 = c(1, 2)),
    cols = list(list(id = "c1", name = "a", type = "num", len = 8L, disp = "a"))
  )
  eng <- new.env(parent = emptyenv())
  eng$s <- new.env(parent = emptyenv())
  eng$s$work <- new.env(parent = emptyenv())
  eng$s$sql <- new.env(parent = emptyenv())
  ctx <- sql_ctx(eng, rel)
  lower_one <- function(ex) {
    prog <- parse_program(paste0("proc sql; select ", ex, " from t; quit;"), resolved = TRUE)
    idx <- which(vapply(prog$steps, function(st) !is.null(st$stmt$query), logical(1)))[1]
    sql_lower(prog$steps[[idx]]$stmt$query$items[[1]]$expr, ctx)
  }
  # an error inside a CASE condition is checked when validate = TRUE
  low_case <- lower_one("case when no_such_fn123(a) > 0 then 1 else 2 end")
  expect_error(
    sql_lower_type(low_case, ctx, validate = TRUE),
    "Function NO_SUCH_FN123 could not be located",
    class = "sasonr_syntax_error"
  )
  # outer call gate runs before descending into argument expressions
  low_nest <- lower_one("outer_no_fn(inner_no_fn(a))")
  expect_error(
    sql_lower_type(low_nest, ctx, validate = TRUE),
    "Function OUTER_NO_FN could not be located",
    class = "sasonr_syntax_error"
  )
})
