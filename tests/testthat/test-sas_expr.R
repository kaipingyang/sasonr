# sas_expr() inside dplyr verbs and as the translator's form of a condition
# (spec 20 section 0).

sx_edge <- function() {
  tibble::tibble(
    x = c(0.5, NA, 2, 0.2, sas_missing(".A"), -3, 1, sas_missing("._"), 0, 65),
    y = c(1, 0.5, NA, 0.2, 5, -3, sas_missing(".B"), 2, -0, 1),
    s = c("F", "F ", "M", "", NA, "F", "M  ", "f", "F", "M"),
    g = rep(c(1, 2), each = 5)
  )
}

sx_script <- function(r) paste(as.character(sas_script(r, log = "none")), collapse = "\n")

test_that("in filter() sas_expr() keeps the rows of the SAS truth", {
  d <- sx_edge()
  got <- dplyr::filter(d, sas_expr("x < 1 and s = 'F'"))
  want <- d[sas_true(sas_and(sas_lt(d$x, 1), sas_eq(d$s, "F"))), ]
  expect_identical(got, want)
  # missing values (also special ones) compare below every number
  expect_identical(
    dplyr::filter(d, sas_expr("x < 1"))$x,
    d$x[sas_true(sas_lt(d$x, 1))]
  )
  # trailing blanks do not count, NA is blank
  expect_identical(dplyr::filter(d, sas_expr("s = 'F'"))$s, c("F", "F ", "F", "F"))
  expect_identical(nrow(dplyr::filter(d, sas_expr("s = ' '"))), 2L)
  expect_identical(nrow(dplyr::filter(d, sas_expr("x = .A"))), 1L)
  expect_identical(
    dplyr::filter(d, sas_expr("x > y or x in (2, 0)")),
    d[sas_true(sas_or(sas_gt(d$x, d$y), sas_in(d$x, c(2, 0)))), ]
  )
  # an existing object and names in any case
  e <- sas_expr("X ne 1")
  expect_identical(dplyr::filter(d, sas_expr(e)), d[sas_true(sas_ne(d$x, 1)), ])
})

test_that("in mutate() sas_expr() gives the SAS value, per group and per branch", {
  d <- sx_edge()
  got <- dplyr::mutate(d, f = sas_expr("x > y"), v = sas_expr("x + 1"))
  expect_identical(got$f, sas_gt(d$x, d$y))
  expect_identical(got$f, c(0, 0, 1, 0, 0, 0, 1, 0, 0, 1))
  expect_identical(got$v, sas_rt_arith(d$x, 1, "+"))
  grp <- dplyr::mutate(dplyr::group_by(d, g), f = sas_expr("x > y"), n = sum(sas_expr("x < 1")))
  expect_identical(grp$f, got$f)
  expect_identical(grp$n, rep(c(4, 3), each = 5))
  sm <- dplyr::summarise(dplyr::group_by(d, g), n = sum(sas_expr("s = 'F'")))
  expect_identical(sm$n, c(2, 2))
  # in a branch the rows of the branch; nested branches too
  br <- dplyr::mutate(
    d,
    k = sas_if_else(
      sas_expr("x > 0") ~ sas_if_else(sas_expr("s = 'M'") ~ "pm", .else = "p"),
      .else = "n"
    )
  )
  want <- ifelse(sas_true(sas_gt(d$x, 0)), ifelse(sas_true(sas_eq(d$s, "M")), "pm", "p"), "n")
  expect_identical(br$k, want)
  sel <- dplyr::mutate(
    d,
    k = sas_select(sas_expr("x = 2") ~ 1, sas_expr("y = .B") ~ 2, .otherwise = 0)
  )
  expect_identical(sel$k, c(0, 0, 1, 0, 0, 0, 2, 0, 0, 0))
})

test_that("the text is parsed once and its code made once per column types", {
  d <- sx_edge()
  text <- "x >= 0.2 and s ne 'M' or y = ."
  dplyr::filter(d, sas_expr(text))
  ent <- sx_entry(text)
  dplyr::filter(dplyr::group_by(d, g), sas_expr(text))
  dplyr::mutate(dplyr::group_by(d, g), f = sas_expr(text))
  expect_true(identical(ent, sx_entry(text)))
  expect_identical(ls(ent$codes), "num,char,num")
  dplyr::filter(dplyr::mutate(d, x = as.character(x)), sas_expr("x = '2'"))
  expect_length(ls(sx_entry("x = '2'")$codes), 1L)
})

test_that("errors: syntax with its line, unknown variables, column types", {
  expect_error(sas_expr("x < "), class = "sasonr_syntax_error")
  expect_error(sas_expr("x < 1 and\n y > > 2"), "SAS line 2")
  expect_error(sas_expr(""), class = "sasonr_error")
  d <- sx_edge()
  expect_error(dplyr::filter(d, sas_expr("zz > 1")), "Variable zz is not on file")
  expect_error(
    dplyr::filter(dplyr::mutate(d, x = x > 0), sas_expr("x > 1")),
    "must be a character or numeric column"
  )
  # WHERE rules: no conversion between character and numeric values
  expect_error(dplyr::filter(d, sas_expr("s > 1")), class = "sasonr_unsupported")
  # a number below the smallest normal number in a comparison fails loud
  tiny <- 2.2250738585072014e-308 / 4
  expect_error(
    dplyr::filter(tibble::tibble(x = tiny, y = tiny), sas_expr("x < y")),
    class = "sasonr_unsupported"
  )
})

test_that("the object prints its text and, when proven, its R form", {
  expect_output(print(sas_expr("x < 1 and y > 2")), "<sas_expr> x < 1 and y > 2")
  expect_output(
    print(sas_expr("x < 1 and y > 2")),
    "R form: (x < 1 | is.na(x)) & y > 2",
    fixed = TRUE
  )
  out <- capture.output(print(sas_expr("x < 1 and s = 'F'")))
  expect_identical(out, "<sas_expr> x < 1 and s = 'F'")
  # outside a verb it stays the text (WHERE of the step verbs)
  expect_s3_class(sas_expr("x > 1"), c("sas_expr", "sas_stmt_text"))
  expect_identical(as.character(unclass(sas_expr("x > 1"))), "x > 1")
})

test_that("the translator writes nested helpers as sas_expr(), one helper or plain R as code", {
  d <- sx_edge()
  code <- "data a; set d; where x < 1 and s = 'F'; run;
data b; set d; if x > y; f = (x > y); if s = 'F' and y > 0 then k = 1; else k = 2; run;
data c; set d; flag = x > 0; if flag; if x > 0.2; if x + 1 > y; run;
proc print data=d; where x > y; run;"
  r <- sas_run(code, work = list(d = d))
  txt <- sx_script(r)
  expect_match(
    txt,
    "set = sas_dataset(\"d\", where = sas_expr(\"x < 1 and s = 'F'\"))",
    fixed = TRUE
  )
  expect_match(txt, "dplyr::filter(sas_expr(\"x > y\"))", fixed = TRUE)
  expect_match(txt, "k = sas_if_else(sas_expr(\"s = 'F' and y > 0\") ~ 1, .else = 2)", fixed = TRUE)
  # one helper: the helper; proven: plain R; arithmetic: the helpers stay
  expect_match(txt, "dplyr::filter(sas_true(flag))", fixed = TRUE)
  expect_match(txt, "dplyr::filter(x > 0.2)", fixed = TRUE)
  expect_match(txt, "sas_add(x, 1", fixed = TRUE)
  # the same run with the pass off (the helper code)
  withr::local_options(sasonr.passes = c("by_first_value", "unused_first_last"))
  r0 <- sas_run(code, work = list(d = d))
  # (PROC PRINT keeps `where = sas_expr()`: the step verb's argument)
  expect_false(grepl("(filter|where_cond|if_else)\\(sas_expr", sx_script(r0)))
  expect_identical(r$work, r0$work)
  expect_identical(unclass(sas_log(r)), unclass(sas_log(r0)))
  expect_identical(r$work, sas_run(code, work = list(d = d), level = "L3")$work)
})

test_that("a text that does not give the same code again keeps the code", {
  # unknown types, a name that is not a SAS name, calls outside the set
  num <- function(v) "num"
  code <- quote(sas_true(sas_and(sas_gt(x, y), sas_eq(s, "F"))))
  expect_identical(sx_cond_form(code, function(v) NULL), code)
  expect_identical(sx_cond_form(code, num), code)
  expect_identical(
    sx_cond_form(code, function(v) if (v == "s") "char" else "num"),
    quote(sas_expr("x > y and s = 'F'"))
  )
  odd <- quote(sas_true(sas_and(sas_gt(`first.x`, y), sas_eq(s, "F"))))
  expect_identical(sx_cond_form(odd, num), odd)
  fn <- quote(sas_true(sas_and(sas_gt(sas_fn_abs(x), y), sas_eq(x, 1))))
  expect_identical(sx_cond_form(fn, num), fn)
  # precedence: OR inside AND, NOT, the right operand of the same operator
  t <- function(e) sx_unparse(e)$text
  expect_identical(
    t(quote(sas_and(sas_or(sas_gt(a, 1), sas_eq(b, 2)), sas_lt(c, 3)))),
    "(a > 1 or b = 2) and c < 3"
  )
  expect_identical(t(quote(sas_not(sas_gt(a, 1)))), "not (a > 1)")
  expect_identical(t(quote(sas_or(a, sas_or(b, c)))), "a or (b or c)")
  expect_identical(t(rlang::call2("sas_lt", quote(a), rlang::call2("-", 2.5))), "a < -2.5")
  expect_identical(t(quote(sas_eq(a, 0.1))), "a = 0.1")
  expect_identical(t(quote(sas_eq(s, "it's"))), "s = 'it''s'")
})
