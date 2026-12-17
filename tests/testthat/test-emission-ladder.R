# The emission rule of conditions (spec 20 section 0): a condition with an R
# form proven equal is plain R, one helper stays the helper, two or more
# nested helpers are sas_expr("..."); the values and the rows taken are those
# of the row-wise run on every row, missing and special missing included.

el_script <- function(r) paste(as.character(sas_script(r, log = "none")), collapse = "\n")

el_data <- "data a; input x y; datalines;
1 2
3 0
. 1
901 5
2 901
902 .
903 -4
-2.5 3
4 4
;
data a; set a;
  if x = 901 then x = .a; if x = 902 then x = ._; if x = 903 then x = .z;
  if y = 901 then y = .b;
run;
"

el_check <- function(stmts) {
  code <- paste0(el_data, "data b; set a; ", stmts, " run;")
  r <- sas_run(code)
  rows <- sas_run(code, level = "L3")
  expect_identical(r$work, rows$work)
  expect_identical(unclass(sas_log(r)), unclass(sas_log(rows)))
  el_script(r)
}

test_that("a comparison with a number constant in sas_if_else() is plain R", {
  forms <- list(
    c("x = 2", "x == 2 ~"),
    c("x ne 2", "x != 2 | is.na(x) ~"),
    c("x < 2", "x < 2 | is.na(x) ~"),
    c("x <= 2", "x <= 2 | is.na(x) ~"),
    c("x > 2", "x > 2 ~"),
    c("x >= 2", "x >= 2 ~"),
    c("x > -2.5", "x > -2.5 ~"),
    c("x < -2.5", "x < -2.5 | is.na(x) ~")
  )
  for (f in forms) {
    txt <- el_check(paste0("if ", f[[1]], " then g = 1; else g = 2;"))
    expect_match(txt, f[[2]], fixed = TRUE)
    expect_no_match(txt, "sas_expr(", fixed = TRUE)
  }
  # in sas_select() too
  txt <- el_check("select; when (x < 2) k = 1; when (x > 3) k = 2; otherwise k = 3; end;")
  expect_match(txt, "sas_select(x < 2 | is.na(x) ~ 1, x > 3 ~ 2", fixed = TRUE)
  # AND / OR of such comparisons
  txt <- el_check("if x > 1 and y < 3 then g = 1; else g = 2;")
  expect_match(txt, "x > 1 & (y < 3 | is.na(y)) ~", fixed = TRUE)
})

test_that("comparisons without a proven R form keep one helper", {
  # 0 (a number below the smallest normal number compares as 0), two
  # variables (missing values order by kind), character values (trailing
  # blanks)
  txt <- el_check("if y > 0 then g = x / y; else g = -1;")
  expect_match(txt, "sas_if_else(sas_gt(y, 0) ~", fixed = TRUE)
  txt <- el_check("if x > y then g = 1; else g = 2; if x ne y then h = 1;")
  expect_match(txt, "sas_gt(x, y) ~", fixed = TRUE)
  expect_match(txt, "sas_ne(x, y) ~", fixed = TRUE)
  txt <- el_check("length c $4; c = 'ab'; if c = 'ab' then g = 1;")
  expect_match(txt, "sas_eq(c, \"ab\") ~", fixed = TRUE)
  txt <- el_check("if missing(x) then g = 1;")
  expect_match(txt, "sas_fn_missing(x) ~", fixed = TRUE)
  expect_no_match(txt, "sas_true(", fixed = TRUE)
})

test_that("two or more nested helpers are sas_expr(), in conditions and values", {
  txt <- el_check("if not (x > 1) then g = 1; else g = 2;")
  expect_match(txt, "sas_expr(\"not (x > 1)\") ~", fixed = TRUE)
  txt <- el_check("if x > y or y = 0 then g = 1; else g = 2;")
  expect_match(txt, "sas_expr(\"x > y or y = 0\") ~", fixed = TRUE)
  txt <- el_check("z = (x > 1 and y < 3); w = (x > 1); v = not (x = y);")
  expect_match(txt, "z = sas_expr(\"x > 1 and y < 3\")", fixed = TRUE)
  expect_match(txt, "w = sas_gt(x, 1)", fixed = TRUE)
  expect_match(txt, "v = sas_expr(\"not (x = y)\")", fixed = TRUE)
  # a special missing value is a constant: one helper
  txt <- el_check("e = (x = .A); if x = .Z then g = 1;")
  expect_match(txt, "e = sas_eq(x, sas_missing(\".A\"))", fixed = TRUE)
  expect_match(txt, "sas_eq(x, sas_missing(\".Z\")) ~", fixed = TRUE)
})
