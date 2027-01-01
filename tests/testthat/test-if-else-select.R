# sas_if_else() and sas_select(): IF-THEN/ELSE and SELECT groups whose
# branches run only on their rows.

ies_script <- function(r) paste(as.character(sas_script(r, log = "none")), collapse = "\n")

test_that("translated IF and SELECT statements use sas_if_else() and sas_select()", {
  code <- "data a; input x y c $; datalines;
1 2 a
2 1 bb
. 3 c
4 5 bb
;
data b; set a;
  if y ne 0 then r = x / y;
  select (c); when ('a') k = 1 / y; when ('bb', 'c') k = 2; otherwise k = 3; end;
  select; when (x = 1) m = 1 / y; otherwise m = 0; end;
  if x > 1 then do; p = x / y; q = p + 1; end; else do; q = -1; end;
  if y > 1 then do; if x > 1 then do; t = 1; u = t + x; end; end;
  if x = 1 then g = 'a'; else if x = 2 then g = 'b'; else g = 'c';
run;"
  r <- sas_run(code)
  rows <- sas_run(code, level = "L3")
  expect_identical(r$work, rows$work)
  expect_identical(unclass(sas_log(r)), unclass(sas_log(rows)))
  txt <- ies_script(r)
  expect_match(
    txt,
    "r = sas_if_else(sas_ne(y, 0) ~ sas_div(x, y), .else = r)",
    fixed = TRUE
  )
  expect_match(txt, "k = sas_select\\(\\s*\\.x = c,\\s*\"a\" ~", perl = TRUE)
  expect_match(txt, "c(\"bb\", \"c\") ~ 2", fixed = TRUE)
  expect_match(txt, "m = sas_select\\(\\s*x == 1 ~", perl = TRUE)
  expect_match(
    txt,
    "tibble::tibble(p = sas_div(x, y), q = sas_add(p, 1))",
    fixed = TRUE
  )
  expect_match(txt, ".else = tibble::tibble(q = -1)", fixed = TRUE)
  expect_match(txt, ".else = tibble::tibble(t = t, u = u)", fixed = TRUE)
  expect_false(grepl("function(.i)", txt, fixed = TRUE))
  # a call that assigns one variable: its values, no data frame around them
  expect_match(txt, "g = sas_if_else(", fixed = TRUE)
  expect_no_match(txt, "tibble::tibble(g =", fixed = TRUE)
})

test_that("a SELECT group without OTHERWISE stays on the row loop", {
  code <- "data a; input x; datalines;
1
2
;
data b; set a; select (x); when (1) y = 1; when (2) y = 2; end; run;"
  r <- sas_run(code)
  expect_identical(r$work$b$y, c(1, 2))
  expect_false(grepl("sas_select(", ies_script(r), fixed = TRUE))
})

test_that("SELECT without OTHERWISE writes the ERROR at the END statement", {
  code <- paste(
    "data have; input x; datalines;",
    "1",
    "2",
    "3",
    "; run;",
    "data want; set have;",
    "  select (x);",
    "    when (1) y=1;",
    "    when (2) y=2;",
    "  end;",
    "run;",
    sep = "\n"
  )
  r <- suppressWarnings(sas_run(code, on_error = "sas"))
  m <- msgs(r)
  expect_true(
    "ERROR: Unsatisfied WHEN clause and no OTHERWISE clause at line 10 column 3." %in%
      m
  )
  expect_identical(r$work$want$y, c(1, 2))
  expect_true(any(grepl("WORK.WANT may be incomplete", m, fixed = TRUE)))

  code2 <- sub("select (x);", "select;", code, fixed = TRUE)
  code2 <- sub("when (1) y=1;", "when (x=1) y=1;", code2, fixed = TRUE)
  code2 <- sub("when (2) y=2;", "when (x=2) y=2;", code2, fixed = TRUE)
  r2 <- suppressWarnings(sas_run(code2, on_error = "sas"))
  expect_true(
    "ERROR: Unsatisfied WHEN clause and no OTHERWISE clause at line 10 column 3." %in%
      msgs(r2)
  )
  expect_identical(r2$work$want$y, c(1, 2))
  tr <- sas_translate(code)
  expect_match(
    tr$steps[[2]]$code,
    "sas_rt_select_error(.at = c(10L, 3L))",
    fixed = TRUE
  )
})
