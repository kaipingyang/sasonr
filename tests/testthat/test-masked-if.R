# Assignments under IF / ELSE IF / SELECT / IF ... THEN DO in vectorised
# steps: each value is computed only on the rows where its branch runs
# (sas_if_else(), sas_select()), so a row whose condition is false raises no data error, NOTE
# or missing-value place and the step is not re-run row by row.

mi_script <- function(r) paste(as.character(sas_script(r)), collapse = "\n")

mi_run_script <- function(txt) {
  env <- new.env(parent = globalenv())
  suppressMessages(eval(parse(text = txt, keep.source = FALSE), env))
  env$s
}

mi_prog <- "data a; input Aval Base p $8.; datalines;
10 5 ab(cd)
3 0 xyz
. 2 q(r)
4 0 (x)
. 0 (
;
data b; set a;
  if Base ne 0 then r = (Aval - Base) / Base * 100;
  i = index(p, '('); j = find(p, ')', -length(p));
  if i > 0 and j > i then u = substr(p, i + 1, j - i - 1);
  if Base = 0 then w = 1; else if Aval / Base > 1 then w = 2; else w = Aval / Base;
  if Base ne 0 then do; q = Aval / Base; if q > 1 then z = log(q - 1); s + 1 / Base; end;
  select; when (Base = 0) k = 0; otherwise k = 1 / Base; end;
  if Base ne 0 then substr(p, 1, 1) = put(Aval / Base, 1.);
run;
"

test_that("sas_if_else() evaluates each branch on its own rows only", {
  seen <- new.env()
  f <- function(tag, x, val) {
    seen[[tag]] <- x
    rep(val, length(x))
  }
  c2 <- function(x) {
    seen$c2 <- x
    x == 4L
  }
  df <- tibble::tibble(
    id = 1:5,
    c1 = c(TRUE, FALSE, FALSE, FALSE, TRUE),
    g = c(TRUE, TRUE, FALSE, TRUE, TRUE)
  )
  out <- dplyr::mutate(
    df,
    y = sas_if_else(
      !g ~ NA_real_,
      c1 ~ f("v1", id, 1),
      c2(id) ~ f("v2", id, 2),
      .else = f("d", id, 3)
    )
  )$y
  expect_identical(out, c(1, 3, NA, 2, 1))
  expect_identical(seen$v1, c(1L, 5L))
  expect_identical(seen$c2, c(2L, 4L))
  expect_identical(seen$v2, 4L)
  expect_identical(seen$d, 2L)
  # SAS truth of the conditions: missing and 0 are false
  x <- c(2, NA, 0, -1)
  expect_identical(sas_if_else(x ~ "t", .else = "f"), c("t", "f", "f", "t"))
  # no row takes a value: it is not evaluated; `.else = v` keeps the variable
  expect_identical(
    dplyr::mutate(
      tibble::tibble(v = c("a", "b")),
      v = sas_if_else(FALSE ~ stop("not called"), .else = v)
    )$v,
    c("a", "b")
  )
  # without .else the rows no branch takes are an error
  expect_identical(sas_if_else(c(TRUE, FALSE) ~ 1, .else = NA), c(1, NA))
  expect_error(sas_if_else(c(TRUE, FALSE) ~ 1), class = "sasonr_error")
  expect_identical(sas_if_else(c(TRUE, TRUE) ~ 1), c(1, 1))
  # zero rows: the type of the values
  expect_identical(
    dplyr::mutate(
      tibble::tibble(x = numeric()),
      y = sas_if_else(sas_gt(x, 1) ~ "a", .else = "b")
    )$y,
    character()
  )
  # nested calls subset the rows of the outer branch
  d2 <- tibble::tibble(x = c(1, 5, 9))
  expect_identical(
    dplyr::mutate(
      d2,
      y = sas_if_else(
        sas_gt(x, 2) ~ sas_if_else(sas_gt(x, 6) ~ x * 10, .else = x),
        .else = 0
      )
    )$y,
    c(0, 5, 90)
  )
  # a value of the wrong length or a one-sided formula fails
  expect_error(sas_if_else(c(TRUE, TRUE) ~ c(1, 2, 3)), class = "sasonr_error")
  expect_error(sas_if_else(~1), class = "sasonr_error")
})

test_that("guarded division and SUBSTR run vectorised, with the row loop's log", {
  withr::local_options(sasonr.step_notes = TRUE)
  r <- sas_run(mi_prog)
  rows <- sas_run(mi_prog, level = "L3")
  expect_identical(r$work, rows$work)
  expect_identical(unclass(sas_log(r)), unclass(sas_log(rows)))
  txt <- mi_script(r)
  # no row-by-row re-run, and no value of a guarded branch over every row
  expect_false(grepl("ran row by row", txt, fixed = TRUE))
  expect_false(grepl("dplyr::if_else(", txt, fixed = TRUE))
  expect_false(grepl("dplyr::case_when(", txt, fixed = TRUE))
  expect_match(txt, "sas_if_else(", fixed = TRUE)
  expect_match(txt, "sas_select(", fixed = TRUE)
  expect_false(grepl("function(.i)", txt, fixed = TRUE))
  m <- msgs(r)
  expect_false(any(grepl("Division by zero|Invalid", m)))
  # the missing-value places count the rows where the branches ran
  expect_true(any(grepl("1 at 9:31 ", m, fixed = TRUE)))
  # the script runs as written and gives the same data and log
  s <- mi_run_script(txt)
  expect_identical(sas_work(s), r$work)
  expect_identical(unclass(sas_log(s)), unclass(sas_log(r)))
})

test_that("a data error on a row where the branch runs still re-runs row by row", {
  withr::local_options(sasonr.step_notes = TRUE)
  code <- sub("log(q - 1)", "log(q - 2)", mi_prog, fixed = TRUE)
  r <- sas_run(code)
  rows <- sas_run(code, level = "L3")
  expect_identical(r$work, rows$work)
  expect_identical(unclass(sas_log(r)), unclass(sas_log(rows)))
  expect_match(mi_script(r), "ran row by row", fixed = TRUE)
  expect_true(any(grepl("Invalid argument to function LOG", msgs(r), fixed = TRUE)))
})

test_that("a guarded LAG keeps the code over every row", {
  code <- "data a; input x @@; datalines;
1 0 2 0 4
;
data b; set a; if x ne 0 then y = lag(x) / x; run;"
  r <- sas_run(code)
  expect_identical(r$work, sas_run(code, level = "L3")$work)
  expect_false(grepl("sas_if_else(", mi_script(r), fixed = TRUE))
})

test_that("masked IF evaluation is linear in the number of rows", {
  skip_if_not_perf()
  code <- "data b; set a; if base ne 0 then r = (aval - base) / base * 100;
    if i > 0 then u = substr(p, i, 2); else if base = 1 then u = 'x'; else u = substr(p, 2, 1); run;"
  mk <- function(n) {
    tibble::tibble(
      aval = rep_len(c(1, NA, 3, 4), n),
      base = rep_len(c(0, 1, 2), n),
      i = rep_len(c(0, 1, 3), n),
      p = rep_len(c("ab(cd)", "xyz"), n)
    )
  }
  best <- function(n) {
    d <- mk(n)
    min(vapply(1:3, function(k) system.time(sas_run(code, work = list(a = d)))[["elapsed"]], 0))
  }
  best(100)
  small <- best(5e4)
  large <- best(2e5)
  # linear: about 4; the fixed cost of a run keeps it below
  expect_lt(large / small, 6)
  # vectorised: far below the row loop's ~0.5 ms per row
  expect_lt(large, 10)
})

test_that("_N_ in a guarded value takes the values of the rows that run", {
  code <- "data a; input x @@; datalines;
1 0 2 0 4
;
data b; set a; if x ne 0 then y = _n_ / x; run;"
  r <- sas_run(code)
  expect_match(
    mi_script(r),
    "sas_if_else\\(\\s*sas_expr\\(\"x ne 0\"\\) ~\\s*sas_div\\(`_n_`, x",
    perl = TRUE
  )
  expect_identical(r$work$b$y, c(1, NA, 1.5, NA, 1.25))
  expect_identical(r$work, sas_run(code, level = "L3")$work)
})

test_that("random-number functions in a guarded value fail loud (none is supported)", {
  pre <- "data a; input x @@; datalines;\n1 0 2\n;\n"
  expect_error(
    sas_run(paste0(pre, "data b; set a; if x ne 0 then y = ranuni(1) / x; run;")),
    class = "sasonr_unsupported"
  )
  expect_error(
    sas_run(paste0(
      pre,
      "data b; set a; call streaminit(1); if x ne 0 then y = rand('uniform'); run;"
    )),
    class = "sasonr_unsupported"
  )
  expect_true(mask_blocked(quote(sas_fn_ranuni(1))))
  expect_true(mask_blocked(quote(sas_fn_rand("uniform"))))
})

test_that("a character variable first assigned under a guard that holds on no row keeps its length", {
  withr::local_options(sasonr.step_notes = TRUE)
  code <- "data a; input x @@; datalines;
1 0 2
;
data b; set a; if x > 5 then c = substr('abc', x, 1); run;
proc contents data=b; run;"
  r <- sas_run(code)
  rows <- sas_run(code, level = "L3")
  expect_identical(r$work, rows$work)
  expect_identical(unclass(sas_log(r)), unclass(sas_log(rows)))
  expect_identical(r$work$b$c, rep("", 3))
  expect_match(mi_script(r), "sas_if_else(", fixed = TRUE)
  # an empty subset keeps the values as they are, in their type
  expect_identical(
    dplyr::mutate(
      tibble::tibble(v = c("a", "b")),
      v = sas_if_else(FALSE ~ stop("not called"), .else = v)
    )$v,
    c("a", "b")
  )
  expect_error(sas_if_else(c(TRUE, FALSE, TRUE) ~ 1, c(TRUE, FALSE) ~ 2), class = "sasonr_error")
})

test_that("a LAG inside IF-THEN DO is computed over every row first under the outer guard", {
  withr::local_options(sasonr.step_notes = TRUE)
  code <- "data a; input x @@; datalines;
1 0 2 0 4 3
;
data b; set a; if x > 0 then do; z = 1 / x; if x > 1 then y = lag(x) / x; end; run;"
  r <- sas_run(code)
  rows <- sas_run(code, level = "L3")
  expect_identical(r$work, rows$work)
  expect_identical(unclass(sas_log(r)), unclass(sas_log(rows)))
  # the vectorised code (the missing LAG value of the fallback re-runs this
  # run row by row): the inner guard is evaluated on the outer guard's rows
  tr <- sas_translate(code)
  txt <- tr$steps[[length(tr$steps)]]$code
  expect_match(
    txt,
    "\\.g2 = sas_if_else\\(\\.g1 ~ sas_true\\(sas_gt\\(x, 1\\)\\), \\.else = FALSE\\)",
    perl = TRUE
  )
  expect_match(txt, "\\.k[0-9]+ = sas_div\\(", perl = TRUE)
  expect_match(txt, "y = sas_if_else\\(\\.g2 ~ \\.k[0-9]+, \\.else = y\\)", perl = TRUE)
  expect_false(grepl("dplyr::if_else(", txt, fixed = TRUE))
  expect_identical(r$work$b$y, c(NA, NA, NA, NA, 0.5, 4 / 3))
})

test_that("compile-time NOTEs of a guarded value are written once", {
  withr::local_options(sasonr.step_notes = TRUE)
  for (stmt in c(
    "if x = 2 then y = 1/0;",
    "if x = 2 then y = 1/0; else y = 2;",
    "if x > 0 then do; if x = 2 then y = 1/0; end;",
    "if x = 2 then y = lag(x) + 1/0;",
    "select; when (x = 2) y = 1/0; otherwise y = 1; end;"
  )) {
    code <- paste0("data out;\n  input x;\n  ", stmt, "\n  datalines;\n1\n2\n;\nrun;")
    m <- msgs(sas_run(code))
    expect_identical(sum(grepl("during the compilation phase", m)), 1L, info = stmt)
    expect_identical(m, msgs(sas_run(code, level = "L3")), info = stmt)
  }
})

test_that("a THEN / ELSE pair of DO blocks of one assignment is one sas_if_else()", {
  withr::local_options(sasonr.step_notes = TRUE)
  code <- "data a; input x y; datalines;
4 2
3 0
5 .
1 -1
;
data b; set a; if y > 0 then do; g = x / y; end; else do; g = -1; end; run;"
  r <- sas_run(code)
  rows <- sas_run(code, level = "L3")
  expect_identical(r$work, rows$work)
  expect_identical(unclass(sas_log(r)), unclass(sas_log(rows)))
  tr <- sas_translate(code)
  txt <- tr$steps[[length(tr$steps)]]$code
  expect_match(txt, "(?s)g = sas_if_else\\(.*~ sas_div\\(x, y.*\\.else = -1\\s*\\)", perl = TRUE)
  expect_false(grepl("dplyr::if_else(", txt, fixed = TRUE))
})

test_that("guarded values without effects and LAG chains use sas_if_else()", {
  withr::local_options(sasonr.step_notes = TRUE)
  for (stmt in c(
    "if y > 0 then g = 1;",
    "if y > 0 then do; g = lag(x); end;",
    "if y > 0 then g = lag(x); else if y < 0 then g = 5; else g = x / y;",
    "select; when (y > 0) g = lag(x); when (y < 0) g = 1; otherwise g = x / y; end;",
    "if x > 3 then do; if y > 0 then g = lag(x) + 1; end;"
  )) {
    code <- paste0(
      "data a; input x y; datalines;\n4 2\n3 0\n5 .\n1 -1\n6 3\n;\ndata b; set a; ",
      stmt,
      " run;"
    )
    r <- sas_run(code)
    rows <- sas_run(code, level = "L3")
    expect_identical(r$work, rows$work, info = stmt)
    expect_identical(unclass(sas_log(r)), unclass(sas_log(rows)), info = stmt)
    txt <- paste(sas_translate(code)$steps[[2]]$code, collapse = "\n")
    expect_false(grepl("dplyr::if_else(", txt, fixed = TRUE), info = stmt)
    expect_false(grepl("dplyr::case_when(", txt, fixed = TRUE), info = stmt)
  }
})
