# Display engine limits (PERCENT, exact integer digits, BEST narrow E form,
# HOURw.d), step exceptions in SELECT, PROC SQL math-error NOTEs, FIRSTOBS= and
# OBS= MIN, the WHERE note and the WHERE length limit.
hexd <- function(h) {
  readBin(
    as.raw(strtoi(substring(h, seq(1, 15, 2), seq(2, 16, 2)), 16L)),
    "double",
    size = 8L,
    endian = "big"
  )
}

test_that("step exception: SELECT whens and otherwise are traversed", {
  expect_error(
    sas_run(
      "data a; select; when (1) output; otherwise; end; x = constant('EXACTINT', 1e300); run;"
    ),
    class = "sasonr_unsupported"
  )
  expect_error(
    sas_run("data a; if 0 then y = 1; else output; x = constant('EXACTINT', 1e300); run;"),
    class = "sasonr_unsupported"
  )
  st <- sas_parse("data a; select; when (1) y = 1; otherwise y = 2; end; run;")$steps[[1]]
  expect_true(sasonr:::step_runs_once(st))
})

test_that("PROC SQL: math-error NOTEs fail loud instead of being dropped, the runtime state is restored", {
  expect_error(
    sas_run("data one; x = 0; run; proc sql; create table t as select 1 / x as y from one; quit;"),
    class = "sasonr_unsupported"
  )
  # PROC SQL writes no missing-value NOTE
  expect_silent(sas_run(
    "data one; x = .; run; proc sql; create table t as select x + 1 as y from one; quit;"
  ))
  # the session's run-time state is reset when the SQL statement fails loud:
  # the next submission writes no stale NOTE
  s <- sas_session()
  on.exit(sas_session_close(s))
  expect_error(
    sas_run(
      "data one; x = 0; run; proc sql; create table t as select 1 / x as y from one; quit;",
      session = s,
      on_error = "abort"
    ),
    class = "sasonr_unsupported"
  )
  expect_null(s$rt$places[["mv.generated"]])
  r <- sas_run("data two; set one; run;", session = s)
  expect_false(any(grepl("Division by zero|Missing values|Mathematical", msgs(r))))
})

test_that("FIRSTOBS=MIN is 1, OBS=MIN is 0", {
  st <- sas_parse("data b; set a(firstobs=min); run;")
  expect_identical(st$steps[[1]]$stmts[[1]]$datasets[[1]]$options$firstobs, 1)
  r <- sas_run(
    "data a; do i = 1 to 4; output; end; run; data b; set a(firstobs=min); run; data d; set a(obs=min); run;"
  )
  expect_equal(nrow(r$work$b), 4L)
  expect_equal(nrow(r$work$d), 0L)
})

test_that("WHERE note: a variable compared with any non-variable is written first", {
  wt <- function(src) sasonr:::where_text(sas_parse_expr(src))
  expect_identical(wt("x + 1 = y"), "y=x+1")
  expect_identical(wt("2 = y"), "y=2")
  expect_identical(wt("-x < y"), "y>-x")
  expect_identical(wt("abs(x) < y"), "y>ABS(x)")
  expect_identical(wt("x + 1 = abs(y)"), "x+1=ABS(y)")
  expect_identical(wt("y > x"), "y>x")
  expect_error(wt("2 = x + 1"), class = "sasonr_unsupported")
  expect_error(wt("x + 1 = 2"), class = "sasonr_unsupported")
})

test_that("WHERE note: an omitted argument is written as an empty string", {
  wt <- function(src) sasonr:::where_text(sas_parse_expr(src, where = TRUE))
  expect_identical(wt("scan(w1, w2, , w4) = 'cd'"), "SCAN(w1, w2, , w4)='cd'")
  expect_false(grepl("?", wt("scan(w1, w2, , w4) = 'cd'"), fixed = TRUE))
})

test_that("WHERE: a concatenation beyond 32767 characters fails loud", {
  withr::local_options(list(sasonr.strict = FALSE))
  src <- "data a; length s $32767; s = repeat('x', 32766); run; data b; set a; where s || '|' = 'x'; run;"
  expect_error(sas_run(src), class = "sasonr_unsupported")
})

test_that("a DATA step character expression result beyond 32767 fails loud", {
  withr::local_options(list(sasonr.strict = FALSE))
  src <- "data a; length s $32767; s = repeat('x', 32767); r = s || '|'; run;"
  expect_error(sas_run(src), class = "sasonr_unsupported")
})
