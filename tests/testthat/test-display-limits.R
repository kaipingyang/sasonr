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

test_that("PERCENT: rounding down just below a half point fails loud", {
  f <- function(x, fmt) sas_fn_putn(x, fmt)
  expect_equal(trimws(f(1.0049999999999997, "PERCENT8.")), "101%")
  # PERCENT is the w.d rule on fl(100 |x|)
  expect_equal(trimws(f(-0.0049999999999999975, "PERCENT12.0")), "(        1%)")
  expect_false("down_at" %in% names(formals(sasonr.functions:::fixed_body)))
  expect_false("down_at" %in% names(formals(sasonr.functions:::fit_number)))
  expect_false("down_at" %in% names(formals(sasonr.functions:::sci_dec_text)))
  expect_false("down_at" %in% names(formals(sasonr.functions:::display_round_text)))
})

test_that("exact integer digits where supported (up to 2^53 with 3 decimals)", {
  drt <- sasonr.functions:::display_round_text
  expect_identical(drt(939586291501115008, 0L), "939586291501115008") # 32.
  expect_error(drt(1e18, 0L), class = "sasonr_unsupported") # 1E18-1E21: the known point only
  expect_identical(drt(26745296926266265600, 0L), "26745296926266265600") # 32. of 2.6745296926266266E19
  expect_identical(drt(2^70, 0L), NA_character_)
  expect_identical(drt(1234567890123456, 2L), "1234567890123456.00") # integers below 2^53, d <= 3
  expect_error(drt(1234567890123456, 4L), class = "sasonr_unsupported")
  expect_identical(drt(123456789012345, 2L), "123456789012345.00")
  expect_identical(trimws(sas_fn_putn(26745296926266265600, "32.")), "26745296926266265600")
})

test_that("BESTw. narrow E form and HOURw.d go through the display engine", {
  # BEST8. of a value just below the half point of its 3-digit mantissa:
  # 14 significant digits, then half up
  expect_identical(trimws(sas_fn_putn(1.2599999999999998e-6, "BEST10.")), "1.26E-6")
  expect_identical(trimws(sas_fn_putn(-1.0240438392976625e-12, "BEST8.")), "-102E-14")
  expect_identical(
    trimws(sas_fn_putn(1.25e-6, "BEST8.")),
    trimws(sasonr.functions:::sci_dec_text(1.25e-6, 2L)$text)
  )
  # HOUR4.1 of 900 seconds (0.25 hours, an exact half) rounds as 4.1 does
  expect_identical(trimws(sas_fn_putn(900, "HOUR4.1")), trimws(sas_fn_putn(0.25, "4.1")))
})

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

test_that("w.d writes subnormal values as an unsigned zero", {
  f <- function(x, fmt) trimws(sas_fn_putn(x, fmt))
  for (h in c("8000000000000001", "0000000000000001", "800FFFFFFFFFFFFF")) {
    x <- hexd(h)
    expect_identical(f(x, "32."), "0")
    expect_identical(f(x, "32.2"), "0.00")
    expect_identical(f(x, "32.15"), "0.000000000000000")
    expect_identical(f(x, "1."), "0")
    expect_identical(f(x, "5.3"), "0.000")
  }
  # the smallest negative normal keeps its sign
  x <- hexd("8010000000000000")
  expect_identical(f(x, "32."), "-0")
  expect_identical(f(x, "8.2"), "-0.00")
  expect_identical(f(x, "5.3"), "-.000")
  expect_identical(f(x, "1."), "0")
  # the other formats of the w.d ladder: not supported for a negative subnormal
  expect_error(sas_fn_putn(-5e-324, "COMMA8.2"), class = "sasonr_unsupported")
})

test_that("w.d of integers from 1E20 to 1E23: exact digits, decimals cut to fit, else E form", {
  f <- function(x, fmt) trimws(sas_fn_putn(x, fmt))
  expect_identical(f(1e22, "32."), "10000000000000000000000")
  expect_identical(f(1e22, "32.5"), "10000000000000000000000.00000")
  expect_identical(f(1e22, "32.15"), "10000000000000000000000.00000000")
  expect_identical(f(-1e22, "32.9"), "-10000000000000000000000.0000000")
  expect_identical(f(-1e22, "26.2"), "-10000000000000000000000.0")
  expect_identical(f(1e22, "22."), "1E22")
  expect_identical(f(1e22, "23."), "10000000000000000000000")
  expect_identical(f(-1e22, "23."), "-1E22")
  expect_identical(f(1e21, "21."), "1E21")
  expect_identical(f(1e21, "22."), "1000000000000000000000")
  expect_identical(f(-1e21, "22."), "-1E21")
  expect_identical(f(1e21, "32.15"), "1000000000000000000000.000000000")
  expect_identical(f(1e20, "21."), "100000000000000000000")
  expect_identical(f(1e20, "32.10"), "100000000000000000000.0000000000")
  expect_identical(f(1e23, "32."), "99999999999999991611392")
  expect_identical(f(1e23, "32.2"), "99999999999999991611392.00")
  expect_identical(f(1e23, "22."), "1E23")
  # more than 23 digits that would fit: not supported
  expect_error(sas_fn_putn(1e24, "32."), class = "sasonr_unsupported")
})
