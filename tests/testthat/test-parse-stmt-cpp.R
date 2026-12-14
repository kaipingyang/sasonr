# The compiled statement parser (src/parse_stmt.cpp, R/parse_stmt_cpp.R)
# gives the same steps, node tables and errors as the R statement parser.

parse_both <- function(code) {
  run <- function(on) {
    withr::with_options(list(sasonr.cparse = on, sasonr.ast_table = TRUE), {
      tryCatch(parse_program(code), error = function(e) {
        list(class = class(e), msg = conditionMessage(e), line = e$sas_line)
      })
    })
  }
  list(r = run(FALSE), c = run(TRUE))
}

test_that("covered statements parse as in R, node table included", {
  progs <- c(
    "data a; set b; x = 1; y + 2; if x > 1 then z = 3; else z = 4; if y; run;",
    paste(
      "data a; do i = 1 to 10 by 2 while (i < 5); x = i; end; do; leave; end;",
      "do while (x < 3); x + 1; end; do j = 1, 2, 3; output; end; do over q; end; run;"
    ),
    paste(
      "data a; set b; select (x); when (1, 2) y = 1; when (3) do; y = 2; end;",
      "otherwise; end; select; when (x > 1) delete; end; run;"
    ),
    paste(
      "data a; set b; by id descending x y; keep a b-c x1--x3 p: _all_ q{*};",
      "drop q; length s $8 n 4 t u $ 20; output a b; output; stop; return; run;"
    ),
    "data a; set b; z = x <> y; w = (a + b) * c; continue; run;",
    paste(
      "data a; set b; by g; if first.g and not last.g then x = -1.5e3; y = .a;",
      "z = ._; w = .; d = '01jan2020'd; t = '10:00't; s = 'it''s'; run;"
    ),
    paste(
      "data a; set b; if x in (1, -2, 3:5) then y = 1; if c not in ('a', 'b') then y = 2;",
      "if 1 < x <= 3 then y = 3; if c =: 'a' then y = 4; q = -x; q2 = ^x; run;"
    )
  )
  for (code in progs) {
    b <- parse_both(code)
    expect_identical(b$c, b$r)
  }
})

test_that("statements not covered and errors fall back to the R parser", {
  progs <- c(
    "data a; array q{2} a b; q(1) = 1; put x; x = 1 y = 2; run;",
    "data a; set b; if x then length z $300000; run;",
    "data a; set b; do i = 1 to 3; x = i; run;",
    "data a; set b; end; run;",
    "data a; set b; if x then end; run;",
    "data a; set b; x = 1e999; run;",
    "data a; set b; select; when (1) x = 1; otherwise; otherwise; end; run;"
  )
  for (code in progs) {
    b <- parse_both(code)
    expect_identical(b$c, b$r)
  }
})

test_that("without the option no node table is built", {
  st <- withr::with_options(
    list(sasonr.ast_table = NULL),
    parse_program("data a; set b; x = 1; run;")$steps[[1L]]
  )
  expect_null(attr(st, "ast_table"))
})

test_that("the compiled parser takes the covered statements", {
  p <- new_parser(sas_lex("x = 1; if x then y = 2; put x; z = 3;"))
  b <- cstmt_batch(p)
  expect_length(b$stmts, 2L)
  expect_identical(p$pos, 12L)
  expect_null(cstmt_batch(p))
})
