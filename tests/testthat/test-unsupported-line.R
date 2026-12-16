# A fail-loud condition raised at run time by a function or format that the
# generated code calls carries the SAS line of its statement.

unsupported_of <- function(code) {
  tryCatch(
    {
      sas_run(code, on_error = "abort")
      NULL
    },
    sasonr_unsupported = identity
  )
}

test_that("a row-by-row step: the format's fail-loud condition gets the statement's line", {
  e <- unsupported_of(paste(
    "data a;",
    "  r1 = put(0, best1.); e1 = _error_; _error_ = 0;",
    "  r2 = put(2, best4.); e2 = _error_; _error_ = 0;",
    "  r3 = put(1/3, best1.); e3 = _error_; _error_ = 0;",
    "run;",
    sep = "\n"
  ))
  expect_s3_class(e, "sasonr_unsupported")
  expect_identical(e$sas_line, 4L)
  expect_match(conditionMessage(e), "BEST1\\..*\\(SAS line 4\\)$")
})

test_that("a vectorised step: the condition gets the statement's line", {
  e <- unsupported_of("data a;\n  x = 1;\n  y = x + 1;\n  r = put(x / 3, best1.);\nrun;")
  expect_identical(e$sas_line, 4L)
})

test_that("a vectorised step records the code and line of each statement", {
  meta <- list()
  tr <- translate_step(
    sas_parse("data a;\n  x = 1;\n  r = put(x / 3, best1.);\nrun;")$steps[[1]],
    meta
  )
  expect_identical(tr$level, "L1")
  lines <- vapply(tr$stmt_code, `[[`, 0L, "line")
  expect_identical(lines, c(2L, 3L))
  put_call <- NULL
  find <- function(x) {
    if (is.call(x) && identical(x[[1]], quote(sas_fn_put))) {
      put_call <<- x
    }
    if (is.call(x) || is.list(x)) {
      for (y in as.list(x)) {
        find(y)
      }
    }
  }
  find(tr$stmt_code[[2]]$code)
  expect_false(is.null(put_call))
  expect_identical(stmt_line_of_calls(list(quote(f()), put_call), tr$stmt_code), 3L)
})

test_that("stmt_line_of_calls(): innermost statement, outer calls, ambiguity", {
  stmts <- list(
    list(line = 6L, code = list(quote(g(f(1))))),
    list(
      line = 5L,
      code = list(quote(
        if (a) {
          g(f(1))
        }
      ))
    ),
    list(line = 8L, code = list(quote(h(f(2))))),
    list(line = 9L, code = list(quote(k(f(2)))))
  )
  # f(1) occurs in the IF (line 5) and in the statement nested in it (line 6)
  expect_identical(stmt_line_of_calls(list(quote(g(f(1))), quote(f(1))), stmts), 6L)
  # f(2) occurs on lines 8 and 9: the next call out decides
  expect_identical(stmt_line_of_calls(list(quote(k(f(2))), quote(f(2))), stmts), 9L)
  # no call decides: no line
  expect_null(stmt_line_of_calls(list(quote(f(2))), stmts))
  expect_null(stmt_line_of_calls(list(quote(z())), stmts))
  expect_null(stmt_line_of_calls(list(quote(f(1))), list()))
})

test_that("cnd_at_line() adds the line to the message; NULL keeps the condition", {
  e <- tryCatch(abort_unsupported("x"), sasonr_unsupported = identity)
  expect_identical(cnd_at_line(e, NULL), e)
  e2 <- cnd_at_line(e, 7L)
  expect_identical(e2$sas_line, 7L)
  expect_identical(conditionMessage(e2), "Unsupported: x (SAS line 7)")
})

test_that("a condition raised while the step is analysed gets the statement's line", {
  e <- unsupported_of("data a;\n  x = 1;\n  r = coalescec('E9'x, 'b');\nrun;")
  expect_s3_class(e, "sasonr_unsupported")
  expect_identical(e$sas_line, 3L)
})
