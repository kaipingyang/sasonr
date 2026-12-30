# The conditions of sasonr.lang (lang_abort_*) and of sasonr.functions
# (abort_*) are the same: classes, fields and message.

test_that("lang_abort_syntax() and abort_syntax() give the same condition", {
  catch <- function(expr) tryCatch(expr, error = identity)
  for (args in list(list("bad token", 3L, 7L, "x"), list("bad"), list("bad", NA_integer_))) {
    a <- catch(do.call(lang_abort_syntax, args))
    b <- catch(do.call(abort_syntax, args))
    expect_identical(class(a), class(b))
    expect_identical(conditionMessage(a), conditionMessage(b))
    expect_identical(sort(names(unclass(a))), sort(names(unclass(b))))
    for (f in c("sas_line", "sas_col", "sas_token")) {
      expect_identical(a[[f]], b[[f]])
    }
  }
})

test_that("lang_abort_unsupported() and abort_unsupported() give the same condition", {
  catch <- function(expr) tryCatch(expr, error = identity)
  for (args in list(list("feature", 2L), list("feature"))) {
    a <- catch(do.call(lang_abort_unsupported, args))
    b <- catch(do.call(abort_unsupported, args))
    expect_identical(class(a), class(b))
    expect_identical(conditionMessage(a), conditionMessage(b))
    expect_identical(sort(names(unclass(a))), sort(names(unclass(b))))
    expect_identical(a$sas_line, b$sas_line)
  }
})

test_that("lang_abort_syntax_numbered() and abort_syntax_numbered() give the same condition", {
  catch <- function(expr) tryCatch(expr, error = identity)
  cases <- list(
    list("Expecting an arithmetic operator. (ERROR 388-185)", 3L, 7L, ")"),
    list("bad (ERROR 22-322)", NULL, NULL, ";"),
    list(
      "bad (ERROR 22-322)",
      NA_integer_,
      2L,
      "x",
      also = "ERROR 76-322: Syntax error, statement will be ignored.",
      syserr = 3L,
      also_at = list(NULL),
      extra_marks = list(list(1L, "y", "200")),
      unresolved_ref = TRUE,
      before = "z"
    )
  )
  for (args in cases) {
    a <- catch(do.call(lang_abort_syntax_numbered, args))
    b <- catch(do.call(abort_syntax_numbered, args))
    expect_identical(class(a), class(b))
    expect_identical(conditionMessage(a), conditionMessage(b))
    expect_identical(sort(names(unclass(a))), sort(names(unclass(b))))
    for (f in grep("^sas_", names(unclass(b)), value = TRUE)) {
      expect_identical(a[[f]], b[[f]])
    }
  }
})
