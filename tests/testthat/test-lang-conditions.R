# The conditions of sasonr.lang (lang_abort_*) and of sasonr.functions
# (abort_*) are the same: classes, fields and message.

catch <- function(expr) tryCatch(expr, error = identity)

# class, message, field names and the chosen fields of one condition
cond_sig <- function(e, fields) {
  list(
    class = class(e),
    message = conditionMessage(e),
    names = sort(names(unclass(e))),
    fields = lapply(stats::setNames(fields, fields), function(f) e[[f]])
  )
}

# the lang_ and the functions-layer constructor give the same condition for every args list
same_condition <- function(
  lang_fn,
  fn,
  cases,
  fields = function(b) grep("^sas_", names(unclass(b)), value = TRUE)
) {
  a <- lapply(cases, function(args) catch(do.call(lang_fn, args)))
  b <- lapply(cases, function(args) catch(do.call(fn, args)))
  expect_identical(
    Map(function(x, y) cond_sig(x, fields(y)), a, b),
    lapply(b, function(y) cond_sig(y, fields(y)))
  )
}

test_that("lang_abort_syntax() and abort_syntax() give the same condition", {
  same_condition(
    lang_abort_syntax,
    abort_syntax,
    list(list("bad token", 3L, 7L, "x"), list("bad"), list("bad", NA_integer_)),
    fields = function(b) c("sas_line", "sas_col", "sas_token")
  )
})

test_that("lang_abort_unsupported() and abort_unsupported() give the same condition", {
  same_condition(
    lang_abort_unsupported,
    abort_unsupported,
    list(list("feature", 2L), list("feature")),
    fields = function(b) "sas_line"
  )
})

test_that("lang_abort_syntax_numbered() and abort_syntax_numbered() give the same condition", {
  same_condition(
    lang_abort_syntax_numbered,
    abort_syntax_numbered,
    list(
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
  )
})
