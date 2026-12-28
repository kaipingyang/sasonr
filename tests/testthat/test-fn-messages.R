test_that("the function-layer message table has no severity prefix", {
  msgs <- sasonr:::fn_messages
  expect_true(
    all(c("id", "severity", "sets_error", "template", "wrap_indent", "needs_at") %in% names(msgs))
  )
  expect_false(any(grepl("^(NOTE|WARNING|ERROR):", msgs$template)))
  expect_identical(anyDuplicated(msgs$id), 0L)
  expect_identical(msgs$wrap_indent[msgs$id == "fn.dist_first_arg"], 7L)
  expect_true(all(msgs$needs_at[
    msgs$id %in% c("data.invalid_numeric", "data.invalid_numeric_value")
  ]))
})

test_that("invalid numeric data needs a source place", {
  rec <- sasonr:::fn_message_record
  body <- sasonr:::fn_message_body
  expect_error(
    rec("data.invalid_numeric", NULL, list(name = "x", value = "abc")),
    class = "sasonr_error"
  )
  expect_identical(
    body(rec("data.invalid_numeric", c(2L, 3L), list(name = "x", value = "abc"))),
    "Invalid numeric data, x='abc' , at line 2 column 3."
  )
  expect_identical(
    body(rec("data.invalid_numeric_value", c(2L, 3L), list(value = "abc"))),
    "Invalid numeric data, 'abc' , at line 2 column 3."
  )
})
