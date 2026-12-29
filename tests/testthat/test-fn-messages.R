test_that("the function-layer message table has no severity prefix", {
  msgs <- sasonr.functions:::fn_messages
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

test_that("invalid numeric data without a source place renders a blank place", {
  rec <- sasonr.functions:::fn_message_record
  body <- sasonr.functions:::fn_message_body
  expect_identical(
    body(rec("data.invalid_numeric", NULL, list(name = "x", value = "abc"))),
    "Invalid numeric data, x='abc'."
  )
  expect_identical(
    body(rec("data.invalid_numeric_value", NULL, list(value = "abc"))),
    "Invalid numeric data, 'abc'."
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

test_that("standalone CVT_C2N warns and runs; the engine sink still needs a place", {
  old <- sas_rt_active(NULL)
  on.exit(sas_rt_active(old), add = TRUE)
  expect_warning(
    v <- sas_rt_cvt_c2n("abc"),
    "^Invalid numeric data, 'abc'\\.$",
    class = "sasonr_data_error"
  )
  expect_true(is.na(v))

  s <- sas_session()
  sas_rt_active(s)
  expect_error(
    sasonr:::fn_sink_event_engine("data.invalid_numeric_value", NULL, value = "abc"),
    class = "sasonr_error"
  )
})
