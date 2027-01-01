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
