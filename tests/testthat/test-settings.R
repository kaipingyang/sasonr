# sas_settings(): the settings of a procedure (spec 12 section 7).

test_that("session_settings(s) is the snapshot of a session and does not follow it", {
  s <- sas_session()
  sas_run("options ls=100 center; title 'T1'; proc format; value yn 1 = 'Yes'; run;", session = s)
  st <- session_settings(s)
  expect_identical(st, session_settings(s))
  expect_identical(st@linesize, 100L)
  expect_true(st@center)
  expect_identical(st@titles, "T1")
  expect_named(st@formats, "value:yn")
  expect_true(is.list(st@formats) && !is.environment(st@formats))
  sas_run("options ls=120; proc format; value nf 1 = 'One'; run;", session = s)
  expect_identical(st@linesize, 100L)
  expect_named(st@formats, "value:yn")
  expect_error(session_settings("s"), "session", class = "sasonr_error")
  expect_error(sas_settings(linesize = 80, session = s), "unused argument")
})
