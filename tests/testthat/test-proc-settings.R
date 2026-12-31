# The registry procedures compute from their settings (spec 12 step 2).

test_that("a procedure computes from its settings, not from the session", {
  df <- tibble::tibble(g = c("a", "b", "a"), x = c(1, 2, 4))
  step <- sas_parse("proc means data=d n mean; class g; var x; run;")$steps[[1]]
  s <- sas_session(work = list(d = df))
  b <- sasonr:::means_step_spec(step, s$meta, s$last)
  r1 <- sasonr:::proc_compute("means", df, b$spec, sas_settings(linesize = 132L))
  expect_s3_class(r1, "sasonr_proc_result")
  expect_identical(r1$status, "ok")
  expect_length(r1$tables, 1L)
  expect_match(format(r1)[1], "The MEANS Procedure")
  expect_identical(sasonr:::validate_sasonr_proc_result(r1), r1)
  # a session bound with another line size does not change the computation
  s2 <- sas_session()
  sas_run("options ls=64;", session = s2)
  old <- sasonr:::sas_rt_active(s2)
  on.exit(sasonr:::sas_rt_active(old), add = TRUE)
  r2 <- sasonr:::proc_compute("means", df, b$spec, sas_settings(linesize = 132L))
  expect_identical(r2$listing, r1$listing)
  expect_error(
    sasonr:::proc_compute("means", df, b$spec, list(linesize = 132L)),
    class = "sasonr_internal_error"
  )
})

test_that("the user formats of a procedure come from its settings", {
  df <- tibble::tibble(g = c(1, 2, 1))
  s <- sas_session(work = list(d = df))
  sas_run("proc format; value g 1 = 'One' 2 = 'Two'; run;", session = s)
  st <- session_settings(s)
  step <- sas_parse("proc freq data=d; tables g; format g g.; run;")$steps[[1]]
  old <- sasonr:::sas_rt_active(s)
  b <- sasonr:::freq_step_spec(step, s$meta, s$last)
  sasonr:::sas_rt_active(old)
  # no session is bound: the catalog comes from the settings only
  with_fmt <- sasonr:::proc_compute("freq", df, b$spec, st)
  expect_true(any(grepl("One", format(with_fmt))))
  # without it the format is unknown and the step fails loud
  expect_error(
    sasonr:::proc_compute("freq", df, b$spec, sas_settings()),
    class = "sasonr_unsupported"
  )
  # the scope ends with the computation
  expect_null(sasonr.functions:::user_fmt("g", FALSE))
})
