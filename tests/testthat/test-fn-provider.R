# The function-layer provider follows the active session and falls back to
# the standalone defaults when no session is active (WP-14).

test_that("fn_cfg follows the active session", {
  s1 <- sas_session()
  s2 <- sas_session()
  on.exit(
    {
      sas_session_close(s1)
      sas_session_close(s2)
    },
    add = TRUE
  )
  sas_options(s1, missing = " ")
  sas_options(s2, missing = ".")
  old <- sas_rt_active(NULL)
  on.exit(sas_rt_active(old), add = TRUE)
  sas_rt_active(s1)
  expect_identical(fn_cfg()$options$missing, " ")
  sas_rt_active(s2)
  expect_identical(fn_cfg()$options$missing, ".")
  sas_rt_active(NULL)
  expect_true(is.environment(fn_cfg()))
  expect_identical(fn_cfg()$options$missing, ".")
})

test_that("standalone defaults match a fresh session on the function sample", {
  s <- sas_session()
  on.exit(sas_session_close(s), add = TRUE)
  x <- rep(NA_real_, 4)
  old <- sas_rt_active(NULL)
  on.exit(sas_rt_active(old), add = TRUE)
  standalone <- sas_fn_put(x, "8.")
  sas_rt_active(s)
  expect_identical(sas_fn_put(x, "8."), standalone)
  sas_options(s, missing = " ")
  expect_false(identical(sas_fn_put(x, "8."), standalone))
})

test_that("standalone and fresh session agree on strict, YEARCUTOFF and precision", {
  s <- sas_session()
  on.exit(sas_session_close(s), add = TRUE)
  old <- sas_rt_active(NULL)
  on.exit(sas_rt_active(old), add = TRUE)
  old_opt <- options(sasonr.strict = TRUE)
  on.exit(options(old_opt), add = TRUE)
  expect_error(sas_fn_cosh(1), class = "sasonr_strict_error")
  expect_error(sas_fn_probt(1.5, 10), class = "sasonr_strict_error")
  sas_rt_active(s)
  expect_error(sas_fn_cosh(1), class = "sasonr_strict_error")
  expect_error(sas_fn_probt(1.5, 10), class = "sasonr_strict_error")
  sas_rt_active(NULL)
  y <- sas_fn_input("15JAN20", "date9.")
  sas_rt_active(s)
  expect_identical(sas_fn_input("15JAN20", "date9."), y)
  options(sasonr.strict = FALSE)
  expect_identical(sas_fn_cosh(1), cosh(1))
  sas_rt_active(NULL)
  expect_identical(sas_fn_cosh(1), cosh(1))
})
