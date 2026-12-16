# ORDINAL, INTNX and INTCK on whole vectors: values and NOTEs per row.

test_that("ORDINAL orders missing values first, row by row", {
  a <- c(3, sas_missing(".A"), 2, -0)
  b <- c(sas_missing("._"), 1, NA, 0)
  d <- c(1, NA, 2, 5)
  r <- sas_fn_ordinal(c(1, 2, 3, 2), a, b, d)
  expect_identical(sas_miss_code(r[1]), 0L)
  expect_identical(sas_miss_code(r[2]), 2L)
  expect_identical(r[3], 2)
  # -0 and 0 are equal: the first in argument order
  expect_identical(1 / r[4], 1 / 0)
  expect_identical(sas_fn_ordinal(1, 5), 5)
})

test_that("INTNX and INTCK write one NOTE per invalid row, at most 1000", {
  # an invalid interval is the numbered NOTE of argument 1
  s <- sas_session()
  s$rt <- new_rt_state()
  old <- sas_rt_active(s)
  on.exit(sas_rt_active(old))
  v <- sas_fn_intnx(c("month", "foo", "month"), c(21915, 1, 1e10), 1)
  expect_identical(v, c(21946, NA, NA))
  expect_identical(
    s$rt$notes,
    c(
      "NOTE: Argument 1 to function INTNX('foo',1,1) is invalid.",
      "NOTE: Invalid argument to function INTNX('month',10000000000,1)."
    )
  )
  expect_identical(unname(s$rt$places$math.failed), 2L)
  s$rt <- new_rt_state()
  sas_rt_active(s)
  v <- sas_fn_intnx("day", 21915, 1, c("b", "x"))
  expect_identical(v, c(21916, NA))
  expect_identical(s$rt$notes, "NOTE: Argument 4 to function INTNX('day',21915,1,'x') is invalid.")
  s$rt <- new_rt_state()
  sas_rt_active(s)
  sas_fn_intck("foo", rep(1, 1500), 2)
  expect_length(s$rt$notes, 1000L)
  expect_identical(unname(s$rt$places$math.failed), 1500L)
  expect_true(s$rt$err)
})
