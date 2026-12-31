# Function details: CAT/CATT/CATS of numbers, COUNTC and INDEXC modifiers, JULDATE,
# the tails of LOGSDF/SDF/LOGCDF, noncentral F and t, zero-length STRIP/TRIMN,
# SYMGET names and blank literals.

run1 <- function(stmts, setup = "") {
  res <- sas_run(paste0("data d; ", setup, " ", stmts, " e = _error_; run;"))
  res$work$d
}

test_that("CAT/CATT/CATS write numbers without leading blanks", {
  expect_equal(sas_fn_cat("x", 1), "x1")
  expect_equal(sas_fn_cat("a", NA_real_, "b"), "a.b")
  expect_equal(sas_fn_catt("x", 3), "x3")
  d <- run1("r1 = cat('x', 1); r2 = cat('a', ., 'b'); r3 = cat('a', '', 'b'); r4 = catt('x', 3);")
  expect_equal(c(d$r1, d$r2, d$r3, d$r4), c("x1", "a.b", "a b", "x3"))
})

test_that("COUNTC V modifier counts characters not in the list; INDEXC takes several excerpts", {
  expect_equal(sas_fn_countc("abc", "ab", "v"), 1)
  expect_equal(sas_fn_indexc("abc", "x", "yz"), 0)
  expect_equal(sas_fn_indexc("abc", "x", "c"), 3)
  d <- run1("r = indexc('abc', 'x', 'c');")
  expect_equal(d$r, 3)
})


test_that("FINV: missing from p = 0.999999 on, fail loud where the result is not known", {
  expect_equal(lenient(sas_fn_finv(0.9999989999999, 2, 10)), 74.244658039, tolerance = 1e-10)
  expect_warning(v <- lenient(sas_fn_finv(0.999999, 2, 10)), class = "sasonr_data_error")
  expect_true(is.na(v))
  d <- lenient(run1("r = finv(0.999999, 30, 100, 5);"))
  expect_true(is.na(d$r))
  expect_identical(d$e, 1)
  # far lower tail, small or huge degrees of freedom: not determined, also
  # with sasonr.strict = FALSE
  expect_error(lenient(sas_fn_finv(1e-300, 2, 10, 1)), class = "sasonr_unsupported")
  expect_error(lenient(sas_fn_finv(0.5, 0.1, 10)), class = "sasonr_unsupported")
  expect_error(lenient(run1("r = finv(1e-300, 2, 10, 1);")), class = "sasonr_unsupported")
})


test_that("zero-length results of STRIP and TRIMN have LENGTHC 0", {
  expect_equal(sas_fn_lengthc(sas_fn_strip("   ")), 0)
  expect_equal(sas_fn_lengthc(sas_fn_trimn("   ")), 0)
  d <- run1("r1 = lengthc(strip('   ')); r2 = lengthc(trimn('   ')); r3 = lengthc(trim('   '));")
  expect_equal(c(d$r1, d$r2, d$r3), c(0, 0, 1))
})

test_that("SYMGET: a name with a leading blank is invalid", {
  res <- sas_run(
    "%let mv = hello;\ndata d; r1 = symget('mv'); r2 = symget(' mv '); e = _error_; run;"
  )
  expect_equal(res$work$d$r1, "hello")
  expect_equal(res$work$d$r2, "")
  expect_equal(res$work$d$e, 1)
  expect_true(any(grepl("Invalid argument to function SYMGET(' mv ')", msgs(res), fixed = TRUE)))
})
