# Vector arguments: a call over several rows gives, row by row, what a call
# per row gives (values, and whether the call fails).

per_row <- function(f, ...) {
  args <- list(...)
  n <- max(lengths(args))
  unlist(lapply(seq_len(n), function(i) {
    suppressWarnings(do.call(f, lapply(args, function(a) if (length(a) == 1L) a else a[i])))
  }))
}

test_that("NVALID: a blank option (or NA) in one row leaves the other rows", {
  x <- c("abc", "_a1", "1abc")
  o <- c("v7", NA, "any")
  r <- suppressWarnings(sas_fn_nvalid(x, o))
  expect_identical(r, per_row(sas_fn_nvalid, x, o))
  # a character NA is the blank option: the default V7 rules
  expect_identical(r, c(1, 1, 1))
})

test_that("WEEK: a missing descriptor in one row leaves the other rows", {
  r <- suppressWarnings(sas_fn_week(c(23450, 23450), c("v", NA)))
  expect_identical(r, per_row(sas_fn_week, c(23450, 23450), c("v", NA)))
  expect_identical(r[2], NA_real_)
})

test_that("CDF, PDF, SDF and QUANTILE take the distribution of each row", {
  withr::local_options(sasonr.strict = FALSE)
  suppressWarnings({
    d <- c("POISSON", "T", "NORMAL", NA)
    x <- c(2, 2, 1.96, 1)
    p <- c(1.5, 5, 0, 1)
    for (f in list(
      sas_fn_cdf,
      sas_fn_sdf,
      sas_fn_pdf,
      sas_fn_logcdf,
      sas_fn_logsdf,
      sas_fn_logpdf
    )) {
      expect_identical(f(d, x, p), per_row(f, d[-4], x[-4], p[-4]) |> c(NA_real_))
    }
    expect_identical(
      sas_fn_quantile(c("T", "CHISQ"), c(0.975, 0.95), c(10, 3)),
      c(sas_fn_quantile("T", 0.975, 10), sas_fn_quantile("CHISQ", 0.95, 3))
    )
    # one distribution for every row: one call
    expect_identical(sas_fn_cdf("NORMAL", c(0, 1.96)), stats::pnorm(c(0, 1.96)))
  })
})

test_that("the argument domain of the distribution functions is decided per row", {
  withr::local_options(sasonr.strict = TRUE)
  # 1E16 is outside the exact domain for the row that names a distribution;
  # the unknown name of the first row does not decide for the second
  expect_error(sas_fn_cdf(c("ZZZ", "NORMAL"), 1e16), class = "sasonr_strict_error")
})

test_that("VERIFY takes the characters of each row's set", {
  x <- c("abc123", "aaa", "ab ")
  s <- c("abc", "a", NA)
  expect_identical(sas_fn_verify(x, s), per_row(sas_fn_verify, x, s))
  expect_identical(sas_fn_verify(x, s)[1:2], c(4, 0))
  # one set for every row
  expect_identical(sas_fn_verify(x, "abc"), c(4, 0, 3))
  expect_identical(sas_fn_verify(c("abcd", "abcd"), c("ab", "abcd"), "c"), c(4, 0))
})


test_that("CATS decides the text of each number by itself", {
  x <- c(1.5e-6, 1, 123456789012345)
  expect_identical(cat_num_text(x), vapply(x, cat_num_text, ""))
  # a whole number in another row does not send 2.5E-7 through BEST32.
  expect_identical(cat_num_text(c(2.5e-7, 1)), c("2.5E-7", "1"))
  expect_identical(
    cat_num_text(c(1, 123456789012345, 0.5)),
    vapply(c(1, 123456789012345, 0.5), cat_num_text, "")
  )
})

test_that("SUBSTRN with an infinite position or length fails loud with its own message", {
  for (a in list(list(Inf, 1), list(-Inf, 1), list(1, Inf), list(1, -Inf))) {
    expect_error(
      sas_fn_substrn("abc", a[[1]], a[[2]]),
      "SUBSTRN with an infinite position or length",
      class = "sasonr_unsupported"
    )
  }
  expect_error(sas_fn_substrn("abc", -Inf), "infinite position", class = "sasonr_unsupported")
  expect_identical(sas_fn_substrn("abc", 2, 5), "bc")
})
