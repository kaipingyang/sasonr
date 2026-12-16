# The third batch of vectorised functions: MEDIAN and PCTL of extreme
# values and zeros, STD and KURTOSIS of vectors (fixed expectations).

impl3 <- function(name) fn_layer_impl[[name]]

test_that("MEDIAN rounds the sum of the two middle values once", {
  hex <- function(h) {
    vapply(
      h,
      function(s) {
        readBin(
          as.raw(strtoi(substring(s, seq(1, 15, 2), seq(2, 16, 2)), 16L)),
          "double",
          endian = "big"
        )
      },
      0
    )
  }
  x <- unname(hex(c("3FE5C50B49700000", "4102995998600000", "40C0500D76800000")))
  y <- unname(hex(c("3D32C40042FAC281", "401938555DB14002", "3D70011F2CEB2383")))
  expect_identical(
    impl3("median")(x, y),
    unname(hex(c("3FD5C50B49700259", "40F2998C090ABB63", "40B0500D76800001")))
  )
  expect_identical(impl3("median")(x, y), (x + y) / 2)
  # two negative zeros: -0
  expect_identical(1 / impl3("median")(-0, -0), -Inf)
  expect_identical(1 / impl3("median")(-0, 0), Inf)
})

test_that("order statistics: overflow is an invalid argument, mixed zeros fail loud", {
  withr::local_options(sasonr.strict = TRUE)
  expect_warning(
    r <- sas_fn_median(1e308, 1e308),
    "Invalid argument to function MEDIAN",
    class = "sasonr_data_error"
  )
  expect_identical(r, NA_real_)
  expect_warning(r <- sas_fn_median(1e308, -1e308, 1e308, 1e308), "Invalid argument")
  expect_identical(r, NA_real_)
  expect_warning(
    r <- sas_fn_pctl(25, 1e308, 1e308, 1e308, 1e308),
    "Invalid argument to function PCTL"
  )
  expect_identical(r, NA_real_)
  expect_identical(sas_fn_median(1e308, 1e300, 1), 1e300)
  expect_identical(sas_fn_pctl(50, -1.7e308, -1.7e308, 1, 2), (-1.7e308 + 1) / 2)
  # which of several zeros of both signs is the result is not established
  expect_error(sas_fn_median(0, 0, -0, -1, 1), class = "sasonr_strict_error")
  expect_error(sas_fn_largest(2, 0, -2, -0, -1), class = "sasonr_strict_error")
  expect_error(sas_fn_smallest(3, 0, -2, -0, -1), class = "sasonr_strict_error")
  expect_error(sas_fn_pctl(50, 0, -0, -0), class = "sasonr_strict_error")
  expect_identical(1 / sas_fn_pctl(50, 0, -0), Inf)
  expect_error(sas_fn_median(-0, -0, 0, 1), class = "sasonr_strict_error")
  expect_error(sas_fn_median(5e-324, 0), class = "sasonr_unsupported")
  # determined: the mean of -0 and 0, one sign only, a non-zero result
  expect_identical(1 / sas_fn_median(-0, 0), Inf)
  expect_identical(1 / sas_fn_median(-0, 0, 1, -1), Inf)
  expect_identical(1 / sas_fn_median(-0, -0, 1), -Inf)
  expect_identical(sas_fn_largest(1, 0, -0, 3), 3)
  expect_identical(sas_fn_median(c(1, 0), c(2, 0), c(3, 5)), c(2, 0))
})

test_that("STD of a vector with missing values in a row", {
  withr::local_options(sasonr.strict = FALSE)
  v <- sas_fn_std(c(NA, 18.4), c(-202.3, 67.9), c(109.6, 53.3), c(-47.1, -112.2))
  expect_identical(v, c(sas_fn_std(NA, -202.3, 109.6, -47.1), sas_fn_std(18.4, 67.9, 53.3, -112.2)))
  k <- sas_fn_kurtosis(c(NA, 1, 2), c(2, 5, 1), c(4, 2, 9), c(8, 7, 3), c(1, NA, 4))
  expect_identical(
    k,
    c(sas_fn_kurtosis(2, 4, 8, 1), sas_fn_kurtosis(1, 5, 2, 7), sas_fn_kurtosis(2, 1, 9, 3, 4))
  )
})
