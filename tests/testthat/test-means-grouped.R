bits_na <- function(x) {
  x <- as.double(x)
  x[is.na(x)] <- NA_real_
  writeBin(x, raw())
}

test_that("means_grouped_stats() equals means_cell_stats() cell by cell", {
  set.seed(7)
  pools <- list(
    function(n) round(rnorm(n, 50, 10), 2),
    function(n) sample(c(0.1, 0.2, 0.3, 1.1), n, TRUE),
    function(n) sample(c(0, -0, 1, -1), n, TRUE),
    function(n) sample(c(1e16, 1, -1e16, 3), n, TRUE),
    function(n) rep(123456.789, n) + sample(c(0, 1e-11), n, TRUE),
    function(n) sample(c(1e150, 1, 2), n, TRUE)
  )
  plain <- means_grouped_plain
  checked <- 0L
  names_ok <- logical(1200L)
  bits_ok <- logical(1200L)
  for (it in 1:120) {
    n <- sample(c(1:8, 40), 1)
    gid <- sort(sample(sample(1:5, 1), n, TRUE))
    gid <- match(gid, unique(gid))
    G <- max(gid)
    x <- pools[[1 + it %% length(pools)]](n)
    x[runif(n) < 0.15] <- NA
    stats <- unique(c(sample(plain, 8), if (it %% 4 == 0) c("lclm", "uclm")))
    sp <- list(
      vardef = if (it %% 3 == 0) "n" else "df",
      alpha = 0.05,
      two_sided = it %% 2 == 0,
      qntldef = 1 + it %% 5,
      exclnpwgt = FALSE
    )
    g <- means_grouped_stats(x, gid, G, NULL, stats, sp)
    for (k in which(!g$bad)) {
      r <- which(gid == k)
      old <- means_cell_stats(x[r], rep(1, length(r)), NULL, stats, sp, sp$two_sided)
      names_ok[checked + 1L] <- identical(names(old), colnames(g$value))
      bits_ok[checked + 1L] <- identical(bits_na(g$value[k, ]), bits_na(old))
      checked <- checked + 1L
    }
  }
  expect_gt(checked, 150L)
  expect_lt(checked, 1200L)
  expect_equal(which(!(names_ok[seq_len(checked)])), integer(), ignore_attr = TRUE)
  expect_equal(which(!(bits_ok[seq_len(checked)])), integer(), ignore_attr = TRUE)
})

test_that("cells the grouped kernel does not take are flagged", {
  sp <- list(vardef = "df", alpha = 0.05, two_sided = TRUE, qntldef = 5L)
  # values beyond 1E140 (the one-cell kernel fails loud)
  g <- means_grouped_stats(c(1, 2, 1e150, 3), c(1L, 1L, 2L, 2L), 2L, NULL, c("mean", "std"), sp)
  expect_identical(g$bad, c(FALSE, TRUE))
  # a 0 median of data with -0
  g <- means_grouped_stats(c(-0, 0, 0), c(1L, 1L, 1L), 1L, NULL, "median", sp)
  expect_true(g$bad)
  # WEIGHT, MODE and frequencies other than 1 go to the one-cell kernel
  expect_equal(
    which(!(means_grouped_stats(1:3, rep(1L, 3), 1L, NULL, "mode", sp)$bad)),
    integer(),
    ignore_attr = TRUE
  )
  expect_true(means_grouped_stats(c(1, 2), c(1L, 1L), 1L, c(1, 2), "sum", sp)$bad)
  expect_true(means_grouped_stats(c(1, 2), c(1L, 1L), 1L, NULL, "sum", c(sp, weight = "w"))$bad)
})

test_that("a cell of one value keeps the sign of its zero sum before the +0 rule", {
  sp <- list(vardef = "df", alpha = 0.05, two_sided = TRUE, qntldef = 5L)
  g <- means_grouped_stats(c(-0, 5, -0), c(1L, 2L, 3L), 3L, NULL, c("sum", "min"), sp)
  expect_identical(1 / g$value[, "min"], c(-Inf, 0.2, -Inf))
  expect_identical(1 / g$value[, "sum"], c(Inf, 0.2, Inf))
})
