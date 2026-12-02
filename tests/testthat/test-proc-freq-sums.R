test_that("the Pearson chi-square adds the cell contributions row by row in double precision", {
  tb <- matrix(c(15, 9, 6, 10, 5, 5, 13, 9, 10, 15, 10, 9), nrow = 3, byrow = TRUE)
  e <- outer(rowSums(tb), colSums(tb)) / sum(tb)
  terms <- (tb - e)^2 / e
  row_wise <- 0
  for (i in seq_len(nrow(tb))) {
    for (j in seq_len(ncol(tb))) {
      row_wise <- row_wise + terms[i, j]
    }
  }
  got <- freq_chisq(tb, seq_len(3), seq_len(4))$pchi
  expect_identical(got, row_wise)
  # the table is chosen so that the extended-precision sum() differs
  expect_false(identical(got, sum(terms)))
})

test_that("the one-way chi-square with non-integer weights uses sequential sums", {
  w <- c(1.02, 1.59, 0.9, 5.72, 3.37)
  code <- "data t; input g $ w; datalines;
a 1.02
b 1.59
c 0.9
d 5.72
e 3.37
;
run;
proc freq data=t noprint; weight w; tables g / chisq; output out=o n pchi; run;"
  old <- options(sasonr.strict = FALSE)
  on.exit(options(old))
  s <- sas_session()
  on.exit(sas_session_close(s), add = TRUE)
  # the OUTPUT statistics are outside the registry: the warning is expected
  suppressWarnings(sas_run(code, session = s))
  w_all <- sas_work(s)
  o <- w_all[[match("o", tolower(names(w_all)))]]
  names(o) <- toupper(names(o))
  n <- 0
  for (v in w) {
    n <- n + v
  }
  e <- n / 5
  x2 <- 0
  for (v in w) {
    x2 <- x2 + (v - e)^2 / e
  }
  expect_identical(o$N, n)
  expect_identical(o[["_PCHI_"]], x2)
})

test_that("the common odds ratio sums over the strata in stratum order", {
  m <- rbind(c(5, 12, 2, 2), c(2, 19, 2, 14), c(8, 15, 2, 18), c(9, 16, 17, 19), c(9, 13, 9, 9))
  tab <- array(0, dim = c(5, 2, 2))
  tab[, 1, 1] <- m[, 1]
  tab[, 2, 1] <- m[, 2]
  tab[, 1, 2] <- m[, 3]
  tab[, 2, 2] <- m[, 4]
  r <- freq_cmh_common(tab, 0.05)
  a <- m[, 1]
  cc <- m[, 2]
  b <- m[, 3]
  dd <- m[, 4]
  n <- a + b + cc + dd
  seq_add <- function(x) {
    acc <- 0
    for (v in x) {
      acc <- acc + v
    }
    acc
  }
  expect_identical(r$ormh[1], seq_add(a * dd / n) / seq_add(b * cc / n))
  expect_false(identical(r$ormh[1], sum(a * dd / n) / sum(b * cc / n)))
})

test_that("BINOMIAL with non-integer weights fails loud", {
  code <- "data t; input g $ w; datalines;
a 1.5
b 2
;
run;
proc freq data=t; weight w; tables g / binomial; run;"
  old <- options(sasonr.strict = FALSE)
  on.exit(options(old))
  expect_error(sas_run(code, on_error = "abort"), class = "sasonr_unsupported")
})
