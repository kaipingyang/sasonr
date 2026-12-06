# The one-number branches of the comparisons and of sas_true() (row-wise
# code) give what the general branch gives.

test_that("comparisons of two numbers agree with the general branch", {
  vals <- list(0, -0, 1, -1, 0.5, 1e308, -1e308, 2.5e-308, NA_real_, sas_missing(".A"))
  ops <- list(
    sas_eq = `==`,
    sas_ne = `!=`,
    sas_lt = `<`,
    sas_le = `<=`,
    sas_gt = `>`,
    sas_ge = `>=`
  )
  for (nm in names(ops)) {
    f <- get(nm, asNamespace("sasonr"))
    for (a in vals) {
      for (b in vals) {
        one <- f(a, b)
        # the vector form takes the general branch
        gen <- f(c(a, a), c(b, b))[1]
        expect_identical(one, gen, info = paste(nm, format(a), format(b)))
        expect_identical(one, as.numeric(ops[[nm]](sasonr:::sas_cmp(c(a, a), c(b, b))[1], 0L)))
      }
    }
  }
})

test_that("sas_true() of one number agrees with the general branch", {
  for (x in list(0, -0, 1, -2.5, 1e308, NA_real_, sas_missing(".B"))) {
    expect_identical(sas_true(x), sas_true(c(x, x))[1], info = format(x))
  }
  expect_error(sas_true(4.9e-324), class = "sasonr_unsupported")
})

test_that("the rewritten row loop computes a character literal once", {
  st <- new.env()
  st$readers <- list()
  code <- quote(pdv$flag <- sas_as_char("Y", 3L))
  out <- frame_specialize(code, new.env(), st)
  expect_identical(out, quote(pdv$flag <- "Y  "))
  # a value sas_as_char() refuses stays a call
  code2 <- quote(pdv$flag <- sas_as_char("Y", -1))
  expect_identical(frame_specialize(code2, new.env(), st), code2)
})
