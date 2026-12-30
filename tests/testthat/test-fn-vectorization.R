# Vectorized semantics and linearity guard tests for GCD, LCM, REVERSE, RANK,
# BYTE, WHICHN, WHICHC, CHOOSEN, CHOOSEC, GEOMEAN, HARMEAN and CATX.

test_that("BYTE of a value between 0 and 1 is an empty string on its own row", {
  expect_identical(
    lenient(sas_fn_byte(c(0.3, 65, 0.999, 66))),
    c("", "A", "", "B")
  )
  expect_identical(lenient(sas_fn_byte(0.5)), "")
  expect_identical(
    lenient(sas_fn_byte(c(0, -0, 0.5, 255.5))),
    c(" ", " ", "", " ")
  )
  prog <- "data a; input x @@; y = byte(x); datalines;\n0.3 65 66 0.7 67\n;\nrun;"
  for (level in c("auto", "L3")) {
    r <- suppressWarnings(lenient(sas_run(prog, level = level)))
    expect_identical(r$work$a$y, c("", "A", "B", "", "C"))
  }
  r <- suppressWarnings(lenient(sas_run("data a; y = byte(0.5); z = byte(66); run;")))
  expect_identical(c(r$work$a$y, r$work$a$z), c("", "B"))
})
