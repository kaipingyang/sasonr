# ROUND family, INT/FLOOR/CEIL and w.d-type formats: values and display.

hex <- function(x) {
  toupper(paste(as.character(writeBin(x, raw(), size = 8L, endian = "big")), collapse = ""))
}


test_that("a subnormal literal is a syntax error", {
  expect_error(sas_run("data a; x = 1e-310; run;"), class = "sasonr_syntax_error")
})
