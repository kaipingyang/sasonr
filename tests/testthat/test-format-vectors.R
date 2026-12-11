# $QUOTEw. and $HEXw. write a whole vector at once; each value's text is the
# one it has on its own.

test_that("$QUOTEw. cuts each value so that the closing quote fits", {
  x <- c("abc", "a\"b", " ", "  ab ")
  q4 <- sas_format(x, sas_fmt_text("$quote4."))
  expect_identical(q4, c("\"ab\"", "\"a\" ", "\"\"  ", "\"  \""))
  q5 <- sas_format(x, sas_fmt_text("$quote5."))
  expect_identical(q5, c("\"abc\"", "\"a\"\"\"", "\"\"   ", "\"  a\""))
  q10 <- chr_rtrim(sas_format(x, sas_fmt_text("$quote10.")))
  expect_identical(q10, c("\"abc\"", "\"a\"\"b\"", "\"\"", "\"  ab\""))
})

test_that("$HEXw. writes the bytes of each value up to the width", {
  x <- c("abc", " ", "a", "MiXeD")
  expect_identical(sas_format(x, sas_fmt_text("$hex1.")), c("6", "2", "6", "4"))
  expect_identical(sas_format(x, sas_fmt_text("$hex2.")), c("61", "20", "61", "4D"))
  expect_identical(
    sas_format(x, sas_fmt_text("$hex6.")),
    c("616263", "20    ", "61    ", "4D6958")
  )
  expect_identical(
    chr_rtrim(sas_format(x, sas_fmt_text("$hex10."))),
    c("616263", "20", "61", "4D69586544")
  )
})
