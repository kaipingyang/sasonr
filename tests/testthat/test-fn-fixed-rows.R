# NVALID, INDEXW, TRANSTRN and NOTALPHA, INPUT with different fields per
# row, and BESTw. of edge values (fixed expectations).

test_that("NVALID by naming rule", {
  expect_identical(
    sas_fn_nvalid(c("abc", "1abc", "my var", "_", "a b"), "v7"),
    c(1, 0, 0, 1, 0)
  )
  expect_identical(sas_fn_nvalid("my var", "any"), 1)
  expect_identical(sas_fn_nvalid("", "any"), 0)
  expect_identical(sas_fn_nvalid(c("ABC", "abc"), "upcase"), c(1, 0))
  expect_identical(sas_fn_nvalid(c("\"a b\"n", "a b"), "nliteral"), c(1, 0))
  expect_identical(sas_fn_nvalid(c("abc", "ABC", "my var"), c("V7", "upcase", "any")), c(1, 1, 1))
})

test_that("INDEXW with delimiters per row", {
  expect_identical(sas_fn_indexw("the cat sat", c("cat", "at")), c(5, 0))
  expect_identical(sas_fn_indexw("a;b;c", c("b", "c"), ";"), c(3, 5))
  expect_identical(
    sas_fn_indexw(c("cat cat", "x", "a b", "a b"), c("cat", "x", " b", "b ")),
    c(1, 1, 3, 3)
  )
  # a delimiter list with a blank and other characters is outside the exact
  # domain: fails loud under strict
  expect_error(sas_fn_indexw("abc cat", "cat", " c"), class = "sasonr_unsupported")
  expect_identical(sas_fn_indexw(c("a", "x a"), c("ab", "a")), c(0, 3))
})

test_that("TRANSTRN replaces every occurrence", {
  expect_identical(sas_fn_transtrn("banana", "an", "AN"), "bANANa")
  expect_identical(
    sas_fn_transtrn(c("aaa", "abab", "ABC"), c("a", "ab", "b"), c("bb", "x", "x")),
    c("bbbbbb", "xx", "ABC")
  )
  expect_identical(sas_fn_transtrn("abc", "x", "y"), "abc")
  expect_identical(sas_fn_transtrn("a'b", "'", "\""), "a\"b")
})

test_that("NOTALPHA with start positions per row", {
  expect_identical(
    sas_fn_notalpha(c("ab1", "abc", "a1b", "ab1", "  ab  "), c(1, 1, 3, -1, 3)),
    c(3, 0, 0, 0, 5)
  )
  expect_identical(sas_fn_notalpha(c(" ", "   "), c(1, 3)), c(1, 3))
})

test_that("INPUT reads different informats and fields per row", {
  expect_identical(sas_fn_input(c("2403", "2403"), "yymmn4."), c(23436, 23436))
  expect_identical(
    suppressWarnings(sas_fn_input(c("202403", "202413"), "yymmn6.")),
    c(23436, NA)
  )
  expect_identical(
    suppressWarnings(sas_fn_input(c("31dec2023", "29FEB2023"), "date9.")),
    c(23375, NA)
  )
  expect_identical(
    sas_fn_input(c("10:30", "25:00:00", "1:02:03.5", "-1:30"), "hhmmss8."),
    c(37800, 90000, 3723, -5400)
  )
})

test_that("BESTw. of edge values", {
  b <- function(x, ws) vapply(ws, function(w) sas_fmt_best(x, w), "", USE.NAMES = FALSE)
  expect_identical(b(-0, 4L), "   0")
  expect_identical(sas_fmt_best(c(1e15, 2^53 + 2), 16L), c("1000000000000000", "9007199254740994"))
  expect_identical(b(1 / 3, c(8L, 12L)), c("0.333333", "0.3333333333"))
  # the narrow widths below 1 in magnitude fail loud
  expect_error(sas_fmt_best(1 / 3, 4L), class = "sasonr_unsupported")
  expect_identical(b(123456789012, c(4L, 8L, 12L)), c("1E11", "1.235E11", "123456789012"))
  expect_identical(b(1e-10, 8L), "   1E-10")
  expect_identical(b(2^53 + 2, c(4L, 8L, 12L)), c("9E15", "9.007E15", "9.0071993E15"))
})
