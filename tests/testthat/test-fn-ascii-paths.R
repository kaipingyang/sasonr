# ASCII paths of the character class and character list functions: values
# that are all ASCII use one regular-expression search per value; the
# results are those of the general path.

test_that("ANY* and NOT* find class characters forward and backward", {
  expect_identical(
    sas_fn_anydigit(c("ab1", "xyz", "", " 9"), c(1, 1, 1, -5)),
    c(3, 0, 0, 2)
  )
  expect_identical(sas_fn_notalpha(c("ab1", "xyz", "", " 9")), c(3, 0, 0, 1))
  expect_identical(
    sas_fn_anyalpha("abc 12", c(0, 2, -2, 10, -10, NA, 2.7)),
    c(0, 2, 2, 0, 3, 1, 2)
  )
  expect_identical(sas_fn_anypunct(c("a]b", "a^b", "a\\b", "ab")), c(2, 2, 2, 0))
  expect_identical(sas_fn_notspace(c("   ", "  x ", "")), c(0, 3, 0))
  # a missing value takes the general path
  expect_identical(sas_fn_anydigit(c("a1", NA)), c(2, 0))
})

test_that("COUNTC counts the characters of one list for ASCII values", {
  expect_identical(sas_fn_countc(c("abcabc", "xyz", "A"), "a", "i"), c(2, 0, 1))
  expect_identical(sas_fn_countc("a b c", "a "), 3)
  expect_identical(sas_fn_countc("abc", "a", "k"), 2)
  expect_identical(sas_fn_countc(c("a1b22", ""), "", "d"), c(3, 0))
})

test_that("FINDC finds the characters of one list for ASCII values", {
  expect_identical(sas_fn_findc(c("abcabc", "xyz", "A"), "c", "b"), c(6, 0, 0))
  expect_identical(
    sas_fn_findc("abcabc", "c", c(4, -5, 0, 2.9, 100, -100)),
    c(6, 3, 0, 3, 0, 6)
  )
  expect_identical(sas_fn_findc("aBc", "b", "i"), 2)
  expect_identical(sas_fn_findc("aab", "a", "k"), 3)
})

test_that("PROPCASE capitalises after the delimiters of one list for ASCII values", {
  expect_identical(
    sas_fn_propcase(c("hello WORLD-foo (bar)", "o'neil", "", "--a--b")),
    c("Hello World-Foo (Bar)", "O'neil", "", "--A--B")
  )
  expect_identical(sas_fn_propcase("a-b c", "-"), "A-B c")
  expect_identical(sas_fn_propcase("ab cd", ""), "Ab cd")
})

test_that("PROC SQL moment statistics of a group start from its first value", {
  expect_identical(stats_sql_moment("var", c(1.5, 2, 7)), 9.25)
  m <- matrix(c(NA, 1, NA, 2, NA, 3), nrow = 2)
  k <- stats_moments(m, "sql")
  expect_identical(k$n, c(0, 3))
  expect_identical(k$css, c(NA, 2))
})
