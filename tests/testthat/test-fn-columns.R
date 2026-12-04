# Character and informat functions whose arguments change from row to row:
# every row uses its own target, lists, format or pattern, in a vectorised
# step as in a row-wise one.

test_that("TRANWRD, TRANSLATE and INPUTC take their arguments row by row", {
  expect_identical(
    sas_f_tranwrd(
      c("banana", "banana", "aaa", "abcabc"),
      c("an", "a", "a", "bc"),
      c("AN", "xy", "bb", "x")
    ),
    c("bANANa", "bxynxynxy", "bbbbbb", "axax")
  )
  expect_identical(
    sas_f_translate(c("banana", "a b c", "banana"), c("AN", "ZZ", "N"), c("an", "c", "na")),
    c("bANANA", "a b Z", "b N N ")
  )
  expect_identical(
    sas_f_inputc(c("banana", "banana", "abcabc", "xyz"), c("$3.", "$upcase6.", "$char3.", "$1.")),
    c("ban", "BANANA", "abc", "x")
  )
  d <- sas_run(paste(
    "data rows;",
    "infile datalines dlm='|' dsd truncover;",
    "length s $12 f t $4 fmt $10;",
    "input s f t fmt;",
    "tw = tranwrd(s, trim(f), trim(t));",
    "tl = translate(s, trim(t), trim(f));",
    "ic = inputc(s, trim(fmt));",
    "lw = lengthc(tranwrd(s, trim(f), trim(t)));",
    "datalines;",
    "banana|an|AN|$3.",
    "banana|a|xy|$upcase6.",
    "a b c|c|ZZ|$upcase.",
    "abcabc|abc||$upcase4.",
    "mixedCase|e|E|$upcase9.",
    ";",
    sep = "\n"
  ))$work$rows
  expect_identical(chr_rtrim(d$tw), c("bANANa", "bxynxynxy", "a b ZZ", "", "mixEdCasE"))
  expect_identical(chr_rtrim(d$tl), c("bANANA", "bxnxnx", "a b Z", "", "mixEdCasE"))
  expect_identical(chr_rtrim(d$ic), c("ban", "BANANA", "A B C", "ABCA", "MIXEDCASE"))
  expect_identical(d$lw, c(12, 15, 13, 8, 12))
})

test_that("INDEXC, PRXMATCH and PRXCHANGE take their arguments row by row", {
  expect_identical(
    sas_f_indexc(c("abcdef", "abc", "abc", "ABC"), c("fd", "x", "x", "b"), c("", "yz", "c", "")),
    c(4, 0, 3, 0)
  )
  expect_identical(
    sas_f_prxmatch(c("/b+/", "/z/", "/B/i", "/^a/"), c("abbc", "abc", "abc", " abc")),
    c(2, 0, 2, 0)
  )
  expect_identical(
    sas_f_prxchange(
      c("s/a/X/", "s/a/X/", "s/(\\w+) (\\w+)/$2 $1/", "s/x/y/i"),
      c(-1, 1, -1, -1),
      c("banana", "banana", "hello world", "XxX")
    ),
    c("bXnXnX", "bXnana", "world hello", "yyy")
  )
})

test_that("INPUTN and PUTN take a format per row", {
  # 'abc' is invalid data for 8.: a missing value and the NOTE
  expect_warning(
    v <- sas_f_inputn(
      c("123", "1,234", "2024-03-15", "15MAR2024", "abc"),
      c("8.", "comma8.", "yymmdd10.", "date9.", "8.")
    ),
    "Mathematical operations could not be performed",
    class = "sasonr_data_error"
  )
  expect_identical(v, c(123, 1234, 23450, 23450, NA))
  expect_identical(
    trimws(sas_f_putn(
      c(3.14159, 1234567, -1, 0.5, 23450),
      c("8.2", "comma10.", "z5.", "percent8.", "date9.")
    )),
    c("3.14", "1,234,567", "-0001", "50%", "15MAR2024")
  )
})
