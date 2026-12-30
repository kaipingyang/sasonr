# Character and informat functions whose arguments change from row to row:
# every row uses its own target, lists, format or pattern, in a vectorised
# step as in a row-wise one.

test_that("TRANWRD, TRANSLATE and INPUTC take their arguments row by row", {
  expect_identical(
    sas_fn_tranwrd(
      c("banana", "banana", "aaa", "abcabc"),
      c("an", "a", "a", "bc"),
      c("AN", "xy", "bb", "x")
    ),
    c("bANANa", "bxynxynxy", "bbbbbb", "axax")
  )
  expect_identical(
    sas_fn_translate(c("banana", "a b c", "banana"), c("AN", "ZZ", "N"), c("an", "c", "na")),
    c("bANANA", "a b Z", "b N N ")
  )
  expect_identical(
    sas_fn_inputc(c("banana", "banana", "abcabc", "xyz"), c("$3.", "$upcase6.", "$char3.", "$1.")),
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


test_that("TRANWRD keeps the blanks of variable targets and replacements", {
  d <- sas_run(paste(
    "data rows;",
    "infile datalines dlm='|' dsd truncover;",
    "length s $10 f $3 t $4;",
    "input s f t;",
    "length r6 $6;",
    "pad = tranwrd(s, f, t);",
    "tt = tranwrd(s, trim(f), trim(t));",
    "tn = tranwrd(s, trim(f), trimn(t));",
    "r6 = tranwrd(s, trim(f), trim(t));",
    "ltt = lengthc(tranwrd(s, trim(f), trim(t)));",
    "datalines;",
    "banana|a|xyzw",
    "a  b  c|b|",
    "aaa|a|bbbb",
    "ab ab|ab|",
    ";",
    sep = "\n"
  ))$work$rows
  expect_identical(chr_rtrim(d$pad), c("bananxyzw", "a      c", "aabbbb", ""))
  expect_identical(chr_rtrim(d$tt), c("bxyzwnxyzwnxyzw", "a     c", "bbbbbbbbbbbb", ""))
  # a replacement of zero length (TRIMN of a blank) is one blank
  expect_identical(chr_rtrim(d$tn), c("bxyzwnxyzwnxyzw", "a     c", "bbbbbbbbbbbb", ""))
  expect_identical(chr_rtrim(d$r6), c("bxyzwn", "a", "bbbbbb", ""))
  expect_identical(d$ltt, c(19, 10, 19, 8))
})
