# PROC PRINT on the PROC registry: layout rule and the statements it supports.

pr_have <- "
data have;
  input grp $ sub $ x y;
  label x='X value' y='Y value';
  datalines;
a s1 1 10
a s2 2 20
b s1 3 30
b s2 4 40
;
run;
"
pr_lst <- function(code) {
  l <- sas_run(paste0(pr_have, code))$listing
  l[nzchar(l)]
}

test_that("fields are centred with floor, numbers right- and characters left-aligned", {
  expect_identical(
    pr_lst("proc print data=have; run;"),
    c(
      "Obs    grp    sub    x     y",
      " 1      a     s1     1    10",
      " 2      a     s2     2    20",
      " 3      b     s1     3    30",
      " 4      b     s2     4    40"
    )
  )
})

test_that("a two-line heading centres its field with ceiling", {
  expect_identical(
    pr_lst("proc print data=have label; var x y; run;")[1:3],
    c(
      "         X        Y",
      "Obs    value    value",
      " 1       1        10"
    )
  )
  expect_identical(
    pr_lst("data b; set have; label x='A*b'; run; proc print data=b split='*'; var x; run;")[1:2],
    c(
      "       A",
      "Obs    b"
    )
  )
})

test_that("OBS=, NOOBS, ID and N", {
  expect_identical(pr_lst("proc print data=have obs='Row'; var x; run;")[1], "Row    x")
  expect_identical(pr_lst("proc print data=have noobs; var x; run;")[1:2], c("x", "1"))
  expect_identical(
    pr_lst("proc print data=have; id sub; var x; run;")[1:2],
    c("sub    x", "s1     1")
  )
  expect_identical(utils::tail(pr_lst("proc print data=have n; run;"), 1), "N = 4")
})

test_that("BY pages keep the observation numbers; SUM adds subtotals and the grand total", {
  l <- pr_lst(
    "proc sort data=have; by grp; run; proc print data=have; by grp; sum x; sumby grp; var sub x; run;"
  )
  expect_identical(
    l,
    c(
      "grp=a",
      "Obs    sub    x",
      "  1    s1     1",
      "  2    s2     2",
      "---           -",
      "grp           3",
      "grp=b",
      "Obs    sub     x",
      "  3    s1      3",
      "  4    s2      4",
      "---           --",
      "grp            7",
      "              ==",
      "              10"
    )
  )
  expect_identical(
    utils::tail(pr_lst("proc print data=have; sum x y; run;"), 2),
    c(
      "                     ==    ===",
      "                     10    100"
    )
  )
})

test_that("an empty data set prints nothing", {
  expect_identical(pr_lst("proc print data=have(where=(x > 9)); run;"), character())
})

test_that("PROC PRINT outside the supported rules fails loud", {
  fails <- function(code) expect_error(sas_run(paste0(pr_have, code)), class = "sasonr_unsupported")
  fails("proc print data=have; sum grp; run;")
  fails("proc print data=have; sum x; var y; run;")
  fails("proc print data=have n; sum x; run;")
  fails("proc print data=have; by grp sub; sum x; run;")
  fails("proc print data=have; id sub grp; run;")
  fails("data b; set have; label x='a b c d e f'; run; proc print data=b label; var x; run;")
  fails("proc print data=have double; run;")
})

test_that("a heading piece still longer than the column splits again at an underscore", {
  r <- sas_run(
    "options nocenter; data h; abcd_efgh_ijkl = 1; Var_Mean_Std_Dev = 1; run; proc print data=h; run;"
  )
  lst <- r$listing
  expect_identical(
    lst[1:3],
    c("       abcd_", "       efgh_    Var_Mean_", "Obs     ijkl     Std_Dev")
  )
})

test_that("a name with one lowercase-uppercase change splits only when longer than 4 and its values", {
  lst <- sas_run("options nocenter; data h; AbCd = 1; run; proc print data=h; run;")$listing
  expect_true("Obs    AbCd" %in% lst)
  expect_error(
    sas_run("data h; AbCdEf = 1; run; proc print data=h; run;"),
    class = "sasonr_unsupported"
  )
})

test_that("column positions: formatted numbers right-align the heading, unformatted ones centre rounding up, characters rounding down", {
  lst <- function(code) {
    x <- sas_run(paste("options nocenter;", code))$listing
    x[nzchar(x)]
  }
  expect_identical(
    lst("data a; a = 1.5; format a 6.2; run; proc print data=a noobs; run;"),
    c("     a", "  1.50")
  )
  expect_identical(lst("data a; abc = 1234; run; proc print data=a noobs; run;"), c(" abc", "1234"))
  expect_identical(lst("data a; abcd = 12; run; proc print data=a noobs; run;"), c("abcd", " 12"))
  expect_identical(
    lst("data a; length abcde $ 8; abcde = 'xy'; run; proc print data=a noobs; run;"),
    c("abcde", " xy")
  )
})

test_that("PRINT keeps a sign position in unformatted numeric fields and places narrow headings by the spread of the values", {
  lst <- sas_run(
    "data d; input a e; datalines;\n.\n.\n10 1.5\n20 -2\n-5 3\n;\nrun; proc print data=d noobs; run;"
  )$listing
  lst <- lst[nzchar(lst)]
  expect_equal(lst, c("  a      e", "  .      .", " 10     1.5", " 20    -2.0", " -5     3.0"))
  lst <- sas_run("data d; a = 123; run; proc print data=d noobs; run;")$listing
  expect_equal(lst[nzchar(lst)], c(" a", "123"))
})

test_that("a table too wide for the line is split into column panels, the ID column in each", {
  vars <- sprintf("v%02d", 1:16)
  code <- paste0(
    "options nocenter ls=80; data have; length ",
    paste(vars, collapse = " "),
    " $8; ",
    paste0(vars, "='xxxxxx';", collapse = " "),
    " run; proc print data=have noobs; id v01; run;"
  )
  l <- sas_run(code)$listing
  l <- l[nzchar(l)]
  expect_identical(l[1], paste(c(" v01", sprintf(" v%02d", 2:9)), collapse = "     "))
  expect_identical(
    l[3],
    paste0(" v01      v10", paste0("       ", sprintf("v%02d", 11:16), collapse = ""))
  )
  expect_identical(l[4], paste0("xxxxxx   xxxxxx", strrep("    xxxxxx", 6)))
})

test_that("names wider than one-position values are written down the columns", {
  vars <- sprintf("c%02d", 1:24)
  code <- paste0(
    "options nocenter ls=80; data have; length ",
    paste(vars, collapse = " "),
    " $6; ",
    paste0(vars, "='x';", collapse = " "),
    " run; proc print data=have noobs; run;"
  )
  l <- sas_run(code)$listing
  l <- l[nzchar(l)]
  expect_identical(
    l[1:4],
    c(
      paste(rep("c", 24), collapse = "  "),
      paste(substr(vars, 2, 2), collapse = "  "),
      paste(substr(vars, 3, 3), collapse = "  "),
      paste(rep("x", 24), collapse = "  ")
    )
  )
  # more than one observation in panels is not supported
  code2 <- paste0(
    "options nocenter ls=80; data have; length ",
    paste(vars, collapse = " "),
    " $6; ",
    paste0(vars, "='xxxxxx';", collapse = " "),
    " output; output; run; proc print data=have noobs; run;"
  )
  expect_error(sas_run(code2), class = "sasonr_unsupported")
})

test_that("the Obs field is as wide as the observations of the input data set", {
  code <- paste(
    sep = "\n",
    "options nocenter;",
    "data d; do i = 1 to 30; output; end; run;",
    "proc print data=d(obs=2); run;"
  )
  l <- sas_run(code)$listing
  l <- l[nzchar(trimws(l))]
  expect_identical(l, c("Obs    i", "  1    1", "  2    2"))
})

test_that("special missing values count in the heading of a numeric column", {
  code <- paste(
    sep = "\n",
    "options nocenter;",
    "data d; input a b; datalines;",
    "100 100",
    ".A 200",
    ".Z .",
    "; run;",
    "proc print data=d noobs; run;"
  )
  l <- sas_run(code)$listing
  l <- l[nzchar(trimws(l))]
  expect_identical(l, c("  a     b", "100    100", "  A    200", "  Z      ."))
})

test_that("character values keep the leading blanks only some of them have", {
  code <- paste(
    sep = "\n",
    "options nocenter;",
    "data d; length s $ 8 u $ 12;",
    "s = '  ab'; u = put(42, best12.); output;",
    "s = 'abcd'; u = put(3.14159, best12.); output;",
    "run;",
    "proc print data=d noobs; run;"
  )
  l <- sas_run(code)$listing
  l <- l[nzchar(trimws(l))]
  expect_identical(l, c(" s         u", "  ab         42", "abcd    3.14159"))
})

test_that("a formatted character column is as wide as its format", {
  code <- paste(
    sep = "\n",
    "options nocenter;",
    "data d; length cf $ 6; input cf $ n; format cf $5.; datalines;",
    "ab 1",
    "abc 22",
    "; run;",
    "proc print data=d noobs; run;"
  )
  l <- sas_run(code)$listing
  l <- l[nzchar(trimws(l))]
  expect_identical(l, c("cf        n", "ab        1", "abc      22"))
})

test_that("headings over numbers under user-defined formats follow their labels", {
  code <- paste(
    sep = "\n",
    "options nocenter;",
    "proc format; value rng .A-.C = 'A to C' .D = 'D' . = 'Dot' other = 'Other'; run;",
    "data d; input x; datalines;",
    ".A",
    ".D",
    "1",
    "; run;",
    "proc print data=d noobs; format x rng.; run;"
  )
  l <- sas_run(code)$listing
  l <- l[nzchar(trimws(l))]
  expect_identical(l, c("x", "A to C", "D", "Other"))
})

test_that("a two-line heading as wide as a formatted field is centred", {
  code <- paste(
    sep = "\n",
    "options nocenter;",
    "data d; input v; label v = 'Analysis*Value'; format v 8.2; datalines;",
    "10.5",
    "; run;",
    "proc print data=d noobs split='*'; run;"
  )
  l <- sas_run(code)$listing
  l <- l[nzchar(trimws(l))]
  expect_identical(l, c("Analysis", " Value", "   10.50"))
})

test_that("with BY and SUM the BY label widens the Obs field of every group", {
  code <- paste(
    sep = "\n",
    "options nocenter;",
    "data d; input grp $ x; datalines;",
    "A 1",
    "A 2",
    "B 3",
    "; run;",
    "proc print data=d; by grp; sum x; run;"
  )
  l <- sas_run(code)$listing
  l <- l[nzchar(trimws(l))]
  expect_identical(l[grep("^grp=B", l) + 2L], "  3    3")
})

test_that("a BY group of one observation keeps the Obs field the BY label widens", {
  code <- paste(
    sep = "\n",
    "options nocenter;",
    "data b1; input category $ x; datalines;",
    "A 1",
    "A 2",
    "B 3",
    "; run;",
    "proc print data=b1; by category; sum x; run;"
  )
  l <- sas_run(code)$listing
  l <- l[nzchar(trimws(l))]
  expect_identical(
    l,
    c(
      "category=A",
      "     Obs    x",
      "       1    1",
      "       2    2",
      "--------    -",
      "category    3",
      "category=B",
      "     Obs    x",
      "       3    3",
      "            =",
      "            6"
    )
  )
})

test_that("the Obs field counts the observations WHERE and FIRSTOBS= skip", {
  base <- "options nocenter; data w; do i = 1 to 20; output; end; run;"
  l <- sas_run(paste(base, "proc print data=w; where i < 4; run;"))$listing
  l <- l[nzchar(trimws(l))]
  expect_identical(l, c("Obs    i", "  1    1", "  2    2", "  3    3"))
  l <- sas_run(paste(base, "proc print data=w(firstobs=3 obs=5); run;"))$listing
  l <- l[nzchar(trimws(l))]
  expect_identical(l, c("Obs    i", "  3    3", "  4    4", "  5    5"))
})

test_that("the Obs heading is right-aligned over a field of four digits", {
  code <- "options nocenter; data big; do i = 1 to 1200; output; end; run; proc print data=big(obs=3); run;"
  l <- sas_run(code)$listing
  l <- l[nzchar(trimws(l))]
  expect_identical(l, c(" Obs    i", "   1    1", "   2    2", "   3    3"))
})

test_that("the number of observations of a member that is not found is unknown", {
  # PROC PRINT fails loud on the Obs column of such an input (a view)
  expect_identical(rt_member_nobs("no_such_member"), NA_real_)
})

test_that("leading blanks are shared within a BY group", {
  code <- paste(
    "options nocenter;",
    "data l2; length g $ 1 s $ 8;",
    "g = 'a'; s = '  ab'; output; g = 'a'; s = '  cd'; output;",
    "g = 'b'; s = 'xy'; output;",
    "run;",
    "proc print data=l2 noobs; by g; run;"
  )
  l <- sas_run(code)$listing
  l <- l[nzchar(trimws(l))]
  expect_identical(l, c("g=a", "s", "ab", "cd", "g=b", "s", "xy"))
  code <- paste(
    "options nocenter;",
    "data l1; length s $ 8; s = '   ab'; output; s = 'abcd'; output; run;",
    "proc print data=l1 noobs; run;"
  )
  l <- sas_run(code)$listing
  l <- l[nzchar(trimws(l))]
  expect_identical(l, c("  s", "   ab", "abcd"))
})

test_that("a user-defined character format sizes its column", {
  code <- paste(
    sep = "\n",
    "options nocenter;",
    "proc format; value $sexf 'M' = 'Male' 'F' = 'Female'; run;",
    "data f1; length sx $ 1 c3 $ 3; input sx $ c3 $; datalines;",
    "M ab",
    "F abc",
    "; run;",
    "proc print data=f1 noobs; format sx $sexf. c3 $10.; run;"
  )
  l <- sas_run(code)$listing
  l <- l[nzchar(trimws(l))]
  expect_identical(l, c("  sx      c3", "Male      ab", "Female    abc"))
})

test_that("two-line headings over formatted fields", {
  code <- paste(
    sep = "\n",
    "options nocenter;",
    "data s1; input a b c;",
    "label a = 'Ab*Cd' b = 'Abcd*Ef' c = 'Abcdef*G';",
    "format a 4.1 b 4.1 c 4.1; datalines;",
    "1.5 2.5 3.5",
    "; run;",
    "proc print data=s1 noobs split='*'; run;"
  )
  l <- sas_run(code)$listing
  l <- l[nzchar(trimws(l))]
  expect_identical(l, c("  Ab    Abcd    Abcdef", "  Cd     Ef       G", " 1.5     2.5      3.5"))
})

test_that("a number under a user-defined format is as wide as its widest text", {
  code <- paste(
    sep = "\n",
    "options nocenter;",
    "proc format;",
    "  value wide (default=12) 1 = 'one' 2 = 'two';",
    "  value nest 1 = 'one' other = [best6.];",
    "  picture pp low-high = '0009.9';",
    "run;",
    "data a; input w z g; datalines;",
    "1 1 1",
    "2 37 12",
    "1 2.5 12",
    "; run;",
    "proc print data=a noobs; format w wide. z nest. g pp.; run;"
  )
  l <- sas_run(code)$listing
  l <- l[nzchar(trimws(l))]
  expect_identical(
    l,
    c(
      " w       z        g",
      "one    one        1.0",
      "two        37    12.0",
      "one       2.5    12.0"
    )
  )
})

test_that("a user-defined format with a width given: the field is at least that wide", {
  code <- paste(
    sep = "\n",
    "options nocenter;",
    "proc format;",
    "  value yn 1 = 'Y' 0 = 'N';",
    "  value n8a 1 = 'abcde' other = [best8.];",
    "run;",
    "data a; input longname x; datalines;",
    "1 1",
    "0 37",
    "; run;",
    "proc print data=a noobs; format longname yn3. x n8a10.; run;"
  )
  l <- sas_run(code)$listing
  l <- l[nzchar(trimws(l))]
  expect_identical(
    l,
    c(
      "longname    x",
      "  Y         abcde",
      "  N               37"
    )
  )
})

test_that("uneven texts under a user-defined format whose widest text has no leading blank fail loud", {
  code <- paste(
    sep = "\n",
    "proc format; value lb 1 = '  a' 2 = 'bbbbbb'; run;",
    "data a; input x; datalines;",
    "1",
    "2",
    "; run;",
    "proc print data=a noobs; format x lb.; run;"
  )
  expect_error(
    sas_run(code, on_error = "abort"),
    "texts of uneven widths that start with blanks",
    class = "sasonr_unsupported"
  )
})
