# Listing layout: PROC PRINT headings over unformatted numbers and uneven
# character values, PROC SQL report headings and row order, PROC MEANS of an
# empty data set, and source text in LATIN1.

ll_lst <- function(code) {
  x <- sas_run(paste("options nocenter nodate nonumber;", code))$listing
  x[nzchar(x)]
}

test_that("a one-character heading is centred over uneven character values of width 9 and 12", {
  expect_identical(
    ll_lst(
      "data h; length b $ 9; b = 'ABCDEFGHI'; output; b = 'abcdef'; output; run; proc print data=h noobs; run;"
    )[1],
    "    b"
  )
  expect_identical(
    ll_lst(
      "data h; length c $ 9; c = 'ABCDEFGHI'; output; c = 'abcde'; output; run; proc print data=h noobs; run;"
    )[1],
    "c"
  )
  expect_identical(
    ll_lst(
      "data h; length f $ 12; f = 'ABCDEFGHIJKL'; output; f = 'abcdefgh'; output; run; proc print data=h noobs; run;"
    )[1],
    "     f"
  )
})

test_that("headings over unformatted decimals: -0.d, a sign position beside the widest values, 0.d", {
  # a one-character heading is right-aligned over -0.5, a longer one centred
  expect_identical(
    ll_lst("data s; a = -0.5; ab = -0.5; run; proc print data=s noobs; run;")[1],
    "   a     ab"
  )
  expect_identical(ll_lst("data s; a = -1.5; run; proc print data=s noobs; run;")[1], "  a")
  # -1.50 0.25 12.00 (a field of 6 with its sign position): right-aligned
  expect_identical(
    ll_lst("data r; input a; datalines;\n-1.5\n0.25\n12\n;\nrun; proc print data=r noobs; run;")[1],
    "     a"
  )
  # 3.50 100.25 0.10: widths without the leading zero differ by 3
  expect_identical(
    ll_lst("data r; input a; datalines;\n3.5\n100.25\n0.1\n;\nrun; proc print data=r noobs; run;")[
      1
    ],
    "     a"
  )
  expect_identical(
    ll_lst("data r; input a; datalines;\n3.5\n100.25\n;\nrun; proc print data=r noobs; run;")[1],
    "   a"
  )
  # a single negative integer: centred over the field with its sign
  expect_identical(ll_lst("data s; a = -10; run; proc print data=s noobs; run;")[1], " a")
})

test_that("PROC PRINT fails loud on unformatted columns of values below 0.01 that need more decimals", {
  expect_error(
    sas_run("data s; x = 0.0092616967; run; proc print data=s; run;"),
    class = "sasonr_unsupported"
  )
})

test_that("PROC PRINT fails loud on decimal headings outside the widths, decimals and signs it knows", {
  lst <- function(vals, name = "a") {
    sas_run(paste0(
      "data r; input ",
      name,
      "; datalines;\n",
      paste(vals, collapse = "\n"),
      "\n;\nrun; proc print data=r noobs; run;"
    ))
  }
  expect_error(lst(c("0.125", "12.125", "-3.125")), class = "sasonr_unsupported")
  expect_error(lst(c("-1.5", "0.25", "123.5")), class = "sasonr_unsupported")
  expect_error(lst(c("100.125", "0.5"), name = "abcde"), class = "sasonr_unsupported")
})

test_that("PROC SQL headings of numbers without a format widen the column or split in two", {
  lst <- function(code) {
    ll_lst(paste0("data t; x = 1; output; x = 3; output; run; proc sql; ", code, " quit;"))
  }
  expect_identical(lst("select count(*) as abcdefghijklmn from t;")[1], "abcdefghijklmn")
  expect_identical(lst("select count(*) as ab_def_hijkl from t;")[1], "ab_def_hijkl")
  expect_identical(lst("select count(*) as a_bcdefghijklm from t;")[1], "a_bcdefghijklm")
  expect_identical(
    lst("select count(*) as sql_eq_blanks from t;")[1:2],
    c("     sql_eq_", "      blanks")
  )
  expect_identical(
    lst("select count(*) as ab_c_defghijklm from t;")[1:2],
    c("       ab_c_", "  defghijklm")
  )
  expect_identical(
    lst("select count(*) as abcdefghijkl_m from t;")[1:2],
    c("abcdefghijkl_", "            m")
  )
  # the split with the shortest longer line and the longest first line differ
  expect_error(
    sas_run("data t; x = 1; run; proc sql; select x as total_of_y_values from t; quit;"),
    class = "sasonr_unsupported"
  )
})

test_that("a PROC SQL character label with blanks wraps one word a line over a narrow column", {
  lst <- ll_lst(paste(
    "data sd; c = 'abcdef'; run; proc sql;",
    "select c as t length=3 label='T col' from sd;",
    "select c as t length=6 label='The Visit_Name' from sd; quit;"
  ))
  expect_identical(lst[1:4], c("T", "col", "---", "abc"))
  expect_identical(sub("^\f", "", lst[5:7]), c("The", "Visit_Name", "----------"))
  expect_error(
    sas_run(
      "data sd; c = 'abcdef'; run; proc sql; select c as t length=3 label='a b cdef' from sd; quit;"
    ),
    class = "sasonr_unsupported"
  )
})

test_that("a PROC SQL heading with a control character U+0080-U+009F is padded by one column for it", {
  code <- "options nocenter; data a; x = 1; run; proc sql; select x label='a\x96b' from a; quit;"
  Encoding(code) <- "latin1"
  lst <- sas_run(code)$listing
  expect_true("     a\u0096b" %in% sub("^\f", "", lst))
})

test_that("PROC SQL EQT: join criteria compare values without trailing blanks, a subsetting WHERE the lengths", {
  lst <- ll_lst(paste(
    "data s; length s $ 4 t $ 2; input s $ t $; datalines;\nAB A\nABC AB\nABCD AC\nA B\n;\nrun;",
    "data s2; length s $ 4; s = 'AB'; output; s = 'ABCD'; output; run;",
    "data k; length k $ 6; k = 'ABCD'; output; k = 'ABX'; output; run;",
    "proc sql; select count(*) as n from s where s eqt 'ABC';",
    "select count(*) as n from s where s eqt 'AB ';",
    "select count(*) as n from s where s eqt t;",
    "select count(*) as n from s2, k where s2.s eqt k.k; quit;"
  ))
  lst <- sub("^\f", "", lst)
  expect_identical(
    lst[lst != "--------" & lst != "       n"],
    c("       2", "       1", "       1", "       3")
  )
})

test_that("PROC SQL rows whose order is not known fail loud in reports and data sets", {
  base <- "data a; do x = 1, 5, 9; output; end; run; data b; do y = 0, 4; output; end; run;"
  expect_error(
    sas_run(paste(base, "proc sql; select x, y from a, b; quit;")),
    class = "sasonr_unsupported"
  )
  expect_error(
    sas_run(paste(base, "proc sql; create table c as select x, y from a, b; quit;")),
    class = "sasonr_unsupported"
  )
  expect_identical(
    ll_lst(paste(base, "proc sql; select x, y from a, b order by y, x; quit;"))[3:4],
    c("       1         0", "       5         0")
  )
  rem <- "data t; input g $ v; datalines;\nA 1\nA 2\nA 3\n;\nrun;"
  expect_error(
    sas_run(paste(rem, "proc sql; select g, v, sum(v) as s from t group by g; quit;")),
    class = "sasonr_unsupported"
  )
  expect_error(
    sas_run(paste(
      rem,
      "proc sql; create table u as select g, v, sum(v) as s from t group by g; quit;"
    )),
    class = "sasonr_unsupported"
  )
})

test_that("PROC SQL row order: what stays allowed", {
  base <- "data a; do x = 1, 5, 9; output; end; run; data b; do y = 0, 4; output; end; run;"
  # a right table of one row, a result of one row
  expect_identical(
    sas_run(paste(base, "data one; y = 7; run; proc sql; select x, y from a, one; quit;"))$status,
    "ok"
  )
  expect_identical(
    sas_run(paste(base, "proc sql; select x, y from a, b where x = 1 and y = 0; quit;"))$status,
    "ok"
  )
  # a join inside an IN subquery does not reach the enclosing query
  expect_identical(
    sas_run(paste(
      base,
      "proc sql; select x from a where x in (select x from a, b where x > y); quit;"
    ))$status,
    "ok"
  )
  # two WORK data sets of as many rows and the same record length
  expect_identical(
    sas_run(paste(
      base,
      "data c; do z = 2, 3, 4; output; end; run;",
      "proc sql; create table j as select x, z from a, c; quit;"
    ))$status,
    "ok"
  )
  # a remerged group of two rows, and groups whose output rows are the same
  rem <- "data t; input g $ v; datalines;\nA 1\nA 2\nB 3\nB 3\nB 3\n;\nrun;"
  expect_identical(
    sas_run(paste(rem, "proc sql; select g, v, sum(v) as s from t group by g; quit;"))$status,
    "ok"
  )
  expect_identical(
    sas_run(paste(
      rem,
      "proc sql; select g, v, count(*) as n from t where g = 'A' group by g; quit;"
    ))$status,
    "ok"
  )
})

test_that("a NOT NULL column constraint is not supported", {
  expect_error(
    sas_run("proc sql; create table t (a char(5) not null); quit;"),
    class = "sasonr_unsupported"
  )
})

test_that("PROC MEANS of a data set without observations writes no table and a NOTE", {
  withr::local_options(sasonr.step_notes = TRUE)
  r <- sas_run("data e; length x 8; stop; run;\nproc means data=e n; var x; run;")
  expect_false(any(grepl("MEANS", r$listing)))
  expect_true("NOTE: No observations in data set WORK.E." %in% r$log)
})

test_that("source text marked LATIN1 keeps the bytes 0x80-0x9F as their own characters", {
  code <- "title 'a\xe2\x80\x94b'; data a; x = 1; run; proc print data=a noobs; run;"
  Encoding(code) <- "latin1"
  lst <- sas_run(code)$listing
  expect_true(any(grepl("aâ\u0080\u0094b", lst, fixed = TRUE)))
  # case mapping of such a byte is not known (LATIN1 or WLATIN1)
  code <- "data a; x = upcase('x\x9a'); run;"
  Encoding(code) <- "latin1"
  expect_error(sas_run(code), class = "sasonr_unsupported")
  for (stmt in c(
    "%let m = %qupcase(x\x9a);",
    "data a; x = indexc('x\x9a', 'S'); run;",
    "data a; x = find('x\x9a', 'S', 'i'); run;"
  )) {
    code <- stmt
    Encoding(code) <- "latin1"
    expect_error(sas_run(code), class = "sasonr_unsupported")
  }
  # in a comment it does not matter
  code <- "/* a\x96b */ data a; x = upcase('x'); run;"
  Encoding(code) <- "latin1"
  expect_identical(sas_run(code)$status, "ok")
})
