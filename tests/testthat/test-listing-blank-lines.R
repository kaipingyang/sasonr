# Empty lines inside the listing pages of PROC CONTENTS, MEANS and PRINT.

# The lines of the listing from the line `from` on.
lst_from <- function(res, from) {
  l <- res$listing
  l[seq.int(match(from, l), length(l))]
}

test_that("PROC CONTENTS: two empty lines end each table, one follows the column headings", {
  res <- sas_run(
    "
data a;
  input id x name $;
  datalines;
1 10 a
4 20 b
2 30 c
. 40 d
3 50 e
;
run;
proc sql;
create table t as select * from a order by id;
quit;
proc contents data=t; run;
"
  )
  expect_equal(
    lst_from(res, "Encoding             utf-8  Unicode (UTF-8)"),
    c(
      "Encoding             utf-8  Unicode (UTF-8)",
      "",
      "",
      "Alphabetic List of Variables and Attributes",
      "",
      "#    Variable    Type    Len",
      "",
      "1    id          Num       8",
      "3    name        Char      8",
      "2    x           Num       8",
      "",
      "",
      "  Sort Information",
      "",
      "Sortedby       id",
      "Validated      YES",
      "Character Set  ASCII"
    )
  )
})

test_that("PROC CONTENTS POSITION: the two variable tables are two empty lines apart", {
  res <- sas_run(
    "
data d;
  length name $ 20 city $ 15;
  name = 'Alice'; city = 'Rome'; age = 30;
  output;
run;
proc contents data=d position; run;
"
  )
  expect_equal(
    lst_from(res, "Alphabetic List of Variables and Attributes"),
    c(
      "Alphabetic List of Variables and Attributes",
      "",
      "#    Variable    Type    Len",
      "",
      "3    age         Num       8",
      "2    city        Char     15",
      "1    name        Char     20",
      "",
      "",
      " Variables in Creation Order",
      "",
      "#    Variable    Type    Len",
      "",
      "1    name        Char     20",
      "2    city        Char     15",
      "3    age         Num       8"
    )
  )
})

means_data <- "
data have;
  input grp $ sub $ x y;
  datalines;
a s1 1 10
a s2 2 20
a s1 3 30
b s1 4 40
b s2 5 50
b s2 . 60
;
run;
"

test_that("PROC MEANS: an empty line separates the rows of two class level combinations", {
  res <- sas_run(paste0(means_data, "proc means data=have; class grp sub; var x; run;"))
  expect_equal(
    lst_from(res, "The MEANS Procedure"),
    c(
      "The MEANS Procedure",
      "",
      "                                     Analysis Variable : x",
      "",
      "                          N",
      "grp         sub         Obs    N            Mean         Std Dev         Minimum         Maximum",
      strrep("-", 96),
      "a           s1            2    2       2.0000000       1.4142136       1.0000000       3.0000000",
      "",
      "            s2            1    1       2.0000000               .       2.0000000       2.0000000",
      "",
      "b           s1            1    1       4.0000000               .       4.0000000       4.0000000",
      "",
      "            s2            2    1       5.0000000               .       5.0000000       5.0000000",
      strrep("-", 96)
    )
  )
})

test_that("PROC MEANS: with several analysis variables the empty line follows each class level", {
  res <- sas_run(paste0(means_data, "proc means data=have; class grp; var x y; run;"))
  l <- lst_from(res, "The MEANS Procedure")
  body <- l[seq.int(which(startsWith(l, "---"))[1] + 1L, length(l) - 1L)]
  expect_equal(
    substr(body, 1, 24),
    c(
      "a             3    x    ",
      "                   y    ",
      "",
      "b             3    x    ",
      "                   y    "
    )
  )
})

test_that("PROC MEANS: two empty lines between the tables of two TYPES", {
  res <- sas_run(paste0(
    means_data,
    "proc means data=have mean sum; class grp sub; types grp sub grp*sub; var x; run;"
  ))
  expect_equal(
    lst_from(res, "The MEANS Procedure")[1:24],
    c(
      "The MEANS Procedure",
      "",
      "            Analysis Variable : x",
      "",
      "              N",
      "sub         Obs            Mean             Sum",
      strrep("-", 47),
      "s1            3       2.6666667       8.0000000",
      "",
      "s2            3       3.5000000       7.0000000",
      strrep("-", 47),
      "",
      "",
      "            Analysis Variable : x",
      "",
      "              N",
      "grp         Obs            Mean             Sum",
      strrep("-", 47),
      "a             3       2.0000000       6.0000000",
      "",
      "b             3       4.5000000       9.0000000",
      strrep("-", 47),
      "",
      ""
    )
  )
})

test_that("PROC MEANS without CLASS writes no empty line between the analysis variables", {
  res <- sas_run(
    "
data have;
  input x y z;
  datalines;
1 10 100
2 20 200
3 30 300
4 40 400
5 50 500
;
run;
proc means data=have;
run;
"
  )
  expect_equal(
    lst_from(res, "The MEANS Procedure"),
    c(
      "The MEANS Procedure",
      "",
      "Variable    N            Mean         Std Dev         Minimum         Maximum",
      strrep("-", 77),
      "x           5       3.0000000       1.5811388       1.0000000       5.0000000",
      "y           5      30.0000000      15.8113883      10.0000000      50.0000000",
      "z           5     300.0000000     158.1138830     100.0000000     500.0000000",
      strrep("-", 77)
    )
  )
})

test_that("PROC PRINT: two empty lines between BY groups", {
  res <- sas_run(
    "
data have;
  input grp $ sub $ x y;
  datalines;
a s1 1 10
a s2 2 20
b s1 3 30
b s2 4 40
;
run;
proc print data=have;
  by grp;
run;
"
  )
  expect_equal(
    res$listing,
    c(
      "grp=a",
      "",
      "Obs    sub    x     y",
      "",
      " 1     s1     1    10",
      " 2     s2     2    20",
      "",
      "",
      "grp=b",
      "",
      "Obs    sub    x     y",
      "",
      " 3     s1     3    30",
      " 4     s2     4    40"
    )
  )
})
