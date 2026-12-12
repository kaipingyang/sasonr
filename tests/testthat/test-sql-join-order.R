run_join <- function(...) {
  old <- options(sasonr.step_notes = FALSE)
  on.exit(options(old))
  suppressWarnings(sas_run(paste(c(...), collapse = "\n")))
}

join_data <- c(
  "data l5; input k lt $; datalines;",
  "3 L1",
  "1 L2",
  "3 L3",
  "2 L4",
  "5 L5",
  ";",
  "run;",
  "data r3; input k rt $; datalines;",
  "2 R1",
  "3 R2",
  "1 R3",
  ";",
  "run;",
  "data r7; input k rt $ v; datalines;",
  "3 R1 1",
  "4 R2 2",
  "1 R3 3",
  "3 R4 4",
  "2 R5 5",
  "1 R6 6",
  "6 R7 7",
  ";",
  "run;"
)

pairs_of <- function(df, a, b) paste(trimws(df[[a]]), trimws(df[[b]]))

test_that("an inner equality join reads the larger table row by row", {
  r <- run_join(
    join_data,
    "proc sql;",
    "create table t1 as select l5.lt, r3.rt, l5.k from l5, r3 where l5.k = r3.k;",
    "create table t2 as select l5.lt, r3.rt, l5.k from r3, l5 where l5.k = r3.k;",
    "create table t3 as select l5.lt, r3.rt from l5 join r3 on l5.k = r3.k;",
    "create table t4 as select l5.lt, r3.rt from r3 inner join l5 on r3.k = l5.k;",
    "quit;"
  )
  want <- c("L1 R2", "L2 R3", "L3 R2", "L4 R1")
  for (t in c("t1", "t2", "t3", "t4")) {
    expect_identical(pairs_of(r$work[[t]], "lt", "rt"), want)
  }
  expect_false(any(c("t1", "t2", "t3", "t4") %in% r$unordered))
})

test_that("a table filtered by a condition of its own is the smaller one when its whole size is", {
  r <- run_join(
    join_data,
    "proc sql;",
    "create table t as select l5.lt, r7.rt, l5.k from l5, r7 where l5.k = r7.k and l5.lt > 'L1';",
    "quit;"
  )
  expect_identical(pairs_of(r$work$t, "lt", "rt"), c("L3 R1", "L2 R3", "L3 R4", "L4 R5", "L2 R6"))
})

test_that("a larger table of many rows keeps its order", {
  r <- run_join(
    "data s300; do i = 1 to 300; k = mod(i * 37, 101); output; end; run;",
    "data s50; do j = 1 to 50; k = mod(j * 13, 61); output; end; run;",
    "proc sql;",
    "create table z1 as select s300.i, s50.j from s300, s50 where s300.k = s50.k;",
    "create table z2 as select s300.i, s50.j from s50, s300 where s300.k = s50.k;",
    "quit;"
  )
  for (z in c("z1", "z2")) {
    d <- r$work[[z]]
    expect_identical(nrow(d), 149L)
    expect_identical(d$i[1:6], c(1, 3, 4, 6, 9, 11))
    expect_identical(d$j[1:6], c(31, 43, 13, 25, 7, 19))
    expect_false(is.unsorted(d$i))
  }
})

test_that("LEFT, RIGHT and FULL equality joins give their rows by key", {
  r <- run_join(
    "data u5; input k lt $; datalines;",
    "4 U1",
    "2 U2",
    ". U3",
    "7 U4",
    "1 U5",
    ";",
    "run;",
    "data v6; input k rt $ v; datalines;",
    "7 V1 1",
    "3 V2 2",
    "1 V3 3",
    ". V4 4",
    "2 V5 5",
    "9 V6 6",
    ";",
    "run;",
    "proc sql;",
    "create table a as select u5.lt, v6.rt, u5.k from u5 left join v6 on u5.k = v6.k;",
    "create table b as select u5.lt, v6.rt, v6.k from v6 left join u5 on u5.k = v6.k;",
    "create table c as select u5.lt, v6.rt, u5.k, v6.k as k2 from v6 full join u5 on u5.k = v6.k;",
    "create table d as select u5.lt, v6.rt, u5.k from u5 left join v6 on u5.k = v6.k and v6.v > 2;",
    "create table e as select u5.lt, v6.rt, v6.k from u5 right join v6 on u5.k = v6.k and v6.v ne 5;",
    "quit;"
  )
  expect_identical(pairs_of(r$work$a, "lt", "rt"), c("U3 V4", "U5 V3", "U2 V5", "U1 ", "U4 V1"))
  expect_identical(
    pairs_of(r$work$b, "lt", "rt"),
    c("U3 V4", "U5 V3", "U2 V5", " V2", "U4 V1", " V6")
  )
  expect_identical(
    pairs_of(r$work$c, "lt", "rt"),
    c("U3 V4", "U5 V3", "U2 V5", " V2", "U1 ", "U4 V1", " V6")
  )
  expect_identical(pairs_of(r$work$d, "lt", "rt"), c("U3 V4", "U5 V3", "U2 V5", "U1 ", "U4 "))
  expect_identical(
    pairs_of(r$work$e, "lt", "rt"),
    c("U3 V4", "U5 V3", " V5", " V2", "U4 V1", " V6")
  )
  expect_false(any(c("a", "b", "c", "d", "e") %in% r$unordered))
})

test_that("outer joins on two keys order by the keys in the order of the ON conditions", {
  r <- run_join(
    "data p6; input s $ v lt $; datalines;",
    "B 2 P1",
    "A 1 P2",
    "B 1 P3",
    "A 2 P4",
    "C 1 P5",
    "C 2 P6",
    ";",
    "run;",
    "data q5; input v s $ rt $; datalines;",
    "2 A Q1",
    "1 B Q2",
    "1 A Q3",
    "2 C Q4",
    "3 A Q5",
    ";",
    "run;",
    "data cu; input c $ lt $; datalines;",
    "bb U1",
    "a U2",
    "c U3",
    ";",
    "run;",
    "data cv; infile datalines dsd; input c :$4. rt $; datalines;",
    "c,V1",
    ",V2",
    "bb,V3",
    "a,V4",
    ";",
    "run;",
    "proc sql;",
    "create table sv as select p6.lt, q5.rt from p6 left join q5 on p6.s = q5.s and p6.v = q5.v;",
    "create table vs as select p6.lt, q5.rt from p6 left join q5 on p6.v = q5.v and p6.s = q5.s;",
    "create table fv as select p6.lt, q5.rt from p6 full join q5 on q5.v = p6.v and q5.s = p6.s;",
    "create table ch as select cu.lt, cv.rt from cv full join cu on cu.c = cv.c;",
    "quit;"
  )
  expect_identical(
    pairs_of(r$work$sv, "lt", "rt"),
    c("P2 Q3", "P4 Q1", "P3 Q2", "P1 ", "P5 ", "P6 Q4")
  )
  expect_identical(
    pairs_of(r$work$vs, "lt", "rt"),
    c("P2 Q3", "P3 Q2", "P5 ", "P4 Q1", "P1 ", "P6 Q4")
  )
  expect_identical(
    pairs_of(r$work$fv, "lt", "rt"),
    c("P2 Q3", "P3 Q2", "P5 ", "P4 Q1", "P1 ", "P6 Q4", " Q5")
  )
  expect_identical(pairs_of(r$work$ch, "lt", "rt"), c(" V2", "U2 V4", "U1 V3", "U3 V1"))
})

test_that("equality joins with duplicate keys follow the hash and merge join orders", {
  r <- run_join(
    join_data,
    "proc sql;",
    "create table h as select l5.lt, r7.rt from l5, r7 where l5.k = r7.k;",
    "create table m as select l5.lt, r7.rt from l5 left join r7 on l5.k = r7.k;",
    "quit;"
  )
  # (r7 read row by row; for one of its rows the first match first, the
  # others in reverse order)
  expect_identical(
    pairs_of(r$work$h, "lt", "rt"),
    c("L1 R1", "L3 R1", "L2 R3", "L1 R4", "L3 R4", "L4 R5", "L2 R6")
  )
  # (both tables sorted by the key; within a key the right rows outer)
  expect_identical(
    pairs_of(r$work$m, "lt", "rt"),
    c("L2 R6", "L2 R3", "L4 R5", "L3 R1", "L1 R1", "L3 R4", "L1 R4", "L5 ")
  )
})

test_that("equality joins of an order not implemented fail loud", {
  fails <- function(q) {
    expect_error(
      run_join(join_data, "proc sql;", q, "quit;"),
      class = "sasonr_unsupported"
    )
  }
  # a condition of one table making the sizes unclear
  fails("create table t as select l5.lt, r3.rt from l5, r3 where l5.k = r3.k and l5.lt > 'L1';")
  # an expression of one table
  fails("select l5.lt, r3.k, repeat(r3.rt, 20) as p from l5, r3 where l5.k = r3.k;")
  # three tables; a data set option
  fails("select l5.lt, r3.rt from l5, r3, r3 as x where l5.k = r3.k and r3.k = x.k;")
  fails("select l5.lt, r3.rt from l5(where = (k > 0)), r3 where l5.k = r3.k;")
  # with ORDER BY the order is that of ORDER BY
  r <- run_join(
    join_data,
    "proc sql;",
    "create table t as select l5.lt, r7.rt from l5, r7 where l5.k = r7.k order by lt, rt;",
    "quit;"
  )
  expect_identical(r$work$t$lt[1:3], c("L1", "L1", "L2"))
})

test_that("ordering an equality join does work linear in its rows and in the query", {
  skip_if_not_perf()
  withr::local_options(sasonr.step_notes = FALSE)
  best_of_two <- function(f) min(f(), f())
  time_rows <- function(n) {
    work <- list(
      a = tibble::tibble(i = as.numeric(seq_len(n)), k = as.numeric(seq_len(n))),
      b = tibble::tibble(j = as.numeric(seq_len(2L * n)), k = as.numeric(2L * n - seq_len(2L * n)))
    )
    code <- paste(
      "proc sql noprint;",
      "create table t as select a.i, b.j from a, b where a.k = b.k;",
      "create table u as select a.i, b.j from a left join b on a.k = b.k;",
      "quit;"
    )
    best_of_two(function() system.time(sas_run(code, work = work))[["elapsed"]])
  }
  time_items <- function(m) {
    work <- list(
      a = tibble::tibble(i = as.numeric(1:20), k = as.numeric(1:20)),
      b = tibble::tibble(j = as.numeric(1:40), k = as.numeric(40 - 1:40))
    )
    items <- paste0("a.i + b.j + ", seq_len(m), " as x", seq_len(m), collapse = ", ")
    code <- paste0(
      "proc sql noprint; create table t as select ",
      items,
      " from a, b where a.k = b.k; quit;"
    )
    best_of_two(function() system.time(sas_run(code, work = work))[["elapsed"]])
  }
  time_rows(60)
  expect_lt(time_rows(480) / max(time_rows(60), 0.05), 20)
  expect_lt(time_items(200) / max(time_items(25), 0.05), 20)
})

adsl_adlb <- c(
  "data adsl; input usubjid $ trt $; datalines;",
  "S02 B",
  "S01 A",
  "S03 A",
  ";",
  "run;",
  "data adlb; input usubjid $ paramcd $ avisitn aval; datalines;",
  "S01 ALT 2 12",
  "S02 ALT 1 20",
  "S01 ALT 1 11",
  "S02 AST 1 30",
  "S01 AST 1 15",
  ";",
  "run;"
)

test_that("a one-to-many join with ORDER BY keys that make the rows unique runs", {
  r <- run_join(
    adsl_adlb,
    "proc sql;",
    "create table l as select a.usubjid, a.trt, b.paramcd, b.avisitn, b.aval",
    "  from adsl as a left join adlb as b on a.usubjid = b.usubjid",
    "  order by usubjid, paramcd, avisitn;",
    "create table i as select a.usubjid, a.trt, b.paramcd, b.avisitn, b.aval",
    "  from adsl as a, adlb as b where a.usubjid = b.usubjid",
    "  order by usubjid, paramcd, avisitn;",
    "create table t as select distinct a.usubjid, a.trt",
    "  from adsl as a left join adlb as b on a.usubjid = b.usubjid order by usubjid;",
    "create table e as select a.usubjid, a.trt",
    "  from adsl as a left join adlb as b on a.usubjid = b.usubjid order by usubjid;",
    "quit;"
  )
  expect_identical(r$work$l$aval, c(11, 12, 15, 20, 30, NA))
  expect_identical(r$work$i$aval, c(11, 12, 15, 20, 30))
  expect_identical(trimws(r$work$t$usubjid), c("S01", "S02", "S03"))
  # rows of equal ORDER BY keys that are equal rows
  expect_identical(trimws(r$work$e$usubjid), c("S01", "S01", "S01", "S02", "S02", "S03"))
})

test_that("ORDER BY the key of a LEFT JOIN keeps the order of the merge join", {
  r <- run_join(
    adsl_adlb,
    "proc sql;",
    "create table o as select a.usubjid, b.aval",
    "  from adsl as a left join adlb as b on a.usubjid = b.usubjid order by usubjid;",
    "create table j as select a.usubjid, b.aval from adsl as a left join adlb as b",
    "  on a.usubjid = b.usubjid;",
    "create table f as select * from (select a.usubjid, b.aval from adsl a left join adlb b",
    "  on a.usubjid = b.usubjid order by usubjid);",
    "quit;"
  )
  expect_identical(r$work$j$aval, c(11, 15, 12, 20, 30, NA))
  expect_identical(r$work$o$aval, r$work$j$aval)
  expect_identical(r$work$f$aval, r$work$j$aval)
})

test_that("a join of unknown row order fails loud in every mode (a deferred shape)", {
  withr::local_options(sasonr.strict = FALSE, sasonr.step_notes = FALSE)
  join <- c(
    "proc sql;",
    "create table t as select l5.lt, r3.rt from l5, r3 where l5.k = r3.k and l5.lt > 'L1';",
    "quit;"
  )
  expect_error(
    sas_run(paste(c(join_data, join), collapse = "\n"), on_error = "abort"),
    "row order is not known",
    class = "sasonr_unsupported"
  )
  # with ORDER BY its rows of equal keys go through the strict gate
  code <- c(
    adsl_adlb,
    "proc sql;",
    "create table u as select a.usubjid, b.aval from adsl a left join adlb b",
    "  on a.usubjid = b.usubjid union all select usubjid, 0 from adsl order by 1;",
    "quit;"
  )
  expect_warning(
    r <- sas_run(paste(code, collapse = "\n")),
    "row order may differ",
    class = "sasonr_strict_warning"
  )
  expect_identical(nrow(r$work$u), 9L)
})

test_that("ORDER BY of a set operation over a join of unknown order checks its ties", {
  expect_error(
    run_join(
      adsl_adlb,
      "proc sql;",
      "create table t as select a.usubjid, b.aval from adsl a left join adlb b",
      "  on a.usubjid = b.usubjid union all select usubjid, 0 from adsl order by 1;",
      "quit;"
    ),
    class = "sasonr_unsupported"
  )
})

test_that("ORDER BY ties of different rows of a hash join take the order of the sort", {
  r <- run_join(
    join_data,
    "proc sql;",
    "create table t as select l5.lt, r3.rt from l5, r3 where l5.k = r3.k order by rt;",
    "quit;"
  )
  expect_identical(pairs_of(r$work$t, "lt", "rt"), c("L4 R1", "L3 R2", "L1 R2", "L2 R3"))
})

test_that("inner joins of data sets with sort information fail loud", {
  r <- run_join(
    join_data,
    "proc sort data = l5 out = l5s; by k; run;",
    "proc sql;",
    "create table t as select l5s.lt, r3.rt from l5s left join r3 on l5s.k = r3.k;",
    "quit;"
  )
  # (a LEFT JOIN: a merge join that does not sort the sorted table again)
  expect_identical(pairs_of(r$work$t, "lt", "rt"), c("L2 R3", "L4 R1", "L1 R2", "L3 R2", "L5 "))
  for (q in c(
    "create table t as select l5s.lt, r3.rt from l5s, r3 where l5s.k = r3.k;",
    "create table t as select l5s.lt, r3.rt from r3, l5s where l5s.k = r3.k;",
    "create table t as select l5s.lt, r3.rt from l5s inner join r3 on l5s.k = r3.k;"
  )) {
    expect_error(
      run_join(join_data, "proc sort data = l5 out = l5s; by k; run;", "proc sql;", q, "quit;"),
      class = "sasonr_unsupported"
    )
  }
  expect_error(
    run_join(
      join_data,
      "proc sort data = r3 out = r3s; by k; run;",
      "proc sql;",
      "create table t as select l5.lt, r3s.rt from l5, r3s where l5.k = r3s.k;",
      "quit;"
    ),
    class = "sasonr_unsupported"
  )
})

test_that("numeric columns count with their stored length in the size of a table", {
  code <- c(
    "data a5; length k a1 a2 a3 4; input k a1 a2 a3; datalines;",
    "3 31 32 33",
    "1 11 12 13",
    "5 51 52 53",
    "2 21 22 23",
    "4 41 42 43",
    ";",
    "run;",
    "data b8; input k bt $; datalines;",
    "4 B1",
    "2 B2",
    "7 B3",
    "1 B4",
    "8 B5",
    "3 B6",
    "6 B7",
    "5 B8",
    ";",
    "run;",
    "data a5f; length k a1 a2 a3 8; set a5; run;",
    "proc sql;",
    "create table s as select a5.a1, a5.a2, a5.a3, b8.bt from a5, b8 where a5.k = b8.k;",
    "create table f as select a5f.a1, a5f.a2, a5f.a3, b8.bt from a5f, b8 where a5f.k = b8.k;",
    "quit;"
  )
  r <- run_join(code)
  expect_identical(r$work$s$a1, c(41, 21, 11, 31, 51))
  expect_identical(r$work$f$a1, c(31, 11, 51, 21, 41))
})
