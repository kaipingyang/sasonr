run_so <- function(...) {
  old <- options(sasonr.step_notes = FALSE)
  on.exit(options(old))
  sas_run(paste(c(...), collapse = "\n"))
}

so_mt <- c(
  "data mt; input g $ x tag $; datalines;",
  "B 3 t1",
  "A 1 t2",
  "B 5 t3",
  "C 2 t4",
  "A 4 t5",
  "C 6 t6",
  "B 1 t7",
  "A 2 t8",
  ";",
  "run;"
)

test_that("PROC SQL MEDIAN() of an even count is lo + (hi - lo) / 2", {
  r <- run_so(
    "data md; input g $ x; datalines;",
    "A 0.1",
    "A 0.7",
    "B 1",
    "B 2",
    "B 3",
    "B .",
    "F 0.3",
    "F 0.6",
    "F 0.2",
    "F 0.1",
    "I -1.1",
    "I 0.7",
    "I .",
    "I -0.3",
    "I 0.9",
    ";",
    "run;",
    "data big; g = 'C'; x = 1e308; output; x = 1.5e308; output; run;",
    "proc sql;",
    "create table q01 as select g, median(x) as md, count(x) as n from md group by g;",
    "create table q02 as select median(x) as md from md where g in ('A', 'F', 'I');",
    "create table q05 as select median(x) as md from big;",
    "quit;"
  )
  expect_identical(
    sprintf("%a", r$work$q01$md),
    c("0x1.999999999999ap-2", "0x1p+1", "0x1p-2", "0x1.999999999999ap-3")
  )
  expect_identical(r$work$q01$n, c(2, 3, 4, 4))
  expect_identical(sprintf("%a", r$work$q02$md), "0x1p-2")
  expect_identical(sprintf("%a", r$work$q05$md), "0x1.640306766bac8p+1023")
})

test_that("PROC SQL MEDIAN() of negative values, ties and six values", {
  r <- run_so(
    "data md; length g $1; input g $ x; datalines;",
    "N -0.7",
    "N -0.1",
    "T 1",
    "T 3",
    "T 3",
    "T 5",
    "U 0.1",
    "U 0.2",
    "V 1.1",
    "V 2.2",
    "V 3.3",
    "V 4.4",
    "V 5.5",
    "V 6.6",
    ";",
    "run;",
    "data big; length g $1; g = 'D'; x = 1.7e308; output; x = 1.75e308; output; run;",
    "proc sql;",
    "create table q01 as select g, median(x) as md from md group by g;",
    "create table q03 as select median(x) as md from big;",
    "quit;"
  )
  expect_identical(
    sprintf("%a", r$work$q01$md),
    c("-0x1.9999999999999p-2", "0x1.8p+1", "0x1.3333333333334p-3", "0x1.ecccccccccccdp+1")
  )
  expect_identical(sprintf("%a", r$work$q03$md), "0x1.eb4bdad69ed47p+1023")
})

test_that("the DATA step MEDIAN() function keeps (lo + hi) / 2", {
  r <- run_so("data dsm; m1 = median(0.1, 0.7); run;")
  expect_identical(sprintf("%a", r$work$dsm$m1), "0x1.9999999999999p-2")
})

test_that("MONOTONIC() after another AND condition counts only the rows that pass it", {
  r <- run_so(
    so_mt,
    "proc sql;",
    "create table q05 as select monotonic() as m, tag from mt where x > 2 and monotonic() <= 4;",
    "create table q04 as select monotonic() as m, tag from mt where monotonic() between 2 and 5;",
    "quit;"
  )
  expect_identical(r$work$q05$m, c(1, 2, 3, 4))
  expect_identical(trimws(r$work$q05$tag), c("t1", "t3", "t5", "t6"))
  expect_identical(trimws(r$work$q04$tag), c("t2", "t3", "t4", "t5"))
})

so_mt10 <- c(
  "data mt; input g $ x tag $; datalines;",
  "B 3 t1",
  "A 1 t2",
  "B 5 t3",
  "C 2 t4",
  "A 4 t5",
  "C 6 t6",
  "B 1 t7",
  "A 2 t8",
  "B 7 t9",
  "C 8 t10",
  ";",
  "run;"
)

test_that("MONOTONIC() <=, > and IN after other AND conditions", {
  r <- run_so(
    so_mt10,
    "proc sql;",
    "create table q01 as select monotonic() as m, tag from mt where x > 2 and monotonic() <= 4;",
    "create table q02 as select tag from mt where monotonic() <= 6 and x > 2;",
    "create table q03 as select tag from mt where x > 1 and monotonic() <= 4 and g ne 'C';",
    "create table q06 as select monotonic() as m, tag, x from mt where g ne 'A' and monotonic() > 2;",
    "create table q07 as select tag from mt where x > 2 and tag ne 't5' and monotonic() in (1, 3, 5);",
    "quit;"
  )
  tags <- function(t) trimws(r$work[[t]]$tag)
  expect_identical(tags("q01"), c("t1", "t3", "t5", "t6"))
  expect_identical(tags("q02"), c("t1", "t3", "t5", "t6"))
  expect_identical(tags("q03"), c("t1", "t3", "t5"))
  expect_identical(tags("q06"), c("t4", "t6", "t7", "t9", "t10"))
  expect_identical(r$work$q06$m, c(1, 2, 3, 4, 5))
  expect_identical(tags("q07"), c("t1", "t6", "t10"))
})

test_that("MONOTONIC() >= and BETWEEN after other AND conditions, alone in the step", {
  r <- run_so(
    so_mt10,
    "proc sql;",
    "create table q04 as select tag from mt where x > 2 and g = 'B' and monotonic() >= 2;",
    "quit;",
    "proc sql;",
    "create table q05 as select tag from mt where (x > 2 and monotonic() between 2 and 3);",
    "quit;"
  )
  expect_identical(trimws(r$work$q04$tag), c("t3", "t9"))
  expect_identical(trimws(r$work$q05$tag), c("t3", "t5"))
})

test_that("MONOTONIC() repeated, with WHERE and DISTINCT, GROUP BY or MAX(), or as an ORDER BY key fails loud", {
  for (q in c(
    "create table t as select max(monotonic()) as mm from mt where x > 2;",
    "create table t as select g, max(monotonic()) as mm from mt where x > 2 group by g;",
    "create table t as select distinct g, monotonic() as m from mt where x > 2;",
    "create table t as select g, count(*) as n, monotonic() as m from mt where x > 1 group by g;",
    "create table t as select monotonic() as m, monotonic() as m2, tag from mt;",
    "create table t as select tag from mt where monotonic() >= 2 and monotonic() <= 4;",
    "create table t as select monotonic() as m, tag, x from mt order by 1 desc;",
    "create table t as select monotonic() as m, tag from mt order by m desc;",
    "create table t as select max(monotonic()) as mm from mt;"
  )) {
    expect_error(run_so(so_mt10, "proc sql;", q, "quit;"), class = "sasonr_unsupported")
  }
  r <- run_so(
    so_mt10,
    "proc sql;",
    "create table b as select distinct g, monotonic() as m from mt;",
    "create table c as select monotonic() as m, tag, x from mt order by 2;",
    "quit;"
  )
  expect_identical(trimws(r$work$c$tag), sort(trimws(r$work$mt$tag), method = "radix"))
})

mono_tree <- function(n) {
  list(
    node = "in_list",
    lhs = list(node = "call", name = "monotonic", args = list()),
    items = lapply(seq_len(n), function(i) list(node = "num", value = i))
  )
}

test_that("checking a long statement finds MONOTONIC()", {
  expect_identical(sql_tree_scan(mono_tree(32000))$mono, 1L)
})

test_that("checking a statement for MONOTONIC() is linear in its size", {
  skip_if_not_perf()
  tree <- mono_tree
  s1 <- tree(4000)
  s2 <- tree(32000)
  t1 <- system.time(
    for (i in 1:5) {
      sql_tree_scan(s1)
    }
  )[["elapsed"]]
  t2 <- system.time(sql_tree_scan(s2))[["elapsed"]]
  # 8 times the size: far below 64 times the time of one scan
  expect_lt(t2, max(0.5, 30 * t1 / 5))
})

test_that("MONOTONIC() in statements and forms outside the known ones fails loud", {
  for (q in c(
    "delete from mt where x > 2 and monotonic() <= 2;",
    "update mt set x = 0 where x > 2 and monotonic() <= 2;",
    "update mt set x = monotonic() where x > 2;",
    "insert into mt set g = 'Z', x = monotonic(), tag = 'n';",
    "create table t as select * from mt; insert into t select * from mt where x > 1 and monotonic() <= 4;",
    "create view v as select tag from mt where x > 1 and monotonic() <= 4;",
    "create table t as select tag, monotonic() as m from mt where x > 2 and calculated m <= 2;",
    "create table t as select tag from mt(where = (x > 1)) where monotonic() <= 2;",
    "create table t as select tag from mt where x > 2 and monotonic() < 3;",
    "create table t as select tag from mt where x > 2 and monotonic() <= x;",
    "create table t as select tag from mt where x > 2 and max(monotonic(), 0) <= 2;",
    "create table t as select tag, sum(monotonic(), x) as s from mt where x > 2;",
    "create table t as select tag, monotonic() + 1 as m from mt;",
    "create table t as select tag from mt where x > 2 and monotonic() in (select x from mt);",
    "create table t as select tag from mt a where exists (select 1 from mt b where b.x = a.x and monotonic() < 3);"
  )) {
    expect_error(run_so(so_mt10, "proc sql;", q, "quit;"), class = "sasonr_unsupported")
  }
  for (opt in c("inobs = 5", "outobs = 2")) {
    expect_error(
      run_so(
        so_mt10,
        paste0("proc sql ", opt, ";"),
        "create table t as select monotonic() as m, tag from mt;",
        "quit;"
      ),
      class = "sasonr_unsupported"
    )
  }
})

test_that("MONOTONIC() outside the SELECT list and the WHERE of one query fails loud", {
  for (q in c(
    "create table t as select g, x from mt group by g having x = max(x) and monotonic() <= 2;",
    "create table t as select g, count(*) as n from mt group by g having monotonic() <= 2;",
    "create table t as select tag from mt order by monotonic();",
    "create table t as select tag from mt where x in (select x from mt where x > 2 and monotonic() <= 2);",
    "create table t as select * from (select tag, monotonic() as m from mt);",
    "create table t as select tag from mt union all select tag from mt where monotonic() <= 2;",
    "create table t as select a.tag from mt as a inner join mt as b on a.tag = b.tag and monotonic() <= 3;",
    "create table t as select a.tag from mt as a, mt as b where a.tag = b.tag and monotonic() <= 3;",
    "create table t as select tag, case when x > 2 then monotonic() else 0 end as m from mt;",
    "create table t as select tag, ifn(x > 2, monotonic(), 0) as m from mt;",
    "create table t as select tag from mt where x > 2 and (g = 'A' or monotonic() < 3);",
    "create table t as select tag from mt where x > 2 and ifn(monotonic() < 3, 1, 0) = 1;"
  )) {
    expect_error(run_so(so_mt10, "proc sql;", q, "quit;"), class = "sasonr_unsupported")
  }
})

test_that("PROC SQL MEDIAN(DISTINCT), NMISS(DISTINCT) and SUMWGT(DISTINCT) fail loud", {
  for (fn in c("median", "nmiss", "sumwgt")) {
    q <- paste0("proc sql; create table t as select ", fn, "(distinct x) as m from mt; quit;")
    expect_error(run_so(so_mt10, q), class = "sasonr_unsupported")
  }
})

test_that("MONOTONIC() after a query that called it after other WHERE conditions fails loud", {
  expect_error(
    run_so(
      so_mt10,
      "proc sql;",
      "create table q03 as select tag from mt where x > 1 and monotonic() <= 4 and g ne 'C';",
      "create table q04 as select tag from mt where x > 2 and g = 'B' and monotonic() <= 2;",
      "quit;"
    ),
    class = "sasonr_unsupported"
  )
  # a new PROC SQL step starts again
  r <- run_so(
    so_mt10,
    "proc sql;",
    "create table q03 as select tag from mt where x > 1 and monotonic() <= 4 and g ne 'C';",
    "quit;",
    "proc sql;",
    "create table q02 as select tag from mt where monotonic() <= 6 and x > 2;",
    "quit;"
  )
  expect_identical(trimws(r$work$q02$tag), c("t1", "t3", "t5", "t6"))
})

test_that("MONOTONIC() under OR in WHERE fails loud", {
  expect_error(
    run_so(
      so_mt,
      "proc sql;",
      "create table t as select tag from mt where x > 2 or monotonic() <= 4;",
      "quit;"
    ),
    class = "sasonr_unsupported"
  )
})

test_that("MONOTONIC() in a remerge with groups of three rows fails loud in both modes", {
  q <- "create table q02 as select g, tag, monotonic() as m, sum(x) as s from mt group by g;"
  expect_error(run_so(so_mt, "proc sql;", q, "quit;"), class = "sasonr_unsupported")
  withr::local_options(sasonr.strict = FALSE)
  expect_error(
    suppressWarnings(run_so(so_mt, "proc sql;", q, "quit;")),
    class = "sasonr_unsupported"
  )
})

so_n <- c(
  "data na; input x ta $; datalines;",
  "5 a1",
  "2 a2",
  "8 a3",
  "2 a4",
  ". a5",
  "6 a6",
  ";",
  "run;",
  "data nb; input y tb $; datalines;",
  "3 b1",
  "7 b2",
  "1 b3",
  "7 b4",
  "10 b5",
  ";",
  "run;"
)

# the rows of `df` as "a/b" pairs of its two columns
so_pairs <- function(df) paste(trimws(df[[1]]), trimws(df[[2]]), sep = "/")

so_left_nested <- c(
  "a2/b1",
  "a4/b1",
  "a5/b1",
  "a1/b2",
  "a2/b2",
  "a4/b2",
  "a5/b2",
  "a6/b2",
  "a5/b3",
  "a1/b4",
  "a2/b4",
  "a4/b4",
  "a5/b4",
  "a6/b4",
  "a1/b5",
  "a2/b5",
  "a3/b5",
  "a4/b5",
  "a5/b5",
  "a6/b5"
)

test_that("an outer join without equality keys loops over the table whose rows are not all kept", {
  r <- run_so(
    so_n,
    "proc sql;",
    "create table q04 as select na.ta, nb.tb from na left join nb on na.x < nb.y;",
    "quit;"
  )
  expect_identical(so_pairs(r$work$q04), so_left_nested)
})

test_that("HAVING keeps the rows of a large remerged group in the order of the sort", {
  r02 <- c(
    "data t; do i = 1 to 300; g = mod(i * 7, 11); x = mod(i * 13, 17); tag = i; output; end; drop i; run;",
    "proc sql;",
    "create table q04 as select g, tag, x from t group by g having x = max(x);",
    "quit;"
  )
  r <- run_so(r02)
  expect_identical(
    paste(r$work$q04$tag, collapse = " "),
    "132 30 217 115 200 13 285 98 183 81 268 166 251 64 149 234 47"
  )
})

so_remerged <- c("t5", "t2", "t8", "t3", "t7", "t1", "t6", "t4")

test_that("a query in FROM that remerges groups of three rows keeps the order of the sort", {
  q <- "proc sql; create table v as select * from (select g, tag, sum(x) as s from mt group by g); quit;"
  expect_identical(trimws(run_so(so_mt, q)$work$v$tag), so_remerged)
})

test_that("a set operator keeps the order of its contributors", {
  for (op in c("outer union corr", "union all corr", "union all")) {
    q <- c(
      "proc sql;",
      "create table u as select na.ta, nb.tb from na left join nb on na.x < nb.y",
      paste0("  ", op, " select ta, ta as tb from na;"),
      "quit;"
    )
    u <- run_so(so_n, q)$work$u
    expect_identical(so_pairs(u), c(so_left_nested, paste0("a", 1:6, "/a", 1:6)), label = op)
  }
  for (op in c("union all", "outer union corr")) {
    q <- paste0(
      "proc sql; create table u as select g, tag, sum(x) as s from mt group by g ",
      op,
      " select g, tag, x as s from mt; quit;"
    )
    u <- run_so(so_mt, q)$work$u
    expect_identical(trimws(u$tag), c(so_remerged, paste0("t", 1:8)), label = op)
  }
})

test_that("ORDER BY the group key of a remerge keeps the order of the sort", {
  r <- run_so(
    so_mt,
    "proc sql;",
    "create table q02 as select g, tag, x, sum(x) as s from mt group by g order by g;",
    "create table q03 as select g, tag from mt order by g;",
    "quit;"
  )
  expect_length(r$unordered, 0L)
  expect_identical(trimws(r$work$q02$tag), so_remerged)
  expect_identical(trimws(r$work$q03$tag), so_remerged)
})
