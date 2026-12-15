# Translation levels: vectorised (L1/L2) and row-wise (L3) code of the same
# DATA steps give the same data sets.

test_that("vectorised (L1/L2) and row-wise (L3) code agree on data sets", {
  code <- "
data a; input g $ h $ v; datalines;
A x 1
A x .
A y 3
B y 4
B z 5
;
data s(rename=(tot=total)); set a; by g;
  retain cnt 10;
  if first.g then tot = 0;
  tot + v;
  cnt + 1;
  prev = lag(v);
  if last.g then output;
  keep g tot cnt prev;
run;
data t; set a; if v > 1; length cls $4;
  select (g); when ('A') cls = 'aa'; otherwise cls = 'other'; end;
  if v >= 4 then do; big = 1; note = 'big'; end; else note = 'small';
run;
"
  auto <- sas_run(code)
  rows <- sas_run(code, level = "L3")
  expect_equal(vapply(auto$translation$steps, `[[`, "", "level"), c("L1", "L2", "L1"))
  expect_equal(auto$work, rows$work)
  expect_equal(auto$work$s$total, c(4, 9))
  expect_equal(auto$work$s$cnt, c(13, 15))
  expect_equal(auto$work$t$note, c("sma", "big", "big"))
})

test_that("a retained variable assigned on every row before use is L1 and equals L3", {
  code <- "
data a; input g $ v; datalines;
A 1
A .
B 3
B 4
;
data r1; retain b a; set a; a = v + 1; b = a * 2; run;
data r2; set a; retain k 5 c ''; if v > 3 then delete; k = v; c = g; w = k + 1; run;
data r3; set a; retain d; if v > 1; d = v; run;
"
  auto <- sas_run(code)
  rows <- sas_run(code, level = "L3")
  expect_equal(vapply(auto$translation$steps, `[[`, "", "level"), c("L1", "L1", "L1", "L1"))
  expect_false(any(grepl("sas_rt_carry", vapply(auto$translation$steps, `[[`, "", "code"))))
  expect_equal(auto$work, rows$work)
  expect_equal(names(auto$work$r1), c("b", "a", "g", "v"))
  expect_equal(auto$work$r2$k, c(1, NA, 3))
})

test_that("LEAVE inside a SELECT inside a DO loop leaves only the SELECT", {
  r <- sas_run(
    "
data _null_;
  do i = 1 to 3;
    select (i);
      when (2) leave;
      otherwise;
    end;
    put 'loop i=' i=;
  end;
  put 'after  i=' i=;
run;
"
  )
  put <- msgs(r)[startsWith(msgs(r), "loop") | startsWith(msgs(r), "after")]
  expect_equal(put, c("loop i=i=1", "loop i=i=2", "loop i=i=3", "after  i=i=4"))
  # a LEAVE in a nested iterative DO still leaves that loop (j keeps its value
  # within the iteration of the step); CONTINUE beside a SELECT-level LEAVE
  # fails loud
  r <- sas_run(
    "data a; do i = 1 to 2; select (i); when (1) do j = 1 to 5; if j = 2 then leave; end; otherwise; end; k = i; output; end; run;"
  )
  expect_equal(r$work$a$j, c(2, 2))
  expect_equal(r$work$a$k, c(1, 2))
  expect_error(
    sas_run(
      "data a; do i = 1 to 2; select (i); when (1) leave; otherwise continue; end; end; run;",
      on_error = "abort"
    ),
    class = "sasonr_unsupported"
  )
})

test_that("an iterative DO evaluates TO before it assigns the start to the index", {
  r <- sas_run(
    "
data _null_;
  i = 10;
  put 'before i=' i=;
  do i = 1 to i;
    put 'in     i=' i=;
  end;
  put 'out    i=' i=;
run;
"
  )
  put <- msgs(r)[grepl("^(before|in|out) ", msgs(r))]
  expect_equal(put, c("before i=i=10", sprintf("in     i=i=%d", 1:10), "out    i=i=11"))
  r <- sas_run("data a; i = 3; s = 0; do i = i to 2 * i by i - 2; s + i; end; run;")
  expect_equal(r$work$a$s, sum(3:6))
  expect_equal(r$work$a$i, 7)
})

test_that("the fallback to the level of classify_step() fails loud without a valid level", {
  prog <- "data a; x = 1; run;"
  orig <- classify_step
  local_mocked_bindings(dsir_level = function(an) {
    list(level = NA_character_, reasons = NA_character_)
  })
  expect_equal(sas_translate(prog)$steps[[1]]$level, "L1")
  for (bad in list(NA_character_, "L4", NULL)) {
    local_mocked_bindings(classify_step = function(an) {
      x <- orig(an)
      x["level"] <- list(bad)
      x
    })
    expect_error(sas_translate(prog), "classify_step\\(\\) gave no valid level")
  }
})

test_that("an L3 data set without variables keeps its observations", {
  prog <- "data b(keep=zz); x = 1; run;"
  for (lv in c("auto", "L3")) {
    b <- suppressWarnings(sas_run(prog, level = lv))$work$b
    expect_equal(dim(b), c(1L, 0L))
  }
  prog <- "data b(keep=zz); do x = 1 to 3; output; end; run;"
  for (lv in c("auto", "L3")) {
    b <- suppressWarnings(sas_run(prog, level = lv))$work$b
    expect_equal(dim(b), c(3L, 0L))
  }
})

test_that("OUTPUT statements that name output data sets are L2 and equal L3", {
  withr::local_options(sasonr.step_notes = TRUE)
  code <- "
data s; input x c $; datalines;
1 a
2 b
3 a
4 b
;
data hi lo; set s; y = x * 2; if c = 'a' then output hi; else output lo; run;
data a(keep=x) b(drop=x); set s; z = x + 1; output a; z = 99; output; run;
data m1 m2(rename=(x=w)); set s; if x > 2; run;
"
  auto <- sas_run(code)
  rows <- sas_run(code, level = "L3")
  expect_equal(vapply(auto$translation$steps, `[[`, "", "level"), c("L1", "L2", "L2", "L1"))
  expect_equal(auto$work, rows$work)
  expect_equal(auto$log, rows$log)
  expect_equal(auto$work$hi$y, c(2, 6))
  expect_equal(auto$work$lo$x, c(2, 4))
  # OUTPUT A writes to A only, OUTPUT to both: A has two rows per input row
  expect_equal(auto$work$a$x, rep(1:4, each = 2))
  expect_equal(auto$work$b$z, rep(99, 4))
  expect_equal(auto$work$m2$w, c(3, 4))
})

test_that("STOP right after SET is a row cut (L2) and equals L3", {
  withr::local_options(sasonr.step_notes = TRUE)
  code <- "
data src; input x; datalines;
1
2
3
;
data o1; set src; if x = 2 then stop; y = x * 10; output; run;
data o2; set src; stop; output; run;
data o3; set src; if _n_ > 2 then stop; run;
data o4; set src; if x > 9 then stop; run;
data o5; set src; y = x; if y = 2 then stop; run;
"
  auto <- sas_run(code)
  rows <- sas_run(code, level = "L3")
  expect_equal(
    vapply(auto$translation$steps, `[[`, "", "level"),
    c("L1", "L2", "L2", "L2", "L2", "L3")
  )
  expect_equal(auto$work, rows$work)
  expect_equal(auto$log, rows$log)
  expect_equal(auto$work$o1$y, 10)
  expect_equal(nrow(auto$work$o2), 0L)
  expect_equal(auto$work$o3$x, c(1, 2))
  # the row that executes STOP is read
  lg <- as.character(sas_log(auto))
  expect_true("NOTE: There were 2 observations read from the data set WORK.SRC." %in% lg)
  expect_true("NOTE: There were 1 observations read from the data set WORK.SRC." %in% lg)
})

test_that("STOP in a step without a reading statement is L2 and equals L3", {
  withr::local_options(sasonr.step_notes = TRUE)
  code <- "
data e; length c $4; x = 1; c = 'a'; stop; run;
data f; x = 1; if x = 2 then stop; y = 2; run;
"
  auto <- sas_run(code)
  rows <- sas_run(code, level = "L3")
  expect_equal(vapply(auto$translation$steps, `[[`, "", "level"), c("L2", "L2"))
  expect_equal(auto$work, rows$work)
  expect_equal(auto$log, rows$log)
  expect_equal(nrow(auto$work$e), 0L)
  expect_equal(names(auto$work$e), c("c", "x"))
  expect_equal(auto$work$f$y, 2)
})

test_that("PUT before other statements is L2 and writes the L3 log", {
  withr::local_options(sasonr.step_notes = TRUE)
  code <- "
data src; input x c $; datalines;
1 a
2 b
3 c
;
data o1; set src; put 'before ' x=; y = x * 10; put y 5.1 c; if x = 2 then delete; put 'kept' _n_=; run;
data o2; set src; if x > 1 then put 'big ' x; else put 'small ' x; x = -x; put x=; run;
data _null_; a = 1; put a=; a = 2; put 'now ' a; run;
data o3; set src; put x=; s + x; run;
"
  auto <- sas_run(code)
  rows <- sas_run(code, level = "L3")
  expect_equal(
    vapply(auto$translation$steps, `[[`, "", "level"),
    c("L1", "L2", "L2", "L2", "L3")
  )
  expect_equal(auto$work, rows$work)
  expect_equal(auto$log, rows$log)
  lg <- as.character(sas_log(auto))
  expect_equal(
    lg[grepl("^(before|kept|big|small|x=|a=|now)", lg)][1:12],
    c(
      "before x=1",
      "kept _N_=1",
      "before x=2",
      "before x=3",
      "kept _N_=3",
      "small 1",
      "x=-1",
      "big 2",
      "x=-2",
      "big 3",
      "x=-3",
      "a=1"
    )
  )
  expect_true(" 10.0a" %in% lg)
})

test_that("sas_rt_put_keep() keeps the guarded lines in row then statement order", {
  p <- sas_rt_put_new()
  df <- data.frame(.r = 1:3, .put1 = c("a1", "a2", "a3"), g = c(TRUE, FALSE, TRUE))
  df <- sas_rt_put_keep(df, p, ".put1", "g")
  expect_false(".put1" %in% names(df))
  df$.put2 <- "b"
  df <- sas_rt_put_keep(df[2:3, ], p, ".put2")
  expect_equal(sas_rt_put_flush(p), c("a1", "b", "a3", "b"))
})
