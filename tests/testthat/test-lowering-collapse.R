# Lowering of stateful DATA step patterns to vectorised code (spec 12 section
# 16, spec 01 P1-12 / P1-13): FIRST.-reset sums as collapse::fcumsum(), DOW
# loops, OUTPUT statements, unrolled DO loops. Every pattern is checked against
# the row loop (level = "L3") of the same program.

# the sequential sum statement (the former row loop of sas_rt_cumsum()): the
# reference for sas_rt_sum_incr() + collapse::fcumsum()
ref_sum <- function(x, start, first = NULL) {
  n <- length(x)
  out <- numeric(n)
  acc <- start
  for (i in seq_len(n)) {
    if (!is.null(first) && isTRUE(as.logical(first[i]))) {
      acc <- start
    }
    v <- x[i]
    if (is.na(acc)) {
      if (!is.na(v)) acc <- 0 + v
    } else {
      acc <- acc + (if (is.na(v)) 0 else v)
    }
    out[i] <- if (is.na(acc) && is.na(v)) v else acc
  }
  out
}

new_sum <- function(x, start, first = NULL) {
  inc <- sas_rt_sum_incr(x, start, first, n = length(x))
  g <- if (!is.null(first)) sas_rt_runs(first)
  sas_rt_sum_total(collapse::fcumsum(inc, g = g, na.rm = TRUE))
}

same_bits <- function(a, b) identical(writeBin(a, raw()), writeBin(b, raw()))

test_that("sas_rt_sum_incr() + collapse::fcumsum() adds as the sum statement does", {
  set.seed(1)
  res <- logical(160L)
  slot <- 0L
  for (k in 1:20) {
    n <- sample(0:400, 1)
    x <- runif(n) * 10^sample(-8:16, n, TRUE) * sample(c(-1, 1), n, TRUE)
    x[sample(n, n %/% 10)] <- NA
    x[sample(n, n %/% 20)] <- -0
    first <- if (n) as.numeric(c(TRUE, runif(n - 1) < 0.15)) else numeric()
    for (start in c(0, 10, 0.1, NA)) {
      res[slot + 1L] <- same_bits(new_sum(x, start), ref_sum(x, start))
      res[slot + 2L] <- same_bits(new_sum(x, start, first), ref_sum(x, start, first))
      slot <- slot + 2L
    }
  }
  expect_identical(which(!res), integer())
  # cancellation: double addition in row order, not extended precision
  expect_identical(new_sum(c(1e16, 1, -1e16), 0), c(1e16, 1e16, 0))
  expect_identical(
    new_sum(c(1e16, 1, -1e16, 1e16, 1, -1e16), 0, c(1, 0, 0, 1, 0, 0)),
    c(1e16, 1e16, 0, 1e16, 1e16, 0)
  )
  # the first addition of a run: 0 + -0 is +0
  expect_identical(1 / new_sum(-0, 0), Inf)
  # a missing total stays missing while the values of its run are missing
  expect_identical(new_sum(c(NA, 2, NA, NA, 3), NA, c(1, 0, 0, 1, 0)), c(NA, 2, 2, NA, 3))
  # special missing values keep their kind; another kind fails loud
  a <- sas_na(".A")
  expect_identical(sas_miss_code(new_sum(c(a, 1), a)), sas_miss_code(c(a, 1)))
  expect_error(new_sum(c(a, 1), NA), class = "sasonr_unsupported")
  # overflow and a total that starts at -0 fail loud
  expect_error(new_sum(c(1e308, 1e308), 0), class = "sasonr_unsupported")
  expect_error(sas_rt_sum_incr(1, -0), class = "sasonr_unsupported")
  # the runs of a FIRST. flag as a collapse grouping
  expect_equal(as.integer(sas_rt_runs(c(1, 0, 1, 1, 0))), c(1L, 1L, 2L, 3L, 3L))
  expect_identical(sas_rt_cumsum(c(1, NA, 2), 0, 3), c(1, 1, 3))
})

lc_data <- "
data a; input g h x y; datalines;
1 1 1 5
1 1 . 2
1 2 2 .
2 1 3 1
2 1 -1 7
2 2 1e16 1
2 2 1 1
2 2 -1e16 1
3 1 . .
;
"

expect_lowered <- function(code, levels) {
  tr <- sas_translate(paste0(lc_data, code))
  expect_equal(vapply(tr$steps, function(s) s$level %||% "-", "")[-1], levels)
  if (identical(levels, "L3")) {
    return(invisible(tr))
  }
  auto <- sas_run(paste0(lc_data, code))
  rows <- sas_run(paste0(lc_data, code), level = "L3")
  expect_identical(auto$work, rows$work)
  expect_identical(msgs(auto), msgs(rows))
  auto$tr <- tr
  invisible(auto)
}

test_that("FIRST.-reset sums are collapse::fcumsum() per BY group, also under conditions", {
  r <- expect_lowered(
    "
data s1; set a; by g; if first.g then t = 0; t + x; if last.g then output; run;
data s2; set a; by g h; retain c 10; if first.h then t = 0; if y > 1 then t + x; c + 1; run;
data s3; set a; by g; if first.g then t = 0; select; when (y > 3) t + x; otherwise u + 1; end; run;
data s4; set a; by g; if first.g then t = .; t + x; run;
",
    c("L2", "L2", "L2", "L2")
  )
  code <- r$tr$steps[[2]]$code
  expect_match(code, "sas_cumsum(x, init = 0, .by = first.g", fixed = TRUE)
  expect_false(grepl("sas_rt_sum", code, fixed = TRUE))
  expect_false(grepl("group_by", code))
  expect_equal(r$work$s1$t, c(3, 4, 0))
  # a condition on the carried total itself stays row by row
  expect_lowered("data s5; set a; by g; if first.g then t = 0; if t < 3 then t + x; run;", "L3")
})

test_that("a sum reset under conditions on the current row restarts the total", {
  r <- expect_lowered(
    "
data r1; set a; by g; if y = 1 then t = 0; else if first.g then t + 1; u = t * 2; run;
data r2; set a; retain t 10; if g = 2 then t = 5; t + x; w = t; run;
data r3; set a; if y > 4 then t = 1; if h = 2 then t + x; run;
",
    c("L2", "L2", "L2")
  )
  expect_match(r$tr$steps[[3]]$code, "first = .rsm_t", fixed = TRUE)
  expect_equal(r$work$r2$t[1:4], c(11, 11, 13, 8))
  # the reset after the sum statement, a reset that reads the total, a reset
  # to a missing value stay row by row
  expect_lowered("data r4; set a; t + x; if y = 1 then t = 0; run;", "L3")
  expect_lowered("data r5; set a; if t > 2 then t = 0; t + x; run;", "L3")
  expect_lowered("data r6; set a; if y = 1 then t = .; t + x; run;", "L3")
  # the first row starts at the RETAIN value unless the reset runs there
  expect_identical(
    sas_rt_sum_incr(c(1, 2, 3), 5, first = c(FALSE, TRUE, FALSE), init = 10),
    c(11, 7, 3)
  )
  expect_error(
    sas_rt_sum_incr(1, 5, first = FALSE, init = NA),
    class = "sasonr_unsupported"
  )
})

test_that("constant array subscripts resolve to the element variable", {
  r <- expect_lowered(
    "
data c1; set a; array q{2} x y; z = q{2}; run;
data c2; set a; array q{2,2} g h x y; z = q{2,1}; w = q{1,2}; run;
data c3; set a; array q{2} x y; z = q{1.9}; run;
data c4; set a; array q{2} x y; do i = 1 to 2; z = q{i}; end; run;
data c6; set a; array q{3} x1-x3 (10 20 30); z = q{2}; run;
",
    c("L1", "L1", "L1", "L1", "L1")
  )
  expect_match(r$tr$steps[[2]]$code, "z = y", fixed = TRUE)
  expect_match(r$tr$steps[[3]]$code, "z = x", fixed = TRUE)
  expect_match(r$tr$steps[[3]]$code, "w = h", fixed = TRUE)
  expect_match(r$tr$steps[[4]]$code, "z = x", fixed = TRUE)
  expect_match(r$tr$steps[[5]]$code, "z = x", fixed = TRUE)
  expect_match(r$tr$steps[[6]]$code, "z = x2", fixed = TRUE)
  # an out-of-range constant stays row-wise, for the runtime error of the row loop
  expect_lowered("data c5; set a; array q{2} x y; z = q{5}; run;", "L3")
})

test_that("variable array subscripts read through sas_array()", {
  r <- expect_lowered(
    "
data d1; set a; array q{3} q1-q3; k = g; z = q{k}; run;
data d2; set a; array q{2,2} g h x y; i = h; j = h; z = q{i, j}; run;
data d3; set a; array q{0:2} q1-q3; k = g; z = q{k - 1}; run;
data d4; set a; array q{3} q1-q3; k = g; if q{k} > 2 then z = 1; else z = 0; run;
data d5; set a; by g; if first.g then t = 0; t + x; array q{3} q1-q3; k = g; z = q{k}; run;
data d6; set a; array q{2,2} g h x y; i = h; z = q{i, 1}; run;
",
    c("L1", "L1", "L1", "L1", "L2", "L1")
  )
  code <- function(k) r$tr$steps[[k]]$code
  expect_match(code(2), "sas_array(q1, q2, q3)[k]", fixed = TRUE)
  expect_match(
    code(3),
    "sas_array(g, h, x, y, .dim = c(2L, 2L))[i, j]",
    fixed = TRUE
  )
  expect_match(code(4), "sas_array(q1, q2, q3, .lower = 0L)[sas_sub(k, 1", fixed = TRUE)
  expect_match(code(5), "sas_array(q1, q2, q3)[k]", fixed = TRUE)
  expect_match(code(6), "sas_cumsum(x, init = 0, .by = first.g", fixed = TRUE)
  expect_match(
    code(7),
    "sas_array(g, h, x, y, .dim = c(2L, 2L))[i, 1]",
    fixed = TRUE
  )
  # a variable-subscript write keeps the step row-wise; a read in the same
  # step goes through sas_array()
  tr <- sas_translate(paste0(
    lc_data,
    "data d7; set a; array q{3} q1-q3; k = g; q{k} = 9; z = q{k}; run;"
  ))
  expect_equal(tr$steps[[2]]$level, "L3")
  expect_match(
    tr$steps[[2]]$code,
    "sas_array(pdv$q1, pdv$q2, pdv$q3)[pdv$k]",
    fixed = TRUE
  )
  expect_match(
    tr$steps[[2]]$code,
    "pdv[[.arr_q[sas_rt_idx(pdv$k, 1L, 3L)]]] <- 9",
    fixed = TRUE
  )
  # PUT, the VNAME family and a temporary array keep the row-wise path
  expect_lowered("data d8; set a; array q{3} q1-q3; k = g; put q{k}=; run;", "L3")
  expect_lowered("data d9; set a; array q{3} q1-q3; k = g; z = vname(q{k}); run;", "L3")
  expect_lowered(
    "data d10; set a; array b{3} _temporary_ (1 2 3); b{1} = x; k = g; z = b{k}; run;",
    "L3"
  )
})

test_that("a temporary array of constants reads through sas_array() or a literal", {
  r <- expect_lowered(
    "
data t1; set a; array b {3} _temporary_ (10 20 30); p = x / b{g} * 100; run;
data t2; set a; array b {0:3} _temporary_ (1.5 2 3 4); if h = 2 then q = b{g}; run;
data t4; set a; array b {3} _temporary_ (10 20 30); z = b{2}; run;
data t5; set a; array m {2,3} _temporary_ (11 12 13 21 22 23); z = m{2.2, 1.999}; run;
data t6; set a; array b {-2:0} _temporary_ (7 8 9); z = b{-1.5}; run;
data t7; set a; array m {2,3} _temporary_ (11 12 13 21 22 23); z = m{h, g}; run;
data t8; set a; array c {2} $ 3 _temporary_ ('a' 'bb'); z = c{h}; run;
",
    rep("L1", 7)
  )
  code <- function(k) r$tr$steps[[k]]$code
  expect_match(code(2), "sas_array(10, 20, 30)[g]", fixed = TRUE)
  expect_match(code(3), "sas_array(1.5, 2, 3, 4, .lower = 0L)[g]", fixed = TRUE)
  expect_match(code(4), "z = 20", fixed = TRUE)
  expect_match(code(5), "z = 21", fixed = TRUE)
  expect_match(code(6), "z = 8", fixed = TRUE)
  expect_match(
    code(7),
    "sas_array(11, 12, 13, 21, 22, 23, .dim = c(2L, 3L))[",
    fixed = TRUE
  )
  expect_match(code(8), "sas_array(\"a  \", \"bb \")[h]", fixed = TRUE)
  # an assigned array, character values stay row by row
  expect_lowered("data t3; set a; array b {3} _temporary_ (1 2 3); b{1} = x; z = b{g}; run;", "L3")
  # a subscript out of range: the step runs row by row (where it fails)
  expect_lowered("data t9; set a; array b {3} _temporary_ (1 2 3); z = b{5}; run;", "L3")
  # a subscript that is not a whole number is truncated toward zero
  expect_identical(sas_array(5, 6)[c(1.5, 2.9999, 2 + 2^-51)], c(5, 6, 6))
  expect_identical(sas_array(4, 5, 6, .lower = -1L)[c(-0.5, -1.5, 1.7)], c(5, 4, 6))
  expect_error(sas_array(5, 6)[0.5], class = "sasonr_runtime_error")
})

test_that("a DOW loop is one row per BY group", {
  r <- expect_lowered(
    "
data d1; do until (last.g); set a; by g; total = sum(total, x); n = sum(n, 1); end; mean = total / n; output; total = .; n = .; run;
data d2; do until (last.h); set a; by g h; s + x; end; run;
data d3; do until (last.g); set a; by g; tot = sum(tot, x); output; end; gt = tot; output; tot = .; gt = .; run;
data d4; do until (last.g); set a; by g; if y > 1 then k + 1; end; run;
",
    c("L2", "L2", "L2", "L2")
  )
  expect_true(all(vapply(
    r$tr$steps[-1],
    function(s) "DOW loop as one row per BY group" %in% s$reasons,
    NA
  )))
  expect_equal(r$work$d1$total, c(3, 4, NA))
  # a value carried within the group that the loop reads stays row by row
  expect_lowered("data d5; do until (last.g); set a; by g; if x > 0 then m = x; end; run;", "L3")
  expect_lowered("data d6; do until (last.g); set a; by g; p = q; q = x; end; run;", "L3")
})

test_that("OUTPUT statements are filters and snapshots of the output columns", {
  r <- expect_lowered(
    "
data o1; set a; z = x * 2; if z > 1 then output; run;
data o2; set a; z = 1; output; if x > 1 then do; z = 2; output; end; if y = . then delete; z = 3; output; run;
data o3; length c $ 4; c = 'abcdef'; output; c = 'x'; output; run;
data o4; set a; if x > 0 then output; z = 5; run;
",
    c("L2", "L2", "L2", "L2")
  )
  expect_equal(r$work$o3$c, c("abcd", "x"))
  expect_equal(nrow(r$work$o2), 19L)
  # an OUTPUT before the sum statement completes the total stays row by row
  expect_lowered("data o5; set a; by g; output; t + x; run;", "L3")
  # OUTPUT that names a data set routes the rows; in an iterative DO loop
  # it stays row by row
  expect_lowered("data o6 o7; set a; output o6; run;", "L2")
  expect_lowered("data o8 o9; set a; do i = 1 to h; output o8; end; run;", "L3")
})

test_that("small DO loops with constant bounds are unrolled", {
  r <- expect_lowered(
    "
data u1; do i = 1 to 5; x = i * 2; output; end; run;
data u2; do v = 0, 1; do w = 'a', 'bb'; output; end; end; run;
data u3; set a; array q{2} x y; array r{2} r1-r2; do i = 1 to dim(q); r{i} = q{i} * 10; end; run;
data u4; do k = 5 to 1 by -2; output; end; run;
data u5; do i = 0.1 to 0.5 by 0.1; output; end; run;
",
    c("L2", "L2", "L1", "L2", "L2")
  )
  expect_equal(r$work$u4$k, c(5, 3, 1))
  expect_equal(r$work$u3$i, rep(3, 9))
  # too many iterations, a LAG in the body, a subscript out of range: row loop
  expect_lowered("data u6; do i = 1 to 101; output; end; run;", "L3")
  # no iteration: the OUTPUT statement still turns the implicit output off;
  # a declarative statement in the body acts once
  expect_lowered("data u9; do i = 1 to 0; output; end; run;", "L3")
  expect_lowered("data u10; do i = 1 to 2; length m 8; m = i; end; run;", "L3")
  expect_lowered("data u7; set a; do i = 1 to 2; p = lag(x); end; run;", "L3")
  expect_lowered(
    "data u8; set a; array q{2} x y; do i = 1 to 2; q{i + 1} = 0; end; run;",
    "L3"
  )
})

test_that("the script shows a running sum as sas_cumsum()", {
  tr <- sas_translate(paste0(lc_data, "data s; set a; by g; if first.g then t = 0; t + x; run;"))
  expect_true(any(grepl("sas_cumsum(", as.character(sas_script(tr)), fixed = TRUE)))
})

# missing totals, special missing values, the log of a DOW loop (review of
# the first version): auto and row by row agree on data and log
rv_data <- "
data a; input g h x y; datalines;
1 1 1 5
1 1 . 2
1 2 2 .
2 1 3 1
2 1 -1 7
2 2 .A 1
2 2 1 1
3 1 . .
3 1 -2 0
;
"

expect_same_as_rows <- function(code, level = NULL) {
  p <- paste0(rv_data, code)
  if (!is.null(level)) {
    tr <- sas_translate(p)
    expect_equal(tr$steps[[2]]$level, level, info = code)
  }
  a <- tryCatch(sas_run(p), error = function(e) e)
  b <- tryCatch(sas_run(p, level = "L3"), error = function(e) e)
  if (inherits(b, "error")) {
    expect_s3_class(a, class(b)[1])
    expect_identical(conditionMessage(a), conditionMessage(b))
    return(invisible())
  }
  expect_identical(a$work, b$work, info = code)
  expect_identical(msgs(a), msgs(b), info = code)
}

test_that("a missing total stays missing where a conditional sum statement does not run", {
  # c1: reset to missing, the sum under a condition
  expect_same_as_rows("data o; set a; by g; if first.g then s=.; if y>1 then s+x; run;", "L2")
  # r1, r2: RETAIN s . starts the total missing (not 0)
  expect_same_as_rows("data o; set a; retain s .; s+x; run;", "L2")
  expect_same_as_rows("data o; set a; retain s .; if y>1 then s+x; run;", "L2")
  r <- sas_run("data a; input x; datalines;\n.\n2\n.\n;\ndata o; set a; retain s .; s+x; run;")
  expect_identical(r$work$o$s, c(NA, 2, 2))
  # r13: a special missing start is row by row (it fails loud there)
  expect_same_as_rows("data o; set a; retain s .A; s+x; run;", "L3")
  expect_same_as_rows("data o; set a; retain s; s+x; run;")
})

test_that("a DOW loop keeps the log of SUM and of the statements after OUTPUT", {
  # n2: the missing results of SUM(t, x) are counted in the log
  expect_same_as_rows(
    "data o; do until (last.g); set a(where=(x ne .A)); by g; t=sum(t,x); end; run;",
    "L2"
  )
  expect_same_as_rows("data o; do until (last.g); set a; by g; t=sum(t,x); end; run;")
  # w15, w20: an assignment after the last OUTPUT stays (no uninitialized NOTE)
  expect_same_as_rows(
    "data o; do until (last.g); set a(where=(x ne .A)); by g; t=sum(t,x); end; output; u=t+1; run;"
  )
  expect_same_as_rows(
    "data o; do until (last.g); set a(where=(x ne .A)); by g; t=sum(t,x); output; end; k=1; run;"
  )
})
