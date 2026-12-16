# Cross-row patterns computed over the columns (L2) that a row-by-row run
# (L3) computes one row at a time: LAG/DIF under IF conditions on the current
# row, and a retained running value `t = t + e;`. Both levels must give the
# same data sets and the same log.

l2_data <- function(n = 60, miss = TRUE) {
  set.seed(7)
  x <- round(stats::rnorm(n), 2)
  if (miss) {
    x[c(5, 23, 40)] <- NA
  }
  tibble::tibble(
    id = rep(seq_len(ceiling(n / 6)), each = 6)[seq_len(n)],
    x = x,
    y = round(stats::runif(n) * 10),
    c = sample(c("A", "B", " "), n, TRUE)
  )
}

expect_same_as_rows <- function(code, level, data = l2_data()) {
  auto <- sas_run(code, work = list(inp = data))
  rows <- sas_run(code, work = list(inp = data), level = "L3")
  expect_equal(auto$translation$steps[[1]]$level, level, info = code)
  expect_identical(auto$work$o, rows$work$o, info = code)
  expect_identical(auto$log, rows$log, info = code)
}

test_that("LAG/DIF under conditions on the current row are vectorised", {
  for (code in c(
    "data o; set inp; if x > 0 then l = lag(x); d = dif(x); run;",
    "data o; set inp; if c = 'A' then l = lag2(y); else l = -1; run;",
    "data o; set inp; if x > 0 then do; l = lag(c); m = dif(y); end; run;",
    "data o; set inp; by id; if first.id then l = .; else l = lag(x); run;",
    "data o; set inp; if y > 8; if x > 0 then l = lag(x); run;",
    "data o; set inp; if y > 2 then s + lag(x); run;",
    "data o; set inp; if y > 4 then do; l = lag(x); output; end; run;"
  )) {
    expect_same_as_rows(code, "L2")
  }
})

test_that("LAG/DIF under conditions on carried values stay row by row", {
  expect_same_as_rows(
    "data o; set inp; retain m 0; if y > m then l = lag(x); m = y; run;",
    "L3"
  )
})

test_that("a retained running value t = t + e is vectorised", {
  for (code in c(
    "data o; set inp; retain t 0; t = t + x; run;",
    "data o; set inp; by id; retain n; if first.id then n = 0; n = n + 1; run;",
    "data o; set inp; by id; retain tot 0; if first.id then tot = 0; tot = tot + x; if last.id then output; run;",
    "data o; set inp; retain t; t = x * 2 + t; u = t; run;",
    "data o; set inp; by id; retain t; if first.id then t = .; t = t + y; run;",
    "data o; set inp; retain t 0; t = t + y; if t > 50 then delete; run;"
  )) {
    expect_same_as_rows(code, "L2")
  }
  for (miss in c(TRUE, FALSE)) {
    expect_same_as_rows(
      "data o; set inp; retain t 0; t = t + x; run;",
      "L2",
      l2_data(miss = miss)
    )
  }
})

test_that("other shapes of a retained running value stay row by row", {
  for (code in c(
    "data o; set inp; retain t 0; u = t; t = t + y; run;",
    "data o; set inp; retain t 0; if y > 5 then t = 0; t = t + y; run;",
    "data o; set inp; retain t .a; t = t + y; run;"
  )) {
    expect_same_as_rows(code, "L3")
  }
})

test_that("a running value that overflows is re-run row by row", {
  d <- tibble::tibble(z = c(1e308, 1e308, 1))
  code <- "data o; set inp; retain t 0; t = t + z; run;"
  auto <- sas_run(code, work = list(inp = d))
  rows <- sas_run(code, work = list(inp = d), level = "L3")
  expect_identical(auto$work$o, rows$work$o)
  expect_identical(auto$log, rows$log)
})

test_that("sas_fn_lag(.when =) lags over the rows where the call runs", {
  expect_identical(
    sas_fn_lag(c(1, 2, 3, 4, 5), 1L, .when = c(TRUE, FALSE, TRUE, FALSE, TRUE))[c(1, 3, 5)],
    c(NA, 1, 3)
  )
  expect_identical(sas_fn_dif(c(1, 2, 4), 1L, .when = c(TRUE, TRUE, TRUE)), c(NA, 1, 2))
  expect_identical(sas_fn_lag(5, 1L, .when = c(TRUE, TRUE)), c(NA, 5))
  expect_identical(sas_fn_lag(c("a", "b"), 1L, 2L, .when = c(FALSE, TRUE)), c("a", "  "))
  expect_identical(sas_fn_dif(c(1, 4, 9), .when = c(TRUE, FALSE, TRUE)), c(NA, 4, 8))
})

test_that("sas_retain() carries the last assignment forward", {
  x <- c(3, -1, 5, -2)
  expect_identical(sas_retain(x, .when = x > 0), c(3, 3, 5, 5))
  expect_identical(sas_retain(x, .when = x > 4), c(NA, NA, 5, 5))
  expect_identical(
    sas_retain(list(1, 2), .when = list(c(TRUE, FALSE, TRUE), c(FALSE, FALSE, TRUE))),
    c(1, 1, 2)
  )
  expect_identical(sas_retain("b", .when = c(FALSE, TRUE), .init = "a"), c("a", "b"))
  expect_error(sas_retain(list(1, 2), .when = list(TRUE)), class = "sasonr_error")
})

test_that("sas_rt_recur_add() is linear in the number of rows", {
  skip_if_not_perf()
  # the fastest of three runs (garbage collection adds noise to one run)
  best <- function(n) {
    min(vapply(1:3, function(k) system.time(sas_rt_recur_add(rep(1, n), 0, n = n))[["elapsed"]], 0))
  }
  best(1e5)
  t1 <- best(2e5)
  t2 <- best(8e5)
  expect_lt(t2, 16 * max(t1, 0.05))
})

test_that("LAG of a character value starts with blanks of its length", {
  code <- "
data o;
  length c1 $ 1 c3 $ 3;
  input c1 $ c3 $ y;
  j1 = '[' || lag(c1) || ']';
  j3 = '[' || lag(c3) || ']';
  j3b = '[' || lag2(c3) || ']';
  if y > 1 then k3 = '[' || lag(c3) || ']';
  datalines;
a abc 1
b de 2
c f 3
d ghi 2
;
run;
data p; set o; m3 = '<' || lag(c3) || '>'; if y > 1 then q3 = '<' || lag(c3) || '>'; run;
"
  for (level in c("auto", "L3")) {
    r <- sas_run(code, level = level)
    expect_identical(r$work$o$j1, c("[ ]", "[a]", "[b]", "[c]"), info = level)
    expect_identical(r$work$o$j3, c("[   ]", "[abc]", "[de ]", "[f  ]"), info = level)
    expect_identical(r$work$o$j3b, c("[   ]", "[   ]", "[abc]", "[de ]"), info = level)
    expect_identical(r$work$o$k3, c("", "[   ]", "[de ]", "[f  ]"), info = level)
    expect_identical(r$work$p$m3, c("<   >", "<abc>", "<de >", "<f  >"), info = level)
    expect_identical(r$work$p$q3, c("", "<   >", "<de >", "<f  >"), info = level)
  }
})

test_that("LAG/DIF calls under IF are translated at level L2", {
  prog <- function(n) {
    paste(
      c(
        "data o; set inp;",
        sprintf(
          "if y > %d then do; if x > 0 then l%d = lag(x); end; else m%d = dif(y);",
          seq_len(n) %% 10,
          seq_len(n),
          seq_len(n)
        ),
        "run;"
      ),
      collapse = "\n"
    )
  }
  inp <- tibble::tibble(x = c(1, -1, 2), y = c(1, 5, 9))
  tr <- sas_translate(prog(25), work = list(inp = inp))
  expect_equal(tr$steps[[1]]$level, "L2")
})

test_that("LAG/DIF translation time is linear in the step", {
  skip_if_not_perf()
  prog <- function(n) {
    paste(
      c(
        "data o; set inp;",
        sprintf(
          "if y > %d then do; if x > 0 then l%d = lag(x); end; else m%d = dif(y);",
          seq_len(n) %% 10,
          seq_len(n),
          seq_len(n)
        ),
        "run;"
      ),
      collapse = "\n"
    )
  }
  inp <- tibble::tibble(x = c(1, -1, 2), y = c(1, 5, 9))
  tr_time <- function(n) {
    system.time(sas_translate(prog(n), work = list(inp = inp)))[["elapsed"]]
  }
  tr_time(10)
  t1 <- tr_time(25)
  t2 <- tr_time(100)
  expect_lt(t2, 16 * max(t1, 0.05))
})

test_that("IF-THEN DO blocks of resets let baseline and LOCF carries vectorise", {
  d <- l2_data()
  d$x[c(8, 9)] <- c(sas_missing(".A"), sas_missing("._"))
  d$fl <- ifelse(d$y > 6, "Y", "")
  for (code in c(
    "data o; set inp; by id; retain base locf; l = lag(x);
       if first.id then do; base = .; locf = .; l = .; end;
       if fl = 'Y' then base = x; if not missing(x) then locf = x;
       chg = x - base; f = first.id; g = last.id; run;",
    "data o; set inp; by id; retain base locf bc; length bc $ 3;
       if first.id then do; base = x; bc = ''; end;
       if fl = 'Y' then base = x; if not missing(x) then locf = x;
       if fl = 'Y' then bc = c; chg = (x - base) * 100;
       if x = .A then delete; run;",
    "data o; set inp; by id; retain base;
       if first.id and y > 2 then do; base = .; k = 1; end;
       if fl = 'Y' then base = x; if last.id then output; run;"
  )) {
    expect_same_as_rows(code, "L2", d)
  }
})

test_that("IF-THEN DO blocks and deletes that are not provably the same stay row by row", {
  d <- l2_data()
  d$fl <- ifelse(d$y > 6, "Y", "")
  for (code in c(
    # the condition reads a variable the block assigns
    "data o; set inp; by id; retain base m 0;
       if m = 0 then do; m = 1; base = .; end; if fl = 'Y' then base = x; run;",
    # arithmetic in the condition (a missing-value NOTE on every evaluation)
    "data o; set inp; by id; retain base;
       if x + 1 > 0 then do; base = .; k = 1; end; if fl = 'Y' then base = x; run;",
    # a DELETE between two assignments of the carried value
    "data o; set inp; by id; retain base;
       if first.id then base = .; if y = 3 then delete; if fl = 'Y' then base = x; run;"
  )) {
    expect_same_as_rows(code, "L3", d)
  }
})
