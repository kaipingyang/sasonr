# The rewritten loop of a row-by-row step (rowstep_hoist.R) gives what the loop
# as written gives: the data sets and the log of each program are the same with
# the rewrite forced for every step and with it turned off.

hoist_both <- function(prog, work) {
  run <- function(min_rows) {
    withr::local_options(sasonr.hoist_min_rows = min_rows)
    r <- suppressWarnings(sas_run(prog, work = work, level = "L3"))
    log <- sas_log(r)
    list(work = r$work, log = log[!grepl("real time|cpu time", log)])
  }
  list(on = run(0L), off = run(.Machine$integer.max))
}

hoist_input <- function(n = 60) {
  tibble::tibble(
    id = rep(seq_len(n / 6), each = 6),
    x = rep(
      c(1.5, NA, -2, 0, 3.25, 7, sas_missing(".A"), -0, sas_missing(".Z")),
      length.out = n
    ),
    s = rep(c("abc def", "  xyz", "", "12", "x1y", "3.5"), length.out = n),
    k = rep(c(1, 2, 3, 4, 5), length.out = n),
    a1 = rep(c(seq_len(5) / 7, -0), length.out = n),
    a2 = rev(seq_len(n)) / 3
  )
}

test_that("the rewritten loop gives the data sets and the log of the loop as written", {
  progs <- c(
    "data o; set inp; length t $ 20 u $ 20; t = upcase(strip(s)); u = catx('-', substr(s, 1, 3), t); kk = index(s, 'o'); run;",
    "data o; set inp; y = x + 1; z = k * 2; run;",
    "data o; set inp; y = input(s, 8.); run;",
    "data o; set inp; if k > 2; t = upcase(s); run;",
    "data o; set inp; if k < 2 then delete; t = upcase(s); y = k + 1; run;",
    "data o; if _n_ > 1 then output; set inp; t = upcase(s); run;",
    "data o; set inp; by id; retain tot 0 cnt; if first.id then tot = 0; tot = tot + x; if x > 0 then cnt + 1; if last.id then output; run;",
    "data o; set inp; if k > 2 then l = lag(k); d = dif(k); run;",
    "data o; set inp; array a{2} a1-a2; array b{2} b1-b2; do i = 1 to 2; b{i} = a{i} * 2; end; drop i; run;",
    "data o; set inp; length t $ 12 u $ 12; t = strip(s); u = upcase(t); v = length(u); w = v + k; run;",
    "data o; set inp; length t $ 12; t = upcase(s); if k > 3 then t = 'BIG'; u = cats(t, 'z'); run;",
    "data o; set inp; k = k * 2; y = k + 1; run;",
    "data o(keep = id t y rename = (t = tt)); set inp; length t $ 4; t = s; y = k; run;",
    "data o; set inp; if k > 4 then stop; t = upcase(s); run;",
    "data o; set inp; y = k / (k - 3); run;",
    "data o; set inp; output; t = upcase(s); output; run;",
    "data o; set inp; z = abs(x); w = (x = .A); v = -a1; u = a1 * 2; run;"
  )
  inp <- hoist_input()
  for (p in progs) {
    r <- hoist_both(p, list(inp = inp))
    expect_true(
      identical(r$on$work, r$off$work, num.eq = FALSE, single.NA = FALSE),
      info = p
    )
    expect_identical(r$on$log, r$off$log, info = p)
  }
})

test_that("a lazy variable is in the error dump", {
  inp <- hoist_input(12)
  r <- hoist_both("data o; set inp; y = input(s, 8.); run;", list(inp = inp))
  expect_identical(r$on$log, r$off$log)
  expect_true(any(grepl("a2=", r$on$log, fixed = TRUE)))
})

test_that("a hash object keeps its entries in insertion order and finds every key", {
  prog <- "
data o;
  if _n_ = 1 then do;
    declare hash h(ordered: 'a');
    h.definekey('k');
    h.definedata('k', 'v');
    h.definedone();
    declare hiter it('h');
  end;
  set inp end = eof;
  v = _n_;
  rc = h.replace();
  if eof then do;
    rc = h.remove(key: 3);
    rc = it.first();
    do while (rc = 0);
      output;
      rc = it.next();
    end;
  end;
  keep k v;
run;
"
  inp <- tibble::tibble(k = c(5, 3, 9, 1, 3, 7))
  r <- suppressWarnings(sas_run(prog, work = list(inp = inp)))
  expect_equal(r$work$o$k, c(1, 5, 7, 9))
  expect_equal(r$work$o$v, c(4, 1, 6, 3))
})

test_that("a hash object takes keys longer than a name may be", {
  long <- strrep("k", 12000)
  inp <- tibble::tibble(
    key = paste0(long, c("a", "b", "a", "c")),
    v = c(1, 2, 3, 4)
  )
  prog <- "
data o;
  if _n_ = 1 then do;
    declare hash h();
    h.definekey('key');
    h.definedata('v');
    h.definedone();
  end;
  set inp end = eof;
  rc = h.add();
  if eof then do;
    n = h.num_items;
    v = 0;
    rc2 = h.find();
  end;
  keep rc n v rc2;
run;
"
  o <- suppressWarnings(sas_run(prog, work = list(inp = inp)))$work$o
  expect_equal(o$rc, c(0, 0, 160036, 0))
  expect_equal(o$n[4], 3)
  expect_equal(o$v[4], 4)
  expect_equal(o$rc2[4], 0)
})

test_that("an empty or non-numeric SASONR_HOIST_MIN_ROWS is not set", {
  withr::local_options(sasonr.hoist_min_rows = NULL)
  for (v in c("", "abc")) {
    withr::local_envvar(SASONR_HOIST_MIN_ROWS = v)
    expect_identical(hoist_min_rows(), fast_rows)
  }
  withr::local_envvar(SASONR_HOIST_MIN_ROWS = "0")
  expect_identical(hoist_min_rows(), 0L)
})
