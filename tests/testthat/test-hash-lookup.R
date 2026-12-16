# A read-only hash look-up (DECLARE HASH with DATASET:, FIND or CHECK) runs
# as one keyed match in a vectorised step; its result and log are those of
# the row-by-row step.

hl_data <- function() {
  list(
    lkp = data.frame(
      code = c("A", "B", "A", "C", " B"),
      name = c("first", "beta", "second", "gamma", "lead"),
      val = c(1, 2, 3, 4, 5)
    ),
    drv = data.frame(
      code = c("X", "A", "B", "Y", "C", "A", " B", ""),
      x = 1:8
    )
  )
}

hl_step <- function(body, before = "if 0 then set lkp;", declare_after = FALSE) {
  decl <- paste(
    "if _n_ = 1 then do;",
    "declare hash h(dataset: 'lkp');",
    "h.definekey('code'); h.definedata('name', 'val'); h.definedone();",
    "end;"
  )
  paste(
    "data out;",
    before,
    if (!declare_after) decl,
    "set drv;",
    if (declare_after) decl,
    body,
    "run;"
  )
}

expect_same_as_rows <- function(code, data, level = "L1") {
  auto <- sas_run(code, work = data)
  rows <- sas_run(code, work = data, level = "L3")
  st <- auto$translation$steps[[length(auto$translation$steps)]]
  expect_equal(st$level, level, info = code)
  expect_identical(auto$work, rows$work, info = code)
  expect_identical(
    as.character(sas_log(auto, echo = FALSE)),
    as.character(sas_log(rows, echo = FALSE)),
    info = code
  )
  auto
}

test_that("IF FIND() THEN CALL MISSING is a keyed match: first observation of a key wins", {
  d <- hl_data()
  for (body in c(
    "if h.find() ne 0 then call missing(name, val);",
    "if h.find() then call missing(val, name);",
    "rc = h.find(); if rc ne 0 then call missing(name, val);",
    "if x ne 3; if x = 6 then delete; if h.find() then call missing(name, val);"
  )) {
    r <- expect_same_as_rows(hl_step(body), d)
    expect_match(
      r$translation$steps[[1]]$reasons,
      "hash look-ups as keyed matches",
      all = FALSE
    )
  }
  r <- sas_run(hl_step("if h.find() ne 0 then call missing(name, val);"), work = d)
  expect_identical(
    trimws(r$work$out$name),
    c("", "first", "beta", "", "gamma", "first", "lead", "")
  )
  expect_identical(r$work$out$val, c(NA, 1, 2, NA, 4, 1, 5, NA))
})

test_that("CHECK and FIND with data variables that are not retained", {
  d <- hl_data()
  expect_same_as_rows(hl_step("rc = h.check();"), d)
  expect_same_as_rows(
    hl_step("rc = h.find(); y = val * 2;", before = "length name $8 val 8;"),
    d
  )
  expect_same_as_rows(
    hl_step(
      "val = -1; rc = h.find();",
      before = "length name $8 val 8;",
      declare_after = TRUE
    ),
    d
  )
})

test_that("numeric keys: missing values by kind, -0 as 0", {
  d <- list(
    lkp = data.frame(code = c(NA, sas_missing(".A"), 1, -0), name = c("dot", "a", "one", "zero")),
    drv = data.frame(code = c(NA, sas_missing(".A"), sas_missing(".B"), 1, 0, -0, 2))
  )
  code <- paste(
    "data out; if 0 then set lkp;",
    "if _n_ = 1 then do; declare hash h(dataset: 'lkp');",
    "h.definekey('code'); h.definedata('name'); h.definedone(); end;",
    "set drv; rc = h.find(); if rc ne 0 then call missing(name); run;"
  )
  r <- expect_same_as_rows(code, d)
  expect_identical(trimws(r$work$out$name), c("dot", "a", "", "one", "zero", "zero", ""))
  expect_identical(r$work$out$rc, c(0, 0, 160038, 0, 0, 0, 160038))
})

test_that("an empty driving data set loads the table only when DECLARE comes first", {
  d <- hl_data()
  d$drv <- d$drv[0, ]
  for (after in c(FALSE, TRUE)) {
    expect_same_as_rows(
      hl_step("if h.find() ne 0 then call missing(name, val);", declare_after = after),
      d
    )
  }
})

test_that("look-ups the keyed match does not cover stay row by row", {
  d <- hl_data()
  # a miss keeps the values of the last hit (retained by IF 0 THEN SET)
  expect_same_as_rows(hl_step("rc = h.find();"), d, level = "L3")
  # the data variables read before the look-up
  expect_same_as_rows(
    hl_step("y = val; if h.find() ne 0 then call missing(name, val);"),
    d,
    level = "L3"
  )
  # another method
  expect_same_as_rows(hl_step("rc = h.find(); n = h.num_items;"), d, level = "L3")
})

test_that("a type mismatch between the table and the PDV fails loud", {
  d <- hl_data()
  d$lkp$val <- as.character(d$lkp$val)
  code <- hl_step(
    "if h.find() ne 0 then call missing(name, val);",
    before = "length name $8 val 8;"
  )
  expect_error(sas_run(code, work = d, on_error = "abort"), class = "sasonr_unsupported")
})

test_that("the look-up step takes time linear in its rows", {
  skip_if_not_perf()
  mk <- function(n) {
    list(
      lkp = data.frame(code = sprintf("K%05d", 1:500), val = as.numeric(1:500)),
      drv = data.frame(code = sprintf("K%05d", (seq_len(n) %% 700) + 1L))
    )
  }
  code <- paste(
    "data out; if 0 then set lkp;",
    "if _n_ = 1 then do; declare hash h(dataset: 'lkp');",
    "h.definekey('code'); h.definedata('val'); h.definedone(); end;",
    "set drv; if h.find() ne 0 then call missing(val); run;"
  )
  d1 <- mk(5e4)
  d2 <- mk(2e5)
  t1 <- min(replicate(2, system.time(sas_run(code, work = d1))[["elapsed"]]))
  t2 <- min(replicate(2, system.time(sas_run(code, work = d2))[["elapsed"]]))
  # linear: about 4; quadratic: about 16
  expect_lt(t2 / t1, 8)
})

test_that("several look-ups in one step: two objects, one return code, reads between", {
  d <- hl_data()
  d$grp <- data.frame(code = c("A", "C"), g = c("ga", "gc"), w = c(10, 30))
  two <- function(body) {
    paste(
      "data out; if 0 then set lkp; if 0 then set grp;",
      "if _n_ = 1 then do;",
      "declare hash h(dataset: 'lkp');",
      "h.definekey('code'); h.definedata('name', 'val'); h.definedone();",
      "declare hash g2(dataset: 'grp');",
      "g2.definekey('code'); g2.definedata('g', 'w'); g2.definedone();",
      "end;",
      "set drv;",
      body,
      "run;"
    )
  }
  for (body in c(
    paste(
      "rc = h.find(); if rc ne 0 then call missing(name, val);",
      "r1 = rc;",
      "rc = g2.find(); if rc ne 0 then call missing(g, w);",
      "s = val + w;"
    ),
    paste(
      "if h.find() ne 0 then call missing(name, val);",
      "if g2.find() ne 0 then call missing(g, w);",
      "rc = h.check(); k1 = rc; rc = g2.check();"
    ),
    paste(
      "if h.find() ne 0 then call missing(name, val); v1 = val;",
      "code = 'C';",
      "if h.find() ne 0 then call missing(name, val);",
      "if g2.find() ne 0 then call missing(g, w);"
    )
  )) {
    expect_same_as_rows(two(body), d)
  }
})

test_that("the table is loaded once, with one read NOTE", {
  d <- hl_data()
  d$adsl <- data.frame(code = c("A", "B", "X"), t = 1:3)
  d$drv <- d$drv[order(d$drv$code), ]
  code <- paste(
    "data out; if 0 then set lkp;",
    "if _n_ = 1 then do; declare hash h(dataset: 'lkp');",
    "h.definekey('code'); h.definedata('name', 'val'); h.definedone(); end;",
    "merge drv(in=a) adsl; by code; if a;",
    "if h.find() ne 0 then call missing(name, val); run;"
  )
  r <- expect_same_as_rows(code, d, level = "L2")
  log <- gsub("\\s+", " ", paste(as.character(sas_log(r, echo = FALSE)), collapse = " "))
  expect_identical(lengths(gregexpr("data set WORK.LKP.", log, fixed = TRUE)), 1L)
})

test_that("data variables carried or set by other plans keep the look-up row by row", {
  d <- hl_data()
  l3 <- c(
    # retained by IF 0 THEN SET, a miss keeps the last hit
    hl_step("rc = h.find();"),
    # RETAIN
    hl_step("rc = h.find();", before = "length name $8 val 8; retain val;"),
    # a data variable also on the data set SET reads
    paste(
      "data out; length name $8;",
      "if _n_ = 1 then do; declare hash h(dataset: 'lkp');",
      "h.definekey('code'); h.definedata('name'); h.definedone(); end;",
      "set lkp(keep=code name rename=(code=c0)); code = c0; rc = h.find(); run;"
    ),
    # an array element and a sum statement
    hl_step(
      "array a{*} val; if h.find() ne 0 then call missing(name, val);",
      before = "length name $8 val 8;"
    ),
    hl_step("if h.find() ne 0 then call missing(name, val); val + 1;"),
    # a FIND inside IF or DO
    hl_step("if x > 2 then rc = h.find();", before = "length name $8 val 8;"),
    hl_step("if x > 2 then do; rc = h.find(); end;", before = "length name $8 val 8;")
  )
  for (code in l3) {
    expect_same_as_rows(code, d, level = "L3")
  }
})
