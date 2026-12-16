# A FIND / FIND_NEXT walk over the items of a MULTIDATA: 'Y' key, a CHECK
# inside an expression, DATASET: with data set options and a DECLARE after
# the read run vectorised; their result and log are those of the row-by-row
# step.  A MERGE that assigns its own variables is vectorised when no row
# carries an assigned value.

hw_data <- function() {
  list(
    ex = data.frame(
      id = c("A", "A", "A", "B", "C", "C", "C"),
      d = c(1, NA, 5, 2, NA, 4, 9),
      v = c(10, 20, NA, 30, NA, 40, 50)
    ),
    dr = data.frame(id = c("A", "B", "Z", "C", "A", "C"), t = c(3, 1, 4, 8, 9, NA))
  )
}

hw_step <- function(body, pre = "if 0 then set ex(keep = d v);", after = "drop d v rc;") {
  paste(
    "data out;",
    pre,
    "if _n_ = 1 then do;",
    "declare hash h(dataset: 'ex', multidata: 'y');",
    "h.definekey('id'); h.definedata('d', 'v'); h.definedone();",
    "end;",
    "set dr;",
    body,
    after,
    "run;"
  )
}

hw_same_as_rows <- function(code, data, level = "L1") {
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

test_that("a FIND / FIND_NEXT walk runs once per item rank, vectorised over the rows", {
  d <- hw_data()
  walk <- paste(
    "n = 0; mx = .; lastv = .; gap = .;",
    "rc = h.find();",
    "do while (rc = 0);",
    "n + 1; gap = t - d;",
    "if d <= t then do; mx = max(mx, d + v); lastv = v; end;",
    "rc = h.find_next();",
    "end;"
  )
  r <- hw_same_as_rows(hw_step(walk), d)
  expect_match(r$translation$steps[[1]]$reasons, "hash look-ups", all = FALSE)
  expect_identical(r$work$out$n, c(3, 1, 0, 3, 3, 3))
  expect_identical(r$work$out$mx, c(11, NA, NA, 44, 11, NA))
  # data variables of a LENGTH statement: the last item after the loop,
  # missing on a key without items; the return code of the failed FIND_NEXT
  r <- hw_same_as_rows(
    hw_step(paste(walk, "lastd = d;"), pre = "length d v 8;", after = ""),
    d
  )
  expect_identical(r$work$out$lastd, c(5, 2, NA, 9, 5, 9))
  expect_identical(r$work$out$rc, rep(160038, 6))
})

test_that("walks that keep state across rows stay row by row", {
  d <- hw_data()
  # a total that is not reset before the walk
  hw_same_as_rows(
    hw_step("rc = h.find(); do while (rc = 0); tot + v; rc = h.find_next(); end;"),
    d,
    level = "L3"
  )
  # retained data variables written out (kept on a key without items)
  hw_same_as_rows(
    hw_step(
      "n = 0; rc = h.find(); do while (rc = 0); n + 1; rc = h.find_next(); end;",
      after = "drop rc;"
    ),
    d,
    level = "L3"
  )
  # an OUTPUT inside the loop
  hw_same_as_rows(
    hw_step("rc = h.find(); do while (rc = 0); output; rc = h.find_next(); end;", after = ""),
    d,
    level = "L3"
  )
})

test_that("a data error inside a walk re-runs the step row by row", {
  d <- hw_data()
  r <- sas_run(
    hw_step(
      "x = .; rc = h.find(); do while (rc = 0); x = sum(x, v / (d - 5)); rc = h.find_next(); end;"
    ),
    work = d
  )
  rows <- sas_run(
    hw_step(
      "x = .; rc = h.find(); do while (rc = 0); x = sum(x, v / (d - 5)); rc = h.find_next(); end;"
    ),
    work = d,
    level = "L3"
  )
  expect_identical(r$work, rows$work)
  expect_identical(
    as.character(sas_log(r, echo = FALSE)),
    as.character(sas_log(rows, echo = FALSE))
  )
})

test_that("CHECK in expressions, DATASET: options, a DECLARE after the read", {
  d <- list(
    lk = data.frame(id = c("A", "B", "C"), g = c(1, 2, 1)),
    dr = data.frame(id = c("A", "B", "X", "C", "B", "A"), t = c(1, 0, 3, 4, 5, -2))
  )
  ck <- function(pre) {
    paste(
      "data out; set dr;",
      pre,
      "if _n_ = 1 then do;",
      "declare hash s(dataset: \"lk(where=(g = 1) keep=id g)\");",
      "s.definekey('id'); s.definedone();",
      "end;",
      "length fl $1; fl = ifc(s.check() = 0, 'Y', 'N');",
      "if s.check() = 0 and t > 2 then big = 1;",
      "run;"
    )
  }
  r <- hw_same_as_rows(ck("if t >= 0;"), d)
  expect_identical(r$work$out$fl, c("Y", "N", "N", "Y", "N"))
  hw_same_as_rows(ck(""), d)
  # the first iteration leaves before the DECLARE: the object does not
  # exist when a later row calls it; the vectorised step goes back to the
  # row-by-row run, which stops there too
  expect_error(sas_run(ck("if t > 1;"), work = d))
  expect_error(sas_run(ck("if t > 1;"), work = d, level = "L3"))
})

test_that("MERGE assigning its own variables: vectorised unless a row carries the value", {
  d <- list(
    a = data.frame(id = 1:4, x = c(1, 2, 3, 4)),
    b = data.frame(id = c(1, 3), s = c("p", "q")),
    c = data.frame(id = c(1, 1, 2, 4, 4, 4), z = c(1, 2, 3, 4, 5, 6))
  )
  r <- hw_same_as_rows(
    "data one; merge a(in=ina) b(in=inb); by id; if not inb then s = 'none'; x = x * 10; run;",
    d,
    level = "L2"
  )
  expect_identical(trimws(r$work$one$s), c("p", "n", "q", "n"))
  # one-to-many: the assigned value is kept on the next row of the group
  r <- sas_run("data many; merge a b c; by id; x = x + z; run;", work = d)
  rows <- sas_run("data many; merge a b c; by id; x = x + z; run;", work = d, level = "L3")
  expect_identical(r$work, rows$work)
  expect_identical(r$work$many$x, c(2, 4, 5, NA, 8, 13, 19))
  expect_match(r$translation$steps[[1]]$reasons, "re-run row by row", all = FALSE)
})

test_that("the statement search of an unplaced condition walks function literals", {
  # the walk's statements are a function(.df): its empty formal is skipped
  code <- list(rlang::call2("function", as.pairlist(alist(.df = )), quote(f(.df, a))))
  expect_true(lang_contains(code, quote(f(.df, a))))
  expect_false(lang_contains(code, quote(g(b))))
})
