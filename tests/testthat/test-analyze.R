level_of <- function(code, work = list()) {
  vapply(sas_translate(code, work)$steps, `[[`, "", "level")
}
dat <- list(a = data.frame(g = c("A", "A", "B"), v = c(1, 2, 3)))

test_that("pure row-wise steps are L1", {
  expect_equal(level_of("data b; set a; if v > 1 then w = 1; else w = 2; run;", dat), "L1")
  expect_equal(level_of("data b; set a; where v > 1; keep g; run;", dat), "L1")
})

test_that("recognised cross-row patterns are L2", {
  expect_equal(
    level_of("data b; set a; by g; if first.g then n = 0; n + v; if last.g then output; run;", dat),
    "L2"
  )
  expect_equal(level_of("data b; set a; p = lag(v); run;", dat), "L2")
  expect_equal(level_of("data b; set a end = e; if e then x = 1; run;", dat), "L2")
})

test_that("anything else falls back to L3", {
  expect_equal(
    level_of("data b; set a; retain m 0; if v > m then p = lag(v); m = v; run;", dat),
    "L3"
  )
  expect_equal(level_of("data b; set a; retain m; if v > m then m = v; run;", dat), "L3")
  expect_equal(level_of("data b; do i = 1 to n; output; end; run;"), "L3")
  # OUTPUT naming a data set inside an iterative DO loop
  expect_equal(level_of("data b c; set a; do i = 1 to v; output b; end; run;", dat), "L3")
  # PUT before a sum statement (the total is not there yet where PUT stands)
  expect_equal(level_of("data b; set a; put t=; t + v; run;", dat), "L3")
})

test_that("PDV types and lengths follow first use", {
  an <- sas_analyze(sas_parse(
    "data _null_; x='ab'; x='abcd'; if 0 then y='long text'; y='hi'; z = x || '|'; run;"
  )$steps[[1]])
  expect_equal(an$info$x$len, 2L)
  expect_equal(an$info$y$len, 9L)
  expect_equal(an$info$z$len, 3L)
})

test_that("unknown functions and formats fail loud", {
  # not a SAS 9.4 function: the compile-time ERROR 68-185
  expect_error(
    sas_translate("data _null_; x = notafunction(1); run;"),
    class = "sasonr_syntax_error"
  )
  expect_error(
    sas_translate("data _null_; x = 1; put x= mystery8.; run;"),
    class = "sasonr_unsupported"
  )
  # a character value of another shape than a variable or a quoted string as a number
  expect_error(
    sas_translate("data _null_; x = substr('12', 1, 1) + 1; run;"),
    class = "sasonr_unsupported"
  )
})

test_that("implicit conversions: character values in arithmetic and comparisons, numbers assigned to character variables", {
  withr::local_options(sasonr.step_notes = TRUE)
  r <- sas_run(
    "data out;\n  length c $6 d $8;\n  c = 'abc'; e = '12';\n  n = 3;\n  s = n + c;\n  t = n + e;\n  if e > n then f = 1;\n  d = n;\nrun;"
  )
  expect_identical(r$work$out$s, NA_real_)
  expect_identical(r$work$out$t, 15)
  expect_identical(r$work$out$f, 1)
  expect_identical(r$work$out$d, "       3")
  m <- as.character(sas_log(r, echo = FALSE))
  expect_true("NOTE: Invalid numeric data, c='abc' , at line 5 column 11." %in% m)
  expect_true(any(grepl("^NOTE: Character values have been converted", m)))
  expect_true(any(grepl("^NOTE: Numeric values have been converted", m)))
})

adlb <- list(
  adlb = data.frame(
    usubjid = c("01", "01", "01", "02", "02", "03", "03"),
    aval = c(10, 12, NA, 5, 7, 9, 4),
    ablfl = c("Y", "", "", "", "Y", "", "Y")
  )
)

test_that("baseline carry-forward (retain + first./condition) is L2 and equals L3", {
  codes <- c(
    "data b; set adlb; by usubjid; retain base; if first.usubjid then base = aval; chg = aval - base; run;",
    "data b; set adlb; by usubjid; retain base; if first.usubjid then base = .;
       if ablfl = 'Y' then base = aval; chg = aval - base; run;",
    "data b; set adlb; by usubjid; length bvis $4; retain bvis 'none' n 0;
       if first.usubjid then bvis = 'x'; if ablfl = 'Y' then bvis = 'B' || usubjid; run;",
    "data b; set adlb; by usubjid; retain base; if aval > 0; if first.usubjid then base = .;
       if ablfl = 'Y' then base = aval; chg = aval - base; if last.usubjid then output; run;",
    "data b; set adlb; retain last_y; if ablfl = 'Y' then last_y = aval; run;",
    "data b; set adlb; retain base; if ablfl = 'Y' then do; base = aval; end; run;"
  )
  for (code in codes) {
    auto <- sas_run(code, work = adlb)
    rows <- sas_run(code, work = adlb, level = "L3")
    expect_equal(auto$translation$steps[[1]]$level, "L2", info = code)
    expect_equal(auto$work, rows$work, info = code)
  }
  res <- sas_run(codes[2], work = adlb)$work$b
  expect_equal(res$base, c(10, 10, 10, NA, 7, NA, 4))
  expect_equal(
    sas_run(codes[3], work = adlb)$work$b$bvis,
    c("B01", "B01", "B01", "x", "B02", "x", "B03")
  )
})

test_that("carry-forward shapes that depend on state stay L3", {
  l3 <- c(
    "data b; set adlb; by usubjid; retain base; if first.usubjid then base = .;
       if base = . and aval > 0 then base = aval; run;",
    "data b; set adlb; by usubjid; retain base; x = base; if first.usubjid then base = aval; run;",
    "data b; set adlb; retain base; if ablfl = 'Y' then base = lag(aval); run;",
    "data b; set adlb; by usubjid; retain base; if first.usubjid then base = .; if aval > 6;
       if ablfl = 'Y' then base = aval; run;"
  )
  for (code in l3) {
    auto <- sas_run(code, work = adlb)
    expect_equal(auto$translation$steps[[1]]$level, "L3", info = code)
    expect_equal(auto$work, sas_run(code, work = adlb, level = "L3")$work, info = code)
  }
})

test_that("a numeric expression operand of || is converted at its operator, places in column order", {
  withr::local_options(sasonr.step_notes = TRUE)
  r <- sas_run(
    "data x;\n  a=0; b=0; c=0;\n  r = a + b || c;\n  s = - a || b;\nrun;",
    on_error = "sas"
  )
  l <- as.character(sas_log(r))
  k <- grep("^NOTE: Numeric values have been converted to character values", l)
  expect_match(l[k + 1L], "3:9 +3:16 +4:7 +4:14")
  expect_error(sas_run("data x; r = 1 || 'a'; run;"), class = "sasonr_unsupported")
})
