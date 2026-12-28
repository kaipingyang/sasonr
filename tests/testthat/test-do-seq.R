# sas_do_seq(): the index values of an iterative DO, repeated addition and the
# value of the index after the loop.

test_that("sas_do_seq() follows repeated addition and reports the after value", {
  s <- sas_do_seq(1, 3)
  expect_identical(as.numeric(s), c(1, 2, 3))
  expect_identical(attr(s, "after"), 4)
  expect_identical(as.numeric(sas_do_seq(1L, 3L, 1L)), c(1, 2, 3))
  # a loop that runs zero times leaves the index at FROM
  s <- sas_do_seq(1, 0, 1)
  expect_identical(as.numeric(s), numeric())
  expect_identical(attr(s, "after"), 1)
  # negative BY
  s <- sas_do_seq(3, 1, -1)
  expect_identical(as.numeric(s), c(3, 2, 1))
  expect_identical(attr(s, "after"), 0)
  # fractional BY: the values are repeated additions, also under the fuzz
  s <- sas_do_seq(0, 0.3, 0.1)
  expect_length(s, 4L)
  expect_identical(s[4], 0 + 0.1 + 0.1 + 0.1)
  expect_identical(attr(s, "after"), s[4] + 0.1)
  expect_identical(as.numeric(sas_do_seq(0.3, 0, -0.1))[4], 0.3 - 0.1 - 0.1 - 0.1)
  # missing and zero controls stop like the row test
  expect_error(sas_do_seq(1, 3, 0), class = "sasonr_runtime_error", regexp = "BY value")
  expect_error(sas_do_seq(1, 3, NA_real_), class = "sasonr_runtime_error", regexp = "BY value")
  expect_error(sas_do_seq(NA_real_, 3, 1), class = "sasonr_runtime_error", regexp = "control value")
  expect_error(sas_do_seq(1, NA_real_, 1), class = "sasonr_runtime_error", regexp = "control value")
})

test_that("a safe iterative DO runs as a for loop over sas_do_seq()", {
  pre <- "data a; input n; datalines;\n3\n;\n"
  code <- paste0(pre, "data out; set a; do i = 1 to n; x = i; output; end; run;")
  cd <- sas_translate(code)$steps[[2]]$code
  expect_match(cd, "sas_do_seq(.from1, .to1, .by1)", fixed = TRUE)
  expect_match(cd, "for (.v1 in .seq1) {", fixed = TRUE)
  expect_match(cd, "pdv$i <- attr(.seq1, \"after\")", fixed = TRUE)
  expect_false(grepl("sas_rt_do_test", cd, fixed = TRUE))
  # the loop that is not known to be safe keeps the while form
  for (body in c(
    "do i = 1 to n; if i = 2 then leave; x = i; output; end;",
    "do i = 1 to n; i = i + 1; x = i; output; end;",
    "do i = 1 to n; i + 1; x = i; output; end;",
    "do i = 1 to n while (i < 2); x = i; output; end;",
    "do i = 1 to n; if i = 2 then delete; x = i; output; end;",
    "do i = 1 to n; if i = 2 then return; x = i; output; end;",
    "do i = 1 to n; if i = 2 then stop; x = i; output; end;",
    "do i = 1 to n; if i = 2; x = i; output; end;",
    "do i = 1 to n; do i = 1 to 2; x = i; end; end;",
    "do i = 1 to n; call missing(x); output; end;",
    "array v{2} x i; do i = 1 to n; x = i; output; end;"
  )) {
    tr <- sas_translate(paste0(pre, "data out; set a; ", body, " run;"))
    expect_match(tr$steps[[2]]$code, "sas_rt_do_test", fixed = TRUE, info = body)
  }
  # CONTINUE is next in the for form
  tr <- sas_translate(paste0(
    pre,
    "data out; set a; do i = 1 to n; if i = 2 then continue; x = i; output; end; run;"
  ))
  cd <- tr$steps[[2]]$code
  expect_match(cd, "for (.v1 in .seq1) {", fixed = TRUE)
  expect_match(cd, "next", fixed = TRUE)
  # TO is evaluated once, before the index is assigned: 1 to the old i (10)
  code2 <- paste0(
    "data _null_; i = 10; do i = 1 to i; put 'in i=' i=; end; put 'out i=' i=; run;"
  )
  tr <- sas_translate(code2)
  cd <- tr$steps[[1]]$code
  expect_match(cd, ".to1 <- pdv$i", fixed = TRUE)
  expect_match(cd, "sas_do_seq(.from1, .to1, .by1)", fixed = TRUE)
  lines <- as.character(sas_log(sas_run(code2), echo = FALSE))
  expect_true(all(c("in i=i=1", "in i=i=10", "out i=i=11") %in% lines))
})

test_that("the for and while forms give the same values, notes and messages", {
  pre <- "data a; input n; datalines;\n3\n;\n"
  safe <- "data out; set a; do i = 1 to n; x = i; output; end; run;"
  # a false CALL disqualifies the for form without running anything
  forced_while <- "data out; set a; do i = 1 to n; if 0 then call missing(x); x = i; output; end; run;"
  code1 <- paste0(pre, safe)
  code2 <- paste0(pre, forced_while)
  expect_match(sas_translate(code1)$steps[[2]]$code, "for (.v1 in .seq1)", fixed = TRUE)
  expect_match(sas_translate(code2)$steps[[2]]$code, "sas_rt_do_test", fixed = TRUE)
  r1 <- sas_run(code1)
  r2 <- sas_run(code2)
  expect_identical(r1$work, r2$work)
  expect_identical(msgs(r1), msgs(r2))
  # fractional and negative BY, and a zero-pass loop
  grid <- "
data grid;
  do f = 0 to 0.3 by 0.1; n + 1; end;
  put 'G1' n= f hex16.;
  do f = 0.3 to 0 by -0.1; n + 1; end;
  put 'G5' n= f hex16.;
  do f = 3 to 1 by -1; n + 1; end;
  put 'N' n= f=;
  do f = 1 to 0 by 1; n + 1; end;
  put 'Z' n= f=;
run;
"
  rg <- sas_run(grid)
  log <- as.character(sas_log(rg, echo = FALSE))
  expect_true(any(grepl("G1n=4 3FD999999999999A", log, fixed = TRUE)))
  expect_true(any(grepl("G5n=8 BFB999999999999C", log, fixed = TRUE)))
  expect_true(any(grepl("Nn=11 f=0", log, fixed = TRUE)))
  expect_true(any(grepl("Zn=11 f=1", log, fixed = TRUE)))
})

test_that("hash method statements and expressions keep the while form", {
  make <- function(body) {
    paste0(
      "data out; length k $4 i 8;\n",
      "if _n_ = 1 then do;\n",
      "  declare hash h();\n",
      "  h.definekey('k');\n",
      "  h.definedata('i');\n",
      "  h.definedone();\n",
      "  k = 'a'; i = 99; rc = h.add();\n",
      "end;\n",
      "do i = 1 to 3;\n",
      "  k = 'a';\n",
      "  ",
      body,
      "\n",
      "  x = i;\n",
      "  output;\n",
      "end;\n",
      "run;"
    )
  }
  for (body in c("rc = h.find();", "h.find();")) {
    code <- make(body)
    cd <- sas_translate(code)$steps[[1]]$code
    expect_match(cd, "sas_rt_do_test", fixed = TRUE, info = body)
    expect_false(grepl("sas_do_seq", cd, fixed = TRUE), info = body)
    r <- sas_run(code)
    expect_equal(nrow(r$work$out), 1L, info = body)
    expect_identical(r$work$out$i, 99, info = body)
    expect_identical(r$work$out$x, 99, info = body)
  }
})

test_that("loop_seq_ok rejects ABORT; the parser does not emit it yet", {
  s <- list(
    kind = "iter",
    var = "i",
    to = list(node = "num", value = 3),
    body = list(list(stmt = "abort"))
  )
  expect_false(sasonr:::loop_seq_ok(s, list(arrays = list())))
  expect_error(
    sas_translate("data out; do i = 1 to 3; abort; end; run;"),
    class = "sasonr_unsupported"
  )
})
