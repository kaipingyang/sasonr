# The generated row-by-row (L3) code shows the step's statements; the
# per-step plumbing lives in run-time helpers (sas_rt_step_state() ...).

l3_code <- function(code) {
  tr <- sas_translate(code, level = "L3")
  paste(tr$steps[[length(tr$steps)]]$code, collapse = "\n")
}

test_that("the step state replaces the plumbing variables", {
  x <- l3_code("data a; do i = 1 to 3; x = i * 2; output; end; run;")
  expect_match(x, ".st <- sas_rt_step_state(", fixed = TRUE)
  expect_match(x, "pdv <- .st$pdv", fixed = TRUE)
  expect_match(x, "sas_rt_step_loop(", fixed = TRUE)
  expect_match(x, "    sas_rt_iter_begin(.st)\n", fixed = TRUE)
  expect_match(x, "if (sas_rt_iter_end(.st)) break", fixed = TRUE)
  expect_match(x, "sas_rt_write_pdv(.st, pdv)", fixed = TRUE)
  expect_match(x, "work$a <- sas_rt_step_output(.st, 1L)", fixed = TRUE)
  for (old in c(".proto", ".n_iter", ".reset", ".out1", ".vars1", "tryCatch", ".dump", ".status")) {
    expect_false(grepl(old, x, fixed = TRUE), label = old)
  }
})

test_that("DELETE, RETURN and the subsetting IF end the iteration as control flow", {
  x <- l3_code("data a; do i = 1 to 3; if i = 2 then delete; x = i; end; if x then return; run;")
  expect_match(x, ".status <- sas_rt_iter_begin(.st)", fixed = TRUE)
  expect_match(x, ".status <- \"delete\"\n", fixed = TRUE)
  expect_match(x, ".status <- \"return\"\n", fixed = TRUE)
  # the DO loop left by DELETE leaves the iteration's block too
  expect_match(x, "if (.status != \"ok\") {", fixed = TRUE)
  expect_match(x, "if (sas_rt_iter_end(.st, .status, output = TRUE)) break", fixed = TRUE)
  cls <- data.frame(
    sex = c("M", "F", "F", "M", "M", "F"),
    age = c(11, 12, 13, 14, 15, 16),
    stringsAsFactors = FALSE
  )
  for (code in c(
    "data a; do i = 1 to 4; if i = 2 then delete; output; end; run;",
    "data a; set c; if age > 12; if sex = 'F' then return; age = -age; run;",
    "data a; set c; do j = 1 to 3; if j = 2 and age > 13 then delete; end; run;",
    "data a; set c; do j = 1 to 2; select; when (age > 14) do; if sex = 'M' then leave; delete; end; otherwise; end; end; run;"
  )) {
    expect_identical(
      sas_run(code, work = list(c = cls), level = "L3")$work$a,
      sas_run(code, work = list(c = cls))$work$a
    )
  }
  res <- sas_run(
    "data a; set c; if age > 12; if sex = 'F' then return; age = -age; run;",
    work = list(c = cls)
  )
  expect_identical(res$work$a$age, c(13, -14, -15, 16))
})

test_that("DO loops with constant bounds and DO UNTIL without CONTINUE are plain loops", {
  x <- l3_code("data a; do i = 1 to 3; x = i; output; end; run;")
  expect_match(x, "pdv$i <- 1\n", fixed = TRUE)
  expect_match(x, ".seq1 <- sas_do_seq(1, 3, 1)", fixed = TRUE)
  expect_match(x, "for (.v1 in .seq1) {", fixed = TRUE)
  expect_match(x, "pdv$i <- attr(.seq1, \"after\")", fixed = TRUE)
  expect_false(grepl("sas_rt_do_test", x, fixed = TRUE))
  expect_false(grepl(".from", x, fixed = TRUE))
  x <- l3_code("data a; do until (x > 2); x = sum(x, 1); output; end; run;")
  expect_false(grepl(".first", x, fixed = TRUE))
  expect_match(x, "if (sas_true(sas_gt(pdv$x, 2))) break", fixed = TRUE)
  # CONTINUE is next in the for form
  x <- l3_code("data a; do i = 1 to 3; if i = 2 then continue; output; end; run;")
  expect_match(x, "for (.v1 in .seq1) {", fixed = TRUE)
  expect_match(x, "next", fixed = TRUE)
  # the results do not depend on the form
  for (code in c(
    "data a; do i = 1 to 3; x = i; output; end; run;",
    "data a; do i = 3 to 1 by -1; x = i; output; end; put i=; run;",
    "data a; do until (x > 2); x = sum(x, 1); output; end; run;",
    "data a; do i = 1 to 4; if i = 2 then continue; if i = 4 then leave; output; end; run;"
  )) {
    expect_identical(sas_run(code, level = "L3")$work$a, sas_run(code)$work$a)
  }
})

test_that("an empty OTHERWISE writes no empty else; _ERROR_ syncs at the end of the iteration without PUT", {
  x <- l3_code(
    "data a; do i = 1 to 2; select (i); when (1) x = 1; otherwise; end; output; end; run;"
  )
  expect_false(grepl("else {\n", x, fixed = TRUE))
  x <- l3_code("data a; do i = 1 to 2; x = 1 / (i - 1); output; end; run;")
  expect_identical(lengths(regmatches(x, gregexpr("sas_rt_err_sync", x, fixed = TRUE))), 0L)
  x <- l3_code("data a; do i = 1 to 2; x = 1 / (i - 1); put x=; output; end; run;")
  expect_gt(lengths(regmatches(x, gregexpr("sas_rt_err_sync", x, fixed = TRUE))), 0L)
})
