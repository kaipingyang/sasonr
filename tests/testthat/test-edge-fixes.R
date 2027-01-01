# Edge cases of functions, informats and formats: documented results for
# special arguments, and the arguments that fail loud.

# Run a DATA step in a new session: the log and the WORK data sets.
ef_run <- function(code) {
  s <- sas_session()
  r <- sas_run(code, session = s)
  list(log = r$log, work = sas_work(s))
}

test_that("FIND, FINDC and FINDW: the start position", {
  expect_identical(sas_fn_findc("abc", "b", c(2.5, -2.5)), c(2, 2))
  withr::local_options(sasonr.strict = TRUE)
  d <- ef_run(
    "data a; x = find('abc', 'c', ._); y = findc('abc', 'b', ._);
     z = findw('a b', 'b', ' ', '', ._); run;"
  )$work$a
  expect_true(is.na(d$x) && is.na(d$y) && is.na(d$z))
})

test_that("SCAN: a word number of 2^31 or more is an invalid argument", {
  res <- ef_run("data a; r = scan('a b c', 2**31); run;")
  expect_true(any(grepl("Invalid argument to function SCAN", res$log, fixed = TRUE)))
})

test_that("arithmetic results below the smallest normal number are 0", {
  d <- ef_run("data a; x = constant('small') / 4; y = -constant('small') / 4; run;")$work$a
  expect_identical(d$x, 0)
  expect_identical(1 / d$y, -Inf)
})

test_that("unknown cases fail loud", {
  expect_error(sas_fn_countc("abc", "a ", "k"), class = "sasonr_unsupported")
  expect_error(sas_fn_catx("-", 123456789012.5), class = "sasonr_unsupported")
  expect_error(sas_fn_substr("abc", 2^31), class = "sasonr_unsupported")
  expect_error(sas_fn_input(c("41", "4100"), "$hex4."), class = "sasonr_unsupported")
  expect_error(sas_fn_input("4100", "$hex4."), class = "sasonr_unsupported")
  expect_error(sas_run("data a; x = 'a' || '00'x; run;", on_error = "abort"))
})

test_that("subnormal results of *, / and SUM are 0 on every path; subnormal text is invalid", {
  w <- ef_run(
    "data s; x = constant('small'); run;
     data t; set s; z = x * 0.25; zn = -x * 0.25; q = x / 4; s1 = sum(x, -1.5 * x); run;"
  )$work$t
  expect_identical(w$z, 0)
  expect_identical(1 / w$zn, -Inf)
  expect_identical(w$q, 0)
  expect_identical(1 / w$s1, -Inf)
  # one row and two rows: the same result
  w2 <- ef_run(
    "data s; x = constant('small'); output; output; run;
     data t; set s; z = x * 0.25; run;"
  )$work$t
  expect_identical(w2$z, c(0, 0))
  expect_identical(1 / sas_fn_sum(2.2250738585072014e-308, -3.3376107877608021e-308), -Inf)
  expect_identical(suppressWarnings(sas_fn_input("1e-310", "best32.")), NA_real_)
})

test_that("other subnormal operands, arguments and results fail loud", {
  bad <- function(code) expect_error(ef_run(code), class = "sasonr_unsupported")
  hex <- "data s; x = input('0000000000000001', hex16.); run; data t; set s;"
  for (stmt in c(
    "y = -x;",
    "y = min(x, 1);",
    "y = coalesce(x, 0);",
    "y = x * 2**60;",
    "y = abs(x);",
    "y = x - 0;"
  )) {
    bad(paste(hex, stmt, "run;"))
  }
  # a + or - result below the smallest normal number (its sign is not known)
  bad("data s; x = constant('small'); run; data t; set s; y = x - 1.5 * x; run;")
  # the sum statement, vectorised and row by row
  bad(
    "data s; input x; datalines;\n3.5e-308\n-3e-308\n3e-308\n;\nrun;
       data t; set s; s + x; run;"
  )
  bad(
    "data s; input x; datalines;\n3.5e-308\n-3e-308\n3e-308\n;\nrun;
       data t; set s; s + x; if _n_ = 2 then put s=; run;"
  )
  bad("data t; y = divide(constant('small'), 4); run;")
  bad("data t; y = uss(1e-160); run;")
  # a comparison takes it as 0 (two of them compared fail loud)
  d <- ef_run(paste(hex, "if x > 0 then y = 1; z = (x = 0); run;"))$work$t
  expect_identical(c(d$y, d$z), c(NA, 1))
  bad(paste(hex, "w = x; y = (x = w); run;"))
  expect_error(sas_fn_min(2^-1074, 1), class = "sasonr_unsupported")
})

test_that("a number below the smallest normal number read with HEX16.", {
  w <- ef_run(
    "data t; x = input('0000000000000001', hex16.); y = x + 0; run;"
  )$work$t
  expect_identical(w$x, 2^-1074)
  expect_identical(1 / w$y, Inf)
  expect_identical(sas_fmt_apply(2^-1074, 32L), strrep(" ", 31) |> paste0("0"))
  # results that depend on how the number is taken fail loud
  for (code in c("length c $ 8; c = put(x, comma8.2);")) {
    expect_error(
      ef_run(paste("data t; x = input('0000000000000001', hex16.);", code, "run;")),
      class = "sasonr_unsupported"
    )
  }
})

test_that("MEAN of two values whose sum overflows is an invalid argument", {
  withr::local_options(sasonr.step_notes = TRUE)
  r <- ef_run("data t; x = mean(1e308, 1e308); e = _error_; run;")
  expect_true(is.na(r$work$t$x))
  expect_identical(r$work$t$e, 1)
  expect_true(any(grepl(
    "NOTE: Invalid argument to function MEAN(1E308,1E308) at line 1",
    r$log,
    fixed = TRUE
  )))
  expect_true(any(grepl("Mathematical operations could not be performed", r$log, fixed = TRUE)))
  # with more values: not known
  expect_error(
    ef_run("data t; x = mean(1e308, 1e308, -1e308); run;"),
    class = "sasonr_unsupported"
  )
})

test_that("the conversion NOTE of a negative constant gives the place of its sign", {
  withr::local_options(sasonr.step_notes = TRUE)
  r <- ef_run("data t; r = countw(-12.5, '.'); run;")
  i <- grep("converted to character", r$log, fixed = TRUE)
  expect_match(r$log[i + 1L], "1:20", fixed = TRUE)
})
