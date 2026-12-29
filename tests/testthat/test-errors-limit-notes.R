test_that("invalid-argument NOTEs and dumps stop at the ERRORS= limit", {
  r <- sas_run(
    "data base;
  length arm $1;
  do i = 1 to 25;
    arm = byte(64 + mod(i, 3) + 1);
    output;
  end;
run;
data t25c;
  set base;
  length g $3;
  g = cat(arm, \"adult\");
run;"
  )
  arm <- rep(c("B", "C", "A"), length.out = 20)
  note <- sprintf(
    "NOTE: Argument 2 to function CAT('%s','adult') at line 11 column 7 is invalid.",
    arm
  )
  dump <- sprintf("arm=%s i=%d g=  _ERROR_=1 _N_=%d", arm, 1:20, 1:20)
  expected <- as.vector(rbind(note, dump))
  expected <- append(
    expected,
    "NOTE: Further warning from this call to CAT will be suppressed.",
    after = 8
  )
  expected <- append(
    expected,
    "WARNING: Limit set by ERRORS= option reached.  Further errors of this type will not be printed.",
    after = length(expected) - 1L
  )
  got <- grep(
    "^(NOTE: Argument|NOTE: Further|WARNING: Limit|arm=)",
    r$log,
    value = TRUE
  )
  expect_identical(got, expected)
})

test_that("no invalid-argument NOTE text is built after the ERRORS= limit", {
  withr::local_options(sasonr.step_notes = TRUE)
  calls <- 0L
  real_at_text <- at_text
  local_mocked_bindings(
    at_text = function(.at) {
      calls <<- calls + 1L
      real_at_text(.at)
    },
    .package = "sasonr.functions"
  )
  r <- sas_run(
    "data a;
  do i = 1 to 1000;
    x = i;
    output;
  end;
run;
data b;
  set a;
  y = log(-x);
run;"
  )
  # the first evaluation of the whole column builds one NOTE, the row-by-row
  # rerun one per dump
  expect_lte(calls, errors_limit + 1L)
  expect_length(grep("^NOTE: Invalid argument to function LOG", r$log), 20L)
  expect_match(paste(r$log, collapse = "\n"), "\n +1000 at 9:7")
})
