test_that("CATX longer than its target is blank on every observation", {
  r <- sas_run(
    "data trial;
  input arm $ age;
  length group $6;
  group = catx(\"-\", arm, \"adult\");
  datalines;
A 34
A 51
B 47
;
run;"
  )
  d <- r$work$trial
  expect_identical(d$group, rep("", 3))
  log <- msgs(r)
  expect_length(grep("WARNING: In a call to the CATX function", log, fixed = TRUE), 3L)
  expect_true(any(grepl(
    "NOTE: Argument 3 to function CATX('-','B       ','adult') at line 4 column 11 is invalid.",
    log,
    fixed = TRUE
  )))
  expect_true(any(grepl("_ERROR_=1 _N_=3", log, fixed = TRUE)))
})

test_that("CATS, CATT and CAT longer than their target are blank", {
  r <- sas_run(
    "data t2;
  input arm $ age;
  length g1 g2 g3 $4;
  g1 = cats(arm, \"adult\");
  g2 = catt(arm, \"adult\");
  g3 = cat(arm, \"adult\");
  datalines;
A 34
B 47
;
run;"
  )
  d <- r$work$t2
  expect_identical(c(d$g1, d$g2, d$g3), rep("", 6))
  log <- msgs(r)
  expect_true(any(grepl(
    "NOTE: Argument 2 to function CATS('A       ','adult') at line 4 column 8 is invalid.",
    log,
    fixed = TRUE
  )))
  expect_true(any(grepl(
    "The correct result would contain 13 characters",
    log,
    fixed = TRUE
  )))
})

test_that("the buffer WARNING of one call stops after five, the NOTEs after 20 dumps", {
  r <- sas_run(
    "data base;
  length arm $1;
  do i = 1 to 25;
    arm = 'A';
    output;
  end;
run;
data t;
  set base;
  length g $4;
  g = cats(arm, 'adult');
run;"
  )
  expect_identical(r$work$t$g, rep("", 25))
  log <- msgs(r)
  expect_length(grep("WARNING: In a call to the CATS function", log, fixed = TRUE), 5L)
  expect_length(
    grep("NOTE: Further warning from this call to CATS will be suppressed.", log, fixed = TRUE),
    1L
  )
  expect_length(grep("NOTE: Argument 2 to function CATS", log, fixed = TRUE), 20L)
  expect_length(grep("WARNING: Limit set by ERRORS= option reached.", log, fixed = TRUE), 1L)
  expect_false(any(grepl("_N_=21", log, fixed = TRUE)))
})

test_that("CATS whose target is an argument is cut to the target length", {
  r <- sas_run(
    "data a;
  length t $1 c $3;
  t = '';
  do c = 'a', 'b';
    t = cats(t, c);
  end;
run;"
  )
  expect_identical(r$work$a$t, "a")
  expect_false(any(grepl("WARNING", msgs(r), fixed = TRUE)))
})
