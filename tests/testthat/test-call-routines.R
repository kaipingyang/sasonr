test_that("CALL SORTN in an IF branch: one helper call, other rows keep their values", {
  prog <- paste(
    "data d;",
    "  input x y z;",
    "  if x > 1 then call sortn(x, y, z);",
    "  datalines;",
    "2 1 3",
    "1 8 7",
    ";",
    "run;",
    sep = "\n"
  )
  tr <- sas_translate(prog)
  code <- paste(
    vapply(tr$steps, function(s) paste(s$code, collapse = "\n"), ""),
    collapse = "\n"
  )
  expect_length(gregexpr("sas_call_sortn", code, fixed = TRUE)[[1]], 1L)
  r <- sas_run(prog)
  d <- r$work$d
  expect_identical(unlist(d[c("x", "y", "z")], use.names = FALSE), c(1, 1, 2, 8, 3, 7))
})

test_that("CALL SORTN / MISSING with array and variable-list targets", {
  r1 <- sas_run("data a; array a{3} (3 1 2); call sortn(of a{*}); run;")
  expect_identical(unlist(r1$work$a[c("a1", "a2", "a3")], use.names = FALSE), c(1, 2, 3))
  r2 <- sas_run("data c; array a{3} (3 1 2); i = 2; call sortn(a{1}, a{i}, a{3}); run;")
  expect_identical(unlist(r2$work$c[c("a1", "a2", "a3")], use.names = FALSE), c(1, 2, 3))
  expect_error(
    sas_run("data b; x1 = 1; x2 = 2; x3 = 3; call missing(x1-x3); run;", on_error = "sas"),
    class = "sasonr_unsupported"
  )
})

test_that("DATA step columns carry no R attributes (nothing to restore in the helpers)", {
  r <- sas_run("data e; format x date9.; label x='X'; x = '01JAN2020'd; run;")
  expect_null(attributes(r$work$e$x))
})

test_that("CALL MISSING with an `of` variable list sets the variables to missing", {
  r <- sas_run("data m; x1 = 1; x2 = 2; x3 = 3; call missing(of x1-x3); run;")
  expect_identical(
    unlist(r$work$m[c("x1", "x2", "x3")], use.names = FALSE),
    c(NA_real_, NA_real_, NA_real_)
  )
})

test_that("CALL MISSING of variables first seen in the step runs", {
  # the variables are new in this step: the generated call runs on the
  # initial values (the dead initial value pass keeps them)
  r <- sas_run("data x; call missing(a, b); run;")
  expect_identical(names(r$work$x), c("a", "b"))
  expect_identical(nrow(r$work$x), 1L)
  expect_true(all(is.na(r$work$x$a)) && all(is.na(r$work$x$b)))
})
