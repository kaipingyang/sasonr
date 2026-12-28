# WHERE expressions and compile errors, with invented values only.

test_that("MEDIAN and PCTL interpolation overflow fail loud only in WHERE", {
  withr::local_options(sasonr.strict = FALSE)
  expected_data <- paste(
    "data w;",
    "  w1 = 1e308;",
    "  w2 = 1e308;",
    "  __ref = median(w1, w2);",
    "run;",
    sep = "\n"
  )
  res <- sas_run(expected_data, on_error = "sas")
  expect_identical(res$status, "ok")
  expect_true(is.na(res$work$w[["__ref"]]))

  expected_pctl_data <- paste(
    "data w;",
    "  w1 = 50;",
    "  w2 = 1e308;",
    "  w3 = 1e308;",
    "  __ref = pctl(w1, w2, w3);",
    "run;",
    sep = "\n"
  )
  res <- sas_run(expected_pctl_data, on_error = "sas")
  expect_identical(res$status, "ok")
  expect_true(is.na(res$work$w[["__ref"]]))

  expect_error(
    sas_run(
      paste(
        "data w;",
        "  w1 = 1e308;",
        "  w2 = 1e308;",
        "run;",
        "data out;",
        "  set w;",
        "  where median(w1, w2) = 0;",
        "run;",
        sep = "\n"
      )
    ),
    class = "sasonr_unsupported"
  )

  expect_error(
    sas_run(
      paste(
        "data w;",
        "  w1 = 50;",
        "  w2 = 1e308;",
        "  w3 = 1e308;",
        "run;",
        "data out;",
        "  set w;",
        "  where pctl(w1, w2, w3) = 0;",
        "run;",
        sep = "\n"
      )
    ),
    class = "sasonr_unsupported"
  )
})

test_that("WHERE LARGEST keeps the sign of the first zero", {
  withr::local_options(sasonr.strict = FALSE)
  local_mocked_bindings(
    feature_contexts = function(name) c("data", "where", "sql", "sysfunc")
  )
  res <- suppressWarnings(sas_run(
    paste(
      "data w;",
      "  w1 = 1;",
      "  w2 = -0;",
      "  w3 = 0;",
      "run;",
      "data out;",
      "  set w;",
      "  where put(largest(w1, w2, w3), hex16.) = '8000000000000000';",
      "  r = 1;",
      "  keep r;",
      "run;",
      sep = "\n"
    )
  ))
  expect_identical(res$status, "ok")
  expect_identical(nrow(res$work$out), 1L)
})

test_that("an invalid hexadecimal string stops the step and keeps its schema", {
  local_mocked_bindings(
    feature_contexts = function(name) c("data", "where", "sql", "sysfunc")
  )
  res <- sas_run(
    paste(
      "options nosyntaxcheck;",
      "data w;",
      "  w1 = 'E9'x || 'aE9'x;",
      "  w2 = 'E9'x;",
      "  __ref = count('E9'x || 'aE9'x, 'E9'x);",
      "run;",
      "data out;",
      "  set w;",
      "  where count(w1, w2) = __ref;",
      "  r = __ref;",
      "  keep r;",
      "run;",
      sep = "\n"
    ),
    on_error = "sas"
  )
  expect_identical(res$status, "error")
  expect_true(any(grepl(
    "ERROR: Invalid hexadecimal constant string 'aE9'x.",
    res$log,
    fixed = TRUE
  )))
  expect_identical(nrow(res$work$w), 0L)
  expect_identical(names(res$work$w), c("w1", "w2", "__ref"))
  expect_identical(
    vapply(res$work$w, function(x) class(x)[1L], ""),
    c(w1 = "character", w2 = "character", `__ref` = "numeric")
  )
  expect_identical(nrow(res$work$out), 0L)
  expect_identical(names(res$work$out), "r")
})
