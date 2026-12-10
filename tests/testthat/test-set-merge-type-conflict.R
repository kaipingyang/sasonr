# SET / MERGE of data sets that hold one variable as numeric in one and as
# character in another: the step is an error ("Variable x has been defined as
# both character and numeric"); sasonr stops with sasonr_unsupported and the
# documented message, never with a raw vctrs error.

type_inputs <- "
data a; x = 1; k = 1; run;
data b; length x $3; x = 'abc'; k = 1; run;
data c; x = 2; k = 2; run;
"

expect_type_conflict <- function(step, strict = TRUE, on_error = "sas") {
  withr::local_options(sasonr.strict = strict)
  err <- expect_error(
    sas_run(paste0(type_inputs, step), on_error = on_error),
    class = "sasonr_unsupported"
  )
  expect_false(inherits(err, "vctrs_error"))
  expect_match(
    conditionMessage(err),
    "Variable x has been defined as both character and numeric",
    fixed = TRUE
  )
  invisible(err)
}

test_that("SET with a numeric and a character x stops with sasonr_unsupported", {
  expect_type_conflict("data s; set a b; run;")
  expect_type_conflict("data s; set b a; run;")
  expect_type_conflict("data s; set a c b; run;")
  expect_type_conflict("data s; set a b; by k; run;")
})

test_that("MERGE with a numeric and a character x stops with sasonr_unsupported", {
  expect_type_conflict("data s; merge a b; by k; run;")
  expect_type_conflict("data s; merge b a; by k; run;")
  expect_type_conflict("data s; merge a c b; by k; run;")
})

test_that("the type conflict does not depend on strict or on_error", {
  for (strict in c(TRUE, FALSE)) {
    for (on_error in c("sas", "abort")) {
      expect_type_conflict("data s; set a b; run;", strict, on_error)
      expect_type_conflict("data s; merge a b; by k; run;", strict, on_error)
    }
  }
})

test_that("same-type data sets still combine", {
  res <- sas_run(paste0(type_inputs, "data s; set a c; run; data m; merge a c; by k; run;"))
  expect_equal(nrow(res$work$s), 2L)
  expect_equal(nrow(res$work$m), 2L)
})
