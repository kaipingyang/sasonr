# options(sasonr.precision): the accepted numeric precision level and the
# strict gate (registry.R feature_gated(), precision_option()).

test_that("sasonr.precision defaults to E0 and accepts the four levels", {
  withr::local_options(sasonr.precision = NULL)
  expect_identical(precision_option(), "E0")
  for (p in c("E0", "E1", "E2", "E3")) {
    withr::local_options(sasonr.precision = p)
    expect_identical(precision_option(), p)
  }
  withr::local_options(sasonr.precision = "e2")
  expect_identical(precision_option(), "E2")
})

test_that("an invalid sasonr.precision is a clear error", {
  withr::local_options(sasonr.precision = "E4")
  expect_error(precision_option(), class = "sasonr_error")
  expect_error(precision_option(), "sasonr.precision")
  withr::local_options(sasonr.precision = 1)
  expect_error(precision_option(), class = "sasonr_error")
  withr::local_options(sasonr.precision = c("E0", "E1"))
  expect_error(precision_option(), class = "sasonr_error")
  expect_error(sas_run("data a; x = 1; run;"), "sasonr.precision")
})

test_that("at E0 only the status decides, as before the option", {
  withr::local_options(sasonr.precision = "E0")
  expect_true(feature_gated("approximate"))
  expect_true(feature_gated("approximate", "E1"))
  expect_true(feature_gated("unsupported", "E1"))
  expect_true(feature_gated(NA_character_, "E1"))
  expect_false(feature_gated("supported"))
  expect_false(feature_gated("supported", "E0"))
  expect_false(feature_gated("supported", ""))
  expect_false(feature_gated("partial", NA_character_))
})

test_that("an approximate feature runs when its level is accepted", {
  withr::local_options(sasonr.precision = "E2")
  expect_false(feature_gated("approximate", "E1"))
  expect_false(feature_gated("approximate", "E2"))
  expect_true(feature_gated("approximate", "E3"))
  # no level: not measured, gated whatever the option
  expect_true(feature_gated("approximate", NA_character_))
  expect_true(feature_gated("approximate", ""))
  # other statuses are not opened by a level
  expect_true(feature_gated("unsupported", "E1"))
  expect_true(feature_gated("mismatch", "E1"))
})

test_that("a feature below the accepted level is gated", {
  withr::local_options(sasonr.precision = "E1")
  expect_true(feature_gated("supported", "E2"))
  expect_false(feature_gated("supported", "E1"))
  expect_true(feature_gated("supported", "E9"))
})

test_that("the gate in a program follows the registered level", {
  local_mocked_bindings(
    feature_precision = function(kind, name) {
      if (kind == "function" && toupper(name) == "PROBT") "E1" else NA_character_
    },
    feature_contexts = function(name) c("data", "where", "sql", "sysfunc")
  )
  code <- "data a; y = probt(1.5, 10); run;"
  withr::local_options(sasonr.strict = TRUE, sasonr.precision = "E0")
  expect_error(sas_run(code), class = "sasonr_strict_error")
  withr::local_options(sasonr.precision = "E1")
  res <- expect_no_warning(sas_run(code))
  expect_true(is.double(res$work$a$y))
  # the decision is not remembered across a change of the option
  withr::local_options(sasonr.precision = "E0")
  expect_error(sas_run(code), class = "sasonr_strict_error")
})

test_that("the option is read once per submission", {
  n <- 0L
  local_mocked_bindings(
    precision_option = function() {
      n <<- n + 1L
      "E3"
    },
    feature_precision = function(kind, name) {
      if (kind == "function" && toupper(name) == "PROBT") "E3" else NA_character_
    },
    feature_contexts = function(name) c("data", "where", "sql", "sysfunc")
  )
  withr::local_options(sasonr.strict = TRUE)
  res <- sas_run("data a; y = probt(1.5, 10); z = probt(2, 5); run;")
  expect_true(is.double(res$work$a$z))
  expect_identical(n, 1L)
})

test_that("a PROC statistic follows its registered level", {
  local_mocked_bindings(
    proc_stat_status = function(proc, stat, condition = "default") "approximate",
    proc_stat_precision = function(proc, stat, condition = "default") "E2"
  )
  withr::local_options(sasonr.strict = TRUE, sasonr.precision = "E1")
  expect_error(proc_stat_check("MEANS", "SKEWNESS"), class = "sasonr_strict_error")
  withr::local_options(sasonr.precision = "E2")
  expect_no_error(proc_stat_check("MEANS", "SKEWNESS"))
})

test_that("the registries read without a precision column give no level", {
  local_mocked_bindings(
    sas_proc_stat_registry = function() {
      data.frame(proc = "MEANS", statistic = "N", condition = "default", status = "supported")
    }
  )
  expect_identical(proc_stat_precision("MEANS", "N"), NA_character_)
})
