# The BY order check uses the value of a BY variable in the step's PDV: the
# character or numeric length declared by the step, not the raw input value.

by_length_data <- function() {
  paste(
    "data dB; length g $2; input g $ x; datalines;",
    "AB 1",
    "AC 2",
    "AA 3",
    ";",
    "run;",
    sep = "\n"
  )
}

test_that("repro A: a shorter character BY length makes one sorted group", {
  code <- paste(
    by_length_data(),
    "data want; length g $1; set dB; by g; if last.g then output; run;",
    sep = "\n"
  )
  r <- sas_run(code, on_error = "abort")
  expect_equal(as.data.frame(r$work$want), data.frame(g = "A", x = 3))
})

test_that("repro B: the truncated character BY value is checked before PUT", {
  code <- paste(
    by_length_data(),
    "data _null_; length g $1; set dB; by g;",
    "  put \"B g=\" g \"x=\" x \"first=\" first.g \"last=\" last.g;",
    "run;",
    sep = "\n"
  )
  r <- sas_run(code, on_error = "abort")
  log <- as.character(sas_log(r, echo = FALSE))
  want <- c(
    "B g=A x=1 first=1 last=0",
    "B g=A x=2 first=0 last=0",
    "B g=A x=3 first=0 last=1"
  )
  expect_identical(grep("^B ", log, value = TRUE), want)

  # the function-of-work script gets the same BY lengths from the translation
  sc <- as.character(sas_script(sas_translate(code), log = "none"))
  env <- new.env(parent = globalenv())
  eval(parse(text = sc), envir = env)
  script_log <- as.character(sas_log(env$s, echo = FALSE))
  expect_identical(grep("^B ", script_log, value = TRUE), want)
})

test_that("repro C: a numeric BY length of 3 groups the stored values", {
  code <- paste(
    "data dC; length x 3; input x; datalines;",
    "1.0001",
    "1.0002",
    "1.0003",
    ";",
    "run;",
    "data dC2; set dC; by x;",
    "  put \"C x=\" x \"first=\" first.x \"last=\" last.x;",
    "run;",
    sep = "\n"
  )
  r <- sas_run(code, on_error = "abort")
  log <- as.character(sas_log(r, echo = FALSE))
  expect_identical(
    grep("^C ", log, value = TRUE),
    c(
      "C x=1 first=1 last=0",
      "C x=1 first=0 last=1",
      "C x=1.0002441406 first=1 last=1"
    )
  )
})
