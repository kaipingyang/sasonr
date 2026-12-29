# The step runner's recorder and BY check: a vectorised DATA step writes its
# output rows with sas_data_output(), and the step runner binds the BY order
# check for the read; the generated body has no snapshot or sort helpers.

folds_dow_code <- function() {
  paste(
    "data have; input grp $ val; datalines;",
    "a 1",
    "a 2",
    "a 3",
    "b 10",
    "b 20",
    "; run;",
    "data want;",
    "  do until(last.grp);",
    "    set have;",
    "    by grp;",
    "    total = sum(total, val);",
    "    n = sum(n, 1);",
    "  end;",
    "  mean = total / n;",
    "  output;",
    "  total = .;",
    "  n = .;",
    "run;",
    sep = "\n"
  )
}

test_that("a DOW step writes with sas_data_output and passes its BY to the verb", {
  code <- folds_dow_code()
  tr <- sas_translate(code)
  step <- tr$steps[[2]]
  expect_match(step$code, "sas_data_output(", fixed = TRUE)
  expect_false(grepl("sas_rt_snap", step$code, fixed = TRUE))
  expect_false(grepl("sas_rt_check_sorted", step$code, fixed = TRUE))

  sc <- as.character(sas_script(tr))
  expect_true(any(grepl("by = grp", sc, fixed = TRUE)))
  expect_false(any(grepl("sas_rt_snap", sc, fixed = TRUE)))
  expect_false(any(grepl("sas_rt_check_sorted", sc, fixed = TRUE)))

  want <- data.frame(
    grp = c("a", "b"),
    val = c(3, 20),
    total = c(6, 30),
    n = c(3, 2),
    mean = c(2, 15)
  )
  direct <- sas_run(code)
  expect_equal(as.data.frame(direct$work$want), want)

  env <- new.env(parent = globalenv())
  eval(parse(text = sc), envir = env)
  expect_equal(as.data.frame(sas_work(env$s)$want), want)
})

test_that("the engine checks BY order, including descending BY", {
  unsorted <- paste(
    "data have; input grp $ val; datalines;",
    "b 1",
    "a 2",
    "; run;",
    "data want; set have; by grp; if last.grp then output; run;",
    sep = "\n"
  )
  expect_error(sas_run(unsorted, on_error = "abort"), "not sorted", class = "sasonr_runtime_error")

  desc_code <- paste(
    "data have; input grp $ val; datalines;",
    "b 1",
    "a 2",
    "; run;",
    "data want; set have; by descending grp; if first.grp then output; run;",
    sep = "\n"
  )
  tr <- sas_translate(desc_code)
  sc <- as.character(sas_script(tr))
  expect_true(any(grepl("by = desc(grp)", sc, fixed = TRUE)))
  env <- new.env(parent = globalenv())
  eval(parse(text = sc), envir = env)
  expect_identical(sas_work(env$s)$want$grp, c("b", "a"))
})
