# The vectorised match-merge plan (sas_rt_merge_plan): fixed expectations.
# (The differential comparison with the BY-group loop it replaced is a
# development tool, kept outside the package tests.)

plan_with_note <- function(f, ...) {
  old <- .active$rt
  on.exit(.active$rt <- old)
  .active$rt <- new_rt_state()
  plan <- f(...)
  list(plan = plan, repeats = isTRUE(.active$rt$merge_repeats))
}

test_that("an unsorted data set stops the merge plan as before", {
  dfs <- list(
    tibble::tibble(id = c(2, 1)),
    tibble::tibble(id = c(1, 2))
  )
  expect_error(sas_rt_merge_plan(dfs, "id"), "not sorted")
})

test_that("BY groups in only some data sets carry the last row of a shorter one", {
  dfs <- list(
    tibble::tibble(id = c(NA, 1, 1, 1, 3), a = 1:5),
    tibble::tibble(id = c(sas_missing(".A"), 1, 2, 2), b = 1:4),
    tibble::tibble(id = c(1, 1, 3, 3, 3), c = 1:5)
  )
  new <- plan_with_note(sas_rt_merge_plan, dfs, "id")
  expect_true(new$repeats)
  expect_identical(new$plan$.r2, c(NA, 1L, 2L, NA, NA, 3L, 4L, NA, NA, NA))
})

test_that("MERGE with BY of data sets without observations", {
  withr::local_options(sasonr.step_notes = TRUE)
  code <- "
data a; length name $4; k = 1; x = 1; name = 'aa'; stop; run;
data b; k = 1; y = 2; stop; run;
data c; merge a b; by k; f = first.k; l = last.k; run;
data d; merge a(in = ina) b(in = inb); by k; fa = ina; put 'never ' k=; run;
data s1; input k v; datalines;
1 1
2 2
2 3
;
data e; merge s1(in = in1) b(in = inb); by k; f1 = in1; fb = inb; run;
"
  res <- sas_run(code)
  expect_identical(nrow(res$work$c), 0L)
  expect_identical(names(res$work$c), c("name", "k", "x", "y", "f", "l"))
  expect_identical(nrow(res$work$d), 0L)
  expect_identical(names(res$work$d), c("name", "k", "x", "y", "fa"))
  e <- res$work$e
  expect_identical(e$y, rep(NA_real_, 3))
  expect_identical(e$f1, c(1, 1, 1))
  expect_identical(e$fb, c(0, 0, 0))
  expect_identical(
    msgs(res),
    c(
      "NOTE: The data set WORK.A has 0 observations and 3 variables.",
      "NOTE: The data set WORK.B has 0 observations and 2 variables.",
      "NOTE: There were 0 observations read from the data set WORK.A.",
      "NOTE: There were 0 observations read from the data set WORK.B.",
      "NOTE: The data set WORK.C has 0 observations and 6 variables.",
      "NOTE: There were 0 observations read from the data set WORK.A.",
      "NOTE: There were 0 observations read from the data set WORK.B.",
      "NOTE: The data set WORK.D has 0 observations and 5 variables.",
      "NOTE: The data set WORK.S1 has 3 observations and 2 variables.",
      "NOTE: There were 3 observations read from the data set WORK.S1.",
      "NOTE: There were 0 observations read from the data set WORK.B.",
      "NOTE: The data set WORK.E has 3 observations and 5 variables."
    )
  )
})
