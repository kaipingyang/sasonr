# The vectorised match-merge plan (sas_rt_merge_plan) against the BY-group
# loop it replaced (merge_plan_loop, helper-merge-loop.R), on random
# inputs: BY groups with 0, 1 or several rows in each data set, missing and
# special missing BY values, repeats in several data sets, character BY
# values that differ only in trailing blanks, descending BY variables.

bits <- function(x) {
  if (is.double(x)) {
    return(writeBin(x, raw()))
  }
  attributes(x) <- NULL
  x
}

same_plan <- function(new, old) {
  expect_identical(names(new), names(old))
  for (v in names(old)) {
    expect_identical(bits(new[[v]]), bits(old[[v]]), info = v)
  }
  expect_identical(new, old)
}

plan_with_note <- function(f, ...) {
  old <- .active$rt
  on.exit(.active$rt <- old)
  .active$rt <- new_rt_state()
  plan <- f(...)
  list(plan = plan, repeats = isTRUE(.active$rt$merge_repeats))
}

num_pool <- c(
  NA,
  NaN,
  -0,
  sas_missing(".A"),
  sas_missing("._"),
  sas_missing(".Z"),
  -1,
  0,
  1,
  2.5,
  3
)
chr_pool <- c("", "a", "a  ", "b", "B", "_x", "b ")

random_merge_inputs <- function(n_src, by_kinds, descending) {
  lapply(seq_len(n_src), function(j) {
    n <- sample(0:12, 1)
    df <- tibble::tibble(.rows = n)
    for (k in seq_along(by_kinds)) {
      pool <- if (by_kinds[k] == "num") num_pool else chr_pool
      df[[paste0("k", k)]] <- pool[sample.int(length(pool), n, replace = TRUE)]
    }
    df[[paste0("v", j)]] <- as.numeric(seq_len(n))
    df$shared <- as.numeric(j * 100 + seq_len(n))
    df[sas_order(df, names(df)[seq_along(by_kinds)], descending), ]
  })
}

test_that("the vectorised merge plan equals the BY-group loop on random inputs", {
  withr::local_seed(20261203)
  for (i in seq_len(300)) {
    n_src <- sample(1:4, 1)
    by_kinds <- sample(c("num", "chr"), sample(1:2, 1), replace = TRUE)
    by <- paste0("k", seq_along(by_kinds))
    descending <- sample(c(TRUE, FALSE), length(by), replace = TRUE)
    dfs <- random_merge_inputs(n_src, by_kinds, descending)
    new <- plan_with_note(sas_rt_merge_plan, dfs, by, descending)
    old <- merge_plan_loop(dfs, by, descending)
    same_plan(new$plan, old$plan)
    expect_identical(new$repeats, old$repeats)
  }
})

test_that("the merge input table built on the vectorised plan equals the old one", {
  withr::local_seed(42)
  for (i in seq_len(100)) {
    n_src <- sample(1:3, 1)
    by_kinds <- sample(c("num", "chr"), sample(1:2, 1), replace = TRUE)
    by <- paste0("k", seq_along(by_kinds))
    descending <- sample(c(TRUE, FALSE), length(by), replace = TRUE)
    dfs <- random_merge_inputs(n_src, by_kinds, descending)
    in_vars <- paste0("in", seq_len(n_src))
    new <- sas_rt_merge_input(dfs, by, descending, in_vars)
    old <- local({
      local_mocked_bindings(
        sas_rt_merge_plan = function(dfs, by, descending, ...) {
          merge_plan_loop(dfs, by, descending)$plan
        }
      )
      sas_rt_merge_input(dfs, by, descending, in_vars)
    })
    same_plan(new, old)
  }
})

test_that("an unsorted data set stops the merge plan as before", {
  dfs <- list(
    tibble::tibble(id = c(2, 1)),
    tibble::tibble(id = c(1, 2))
  )
  expect_error(sas_rt_merge_plan(dfs, "id"), "not sorted")
  expect_error(merge_plan_loop(dfs, "id"), "not sorted")
})

test_that("BY groups in only some data sets carry the last row of a shorter one", {
  dfs <- list(
    tibble::tibble(id = c(NA, 1, 1, 1, 3), a = 1:5),
    tibble::tibble(id = c(sas_missing(".A"), 1, 2, 2), b = 1:4),
    tibble::tibble(id = c(1, 1, 3, 3, 3), c = 1:5)
  )
  new <- plan_with_note(sas_rt_merge_plan, dfs, "id")
  same_plan(new$plan, merge_plan_loop(dfs, "id")$plan)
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
