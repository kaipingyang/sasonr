# The result of a member read in from R and changed by no step takes its
# character values as they came in instead of trimming the stored values.

work_out_df <- function(n = 40) {
  data.frame(
    id = as.double(seq_len(n)),
    name = rep(c("ann", "bob", "", "c d"), length.out = n),
    pad = rep(c("x ", "y", ""), length.out = n),
    stringsAsFactors = FALSE
  )
}

count_rtrim <- function(code, work) {
  calls <- 0L
  orig <- chr_rtrim
  local_mocked_bindings(chr_rtrim = function(x) {
    calls <<- calls + 1L
    orig(x)
  })
  r <- sas_run(code, work = work)
  list(calls = calls, r = r)
}

test_that("an unchanged member is not trimmed again when the result is made", {
  a <- work_out_df()
  # `name` came in without trailing blanks, `pad` with some: only `pad` of A
  # and the two columns of the new X are trimmed
  res <- count_rtrim("data x; set a; run;", list(a = a))
  expect_identical(res$calls, 3L)
  expect_identical(res$r$work$a$name, a$name)
  expect_identical(res$r$work$a$pad, sub(" +$", "", a$pad))
  # a member a step replaced is trimmed as before
  res <- count_rtrim("data a; set a; id = 0; run;", list(a = a))
  expect_identical(res$calls, 2L)
  expect_identical(res$r$work$a$name, a$name)
})

test_that("values with NA, trailing blanks and attributes give the result they gave before", {
  a <- work_out_df()
  a$name[2] <- NA
  a$f <- rep(c("u", "v "), length.out = 40)
  attr(a$id, "label") <- "Id"
  r <- sas_run("data x; set a; run;", work = list(a = a))
  s <- sas_session(list(a = a))
  withr::defer(sas_session_close(s))
  stored <- get("a", envir = s$work)
  expected <- chr_rtrim_cols(stored)
  names(expected) <- work_disp_names(names(expected), s$meta$a, "a")
  expect_identical(r$work$a, expected)
})

test_that("a session releases the kept values of a member replaced since", {
  s <- sas_session(list(a = work_out_df()))
  withr::defer(sas_session_close(s))
  expect_true("a" %in% ls(s$work_out))
  sas_run("data a; set a; id = 0; run;", session = s)
  expect_false("a" %in% ls(s$work_out))
})

test_that("the kept values of a member replaced by a step go before the next step", {
  s <- sas_session(list(a = work_out_df(), b = work_out_df()))
  withr::defer(sas_session_close(s))
  seen <- NULL
  orig <- work_out_sweep
  local_mocked_bindings(work_out_sweep = function(session, budget = 8L) {
    orig(session, budget)
    seen <<- c(seen, "a" %in% ls(session$work_out))
  })
  sas_run("data a; set a; id = 0; run; data c; set b; run; data d; set b; run;", session = s)
  # before the first step A is kept; before the second it has been released
  expect_identical(seen[1:2], c(TRUE, FALSE))
  expect_true("b" %in% ls(s$work_out))
})

test_that("the release of kept values does constant work per step", {
  s <- sas_session(stats::setNames(rep(list(work_out_df()), 40), paste0("m", 1:40)))
  withr::defer(sas_session_close(s))
  # one call looks at eight members, the next at the following eight
  work_out_sweep(s)
  expect_identical(s$work_out$.pos, 9L)
  work_out_sweep(s)
  expect_identical(s$work_out$.pos, 17L)
  for (i in 1:3) {
    work_out_sweep(s)
  }
  # a round is over: it starts again with the members still kept
  expect_identical(s$work_out$.pos, 1L)
  expect_length(s$work_out$.queue, 40L)
})
