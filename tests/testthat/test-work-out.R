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
