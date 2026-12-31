# Performance tier: the statements of a program do not rebuild the
# descriptors of every member once per statement.

sql_linear_program <- function(n) {
  vapply(
    seq_len(n),
    function(i) {
      sprintf(
        "proc sql noprint; create table c%d as select x from m%d; quit;",
        i,
        (i - 1L) %% 50L + 1L
      )
    },
    ""
  )
}

sql_linear_run <- function(n) {
  s <- sas_session(
    work = stats::setNames(
      rep(list(data.frame(x = c(1, 2, 3))), 50L),
      paste0("m", seq_len(50L))
    )
  )
  on.exit(sas_session_close(s), add = TRUE)
  code <- paste(sql_linear_program(n), collapse = "\n")
  system.time(sas_run(code, session = s))[["elapsed"]]
}

test_that("SQL statements over 50 members scale linearly (perf tier)", {
  skip_if_not_perf()
  t50 <- sql_linear_run(50L)
  t200 <- sql_linear_run(200L)
  expect_lt(t200 / max(t50, 1e-4), 8)
})
