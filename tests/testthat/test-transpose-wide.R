# PROC TRANSPOSE formats each ID variable once, not value by value, and
# builds the wide table from the distinct names (proc_transpose.R).

test_that("ID text is written once per ID variable however many BY groups", {
  n_subj <- 300L
  rows <- paste(
    rep(sprintf("S%03d", seq_len(n_subj)), each = 4L),
    rep(c("ALT", "AST", "BILI", "CREAT"), n_subj),
    seq_len(4L * n_subj)
  )
  prog <- paste0(
    "data long; input usubjid $ param $ aval; datalines;\n",
    paste(rows, collapse = "\n"),
    "\n;\nrun;\n",
    "proc transpose data=long out=wide; by usubjid; id param; var aval; run;\n"
  )
  n <- 0L
  orig <- proc_value_text
  local_mocked_bindings(proc_value_text = function(...) {
    n <<- n + 1L
    orig(...)
  })
  res <- sas_run(prog)
  w <- res$work$wide
  expect_identical(names(w), c("usubjid", "_NAME_", "ALT", "AST", "BILI", "CREAT"))
  expect_identical(nrow(w), n_subj)
  expect_identical(w$CREAT[1:2], c(4, 8))
  # the ID variable once, plus the BY lines of the step (none without a listing)
  expect_lte(n, 5L)
})
