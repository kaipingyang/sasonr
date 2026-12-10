# Fixed expected results of PROC SQL programs, one file per test file
# (fixtures/sql_expected/<group>.rds: a list named by the hash of the key,
# the program and its input data).  An error is held as its class and
# message, and raised again.

sql_expected_cache <- new.env(parent = emptyenv())

# -0 (the byte compiler folds the literal `-0` to 0)
sql_neg0 <- as.numeric("-0")

sql_expected <- function(group, key, actual = NULL) {
  tab <- sql_expected_cache[[group]]
  if (is.null(tab)) {
    tab <- readRDS(testthat::test_path("fixtures", "sql_expected", paste0(group, ".rds")))
    sql_expected_cache[[group]] <- tab
  }
  h <- rlang::hash(key)
  # (SASONR_SQL_EXPECTED_WRITE=1: write the result of `actual()` as the
  # expected one, after a change of behaviour that is intended)
  if (!is.null(actual) && nzchar(Sys.getenv("SASONR_SQL_EXPECTED_WRITE"))) {
    x <- tryCatch(actual(), error = function(e) {
      structure(list(class(e), conditionMessage(e)), class = "sql_expected_error")
    })
    if (!identical(serialize(x, NULL), serialize(tab[[h]], NULL))) {
      old <- tab[[h]]
      message(
        "sql_expected ",
        group,
        " ",
        h,
        ": ",
        if (inherits(old, "sql_expected_error")) old[[2]] else "result",
        " -> ",
        if (inherits(x, "sql_expected_error")) x[[2]] else "result"
      )
      tab[[h]] <- x
      sql_expected_cache[[group]] <- tab
      saveRDS(
        tab,
        testthat::test_path("fixtures", "sql_expected", paste0(group, ".rds")),
        compress = "xz"
      )
    }
  }
  if (!h %in% names(tab)) {
    stop("no expected result for this program (", group, ")")
  }
  x <- tab[[h]]
  if (inherits(x, "sql_expected_error")) {
    stop(structure(class = x[[1]], list(message = x[[2]], call = NULL)))
  }
  x
}
