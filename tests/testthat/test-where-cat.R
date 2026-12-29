# CAT and CATS in WHERE keep the full 32767-byte length; CATX keeps its
# 200-byte limit.  Overflow drops the row; CAT/CATS log the buffer WARNING,
# CATX does not.

test_that("CAT/CATS keep the full length and CATX keeps its 200-byte limit", {
  withr::local_options(sasonr.strict = FALSE, sasonr.step_notes = TRUE)
  run <- function(setup, call, rows, prefix = NULL, warning = FALSE) {
    code <- paste(
      "data w;",
      paste0("  ", setup),
      paste0("  __ref = cats(lengthc(", call, ")) || '|' || ", call, " || '|';"),
      "run;",
      "data out;",
      "  set w;",
      paste0("  where cats(lengthc(", call, ")) || '|' || ", call, " || '|' = __ref;"),
      "  r = __ref;",
      "run;",
      sep = "\n"
    )
    res <- sas_run(code)
    expect_identical(res$status, "ok")
    expect_identical(nrow(res$work$out), rows)
    out_start <- grep("data out;", res$log)[1]
    where_log <- res$log[seq_along(res$log) > out_start]
    if (!is.null(prefix)) {
      expect_true(startsWith(res$work$out$r, prefix))
    }
    if (rows == 0L) {
      expect_false(any(grepl("Argument .* to function CAT", where_log)))
    }
    has_warning <- any(grepl("buffer allocated for the result", where_log))
    expect_identical(has_warning, warning)
  }
  run("length s $200; s=repeat('ab',99);", "cat(s, ' b ', 'c ')", 1L, "205|")
  run("length s $200; s=repeat('ab',99);", "cats(s, 'b ', ' c')", 1L, "202|")
  run("length s $32767; s=repeat('x',32766);", "cat(s, ' b ', 'c ')", 0L, warning = TRUE)
  run("length s $32767; s=repeat('x',32766);", "cats(s, 'b ', ' c')", 0L, warning = TRUE)
  run("length s $200; s=repeat('ab',99);", "catx('-', s, s)", 0L)
})

test_that("a direct CAT assignment keeps the 200-byte default", {
  withr::local_options(sasonr.strict = FALSE, sasonr.step_notes = TRUE)
  code <- paste(
    "data out;",
    "  length s $200; s = repeat('ab', 99);",
    "  x = cat(s, ' b ', 'c ');",
    "run;",
    sep = "\n"
  )
  res <- sas_run(code)
  expect_identical(res$status, "ok")
  expect_identical(res$work$out$x, "")
  expect_true(any(grepl("buffer allocated for the result", res$log)))
  expect_true(any(grepl("truncated to 200", res$log)))
})
