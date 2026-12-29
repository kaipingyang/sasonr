# A SUBSTR invalid position in a WHERE expression makes the row false; the
# same invalid length returns the remainder and keeps the row.

test_that("SUBSTR in WHERE drops an invalid position and keeps an invalid length", {
  withr::local_options(sasonr.strict = FALSE)
  pos_code <- paste(
    "data w;",
    "  w1 = 'abcdef';",
    "  w2 = 7;",
    "  __ref = cats(lengthc(substr(w1, w2))) || '|' || substr(w1, w2) || '|';",
    "run;",
    "data out;",
    "  set w;",
    "  where cats(lengthc(substr(w1, w2))) || '|' || substr(w1, w2) || '|' = __ref;",
    "run;",
    sep = "\n"
  )
  res <- sas_run(pos_code)
  expect_identical(res$status, "ok")
  expect_identical(nrow(res$work$out), 0L)
  expect_true(any(grepl("Invalid second argument to function SUBSTR", res$log)))

  len_code <- paste(
    "data w;",
    "  w1 = 'abcdef';",
    "  w2 = 2;",
    "  w3 = 0;",
    "  __ref = cats(lengthc(substr(w1, w2, w3))) || '|' || substr(w1, w2, w3) || '|';",
    "run;",
    "data out;",
    "  set w;",
    "  where cats(lengthc(substr(w1, w2, w3))) || '|' || substr(w1, w2, w3) || '|' = __ref;",
    "run;",
    sep = "\n"
  )
  res2 <- sas_run(len_code)
  expect_identical(res2$status, "ok")
  expect_identical(nrow(res2$work$out), 1L)
  expect_true(any(grepl("Invalid third argument to function SUBSTR", res2$log)))
})
