# The PROC PRINT listing pads each column once and pastes each line once
# (proc_print.R listing_base_print()).

test_that("the listing pads columns, not cells: the padding work does not grow per cell", {
  df <- data.frame(id = sprintf("S%04d", 1:3000), x = seq_len(3000) / 4)
  n <- 0L
  orig <- text_pad_right
  local_mocked_bindings(text_pad_right = function(...) {
    n <<- n + 1L
    orig(...)
  })
  l <- sas_ods_listing(sas_proc_print(df))
  expect_true(any(grepl("^ *3000 +S3000 +750", l)))
  expect_lte(n, 40L)
})
