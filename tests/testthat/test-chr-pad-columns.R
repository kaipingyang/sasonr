# The core test kept from test-chr-distinct.R: pad_char_columns() is a core helper.

test_that("pad_char_columns() equals sas_as_char() at the longest value", {
  old_pad <- function(x) sas_as_char(x, descriptor_default(x))
  cols <- list(
    rep(c("ab", "c", NA, ""), 10),
    rep(c("ab  ", "c   "), 20),
    rep(c("abc", "d"), 20)[1:5],
    structure(rep(c("a", "bb"), 20), label = "L"),
    c(rep("a", 40), "été"),
    rep(NA_character_, 40)
  )
  for (x in cols) {
    df <- tibble::tibble(x = x, n = seq_along(x))
    expect_identical(pad_char_columns(df)$x, old_pad(x))
  }
  df0 <- tibble::tibble(x = character())
  expect_identical(pad_char_columns(df0), df0)
})
