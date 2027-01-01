# PROC PRINT layout builder (R/proc_print_layout.R): one table -> one render
# model (spec 14 M3).

ppl_data <- data.frame(
  trt = c("A", "A", "B"),
  id = c("S01", "S02", "S03"),
  aval = c(10.5, 7.25, 3)
)

ppl_tables <- function(...) {
  sas_proc_print(ppl_data, ...)$tables
}

test_that("a BY group with sums becomes heading, Obs, data and subtotal cells", {
  tbs <- ppl_tables(by = trt, var = c(id, aval), sum = aval)
  m <- sasonr.ods::layout_print(tbs[[1]], "html")
  expect_s3_class(m, "sasonr_render_table")
  expect_identical(m$grid, list(nhead = 1L, nbody = 3L, nrowhead = 1L))
  expect_identical(m$rows$part, c("head", "body", "body", "summary"))
  expect_identical(m$rows$total, c("", "", "", "sub"))
  expect_identical(m$rows$group, rep(1L, 4))
  expect_identical(m$cols$role, c("obs", "var", "var"))
  expect_identical(m$cols$sum, c(FALSE, FALSE, TRUE))
  cl <- m$cells
  expect_identical(
    cl$part,
    c(rep("head", 3), rep("rowhead", 2), rep("body", 4), rep("summary", 3))
  )
  lines <- vapply(sasonr.ods:::render_cell_lines(m), paste, "", collapse = "|", USE.NAMES = FALSE)
  expect_identical(lines[cl$part == "head"], c("Obs", "id", "aval"))
  expect_identical(lines[cl$part == "rowhead"], c("1", "2"))
  # the subtotal row: the BY label in the first cell, the total of the SUM
  # column (also kept as the value of its cell)
  sub <- cl$part == "summary"
  expect_identical(lines[sub][c(1, 2)], c("trt", ""))
  expect_identical(cl$value_chr[sub][1:2], c(NA_character_, NA_character_))
  expect_identical(lines[sub][3], trimws(cl$value_chr[sub][3]))
  # the last BY group has the grand total and no subtotal (one observation)
  m2 <- sasonr.ods::layout_print(tbs[[2]], "rtf")
  expect_identical(m2$rows$total, c("", "", "grand"))
  expect_identical(m2$rows$group, rep(2L, 3))
})

test_that("the N line is one cell over every column", {
  tbs <- ppl_tables(var = c(id, aval), options = sas_print_options(noobs = TRUE, n = TRUE))
  m <- sasonr.ods::layout_print(tbs[[1]], "listing")
  ln <- m$cells$part == "line"
  expect_identical(sum(ln), 1L)
  expect_identical(c(m$cells$c0[ln], m$cells$c1[ln]), c(1L, 2L))
  expect_identical(m$lines[length(m$lines)], "N = 3")
  expect_identical(m$grid$nrowhead, 0L)
  # the listing field widths are in the model
  expect_identical(m$cols$lst_width, c(3L, 5L))
})

test_that("the HTML heading of a label keeps its SPLIT= parts on lines", {
  d <- ppl_data
  attr(d$aval, "label") <- "Analysis*Value"
  tb <- sas_proc_print(d, var = aval, options = sas_print_options(split = "*"))$tables[[1]]
  h <- function(dest) {
    m <- sasonr.ods::layout_print(tb, dest)
    sasonr.ods:::render_cell_lines(m)[[2]]
  }
  expect_identical(h("html"), "Analysis\nValue")
  expect_identical(h("rtf"), c("Analysis", "Value"))
})

test_that("building the model is linear in the number of rows", {
  skip_if_not_perf()
  table_of <- function(n) {
    d <- data.frame(i = seq_len(n), c = rep_len(c("abc", "def"), n), x = seq_len(n) / 4)
    sas_proc_print(d)$tables[[1]]
  }
  time_of <- function(tb) {
    median(vapply(
      1:3,
      function(i) system.time(sasonr.ods::layout_print(tb, "listing"))[["elapsed"]],
      1
    ))
  }
  small <- table_of(1000)
  large <- table_of(8000)
  ratio <- time_of(large) / max(time_of(small), 1e-3)
  # 8 times the cells: linear about 8, quadratic about 64
  expect_lt(ratio, 20)
})
