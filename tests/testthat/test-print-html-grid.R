# The HTML table of PROC PRINT is built from column vectors (proc_print_form.R
# html_base_print(), ods_html.R render_html_grid()).  Expected cells: the
# first BY group of the program below (BY, SUM, Obs row headings).

phg_prog <- paste0(
  "data have;\n  input trt $ id $ aval cnt;\n  datalines;\n",
  "A S01 10.5 1\nA S02 7.25 2\nB S03 3 4\nB S04 1.5 1\nB S05 2 3\n;\nrun;\n",
  "proc print data=have;\n  by trt;\n  var id aval cnt;\n  sum aval cnt;\nrun;\n"
)

phg_cells <- function(doc) {
  m <- regmatches(doc, gregexpr('<(th|td) class="([^"]*)"([^>]*)>([^<]*)</', doc, perl = TRUE))[[1]]
  data.frame(
    tag = sub("^<(th|td).*", "\\1", m),
    class = sub('^<(th|td) class="([^"]*)".*', "\\2", m),
    attrs = trimws(sub('^<(th|td) class="[^"]*"([^>]*)>.*', "\\2", m)),
    text = sub("</$", "", sub("^[^>]*>", "", m))
  )
}

test_that("BY groups and sums: the cells of the first table", {
  doc <- sas_ods_html(sas_run(phg_prog))
  tabs <- strsplit(doc, "</table>", fixed = TRUE)[[1]]
  cl <- phg_cells(tabs[1])
  expect_identical(
    cl$text,
    c(
      "Obs",
      "id",
      "aval",
      "cnt",
      "1",
      "S01",
      "10.50",
      "1",
      "2",
      "S02",
      "7.25",
      "2",
      "trt",
      "&nbsp;",
      "17.75",
      "3"
    )
  )
  expect_identical(
    cl$tag,
    c(rep("th", 5), "td", "td", "td", "th", "td", "td", "td", rep("th", 4))
  )
  expect_identical(
    sub("sas-", "", sub(" sas-", " ", cl$class)),
    c(
      "header r",
      "header l",
      "header r",
      "header r",
      "rowheader r",
      "data l",
      "data r",
      "data r",
      "rowheader r",
      "data l",
      "data r",
      "data r",
      "header r",
      "header l",
      "header r",
      "header r"
    )
  )
  expect_identical(cl$attrs[c(1, 5, 13)], c('scope="col"', 'scope="row"', 'scope="col"'))
  # the second group and the grand total
  cl2 <- phg_cells(tabs[2])
  expect_identical(
    tail(cl2$text, 8L),
    c("trt", "&nbsp;", "6.50", "8", "&nbsp;", "&nbsp;", "24.25", "11")
  )
})

test_that("the classes of the cells are worked out once per kind, not per cell", {
  df <- data.frame(id = sprintf("S%04d", 1:2000), x = seq_len(2000) / 4)
  res <- sas_proc_print(df)
  n_align <- 0L
  n_cell <- 0L
  orig_align <- sasonr.ods:::html_align
  orig_cell <- sasonr.ods:::html_cell
  local_mocked_bindings(
    html_align = function(...) {
      n_align <<- n_align + 1L
      orig_align(...)
    },
    html_cell = function(...) {
      n_cell <<- n_cell + 1L
      orig_cell(...)
    },
    .package = "sasonr.ods"
  )
  doc <- sas_ods_html(res)
  expect_identical(lengths(regmatches(doc, gregexpr("<tr>", doc, fixed = TRUE))), 2001L)
  expect_lte(n_align, 6L)
  expect_identical(n_cell, 0L)
})
