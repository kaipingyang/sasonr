# The style layer of the render model and the shared RTF column widths
# (spec 14 sections C.2, C.3).

# A one-row table: a heading over two columns, then cells of the given
# elements and texts.
style_model <- function(texts, elements, head = "Both columns", style = NA_integer_) {
  n <- length(texts)
  new_sasonr_render_table(
    nhead = 1L,
    nrowhead = 0L,
    cells = render_cells(
      r0 = c(1L, rep(2L, n)),
      c0 = c(1L, seq_len(n)),
      c1 = c(n, seq_len(n)),
      part = c("head", rep("body", n)),
      element = c("Header", elements),
      style = style
    ),
    lines = c(head, texts),
    rows = render_rows(2L, part = c("head", "body"), header = c(TRUE, FALSE)),
    cols = render_cols(n),
    styles = list(list())
  )
}

test_that("Styles.RTF lists the elements the builders use, with the default attributes", {
  st <- ods_style("RTF")
  a <- ods_style_attrs(
    st,
    c("Header", "RowHeader", "Data", "Total", "BoxHeader", "LineContent"),
    c("bold", "size", "bg")
  )
  expect_identical(a$bold, c(TRUE, TRUE, FALSE, TRUE, TRUE, FALSE))
  expect_identical(a$size, c(22L, 22L, 20L, 22L, 22L, 20L))
  expect_identical(a$bg, c(17L, 17L, 8L, 17L, 17L, 8L))
  tbl <- ods_table_style(
    st,
    c("frame_width", "rule_width", "cell_padding", "width_padding", "origin")
  )
  expect_identical(
    unlist(tbl),
    c(frame_width = 15L, rule_width = 5L, cell_padding = 60L, width_padding = 125L, origin = 10L)
  )
  # the style is resolved once
  expect_identical(ods_style("RTF"), st)
})

test_that("the document prefix carries the font and colour tables of the style", {
  x <- rtf_prefix(ods_style("RTF"))
  expect_true("{\\f1\\froman\\fprq2\\fcharset0 Times New Roman;}" %in% x)
  expect_true("{\\f2\\fmodern\\fprq1\\fcharset0 Courier;}" %in% x)
  expect_identical(sum(startsWith(x, "\\red")), 17L)
  expect_true("\\red187\\green187\\blue187;" %in% x)
})

test_that("an unknown style, element or attribute value fails loud", {
  st <- ods_style("RTF")
  expect_error(ods_style("Journal"), class = "sasonr_unsupported")
  expect_error(
    ods_style_attrs(st, "Footer", "bold"),
    "style element Footer",
    class = "sasonr_unsupported"
  )
  # no width rule for the BY line in Styles.RTF
  expect_error(
    ods_style_attrs(st, "Byline", "measure"),
    "measure attribute",
    class = "sasonr_unsupported"
  )
  expect_identical(ods_style_attrs(st, "SystemTitle", "bold")$bold, TRUE)
  expect_identical(ods_style_attrs(st, "SystemTitle", "italic")$italic, TRUE)
  expect_error(ods_style_attrs(st, "Data", "no_such"), class = "sasonr_unsupported")
})

test_that("cells with style overrides fail loud", {
  m <- style_model(c("a", "b"), c("Data", "Data"), style = c(NA, 1L, NA))
  expect_error(
    ods_cell_style(m, ods_style("RTF"), "bg"),
    "style overrides",
    class = "sasonr_unsupported"
  )
})

test_that("the HTML style gives each element its kind of grid cell", {
  k <- ods_style_attrs(
    ods_style("HTMLBlue"),
    c("Header", "Total", "RowHeader", "Data", "LineContent", "BoxHeader"),
    "kind"
  )
  expect_identical(k$kind, c("header", "header", "rowheader", "data", "linecontent", "header"))
})

test_that("text widths are the rounded sums of the character advances", {
  w <- rtf_text_widths(c("", "a", "ab", "N = 2"), c(FALSE, FALSE, TRUE, FALSE))
  tab <- rtf_char_widths()
  adv <- function(s, col) sum(tab[[col]][match(strsplit(s, "")[[1]], tab$char)])
  expect_identical(w[1], 0)
  expect_identical(w[2], round(adv("a", "regular_num") / 2048))
  expect_identical(w[3], round(adv("ab", "bold_num") / 2048))
  expect_identical(w[4], round(adv("N = 2", "regular_num") / 2048))
  expect_error(
    rtf_text_widths(c("a", "☃"), c(FALSE, TRUE)),
    "in bold text",
    class = "sasonr_unsupported"
  )
})

test_that("a heading counts by its widest word; a heading over k columns widens each by 1/k", {
  st <- ods_style("RTF")
  fail <- function(what) stop(what)
  m <- style_model(c("1", "22"), c("Data", "Data"), head = "Supercalifragilistic expialidocious x")
  w <- rtf_col_widths(m, st, fail)
  word <- max(rtf_text_widths(c("Supercalifragilistic", "expialidocious", "x"), TRUE))
  expect_identical(w, rep(125 + floor(word / 2), 2))
  # a short heading: the data decide
  m <- style_model(c("1", "22"), c("Data", "Data"), head = "h")
  expect_identical(rtf_col_widths(m, st, fail), 125 + rtf_text_widths(c("1", "22"), FALSE))
})

test_that("the shared width function is linear in the number of cells", {
  skip_if_not_perf()
  st <- ods_style("RTF")
  t1 <- function(n) {
    m <- style_model(rep("123.45", n), rep("Data", n))
    system.time(rtf_col_widths(m, st, stop))[["elapsed"]]
  }
  t1(500)
  a <- t1(2000)
  b <- t1(8000)
  expect_lt(b / max(a, 0.01), 8)
})
