# Contract tests for the calls the core makes into sasonr.ods (spec 23 section 15).

test_that("the core registers its ODS providers", {
  for (k in c("print", "tabulate", "sql")) {
    expect_true(is.function(sasonr.ods:::ods_provider("html_template", k)))
  }
  label <- sasonr.ods:::ods_provider("proc_label", "lookup")
  expect_true(is.logical(label("proctitle", "print")))
  expect_length(label("freq_labels"), 7L)
  ods_register("test_contract_kind", "identity", identity)
  expect_identical(sasonr.ods:::ods_provider("test_contract_kind", "identity"), identity)
})

test_that("the core ODS table entry points build a table the HTML renderer draws", {
  x <- tibble::tibble(grp = c("a", "b"), x = c(1.5, 2.5))
  cols <- sas_ods_cols(
    name = c("grp", "x"),
    role = c("class", "stat"),
    var = c(NA, "x"),
    stat = c(NA, "mean"),
    format = list(NULL, list(text = c("1.5", "2.5"))),
    info = list(list(char = TRUE, fmt = NULL, disp = "grp"), NULL)
  )
  header <- sas_ods_header(
    level = c(1, 1),
    text = list("grp", "x"),
    span = c(1, 1),
    columns = list("grp", "x"),
    role = c("class", "stat")
  )
  template <- sasonr.ods:::sas_table_template(
    x,
    kind = "base.summary",
    cols = cols,
    header = header,
    options = list(print = list(n = 1L))
  )
  by <- sasonr.ods:::sas_ods_by(list(grp = "a"), "grp=a", group = 1L)
  tb <- sas_ods_table(
    x,
    template = template,
    name = "Summary",
    label = "Summary",
    path = "Means.Summary",
    by = by,
    context = sas_ods_context(proc = "Means")
  )
  expect_true(sasonr.ods::ods_table_is(tb))
  doc <- sas_ods_html(tb)
  expect_true(grepl("sas-table", doc, fixed = TRUE))
  expect_true(grepl(">1.5<", doc, fixed = TRUE))
})

test_that("the render-table and renderer entry points draw HTML and RTF", {
  m <- new_sasonr_render_table(
    nhead = 1L,
    nrowhead = 0L,
    cells = render_cells(
      r0 = c(1L, 2L),
      c0 = c(1L, 1L),
      c1 = c(1L, 1L),
      part = c("head", "body"),
      element = c("Header", "Data"),
      style = NA_integer_
    ),
    lines = c("Head", "Value"),
    rows = render_rows(2L, part = c("head", "body"), header = c(TRUE, FALSE)),
    cols = render_cols(1L),
    split = "print",
    frame = "print"
  )
  expect_s3_class(validate_sasonr_render_table(m), "sasonr_render_table")
  html <- paste(
    render_html_grid(
      list(list(
        r0 = 1L,
        r1 = 1L,
        c0 = 1L,
        c1 = 1L,
        text = "Head",
        kind = "header",
        align = "l"
      )),
      1L,
      1L,
      "Example"
    ),
    collapse = "\n"
  )
  expect_true(grepl('<th class="sas-header sas-l" scope="col">Head</th>', html, fixed = TRUE))
  out <- list(list(
    proc = "Print",
    titles = character(),
    footnotes = character(),
    title_segs = list(),
    footnote_segs = list(),
    nocenter = TRUE,
    center = FALSE,
    escapechar = "",
    tables = list(list(
      template = "base.print",
      by = NULL,
      table = NULL,
      render = m
    ))
  ))
  f <- tempfile(fileext = ".rtf")
  on.exit(unlink(f))
  rtf_write_document(out, f, bodytitle = FALSE)
  rtf <- readLines(f)
  expect_true(any(grepl("{Value\\cell}", rtf, fixed = TRUE)))
  expect_identical(sum(grepl("\\trhdr", rtf, fixed = TRUE)), 1L)
})
