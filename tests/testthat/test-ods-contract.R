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
  template <- sasonr.ods::sas_table_template(
    x,
    kind = "base.summary",
    cols = cols,
    header = header,
    options = list(print = list(n = 1L))
  )
  by <- sasonr.ods::sas_ods_by(list(grp = "a"), "grp=a", group = 1L)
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
