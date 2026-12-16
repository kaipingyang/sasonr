# The alignment of the cells of the HTML document: the style element and the
# justification each cell carries, as the HTML destination writes them in its
# class attributes (header "l b" / "r b", row header "l", values "r" ...).

align_prog <- "data have;
  input grp $ sub $;
  datalines;
a s1
a s1
a s2
b s1
b s2
b s2
c s1
;
run;
"

align_cells <- function(r, summary) {
  doc <- sas_ods_html(r)
  tables <- regmatches(doc, gregexpr('(?s)<table class="sas-table".*?</table>', doc, perl = TRUE))[[
    1
  ]]
  tb <- tables[grepl(summary, tables, fixed = TRUE)][[1]]
  m <- regmatches(tb, gregexpr('<(th|td) class="([^"]*)"[^>]*>([^<]*)', tb, perl = TRUE))[[1]]
  data.frame(
    tag = sub("^<(th|td).*", "\\1", m),
    class = sub('^<(th|td) class="([^"]*)".*', "\\2", m),
    text = sub("^[^>]*>", "", m)
  )
}

test_that("html_align() writes the style element and the justification", {
  expect_identical(html_align("header", "r b"), c("sas-header", "sas-r", "sas-b"))
  expect_identical(html_align("data"), "sas-data")
  expect_error(html_align("data", "x"), class = "sasonr_internal_error")
})

test_that("a one-way table: headers at the bottom, numbers on the right", {
  r <- sas_run(paste0(align_prog, "proc freq data=have; tables grp; run;"))
  cl <- align_cells(r, "One-Way Frequencies")
  expect_identical(cl$class[cl$text == "grp"], "sas-header sas-l sas-b")
  expect_identical(cl$class[cl$text == "Frequency"], "sas-header sas-r sas-b")
  expect_identical(cl$class[cl$text == "a"], "sas-rowheader sas-l")
  expect_identical(unique(cl$class[cl$tag == "td"]), "sas-data sas-r")
})

test_that("a crosstabulation: legend beside the table, levels on the right, cells at the top", {
  r <- sas_run(paste0(align_prog, "proc freq data=have; tables grp*sub; run;"))
  doc <- sas_ods_html(r)
  expect_match(doc, '<table class="sas-layout"><tr><td>', fixed = TRUE)
  expect_match(doc, '<th class="sas-header sas-l sas-t sas-stacked" scope="col">', fixed = TRUE)
  cl <- align_cells(r, "Table\u00a0of")
  expect_identical(cl$class[startsWith(cl$text, "Table")], "sas-header sas-c")
  expect_identical(cl$class[cl$text %in% c("grp", "sub")], rep("sas-header sas-c sas-b", 2))
  expect_identical(cl$class[cl$text %in% c("s1", "s2")], rep("sas-header sas-r", 2))
  expect_identical(cl$class[cl$text == "a"], "sas-rowheader sas-l sas-t")
  expect_match(doc, '<td class="sas-data sas-r sas-t sas-stacked">', fixed = TRUE)
})

test_that("statistics tables: the warning is a centred footer in <tfoot>", {
  r <- sas_run(paste0(align_prog, "proc freq data=have; tables grp*sub / chisq; run;"))
  cl <- align_cells(r, "Chi-Square Tests")
  expect_identical(cl$class[cl$text == "Statistic"], "sas-header sas-l sas-b")
  expect_identical(cl$class[cl$text == "DF"], "sas-header sas-r sas-b")
  expect_identical(cl$class[cl$text == "Chi-Square"], "sas-rowheader sas-l")
  doc <- sas_ods_html(r)
  expect_match(
    doc,
    '<tfoot>\n<tr><th class="sas-footer sas-c sas-b" colspan="4">WARNING: ',
    fixed = TRUE
  )
  expect_match(doc, "counts less<br/> than 5.", fixed = TRUE)
})

test_that("PROC MEANS writes its row headings in the data style", {
  r <- sas_run(paste0(
    align_prog,
    "data have; set have; x = _n_; run;
proc means data=have; class grp; var x; run;"
  ))
  cl <- align_cells(r, "Summary statistics")
  expect_identical(cl$class[cl$text == "Analysis Variable : x "], "sas-header sas-c sas-b")
  expect_identical(cl$class[cl$text == "N Obs"], "sas-header sas-r sas-b")
  expect_identical(cl$class[cl$text == "a"], "sas-data sas-l sas-t")
  expect_identical(cl$tag[cl$text == "a"], "th")
})

test_that("the style sheet maps the classes to the alignment and the colours", {
  css <- paste(readLines(system.file("css", "sasonr.css", package = "sasonr")), collapse = "\n")
  rules <- c(
    ".sasonr-output table.sas-table .sas-l { text-align: left; }",
    ".sasonr-output table.sas-table .sas-c { text-align: center; }",
    ".sasonr-output table.sas-table .sas-r { text-align: right; }",
    ".sasonr-output table.sas-table .sas-t { vertical-align: top; }",
    ".sasonr-output table.sas-table .sas-m { vertical-align: middle; }",
    ".sasonr-output table.sas-table .sas-b { vertical-align: bottom; }",
    "background-color: #edf2f9; border-color: #b0b7bb; }",
    ".sasonr-output .sas-center table.sas-table, .sasonr-output .sas-center table.sas-layout { margin-left: auto; margin-right: auto; }"
  )
  for (rule in rules) {
    expect_match(css, rule, fixed = TRUE)
  }
  # a cell is top-aligned unless its class says otherwise
  expect_match(css, "text-align: left; vertical-align: top; }", fixed = TRUE)
  expect_no_match(css, "font-style: italic", fixed = TRUE)
})
