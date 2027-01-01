# PROC SQL query output in the HTML destination (sql_html.R): one procedure
# output per printed query, the cells as the listing writes them.

sqh_cells <- function(doc) {
  m <- regmatches(doc, gregexpr('<(th|td) class="([^"]*)"([^>]*)>([^<]*)</', doc, perl = TRUE))[[1]]
  data.frame(
    tag = sub("^<(th|td).*", "\\1", m),
    class = gsub("sas-", "", sub('^<(th|td) class="([^"]*)".*', "\\2", m)),
    attrs = trimws(sub('^<(th|td) class="[^"]*"([^>]*)>.*', "\\2", m)),
    text = sub("</$", "", sub("^[^>]*>", "", m))
  )
}

sqh_data <- paste0(
  "data have;\n  input name $ grp $ x y;\n  label y='Y value';\n  if name = 'Cid' then x = .A;\n  datalines;\n",
  "Ann a 1 .\nBob . -2 2.5\nCid c . 3\n;\nrun;\n"
)

test_that("a query: headings, numbers on the right, missing values", {
  doc <- sas_ods_html(sas_run(paste0(
    sqh_data,
    "proc sql;\n  select name, grp, x, y, x*2 as d format=6.2 from have;\nquit;\n"
  )))
  expect_match(doc, 'summary="Procedure SQL: Query Results"', fixed = TRUE)
  expect_no_match(doc, "The SQL Procedure", fixed = TRUE)
  cl <- sqh_cells(doc)
  expect_identical(
    cl$text,
    c(
      "name",
      "grp",
      "x",
      "Y value",
      "d",
      "Ann",
      "a",
      "1",
      ".",
      "2.00",
      "Bob",
      "&nbsp;",
      "-2",
      "2.5",
      "-4.00",
      "Cid",
      "c",
      "A",
      "3",
      "."
    )
  )
  expect_identical(
    cl$class[1:10],
    c(
      "header l b",
      "header l b",
      "header r b",
      "header r b",
      "header r b",
      "data l",
      "data l",
      "data r",
      "data r",
      "data r"
    )
  )
  expect_identical(cl$attrs[c(13, 15)], c("nowrap", "nowrap"))
  expect_identical(unique(cl$tag[6:20]), "td")
})

test_that("NUMBER: the Row column as the row heading", {
  cl <- sqh_cells(sas_ods_html(sas_run(paste0(
    sqh_data,
    "proc sql number;\n  select name from have where x > 0;\nquit;\n"
  ))))
  expect_identical(cl$text, c("Row", "name", "1", "Ann"))
  expect_identical(cl$tag, c("th", "th", "th", "td"))
  expect_identical(cl$class, c("header r b", "header l b", "rowheader r", "data l"))
})

test_that("each query has its titles; a query without rows writes no table", {
  doc <- sas_ods_html(sas_run(paste0(
    sqh_data,
    "title 'First';\nfootnote 'Foot';\n",
    "proc sql;\n  select name from have where x > 100;\n  select name from have where x = 1;\n",
    "  title 'Second';\n  create table t as select * from have;\n",
    "  select count(*) as n from t;\nquit;\n"
  )))
  titles <- regmatches(doc, gregexpr('<div class="sas-title">[^<]*', doc))[[1]]
  expect_identical(sub(".*>", "", titles), c("First", "First", "Second"))
  expect_length(gregexpr('<div class="sas-footnote">', doc, fixed = TRUE)[[1]], 3L)
  expect_length(gregexpr("<table", doc, fixed = TRUE)[[1]], 2L)
})

test_that("NOPRINT and a closed HTML destination write no query output", {
  res <- sas_run(paste0(sqh_data, "proc sql noprint;\n  select name from have;\nquit;\n"))
  expect_length(attr(res, "html_output"), 0L)
  res <- sas_run(paste0(sqh_data, "ods html close;\nproc sql;\n  select name from have;\nquit;\n"))
  expect_length(attr(res, "html_output"), 0L)
})

test_that("ODS HTML FILE= receives the query output", {
  f <- tempfile(fileext = ".html")
  on.exit(unlink(f))
  sas_run(paste0(
    sqh_data,
    "ods html file='",
    f,
    "';\nproc sql;\n  select name from have;\nquit;\nods html close;\n"
  ))
  expect_match(paste(readLines(f), collapse = "\n"), "Procedure SQL: Query Results", fixed = TRUE)
})

test_that("shapes without a known HTML view fail loud when the document is written", {
  expect_error(
    sas_ods_html(sas_run(paste0(sqh_data, "proc sql;\n  select x + 1 from have;\nquit;\n"))),
    class = "sasonr_unsupported"
  )
  res <- sas_run(paste0(sqh_data, "proc sql;\n  select '-' || name as m from have;\nquit;\n"))
  expect_error(sas_ods_html(res), class = "sasonr_unsupported")
})

test_that("column modifiers before AS alias", {
  res <- sas_run(paste0(
    sqh_data,
    "proc sql;\n  create table t as select y format=8.2 as y2 from have;\nquit;\n"
  ))
  expect_identical(names(res$work$t), "y2")
  expect_identical(descriptor_value(res$meta$t, "formats", "y2")$text, "8.2")
  expect_identical(descriptor_value(res$meta$t, "labels", "y2"), "Y value")
})

test_that("a two-line heading of a number splits where the longer line is shortest", {
  expect_identical(sasonr.ods::sql_header_lines("Age / 3", 6L)$lines, c("Age", "/ 3"))
  expect_identical(sasonr.ods::sql_header_lines("Height (in)", 8L)$lines, c("Height", "(in)"))
  expect_identical(
    sasonr.ods::sql_header_lines("Number of Physical Observations", 12L)$lines,
    c("Number of", "Physical", "Observations")
  )
})
