# PROC SQL printed query result as an ODS table (G7)

g7_data <- paste0(
  "data have;\n  input name $ grp $ x y;\n  label y='Y value';\n  if name = 'Cid' then x = .A;\n  datalines;\n",
  "Ann a 1 .\nBob . -2 2.5\nCid c . 3\n;\nrun;\n"
)

g7_query <- function(select, number = FALSE) {
  sas_run(paste0(
    g7_data,
    "proc sql",
    if (isTRUE(number)) " number" else "",
    ";\n  select ",
    select,
    " from have;\nquit;\n"
  ))
}

g7_old <- function(res) {
  o <- attr(res, "html_output", exact = TRUE)[[1]]
  tb <- o$tables[[1]]
  list(table = tb, rel = sql_table_render_info(tb))
}

g7_descriptor <- function(a) {
  new_descriptor(
    names = vapply(a$cols, `[[`, "", "id"),
    disp = vapply(a$cols, function(c) c$disp %||% "", ""),
    types = vapply(a$cols, `[[`, "", "type"),
    lengths = vapply(a$cols, function(c) as.integer(c$len), 1L),
    formats = lapply(a$cols, function(c) c$format %||% NULL),
    informats = lapply(a$cols, function(c) c$informat %||% NULL),
    labels = lapply(a$cols, function(c) c$label %||% NULL),
    sortedby = NULL
  )
}

g7_build <- function(a, linesize = 132L) {
  sql_ods_table(
    a$data,
    g7_descriptor(a),
    options = list(number = isTRUE(a$number), linesize = linesize, line = a$line)
  )
}

g7_listing <- function(a, number = isTRUE(a$number), linesize = 132L) {
  sas_sql_listing(
    list(cols = a$cols, data = a$data),
    number = number,
    options = list(linesize = linesize)
  )
}

test_that("sql_ods_table() carries the data, columns, header and options", {
  a <- g7_old(g7_query("name, grp, x, y, x*2 as d format=6.2"))$rel
  tb <- g7_build(a)
  expect_true(sasonr.ods::ods_table_is(tb))
  expect_identical(sasonr.ods::ods_table_get(tb, "name"), "SQL_Results")
  expect_identical(sasonr.ods::ods_table_get(tb, "label"), "Query Results")
  expect_identical(sasonr.ods::ods_table_get(tb, "path"), "SQL.SQL_Results")
  expect_identical(sasonr.ods::ods_table_get(tb, "proc"), "SQL")
  expect_identical(sasonr.ods::ods_table_get(tb, "template"), "base.sql")
  expect_identical(names(sasonr.ods::ods_table_data(tb)), names(a$data))
  expect_identical(nrow(sasonr.ods::ods_table_data(tb)), nrow(a$data))
  cols <- sasonr.ods::ods_table_get(tb, "cols")
  expect_identical(nrow(cols), ncol(a$data))
  expect_true(all(
    c("name", "label", "format", "hidden", "role", "var", "stat", "info") %in% names(cols)
  ))
  expect_identical(
    cols$label,
    c(NA_character_, NA_character_, NA_character_, "Y value", NA_character_)
  )
  expect_identical(sasonr.ods::ods_table_get(tb, "header")$text[[4]], "Y value")
  expect_identical(sasonr.ods::ods_table_get(tb, "sql")$number, FALSE)
  expect_identical(sasonr.ods::ods_table_get(tb, "sql")$linesize, 132L)
})

test_that("the builder's table renders byte-identically to the current path", {
  res <- g7_query("name, grp, x, y, x*2 as d format=6.2")
  old <- g7_old(res)
  a <- old$rel
  tb <- g7_build(a)
  expect_identical(html_base_sql(tb), html_base_sql(old$table))
  expect_identical(sas_sql_listing(tb), g7_listing(a))
})

test_that("NUMBER keeps the Row column through the builder", {
  res <- g7_query("name", number = TRUE)
  old <- g7_old(res)
  a <- old$rel
  tb <- g7_build(a)
  expect_identical(sasonr.ods::ods_table_get(tb, "sql")$number, TRUE)
  expect_identical(html_base_sql(tb), html_base_sql(old$table))
  expect_identical(sas_sql_listing(tb), g7_listing(a))
})

test_that("a report wider than LINESIZE fails the same way from the builder table", {
  a <- g7_old(g7_query("name, grp, x, y, x*2 as d format=6.2"))$rel
  tb <- g7_build(a, linesize = 10L)
  expect_error(g7_listing(a, linesize = 10L), class = "sasonr_unsupported")
  expect_error(sas_sql_listing(tb), class = "sasonr_unsupported")
  expect_identical(
    tryCatch(g7_listing(a, linesize = 10L), error = conditionMessage),
    tryCatch(sas_sql_listing(tb), error = conditionMessage)
  )
  expect_identical(
    tryCatch(
      sas_sql_listing(
        list(cols = a$cols, data = a$data),
        number = FALSE,
        options = list(linesize = 10L)
      ),
      error = conditionMessage
    ),
    tryCatch(sas_sql_listing(tb, options = list(linesize = 10L)), error = conditionMessage)
  )
})
