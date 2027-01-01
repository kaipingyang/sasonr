# DICTIONARY tables from the table lookup (G5)

g5_fmt <- sas_fmt("8.2")

g5_descriptor <- new_descriptor(
  names = c("g", "id", "x"),
  disp = c("g", "id", "x"),
  types = c("char", "num", "num"),
  lengths = c(8L, 5L, 8L),
  formats = list(NULL, NULL, g5_fmt),
  informats = list(NULL, NULL, NULL),
  labels = list(NULL, "Identifier", NULL),
  sortedby = list(vars = "id")
)

g5_members <- tibble::tibble(
  libname = c("WORK", "WORK"),
  memname = c("HAVE", "ZVW"),
  memtype = c("DATA", "VIEW"),
  nobs = c(2, NA_real_),
  memlabel = c("Have data", "A view"),
  typemem = c("TYPE1", ""),
  descriptor = list(
    g5_descriptor,
    new_descriptor(
      names = "v",
      disp = "v",
      types = "char",
      lengths = 4L,
      formats = list(NULL),
      informats = list(NULL),
      labels = list("V"),
      sortedby = NULL
    )
  )
)

g5_lookup <- function(name) {
  stop("sql_dictionary() must read the member metadata, not call the lookup")
}
g5_tables <- sas_sql_tables(
  lookup = g5_lookup,
  members = g5_members,
  views = list(),
  meta = list(),
  work_out = new.env(parent = emptyenv()),
  sashelp = list()
)

test_that("sql_dictionary() builds COLUMNS and TABLES from the member metadata", {
  expect_error(
    sql_dictionary(g5_tables, c("columns", "tables")),
    "one dictionary table name",
    class = "sasonr_error"
  )
  expect_error(sql_dictionary(g5_tables, "members"), class = "sasonr_unsupported")

  cols <- sql_dictionary(g5_tables, "columns")
  expect_identical(cols$libname, c("WORK", "WORK", "WORK", "WORK"))
  expect_identical(cols$memname, c("HAVE", "HAVE", "HAVE", "ZVW"))
  expect_identical(cols$memtype, c("DATA", "DATA", "DATA", "VIEW"))
  expect_identical(cols$name, c("g", "id", "x", "v"))
  expect_identical(cols$type, c("char", "num", "num", "char"))
  expect_identical(cols$length, c(8, 5, 8, 4))
  expect_identical(cols$npos, c(13, 0, 5, 0))
  expect_identical(cols$varnum, c(1, 2, 3, 1))
  expect_identical(cols$label, c("", "Identifier", "", "V"))
  expect_identical(cols$format, c("", "", "8.2", ""))
  expect_identical(cols$informat, c("", "", "", ""))
  expect_identical(cols$sortedby, c(0, 1, 0, 0))
  expect_identical(cols$xtype, c("char", "num", "num", "char"))
  expect_identical(cols$idxusage, rep("", 4))
  expect_identical(cols$notnull, rep("no", 4))
  expect_identical(cols$precision, rep(0, 4))
  expect_true(all(is.na(cols$scale)))
  expect_identical(cols$transcode, rep("yes", 4))

  tbls <- sql_dictionary(g5_tables, "tables")
  expect_identical(tbls$libname, c("WORK", "WORK"))
  expect_identical(tbls$memname, c("HAVE", "ZVW"))
  expect_identical(tbls$memtype, c("DATA", "VIEW"))
  expect_equal(tbls$nobs, c(2, NA_real_))
  expect_equal(tbls$nlobs, c(2, NA_real_))
  expect_identical(tbls$nvar, c(3, 1))
  expect_identical(tbls$num_character, c(1, 1))
  expect_identical(tbls$num_numeric, c(2, 0))
  expect_identical(tbls$memlabel, c("Have data", "A view"))
  expect_identical(tbls$typemem, c("TYPE1", ""))
  expect_equal(tbls$delobs, c(0, NA_real_))
})

test_that("sql_dict_data() keeps the metadata of a dictionary table", {
  for (kind in names(sql_dict_cols)) {
    spec <- sql_dict_cols[[kind]]
    desc <- proc_out_meta(lapply(spec, function(c) {
      list(name = c[1], disp = c[1], char = c[2] == "char", len = as.integer(c[3]), label = c[4])
    }))
    dd <- sql_dict_data(g5_tables, kind, 1L)
    expect_identical(dd$data, sql_dictionary(g5_tables, kind))
    expect_identical(dd$meta, desc)
  }
})

test_that("a named list of data frames is normalised to member metadata", {
  tabs <- list(
    "work.have" = data.frame(g = c("a", "bb"), id = c(1, 2)),
    b = data.frame(z = 1)
  )
  tbls <- sql_dictionary(tabs, "tables")
  expect_identical(tbls$libname, c("WORK", "WORK"))
  expect_identical(tbls$memname, c("B", "HAVE"))
  expect_identical(tbls$memtype, c("DATA", "DATA"))
  expect_equal(tbls$nobs, c(1, 2))
  expect_identical(tbls$nvar, c(1, 2))

  cols <- sql_dictionary(tabs, "columns")
  expect_identical(cols$memname, c("B", "HAVE", "HAVE"))
  expect_identical(cols$name, c("z", "g", "id"))
  expect_identical(cols$type, c("num", "char", "num"))
  expect_equal(cols$length, c(8, 2, 8))
  expect_identical(cols$memtype, rep("DATA", 3))
})

test_that("DICTIONARY reads the table list through the procedure form", {
  have <- data.frame(g = c("a", "bb"), id = c(1, 2))
  attr(have$id, "label") <- "Identifier"
  res <- sas_proc_sql(
    "create table c as select memname, name, type, length, label from dictionary.columns where libname='WORK';",
    tables = list(work.have = have)
  )
  out <- res@tables$c
  expect_identical(out$memname, c("HAVE", "HAVE"), ignore_attr = TRUE)
  expect_identical(out$name, c("g", "id"), ignore_attr = TRUE)
  expect_identical(out$type, c("char", "num"), ignore_attr = TRUE)
  expect_equal(out$length, c(2, 8), ignore_attr = TRUE)
  expect_identical(out$label, c("", "Identifier"), ignore_attr = TRUE)
})
