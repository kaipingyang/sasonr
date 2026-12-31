# SQL phase A4: SASHELP through the tables lookup and layout inputs from the adapter.

test_that("SASHELP tables reach SQL through the tables lookup on both paths", {
  d <- withr::local_tempdir()
  df <- data.frame(
    x = c(1, 2, 3),
    s = c("a", "b", "c"),
    stringsAsFactors = FALSE
  )
  saveRDS(df, file.path(d, "class.rds"))
  withr::local_options(sasonr.sashelp_dir = d)

  r <- sas_run(
    "proc sql; create table out as select x, s from sashelp.class where x >= 2; quit;"
  )
  expect_identical(r$status, "ok")
  expect_identical(r$work$out$x, c(2, 3))
  expect_identical(as.character(r$work$out$s), c("b", "c"))

  # standalone sas_proc_sql() passes SASHELP on the tables lookup as well
  p <- sas_proc_sql(
    "select * from sashelp.class",
    tables = list(other = data.frame(x = 9))
  )
  expect_identical(p@status, "ok")
  expect_length(p@ods, 1L)
  expect_equal(nrow(sasonr.ods::ods_table_data(p@ods[[1]])), 3L)

  # a missing member fails loud with the exact SASHELP message and line
  all_txt <- tryCatch(
    {
      sas_run("proc sql;\nselect * from sashelp.missing_xyz; quit;")
      "no error"
    },
    error = function(e) conditionMessage(e)
  )
  expect_match(all_txt, "SASHELP.MISSING_XYZ (not in the SASHELP directory:", fixed = TRUE)
  expect_match(all_txt, "SAS line 2", fixed = TRUE)
})

test_that("CREATE TABLE layout checks work with adapter and local layout inputs", {
  r <- sas_run(paste0(
    "data t; input g $ v; datalines;\n",
    "a 1\n",
    "a 2\n",
    "b 3\n",
    ";\n",
    "run;\n",
    "proc sql;\n",
    "create table o as select g, sum(v) as s from t group by g order by g;\n",
    "create table o2 as select g from o where s > 1;\n",
    "quit;"
  ))
  expect_identical(r$status, "ok")
  expect_equal(nrow(r$work$o2), 2L)

  # pure standalone execution uses the local layout inputs fallback
  p <- sas_proc_sql(
    "create table o as select g, sum(v) as s from t group by g",
    tables = list(t = data.frame(g = c("a", "a", "b"), v = c(1, 2, 3)))
  )
  expect_identical(p@status, "ok")
  expect_identical(names(p@tables), "o")
})
