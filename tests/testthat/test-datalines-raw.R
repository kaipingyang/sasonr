# DATALINES records in translated code: one raw string and a line range.

dlr_script <- function(prog) {
  format(sas_script(sas_translate(prog)))
}

test_that("DATALINES are written as one raw string with a line range", {
  prog <- "data a;\n  input id name $ x;\n  datalines;\n1 Ann 3.5\n2 Bob 4\n3 Cy .\n;\nrun;\n"
  sc <- dlr_script(prog)
  at <- grep("sas_rt_infile_open(", sc, fixed = TRUE)
  expect_length(at, 1L)
  expect_identical(trimws(sc[at + 1:3]), c("r\"(1 Ann 3.5", "2 Bob 4", "3 Cy .)\","))
  expect_identical(trimws(sc[at + 4L]), "4:6,")
})

test_that("the raw string keeps blanks and tabs and avoids its delimiter", {
  prog <- paste0(
    "data a;\n  input x $ y $;\n  datalines;\n",
    "a)\" b  \n",
    "c)-\"\td\n",
    ";\nrun;\n"
  )
  sc <- dlr_script(prog)
  at <- grep("sas_rt_infile_open(", sc, fixed = TRUE)
  expect_identical(sc[at + 2L], "c)-\"\td)--\",")
  expect_match(sc[at + 1L], "r\"--\\(a\\)\" b  $")
  # the script reads the same records as sas_run()
  f <- withr::local_tempfile(fileext = ".R")
  writeLines(sc, f)
  e <- new.env()
  source(f, local = e)
  s2 <- sas_session()
  sas_run(prog, session = s2)
  expect_identical(sas_work(e$s, trim = FALSE), sas_work(s2, trim = FALSE))
})

test_that("one record with a quote is a raw string; its line number stays one", {
  prog <- "data b;\n  infile datalines dsd;\n  input a $ b $;\n  datalines4;\n\"x;y\",z\n;;;;\nrun;\n"
  sc <- dlr_script(prog)
  at <- grep("sas_rt_infile_open(", sc, fixed = TRUE)
  expect_identical(trimws(sc[at + 1:2]), c("r\"(\"x;y\",z)\",", "5L,"))
})

test_that("sas_rt_infile_open() splits one string by its line numbers", {
  inf <- sas_rt_infile_open("a\n\nb\n", 4:7)
  expect_identical(inf$raw, c("a", "", "b", ""))
  expect_identical(inf$line_no, 4:7)
  expect_error(sas_rt_infile_open("a\nb", 1:3), class = "sasonr_error")
})

test_that("line numbers: a range when consecutive, else each one", {
  expect_identical(cg_line_range(4:6), quote(4:6))
  expect_identical(cg_line_range(c(4L, 6L)), quote(c(4L, 6L)))
  expect_identical(cg_line_range(5L), 5L)
  expect_identical(cg_line_range(integer()), quote(integer()))
})

test_that("records with control characters keep one string per record", {
  expect_false(cg_raw_ok(c("a\rb", "c")))
  expect_true(cg_raw_ok(c("a\tb", "c")))
  expect_identical(cg_datalines_val(c("a\rb", "c"), 1:2), quote(c("a\rb", "c")))
  expect_identical(cg_datalines_val(c("a", "c"), 1:2), "a\nc")
})
