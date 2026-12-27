# The exports are explicit (roxygen @export, no export pattern): any change to
# the exported API must also change tests/testthat/_exports.txt.

test_that("the NAMESPACE exports are exactly the intended API", {
  f <- test_path("_exports.txt")
  x <- readLines(f)
  x <- x[nzchar(x) & !startsWith(x, "#")]
  kind <- sub(" .*$", "", x)
  name <- sub("^\\S+ ", "", x)
  expect_true(all(kind %in% c("public", "internal")))
  expect_false(anyDuplicated(name) > 0)
  exp <- getNamespaceExports("sasonr")
  expect_identical(sort(setdiff(exp, name)), character(), label = "exported but not listed")
  expect_identical(sort(setdiff(name, exp)), character(), label = "listed but not exported")
  # the binding of the active session is never exported
  expect_false("sas_rt_active" %in% exp)
  # every SAS function implementation is public; the helpers of translated
  # PROC SQL code (sas_rt_cvt_*, sas_rt_sql*) are internal
  fns <- grep("^sas_fn_", ls(asNamespace("sasonr")), value = TRUE)
  helpers <- paste0("sas_rt_", sasonr:::fn_layer_internal)
  expect_setequal(intersect(fns, name[kind == "public"]), fns)
  expect_true(all(helpers %in% name[kind == "internal"]))
})

test_that("every sas_* name emitted by cg_call() is exported", {
  files <- list.files(test_path("..", "..", "R"), pattern = "[.]R$", full.names = TRUE)
  lines <- unlist(lapply(files, readLines, warn = FALSE), use.names = FALSE)
  hits <- grep('cg_call\\("sas_', lines, value = TRUE)
  nm <- unique(sub('.*cg_call\\("([^"]+)".*', "\\1", hits))
  expect_identical(sort(setdiff(nm, getNamespaceExports("sasonr"))), character())
})

test_that("fn_call is the parallel name of sas_rt_fcall", {
  a <- fn_call("upcase", sas_fn_upcase, "ab", .at = c(1L, 1L))
  b <- sas_rt_fcall("upcase", sas_fn_upcase, "ab", .at = c(1L, 1L))
  expect_identical(a, b)
})
