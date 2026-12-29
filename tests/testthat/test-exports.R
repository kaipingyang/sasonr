# The exports are explicit (roxygen @export, no export pattern): any change to
# the core exported API must also change tests/testthat/_exports.txt.  The
# function layer's own exports live in sasonr.functions.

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
})

test_that("every SAS function implementation is public in sasonr.functions", {
  fn_exp <- getNamespaceExports("sasonr.functions")
  fns <- grep("^sas_fn_", ls(asNamespace("sasonr.functions")), value = TRUE)
  expect_gt(length(fns), 0L)
  expect_setequal(intersect(fns, fn_exp), fns)
  # the helpers of translated PROC SQL code live in one of the two packages
  helpers <- paste0("sas_rt_", sasonr.functions:::fn_layer_internal)
  expect_true(all(helpers %in% c(getNamespaceExports("sasonr"), fn_exp)))
})

test_that("every sas_* name emitted by cg_call() is exported", {
  files <- list.files(test_path("..", "..", "R"), pattern = "[.]R$", full.names = TRUE)
  lines <- unlist(lapply(files, readLines, warn = FALSE), use.names = FALSE)
  hits <- grep('cg_call\\("sas_', lines, value = TRUE)
  nm <- unique(sub('.*cg_call\\("([^"]+)".*', "\\1", hits))
  exports <- c(getNamespaceExports("sasonr"), getNamespaceExports("sasonr.functions"))
  expect_identical(sort(setdiff(nm, exports)), character())
})

test_that("fn_call() is the exported function-layer entry", {
  expect_identical(sasonr.functions::fn_call("upcase", sas_fn_upcase, "ab", .at = c(1L, 1L)), "AB")
})
