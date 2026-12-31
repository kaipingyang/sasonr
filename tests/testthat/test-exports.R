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

# DATA step and global statement keywords (SAS 9.4 DATA Step Statements:
# Reference; SAS Global Statements: Reference).  An exported sas_<word>() on
# this list must be that statement's implementation, except for the named
# exceptions below.  sas_run() is a non-statement API (run a program); the
# value helpers sas_array(), sas_retain() and sas_select() are named after SAS
# statements but are not statements.  They are named exceptions so any new
# collision fails.
reserved_statement_keywords <- c(
  "abort",
  "array",
  "attrib",
  "by",
  "call",
  "cards",
  "cards4",
  "catname",
  "checkpoint",
  "comment",
  "continue",
  "data",
  "datalines",
  "datalines4",
  "delete",
  "describe",
  "display",
  "dm",
  "do",
  "drop",
  "end",
  "endsas",
  "error",
  "execute",
  "file",
  "filename",
  "footnote",
  "format",
  "goto",
  "if",
  "include",
  "infile",
  "informat",
  "input",
  "keep",
  "label",
  "leave",
  "length",
  "libname",
  "link",
  "list",
  "lock",
  "lockdown",
  "lostcard",
  "merge",
  "missing",
  "modify",
  "null",
  "options",
  "output",
  "page",
  "put",
  "putlog",
  "redirect",
  "remove",
  "rename",
  "replace",
  "resetline",
  "retain",
  "return",
  "run",
  "sasfile",
  "select",
  "set",
  "skip",
  "stop",
  "sum",
  "sysecho",
  "title",
  "update",
  "where",
  "window",
  "x"
)

statement_implementations <- c(
  footnote = "sas_footnote",
  libname = "sas_libname",
  options = "sas_options",
  title = "sas_title"
)

reserved_exports_not_statements <- c("sas_run", "sas_array", "sas_retain", "sas_select")

test_that("a reserved statement keyword is used only by its statement implementation", {
  exports <- unique(c(
    getNamespaceExports("sasonr"),
    getNamespaceExports("sasonr.functions")
  ))
  candidates <- exports[grepl("^sas_[a-z0-9]+$", exports)]
  words <- sub("^sas_", "", candidates)
  hits <- candidates[words %in% reserved_statement_keywords]
  expect_gt(length(hits), 0L)
  allowed <- c(
    unname(statement_implementations),
    reserved_exports_not_statements
  )
  expect_identical(
    sort(setdiff(hits, allowed)),
    character(),
    label = "reserved keyword used by a non-statement export"
  )
  expect_true(all(names(statement_implementations) %in% words))
  expect_true(all(statement_implementations %in% exports))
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
