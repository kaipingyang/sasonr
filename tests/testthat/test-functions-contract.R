# Contract tests for the calls the core makes into sasonr.functions (spec 23
# section 15): the function-layer names the code generator writes and the
# signatures of the calls it builds.

test_that("every generated function-layer name is exported and takes .at", {
  ns <- asNamespace("sasonr.functions")
  info <- get("fn_layer_info", envir = ns)
  names <- ls(info, all.names = TRUE)
  expect_gt(length(names), 100L)
  r_names <- get("fn_r_name", envir = ns)
  targets <- vapply(names, r_names, "")
  exports <- getNamespaceExports("sasonr.functions")
  expect_identical(setdiff(targets, exports), character())

  # Every exported function-layer name (the assignment form of SUBSTR is
  # generated too and is not a registry key) is a function that takes .at.
  fn_names <- union(targets, exports[grepl("^sas_fn_", exports)])
  fns <- mget(fn_names, envir = ns)
  expect_equal(which(!(vapply(fns, is.function, NA))), integer(), ignore_attr = TRUE)
  has_at <- vapply(
    fns[startsWith(fn_names, "sas_fn_")],
    function(f) ".at" %in% names(formals(f)),
    NA
  )
  expect_identical(names(has_at)[!has_at], character())
})

test_that("the generated calls keep the signatures they are built with", {
  signatures <- list(
    sas_fn_abs = c("x", ".at"),
    sas_fn_sum = c("...", ".at"),
    sas_fn_substr = c("x", "pos", "len", ".at", ".where"),
    `sas_fn_substr<-` = c("x", "pos", "len", ".at", "value"),
    sas_fn_lag = c("x", "n", "length", ".when", ".at"),
    sas_fn_dif = c("x", "n", ".when", ".at"),
    sas_fn_put = c("x", "fmt", "align", ".at"),
    sas_fn_input = c("s", "fmt", "qq", ".at"),
    sas_fn_yrdif = c("start", "end", "basis", ".whole", ".at"),
    sas_fn_index = c("x", "s", ".at"),
    sas_fn_trimn = c("x", ".at"),
    sas_fn_missing = c("x", ".at"),
    sas_fn_symget = c("name", "symtab", ".at"),
    sas_fn_exist = c("name", "type", "members", ".at"),
    sas_fn_prxparse = c("re", ".at", "session"),
    sas_cumsum = c("x", "init", ".by", ".when", ".at"),
    sas_retain = c("values", ".when", ".init"),
    sas_fmt = "text"
  )
  got <- lapply(
    mget(names(signatures), envir = asNamespace("sasonr.functions")),
    function(f) names(formals(f))
  )
  expect_identical(got, signatures)
  expect_identical(
    names(formals(getExportedValue("sasonr", "sas_rt_symget"))),
    c("name", "symtab", ".at")
  )
  expect_identical(
    names(formals(getExportedValue("sasonr", "sas_rt_exist"))),
    c("name", "type", "work", ".at")
  )
})

test_that("the generated call shapes reach the documented values", {
  expect_equal(sas_fn_abs(-2), 2)
  expect_identical(sas_fn_substr("abcdef", 2, 3, .at = c(1L, 30L)), "bcd")
  expect_equal(sas_fn_sum(1, 2, NA_real_), 3)
  expect_equal(sas_fn_lag(c(1, 2, 3), 1L), c(NA_real_, 1, 2))
  expect_equal(sas_cumsum(c(1, NA, 2)), c(1, 1, 3))
  expect_equal(
    sas_retain(list(c(3, -1, 5, -2)), .when = list(c(TRUE, FALSE, TRUE, FALSE))),
    c(3, 3, 5, 5)
  )
  expect_identical(
    sas_fmt("date9."),
    list(name = "date", w = 9L, d = NA_integer_, char = FALSE, text = "date9.")
  )
  expect_identical(sas_fn_put(0, sas_fmt("date9.")), "01JAN1960")
})
