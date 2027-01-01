# The value layer (R/values.R): SAS operators and value rules as public
# functions.  Unit tests of the SAS semantics and the checker of the function
# layer.

test_that("every public value function passes the checker of the function layer", {
  fns <- sasonr.functions:::fn_layer_values
  fs <- mget(fns, envir = asNamespace("sasonr.functions"))
  expect_identical(
    vapply(fs, function(f) as.character(body(f)[[2]][[3]][[2]][[2]][[1]]), ""),
    stats::setNames(rep("fn_layer_value_call", length(fns)), fns)
  )
  expect_identical(
    lapply(fs, formals),
    lapply(mget(fns, envir = sasonr.functions:::fn_layer_value_impl), formals)
  )
  # LAG and DIF are functions of the function layer without a registry entry
  lagdif <- mget(c("sas_fn_lag", "sas_fn_dif"), envir = asNamespace("sasonr.functions"))
  expect_identical(
    vapply(lagdif, function(f) as.character(body(f)[[3]][[1]]), ""),
    c(sas_fn_lag = "fn_layer_call", sas_fn_dif = "fn_layer_call")
  )
  withr::local_options(sasonr.strict = TRUE)
  expect_identical(sas_fn_lag(1:2 + 0), c(NA, 1))
})

test_that("a data error inside a step goes to its log, not to a warning of the call", {
  s <- sas_session()
  sas_run("data dm; input age; datalines;\n45\n70\n;\nrun;", session = s)
  old <- sasonr:::sas_rt_active()
  sasonr:::sas_rt_active(s)
  on.exit(sasonr:::sas_rt_active(old), add = TRUE)
  expect_no_warning(r <- sas_div(1, 0))
  expect_identical(r, NA_real_)
})

test_that("the run-time names of earlier versions are gone", {
  ns <- getNamespaceExports("sasonr")
  expect_false(any(c("sas_rt_eq", "sas_rt_true", "sas_rt_rtrim", "sas_rt_iter_run") %in% ns))
  expect_false("chr_rtrim" %in% ns)
})

test_that("translated code calls the public functions", {
  code <- sas_translate(
    "data b; set a; by g; c = (x = 1) and not (s =: 'AB') or x in (1, 2);
     d = s || 't'; m = x <> 2; f = first.g; l = lag(x); k = dif(x); run;",
    work = list(a = data.frame(g = 1, x = 1, s = "ABC"))
  )$steps[[1]]$code
  for (fn in c("sas_eq", "sas_and", "sas_not", "sas_or", "sas_in", "sas_concat", "sas_max_op")) {
    expect_match(code, paste0(fn, "("), fixed = TRUE, info = fn)
  }
  expect_match(code, "colon = TRUE", fixed = TRUE)
  expect_match(code, "sas_first(g)", fixed = TRUE)
  expect_match(code, "sas_fn_lag(x, 1L)", fixed = TRUE)
  expect_match(code, "sas_fn_dif(x, 1L)", fixed = TRUE)
  expect_no_match(
    code,
    "sas_rt_(eq|and|not|or|in|concat|max_op|first|lag_vec|cmp_trunc|true|char)\\("
  )
})
