# The compiled walks of the translator (src/tree_walk.cpp) and the name
# prefilters in front of R walks give the results of the R walks they replace.

test_that("list_field_values_cpp() finds the fields list_field_values() finds", {
  x <- sas_parse(
    "data a; set b;\n if x > 1 then do;\n  y = 2;\n end;\n else z = 'a';\nrun;"
  )$steps[[1]]
  r <- list_field_values(x, "line")
  r <- r[!vapply(r, is.null, NA)]
  cp <- list_field_values_cpp(x, "line")
  expect_identical(sort(unlist(cp)), sort(unlist(r)))
  expect_identical(log_max_line(x), 5L)
  # a pairlist inside: the R walk
  expect_null(list_field_values_cpp(list(a = pairlist(line = 3)), "line"))
  expect_identical(list_field_values_cpp(1, "line"), list())
  # the first of two elements of the same name, as [[ takes it
  expect_identical(list_field_values_cpp(list(line = 1, line = 2), "line"), list(1))
})

test_that("lang_strings_cpp() collects the strings of a call in order", {
  strings_r <- function(e) {
    if (is.character(e)) {
      return(e)
    }
    if (is.call(e) || is.pairlist(e)) {
      return(unlist(lapply(as.list(e), strings_r)))
    }
    character()
  }
  e <- quote(f("a", g(x, c("b", "c")), function(y = "d") "e", list(1)))
  # (without the argument names, which the set tests of drop_dead_inits()
  # do not read)
  expect_identical(lang_strings_cpp(e), unname(strings_r(e)))
  expect_identical(lang_strings_cpp("z"), "z")
  expect_identical(lang_strings_cpp(quote(x)), character())
})

test_that("tree_has_string_cpp() sees a string at any depth", {
  x <- list(a = list(node = "var"), b = list(list(node = "array_ref")))
  expect_true(tree_has_string_cpp(x, "array_ref"))
  expect_false(tree_has_string_cpp(x["a"], "array_ref"))
  expect_true(tree_has_string_cpp(list(pairlist(1)), "array_ref"))
})

test_that("the prefilters of mask_blocked() and sc_positional() agree with the walks", {
  calls <- list(
    quote(a + b),
    quote(sas_rt_lag(x) + 1),
    quote(f(g(sas_fn_ranuni(1)))),
    quote(lapply(x, sas_rt_lag)),
    quote(dplyr::n() + 1),
    quote(f(x, dplyr::row_number())),
    quote(g(`::`))
  )
  for (e in calls) {
    expect_identical(mask_blocked(e), mask_blocked_walk(e))
    expect_identical(sc_positional(e), sc_positional_walk(e))
  }
})

test_that("stmts_collect() equals stmt_collect() of each statement combined", {
  s <- sas_parse(
    "data a; x = 1; if x then do; y = 2; z = 3; end; else w = 4; v = 5; run;"
  )$steps[[1]]$stmts
  each <- unlist(lapply(s, stmt_assigns_all), use.names = FALSE)
  expect_identical(stmts_collect(s, stmt_assigns_all_own), each)
  expect_identical(stmts_collect(list(), stmt_assigns_own), character())
})
