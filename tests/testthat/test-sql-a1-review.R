sql_rv_ctx <- function() {
  d <- data.frame(a = c(1, 2, NA), b = c("ab", "x", "abcd"), stringsAsFactors = FALSE)
  rel <- list(
    data = d,
    cols = list(
      list(id = "a", name = "a", type = "num", len = 8L, disp = "a"),
      list(id = "b", name = "b", type = "char", len = 4L, disp = "b")
    )
  )
  eng <- new.env(parent = emptyenv())
  eng$s <- new.env(parent = emptyenv())
  eng$s$work <- new.env(parent = emptyenv())
  eng$s$sql <- new.env(parent = emptyenv())
  sql_ctx(eng, rel)
}

sql_rv_lower <- function(ex, ctx) {
  prog <- parse_program(paste0("proc sql; select ", ex, " from t; quit;"), resolved = TRUE)
  idx <- which(vapply(prog$steps, function(st) !is.null(st$stmt$query), logical(1)))[1]
  sql_lower(prog$steps[[idx]]$stmt$query$items[[1]]$expr, ctx)
}

test_that("A1 review: PUT/INPUT keep format, width and strict registry checks", {
  ctx <- sql_rv_ctx()
  low_unknown <- sql_rv_lower("put(a, nosuchfmt99.)", ctx)
  expect_error(sql_lower_type(low_unknown, ctx), "ERROR 48-59", class = "sasonr_syntax_error")
  expect_error(
    sql_lower_type(low_unknown, ctx, validate = TRUE),
    "ERROR 48-59",
    class = "sasonr_syntax_error"
  )
  low_width <- sql_rv_lower("put(a, pvalue3.)", ctx)
  expect_error(sql_lower_type(low_width, ctx), "ERROR 156-185", class = "sasonr_syntax_error")
  low_infmt <- sql_rv_lower("input(b, nosuchinfmt99.)", ctx)
  expect_error(sql_lower_type(low_infmt, ctx), "ERROR 48-59", class = "sasonr_syntax_error")

  reg <- sas_feature_registry("formats")
  low_gate <- NULL
  for (nm in reg$name) {
    cand_low <- tryCatch(sql_rv_lower(paste0("put(a, ", nm, "8.)"), ctx), error = function(e) NULL)
    if (is.null(cand_low)) {
      next
    }
    is_strict <- tryCatch(
      {
        sql_lower_type(cand_low, ctx)
        FALSE
      },
      sasonr_strict_error = function(e) TRUE,
      sasonr_error = function(e) FALSE
    )
    if (is_strict) {
      low_gate <- cand_low
      break
    }
  }
  expect_false(is.null(low_gate))
  expect_error(sql_lower_type(low_gate, ctx), class = "sasonr_strict_error")
  expect_error(sql_lower_type(low_gate, ctx, validate = TRUE), class = "sasonr_strict_error")
})

test_that("A1 review: LENGTHM of max-buffer arguments is 32767 and others fail loud", {
  withr::local_options(sasonr.strict = FALSE)
  ctx <- sql_rv_ctx()
  low_max <- sql_rv_lower("lengthm(cats(b, 'x'))", ctx)
  v <- suppressWarnings(sql_eval_lowered(low_max, ctx))
  expect_identical(v, rep(32767, 3L))
  low_unk <- sql_rv_lower("lengthm(substr(b, 1, 2))", ctx)
  expect_error(
    suppressWarnings(sql_eval_lowered(low_unk, ctx)),
    "LENGTHM of a function result",
    class = "sasonr_unsupported"
  )
})

test_that("A1 review: PUT default width of character expressions uses buffer kind", {
  ctx <- sql_rv_ctx()
  low_max <- sql_rv_lower("put(cats(b, 'x'), $char.)", ctx)
  ty <- sql_lower_type(low_max, ctx)
  expect_identical(ty$type, "char")
  expect_equal(ty$len, 32767L)
  low_unk <- sql_rv_lower("put(trim(cats(b, 'x')), $char.)", ctx)
  expect_error(
    sql_lower_type(low_unk, ctx),
    "PUT with the default width",
    class = "sasonr_unsupported"
  )
})

test_that("A1 review: PUT $ format rewrite happens once at lowering and is used by type and eval", {
  orig_uf <- user_fmt
  mock_uf <- function(name, char = FALSE, ...) {
    nm <- sub("[.]$", "", tolower(name))
    if (identical(nm, "myfmt") && isTRUE(char)) {
      list(name = "myfmt", char = TRUE, default_w = 8L)
    } else {
      orig_uf(name, char, ...)
    }
  }
  local_mocked_bindings(user_fmt = mock_uf, .package = "sasonr")
  local_mocked_bindings(user_fmt = mock_uf, .package = "sasonr.functions")
  ctx <- sql_rv_ctx()
  low <- sql_rv_lower("put(b, myfmt.)", ctx)
  expect_true(low$fmt$char)
  expect_true(startsWith(low$fmt$text, "$"))
  ty <- sql_lower_type(low, ctx)
  expect_identical(ty$type, "char")
  seen_fmt <- new.env(parent = emptyenv())
  mock_put <- function(x, fmt, ...) {
    seen_fmt$value <- fmt
    paste0("formatted:", fmt)
  }
  local_mocked_bindings(sas_fn_put = mock_put, .package = "sasonr")
  local_mocked_bindings(sas_fn_put = mock_put, .package = "sasonr.functions")
  v <- sql_eval_lowered(low, ctx)
  expect_identical(seen_fmt$value, low$fmt$text)
  expect_true(startsWith(seen_fmt$value, "$"))
})

test_that("A1 review: FLOOR/INT/CEIL of YRDIF(..., 'AGE') pass .whole = TRUE", {
  ctx <- sql_rv_ctx()
  for (fn in c("floor", "int", "ceil")) {
    low <- sql_rv_lower(paste0(fn, "(yrdif('01JAN2020'd, '01JUN2020'd, 'AGE'))"), ctx)
    v <- sql_eval_lowered(low, ctx)
    expect_true(is.numeric(v))
    expect_identical(v, rep(switch(fn, floor = 0, int = 0, ceil = 1), 3L))
  }
})

test_that("A1 review: type inference uses an explicit stack on deep concat chains", {
  ctx <- sql_rv_ctx()
  low <- list(node = "str", value = "x")
  for (i in seq_len(2500L)) {
    low <- list(node = "binary", op = "||", lhs = low, rhs = list(node = "str", value = "y"))
  }
  ty <- sql_lower_type(low, ctx)
  expect_identical(ty$type, "char")
  expect_equal(ty$len, 2501)
})

test_that("A1 review: conversion/arithmetic places are non-NA and SYMGET fails loud", {
  expect_identical(sql_at_of(list(line = NULL, col = NULL)), c(1L, 1L))
  ctx <- sql_rv_ctx()
  # numeric conversion of character column with non-numeric value runs NOTE path without place abort
  withr::local_options(sasonr.strict = FALSE)
  low_max <- sql_rv_lower("max(b, 1)", ctx)
  v <- suppressWarnings(sql_eval_lowered(
    low_max,
    ctx,
    acc = local({
      e <- new.env()
      e$notes <- character()
      e$math <- 0
      e
    })
  ))
  expect_true(is.numeric(v))
  low_sym <- sql_rv_lower("symget('sysdate9')", ctx)
  expect_error(suppressWarnings(sql_eval_lowered(low_sym, ctx)), class = "sasonr_unsupported")
})

test_that("A1 review: sas_sql_tables validates typed properties", {
  base <- list(
    lookup = function(name) NULL,
    members = data.frame(libname = character()),
    views = list(),
    meta = list(),
    work_out = new.env(parent = emptyenv()),
    sashelp = list()
  )
  expect_true(S7::S7_inherits(do.call(sas_sql_tables, base), sas_sql_tables))
  bad <- list(
    list(lookup = 1),
    list(members = 1L),
    list(views = 1L),
    list(meta = "x"),
    list(work_out = list()),
    list(sashelp = 5)
  )
  for (patch in bad) {
    args <- utils::modifyList(base, patch)
    expect_error(do.call(sas_sql_tables, args))
  }
})

test_that("A1 review: proc_sql tables input is S7 and construct_fns checked", {
  obj <- sql_form_work(list(t = data.frame(x = 1:2)))
  expect_true(S7::S7_inherits(obj, sas_sql_tables))
  res <- sas_sql_execute(
    list(parse_program("proc sql; select * from t; quit;", resolved = TRUE)$steps[[2]]$stmt),
    obj,
    settings = sas_settings()
  )
  expect_true(is.list(res@tables))
  # a bare function carrying legacy attributes is no longer an accepted input to sql_dict_members
  fl <- function(name) NULL
  attr(fl, "members") <- data.frame()
  expect_error(sql_dict_members(fl))
  # construct_fns check runs for non-construct calls before lookup
  ctx <- sql_rv_ctx()
  cname <- construct_fns[[1L]]
  low_c <- list(node = "call", name = cname, args = list(), construct = FALSE)
  expect_error(sql_lower_type(low_c, ctx), "could not be located", class = "sasonr_syntax_error")
})

test_that("A1 review: dead sqlmonotonic helper and sql_type_of alias are gone", {
  expect_false("sas_rt_sqlmonotonic" %in% getNamespaceExports("sasonr"))
  expect_false(exists("sql_type_of", envir = asNamespace("sasonr"), inherits = FALSE))
})

test_that("A1 fix check: character CASE keeps sql_type in validate mode on INSERT VALUES", {
  stmts_of <- function(code) {
    prog <- parse_program(code, resolved = TRUE)
    st <- prog$steps[vapply(prog$steps, function(s) identical(s$type, "sql"), logical(1))]
    lapply(st, `[[`, "stmt")
  }
  run_ins <- function(val_expr) {
    code <- paste0(
      "proc sql; create table t (c char(20)); insert into t values (",
      val_expr,
      "); quit;"
    )
    sas_sql_execute(
      stmts_of(code),
      list(seed = data.frame(x = 1)),
      settings = sas_settings()
    )
  }
  ins_concat <- run_ins("case when 1 = 1 then 'A' else 'B' end || 'x'")
  expect_identical(ins_concat@status, "ok")
  expect_identical(trimws(ins_concat@tables$t$c[[1]]), "Ax")

  ins_eq <- run_ins("case when (case when 1 = 1 then 'A' else 'B' end) = 'A' then 'Y' else 'N' end")
  expect_identical(ins_eq@status, "ok")
  expect_identical(trimws(ins_eq@tables$t$c[[1]]), "Y")

  ins_put <- run_ins("put(case when 1 = 1 then 'A' else 'B' end, $5.)")
  expect_identical(ins_put@status, "ok")
  expect_identical(trimws(ins_put@tables$t$c[[1]]), "A")

  # direct type check with validate = TRUE honours sql_type while checking children
  ctx <- sql_rv_ctx()
  clow <- sql_rv_lower("case when a > 1 then b else 'zz' end", ctx)
  ty_v <- sql_lower_type(clow, ctx, validate = TRUE)
  expect_identical(ty_v$type, "char")
  expect_equal(ty_v$len, clow$sql_type$len)
})

test_that("A1 fix check: work_out kept columns travel in result field not dataframe attribute", {
  prog <- parse_program(
    "proc sql; create table t as select x from a; quit;",
    resolved = TRUE
  )
  st <- lapply(
    prog$steps[vapply(prog$steps, function(s) identical(s$type, "sql"), logical(1))],
    `[[`,
    "stmt"
  )
  res <- sas_sql_execute(st, list(a = data.frame(x = c(1, 2))), settings = sas_settings())
  expect_true(is.list(res@work_out))
  nm <- names(res@tables)[[1]]
  expect_null(attr(res@tables[[nm]], "sql.work_out", exact = TRUE))
})
