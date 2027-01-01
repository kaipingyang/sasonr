s7_t_stmts <- function(code) {
  prog <- parse_program(code, resolved = TRUE)
  steps <- prog$steps[vapply(prog$steps, function(s) identical(s$type, "sql"), logical(1))]
  lapply(steps, `[[`, "stmt")
}

test_that("sql_session_tables returns an S7 tables value with named properties", {
  s <- sas_session(work = list(a = data.frame(x = 1:2, y = c("p", "q"))))
  withr::defer(sas_session_close(s))
  eng <- new.env(parent = emptyenv())
  eng$session <- s
  tables <- sql_session_tables(eng)
  expect_true(S7::S7_inherits(tables, sas_sql_tables))
  expect_named(
    S7::props(tables),
    c("lookup", "members", "views", "meta", "work_out", "sashelp")
  )
  expect_true(is.function(tables@lookup))
  expect_true(is.data.frame(tables@members))
  expect_true(
    "a" %in%
      names(tables@meta) ||
      "A" %in% names(tables@meta) ||
      length(tables@members$memname) == 1L
  )
  expect_identical(sql_tables_prop(tables, "views"), tables@views)
  expect_identical(tables@lookup("a"), s$work$a)
})

test_that("sas_sql_execute reads S7 tables sashelp and metadata properties", {
  df <- data.frame(x = c(1, 2))
  m <- sql_dict_members(list(t = df))
  tlookup <- function(name) {
    if (identical(name, "t") || identical(name, "work.t")) df else NULL
  }
  st_obj <- sas_sql_tables(
    lookup = tlookup,
    members = m,
    views = list(),
    meta = list(),
    work_out = new.env(parent = emptyenv()),
    sashelp = list(shx = data.frame(v = 42))
  )
  res <- sas_sql_execute(
    s7_t_stmts("proc sql; create table out1 as select * from sashelp.shx; quit;"),
    st_obj,
    settings = sas_settings()
  )
  expect_identical(as.numeric(res@tables$out1$v), 42)
  # a bare lookup function without the S7 properties is rejected loudly
  fl <- function(name) tlookup(name)
  expect_error(
    sas_sql_execute(
      s7_t_stmts("proc sql; create table out2 as select * from t; quit;"),
      fl,
      settings = sas_settings()
    ),
    "sas_sql_tables"
  )
})

test_that("sql_sashelp_tables_for uses an explicit stack with pre-order dedup", {
  inner <- list(from = list(list(libref = "sashelp", name = "ShB", line = 9L)))
  deep <- inner
  for (i in seq_len(3000L)) {
    deep <- list(child = deep)
  }
  root <- list(
    line = 3L,
    libref = "sashelp",
    name = "ShA",
    q = list(from = list(libref = "SASHELP", name = "ShB")),
    deep = deep
  )
  local_mocked_bindings(
    sashelp_files = function(nm) paste0(nm, ".sas7bdat"),
    sashelp_member = function(nm, line) data.frame(mem = nm, line = line),
    .package = "sasonr"
  )
  out <- sql_sashelp_tables_for(list(root))
  expect_identical(names(out), c("sha", "shb"))
  expect_identical(out[["sha"]]$mem, "sha")
})

test_that("sql_eval_lowered evaluates deep chains and conversions without codegen", {
  d <- data.frame(c1 = c(1, 2, NA, 5), c2 = c("2", "10", "bad", "4"), stringsAsFactors = FALSE)
  rel <- list(
    data = d,
    cols = list(
      list(id = "c1", name = "c1", type = "num", len = 8L, disp = "c1"),
      list(id = "c2", name = "c2", type = "char", len = 2L, disp = "c2")
    )
  )
  eng <- new.env(parent = emptyenv())
  eng$s <- new.env(parent = emptyenv())
  eng$s$work <- new.env(parent = emptyenv())
  eng$s$sql <- new.env(parent = emptyenv())
  eng$diag <- new.env(parent = emptyenv())
  ctx <- sql_ctx(eng, rel)
  low <- list(node = "var", name = "c1")
  for (i in seq_len(500L)) {
    low <- list(node = "binary", op = "+", lhs = low, rhs = list(node = "num", value = 1))
  }
  v <- sql_eval_lowered(low, ctx)
  expect_identical(v, c(501, 502, NA, 505))
  # EXIST() goes through sas_fn_exist and works on vectors
  w <- sql_eval_lowered(
    list(
      node = "call",
      name = "exist",
      args = list(list(node = "str", value = "WORK.NOSUCHMEMBER"))
    ),
    ctx
  )
  expect_identical(w, rep(0, 4))
  # MONOTONIC() pseudo-column returns the row number vector, even nested
  # inside another function call frame
  mlow <- list(
    node = "call",
    name = "sqlmonotonic",
    args = list(),
    line = 1L,
    construct = TRUE
  )
  expect_identical(sql_eval_lowered(mlow, ctx), as.numeric(1:4))
  expect_identical(sql_eval_lowered(mlow, ctx, rows = c(2L, 4L)), as.numeric(1:2))
  # nested inside another call (fn_call/eval wrapper frame) and subset rows
  mplus <- list(node = "binary", op = "+", lhs = mlow, rhs = list(node = "num", value = 10))
  expect_identical(sql_eval_lowered(mplus, ctx), c(11, 12, 13, 14))
})
