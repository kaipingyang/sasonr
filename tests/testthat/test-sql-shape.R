# The output shape of a SELECT query (R/sql_shape.R) and the DuckDB finishing
# of sql_select() that consumes it

shape_cols <- function() {
  list(
    list(
      id = ".s1",
      name = "x",
      disp = "X",
      quals = "a",
      tname = "a",
      type = "num",
      len = 8L,
      format = "8.2",
      label = "the x"
    ),
    list(id = ".s2", name = "c", disp = "c", quals = "a", tname = "a", type = "char", len = 5L),
    list(id = ".s3", name = "k", disp = "k", quals = "a", tname = "a", type = "num", len = 8L)
  )
}

shape_of <- function(sql, ...) {
  q <- sas_parse(paste0("proc sql; ", sql, "; quit;"))$steps[[2]]$stmt$query
  sql_select_shape(q, shape_cols(), ...)
}

test_that("sql_select_shape() gives the output columns of each kind of item", {
  s <- shape_of(paste(
    "select x, a.c as cc, x + 1 as v, case when x > 1 then 'ab' else 'abcd' end as w,",
    "cats(c, 'z') as t, compress('a b') as f, tranwrd(c, 'a', 'b') as m,",
    "tranwrd('ab', 'a', 'b') as m2, upcase(c) as u length = 3 format = $3. label = 'U',",
    "k from a"
  ))
  expect_s3_class(s, "sasonr_sql_shape")
  cols <- s$cols
  expect_length(cols, 10L)
  # a column: its source column's name, type, length, format and label
  expect_identical(
    cols[[1]][c("name", "disp", "type", "len", "src_id")],
    list(name = "x", disp = "X", type = "num", len = 8L, src_id = ".s1")
  )
  expect_identical(cols[[1]]$format, "8.2")
  expect_identical(cols[[1]]$label, "the x")
  # an alias of a column
  expect_identical(
    cols[[2]][c("name", "type", "len", "src_id")],
    list(name = "cc", type = "char", len = 5L, src_id = ".s2")
  )
  # computed: numeric, CASE of strings (the longest branch)
  expect_identical(
    cols[[3]][c("name", "type", "len", "len_rule")],
    list(name = "v", type = "num", len = 8L, len_rule = "fixed")
  )
  expect_identical(
    cols[[4]][c("type", "len", "len_rule")],
    list(type = "char", len = 4L, len_rule = "fixed")
  )
  # the CAT family keeps 200; constant arguments: the value's length; a
  # function of DATA step length 200 over columns: the longest value
  expect_identical(cols[[5]][c("len", "len_rule")], list(len = 200L, len_rule = "fixed"))
  expect_identical(cols[[6]]$len_rule, "first")
  expect_identical(cols[[7]]$len_rule, "max")
  expect_identical(cols[[8]][c("len", "len_rule")], list(len = 200L, len_rule = "fixed"))
  # LENGTH=, FORMAT=, LABEL= of the item
  expect_identical(
    cols[[9]][c("len", "label", "len_rule")],
    list(len = 3L, label = "U", len_rule = "fixed")
  )
  expect_false(is.null(cols[[9]]$format))
  expect_identical(cols[[10]]$src_id, ".s3")
  expect_false(s$grouped)
})

test_that("sql_select_shape() resolves GROUP BY, summary functions and remerging", {
  s <- shape_of("select k, count(*) as n, max(c) as mc from a group by 1")
  expect_true(s$grouped)
  expect_false(s$remerge)
  expect_identical(attr(s$group[[1]], "item"), 1L)
  expect_identical(s$cols[[2]][c("type", "len")], list(type = "num", len = 8L))
  # MAX() of a character column keeps its type and length
  expect_identical(s$cols[[3]][c("type", "len")], list(type = "char", len = 5L))
  s <- shape_of("select k, x, sum(x) as t from a group by k")
  expect_true(s$remerge)
  s <- shape_of("select k, count(*) as n from a group by k having x > 1")
  expect_true(s$remerge)
  # GROUP BY of a column whose name is also an alias: the column
  s <- shape_of("select x as k, count(*) as n from a group by k")
  expect_null(attr(s$group[[1]], "item"))
  expect_true(s$remerge)
  # GROUP BY without a summary function acts as ORDER BY
  s <- shape_of("select k, x from a group by k order by x")
  expect_false(s$grouped)
  expect_true(s$group_order)
  expect_length(s$order, 2L)
  expect_error(shape_of("select k from a order by max(x)"), "restricted to the SELECT and HAVING")
})

test_that("sql_select_shape() reads no rows and leaves data-dependent types to the projection", {
  local_mocked_bindings(
    sql_eval = function(...) stop("sql_select_shape() evaluated an expression"),
    sql_lower_subquery = function(...) stop("sql_select_shape() ran a subquery")
  )
  s <- shape_of("select x, (select max(k) from b) as m, x * 2 as v from a")
  expect_null(s$cols[[2]]$type)
  expect_identical(s$cols[[2]]$len_rule, "type")
  expect_identical(s$cols[[3]]$type, "num")
  # a correlated query: every computed item is typed in the projection
  s <- shape_of("select x, x * 2 as v from a", correlated = TRUE)
  expect_identical(s$cols[[1]]$type, "num")
  expect_null(s$cols[[2]]$type)
  # a reference that does not resolve: the projection reports it in its turn
  s <- shape_of("select x, nosuch + 1 as v from a")
  expect_null(s$cols[[2]]$type)
})

test_that("sql_select_shape() is linear in the number of items", {
  time_of <- function(n) {
    sql <- paste0(
      "select ",
      paste0("x + ", seq_len(n), " as v", seq_len(n), collapse = ", "),
      " from a"
    )
    q <- sas_parse(paste0("proc sql; ", sql, "; quit;"))$steps[[2]]$stmt$query
    cols <- shape_cols()
    sql_select_shape(q, cols)
    min(vapply(1:3, function(i) system.time(sql_select_shape(q, cols))[["elapsed"]], 1))
  }
  t50 <- time_of(50L)
  t200 <- time_of(200L)
  expect_lt(t200, max(16 * t50, 0.05) / 2)
})

test_that("sql_select_shape() is linear in the number of columns", {
  time_of <- function(n) {
    cols <- lapply(seq_len(n), function(i) {
      list(
        id = paste0(".s", i),
        name = paste0("v", i),
        disp = paste0("v", i),
        quals = "t",
        tname = "t",
        type = "num",
        len = 8L
      )
    })
    q <- sas_parse("proc sql; select * from t where v1 > 1; quit;")$steps[[2]]$stmt$query
    sql_select_shape(q, cols)
    min(vapply(1:3, function(i) system.time(sql_select_shape(q, cols))[["elapsed"]], 1))
  }
  t200 <- time_of(200L)
  t800 <- time_of(800L)
  # (4 times the columns: 4 times the time when linear, 16 when quadratic)
  expect_lt(t800, max(10 * t200, 0.05))
})

shape_work <- function() {
  list(
    a = tibble::tibble(
      k = c(1, 2, 1, 3, 2, 1),
      x = c(5, -1, 2, 7, 0, 3),
      c = c("p", "q", "p", "r", "s", "q")
    ),
    b = tibble::tibble(k = c(1, 2, 4), y = c(10, 20, 40), d = c("u", "v", "w")),
    e = tibble::tibble(k = c(1, 3), z = c(100, 300)),
    u = tibble::tibble(k = c(1, 2, 3, 5), x = c(5, -1, 2, 7))
  )
}

test_that("statements routed to DuckDB finish without the R relational code", {
  calls <- new.env()
  counted <- c(
    "sql_select_group_r",
    "sql_select_distinct_r",
    "sql_select_sort_r",
    "sql_duck_aggregate",
    "sql_join_filter",
    "sql_duck_pairs",
    "sql_eqjoin_inner_order",
    "sql_eqjoin_outer_order",
    "sql_push_down",
    "sql_where_in_turn"
  )
  ns <- asNamespace("sasonr")
  wrap <- function(nm) {
    f <- get(nm, envir = ns)
    force(f)
    function(...) {
      calls[[nm]] <- (calls[[nm]] %||% 0L) + 1L
      f(...)
    }
  }
  route <- get("sql_duck_route", envir = ns)
  kinds <- character()
  local_mocked_bindings(
    sql_select_group_r = wrap("sql_select_group_r"),
    sql_select_distinct_r = wrap("sql_select_distinct_r"),
    sql_select_sort_r = wrap("sql_select_sort_r"),
    sql_duck_aggregate = wrap("sql_duck_aggregate"),
    sql_join_filter = wrap("sql_join_filter"),
    sql_duck_pairs = wrap("sql_duck_pairs"),
    sql_eqjoin_inner_order = wrap("sql_eqjoin_inner_order"),
    sql_eqjoin_outer_order = wrap("sql_eqjoin_outer_order"),
    sql_push_down = wrap("sql_push_down"),
    sql_where_in_turn = wrap("sql_where_in_turn"),
    sql_duck_route = function(eng, st) {
      p <- route(eng, st)
      kinds <<- c(kinds, if (is.null(p)) "R" else p$kind)
      p
    }
  )
  progs <- c(
    "create table o as select x, c, x * 2 as v from a where x > 0",
    "create table o as select k, upcase(c) as u from a",
    "create table o as select distinct k, c from a",
    "create table o as select distinct k, c from a order by k",
    "create table o as select k, x from a(where=(x > 0) firstobs=2)",
    "create table o as select k, count(*) as n, min(c) as mc from a where x > 0 group by k",
    "create table o as select count(distinct c) as n from a",
    "create table o as select u.x, b.y from u, b where u.k = b.k",
    "create table o as select u.x, b.d from u left join b on u.k = b.k",
    "create table o as select u.x, b.d from u left join b on u.k = b.k where u.x > 0",
    # (a chain of three tables has no known row order: its rows are counted)
    "select u.x, b.d, e.z from u left join b on u.k = b.k left join e on u.k = e.k"
  )
  for (p in progs) {
    kinds <- character()
    rm(list = ls(calls), envir = calls)
    r <- withr::with_options(
      list(sasonr.sql_duck = TRUE, sasonr.strict = FALSE),
      suppressWarnings(sas_run(paste0("proc sql noprint; ", p, "; quit;"), work = shape_work()))
    )
    expect_false(identical(kinds, "R"), label = p)
    expect_identical(as.list(calls), list(), label = p)
    expect_true(startsWith(p, "select") || is.data.frame(r$work$o), label = p)
  }
  # the R path, for comparison, does use it
  rm(list = ls(calls), envir = calls)
  withr::with_options(
    list(sasonr.sql_duck = FALSE),
    sas_run("proc sql; create table o as select distinct k, c from a; quit;", work = shape_work())
  )
  expect_identical(calls$sql_select_distinct_r, 1L)
})

test_that("a GROUP BY column named like an alias groups by the column on both paths", {
  w <- list(
    t = tibble::tibble(a = c(1, 1, 2, 2, 3), b = c(5, 6, 5, 6, 7), c = c("x", "y", "x", "y", "z"))
  )
  progs <- c(
    "create table o as select b as a, count(*) as n from t where b > 0 group by a",
    "create table o as select b as a, count(distinct c) as n from t group by a",
    "create table o as select c as a, count(*) as n from t(where=(b > 0)) group by a"
  )
  for (p in progs) {
    code <- paste0("proc sql; ", p, "; quit;")
    run <- function(duck) {
      withr::with_options(list(sasonr.sql_duck = duck, sasonr.strict = FALSE), {
        r <- suppressWarnings(sas_run(code, work = w))
        r$translation <- NULL
        r
      })
    }
    r0 <- run(FALSE)
    r1 <- run(TRUE)
    expect_identical(serialize(r1, NULL), serialize(r0, NULL), label = p)
    # the query remerges: one row per input row
    expect_identical(nrow(r1$work$o), 5L)
  }
})

test_that("deferred PROC SQL shapes fail loud in every mode", {
  expect_setequal(names(sql_deferred_shapes), c("join_order", "remerge_order", "monotonic"))
  w <- list(a = tibble::tibble(k = c(1, 1, 1, 2), x = c(3, 1, 2, 5)))
  code <- "proc sql; create table o as select k, x, sum(x) as s from a group by k; quit;"
  for (strict in c(TRUE, FALSE)) {
    withr::with_options(list(sasonr.strict = strict, sasonr.step_notes = FALSE), {
      expect_error(
        suppressWarnings(sas_run(code, work = w)),
        "remerged PROC SQL query with a group of three rows or more",
        class = "sasonr_unsupported"
      )
    })
  }
  # with ORDER BY the order is that of the keys
  r <- suppressWarnings(sas_run(
    "proc sql; create table o as select k, x, sum(x) as s from a group by k order by k, x; quit;",
    work = w
  ))
  expect_identical(r$work$o$x, c(1, 2, 3, 5))
})
