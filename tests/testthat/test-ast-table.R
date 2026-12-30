# The node table (spec 17): built once per DATA step from the list AST, and the
# read sets of expressions taken from it.

ast_tab_prog <- "
data b;
  set a;
  by g descending h;
  retain t 0;
  length s $ 20;
  array xs{3} x1-x3;
  if first.g then t = 0;
  t + v;
  s = catx('-', substr(name, 1, 3), put(v, 8.2));
  y = sum(of x1-x3, of xs{*}, 2) * -v ** 2;
  if v > 1 and not missing(w) then do;
    do i = 1 to 3 by 1;
      xs{i} = xs{i} + i;
    end;
  end;
  else if v in (1, 2, 3) then z = 'a' || 'b';
  else z = '';
  select (g);
    when (1, 2) k = 1;
    otherwise k = 2;
  end;
  do while (t < 10);
    t = t + 1;
  end;
  if last.g then output;
run;
"

# the table is built on request (no pass reads it yet)
ast_tab_step <- function(code) {
  withr::with_options(list(sasonr.ast_table = TRUE), sas_parse(code)$steps[[1L]])
}

test_that("the parser keeps the node table of every DATA step on request", {
  st <- ast_tab_step(ast_tab_prog)
  tb <- attr(st, "ast_table")
  expect_s3_class(tb, "sasonr_ast_table")
  # the roots are the statements themselves, the other rows their nodes
  expect_identical(tb$node[tb$parent == 0L], st$stmts)
  # without the wrapper rows, the parser's table is the field scan's table
  expect_identical(
    ast_table_finish(lapply(st$stmts, ast_stmt_rows, deep = FALSE)),
    ast_table_build(st$stmts)
  )
  expect_true(all(lengths(tb[names(tb)]) == length(tb$id)))
})

test_that("nodes nested in payloads have rows of their own", {
  code <- "
data b;
  set a(where = (v > 0));
  retain r1 r2 (1 2);
  y = sum(of x1-x3, 2);
  do i = 1 to 3 until (y > 9);
    y + 1;
  end;
  select (g);
    when (1, 2) k = 1;
    otherwise k = 2;
  end;
  put y= z 8.2;
run;
"
  st <- ast_tab_step(code)
  tb <- attr(st, "ast_table")
  kids <- function(i, s = NULL) {
    w <- which(tb$parent == i)
    if (is.null(s)) w else w[tb$slot[w] == s]
  }
  # SELECT: one `when` row per group, with its values and its statement
  w <- which(tb$kind == "when")
  expect_length(w, 1L)
  expect_identical(tb$num[kids(w, "values")], c(1, 2))
  expect_identical(tb$kind[kids(w, "body")], "assign")
  # DO UNTIL: the condition below a while_until row
  u <- which(tb$kind == "while_until")
  expect_identical(tb$kind[kids(u, "cond")], "compare")
  # OF items, PUT items, RETAIN groups, the WHERE= of a data set
  o <- which(tb$kind == "of")
  expect_identical(tb$kind[kids(o)], "of_item")
  pk <- tb$kind[kids(which(tb$kind == "put"))]
  expect_true(length(pk) >= 2L && all(pk == "item"))
  g <- which(tb$kind == "group")
  expect_identical(tb$num[kids(g, "init")], c(1, 2))
  d <- which(tb$kind == "dataset")
  expect_identical(tb$kind[kids(d, "where")], "compare")
  expect_false(any(tb$is_stmt[c(w, u, o, g, d)]))
  # every node of every statement is a row
  is_node <- function(x) is.list(x) && (is.character(x$stmt) || is.character(x$node))
  count <- function(x) {
    (if (is_node(x)) 1L else 0L) +
      (if (is.list(x)) sum(vapply(x, count, 0L)) else 0L)
  }
  wrappers <- c("when", "while_until", "arg", "item", "group", "dataset", "of_item")
  expect_identical(
    sum(tb$is_stmt | !tb$kind %in% wrappers),
    sum(vapply(st$stmts, count, 0L))
  )
})

test_that("rows are in pre-order with contiguous subtrees", {
  tb <- attr(ast_tab_step(ast_tab_prog), "ast_table")
  n <- length(tb$id)
  expect_true(all(tb$parent < tb$id))
  # the rows of a subtree are [i, i + size[i]): every row lies inside the
  # range of its parent
  p <- tb$parent
  inner <- p > 0L
  expect_true(all(tb$id[inner] < p[inner] + tb$size[p[inner]]))
  expect_identical(sum(tb$parent == 0L), attr(tb, "n_roots"))
  expect_identical(tb$size[tb$parent == 0L] |> sum(), n)
  expect_true(all(tb$depth[inner] == tb$depth[p[inner]] + 1L))
  expect_true(all(tb$root == cumsum(tb$parent == 0L)))
})

test_that("the table columns describe the nodes", {
  tb <- attr(ast_tab_step(ast_tab_prog), "ast_table")
  i <- which(tb$kind == "call" & tb$name == "catx")
  expect_length(i, 1L)
  kids <- which(tb$parent == i)
  expect_identical(tb$slot[kids], rep("args", 3L))
  expect_identical(tb$pos[kids], 1:3)
  expect_identical(tb$str[kids[1L]], "-")
  expect_true(all(tb$is_stmt[tb$parent == 0L]))
  expect_identical(tb$kind[tb$parent == 0L][1:3], c("set", "by", "retain"))
  expect_true(all(!is.na(tb$tok_first[tb$is_stmt])))
  expect_true(all(tb$tok_last >= tb$tok_first, na.rm = TRUE))
  expect_identical(tb$num[tb$parent %in% which(tb$name == "substr")], c(NA, 1, 3))
  # a DO body is a list slot of statements
  d <- which(tb$kind == "do" & tb$parent == 0L)
  expect_true(any(tb$slot[tb$parent %in% d] == "body"))
})

test_that("the table is built without recursion on deep expressions", {
  code <- paste0(
    "data b; x = ",
    paste(rep("1", 3000L), collapse = " + "),
    "; y = ",
    strrep("(", 2000L),
    "-1",
    strrep(")", 2000L),
    "; run;"
  )
  st <- ast_tab_step(code)
  tb <- attr(st, "ast_table")
  expect_gt(max(tb$depth), 2999L)
  expect_identical(tb$node[tb$parent == 0L], st$stmts)
})

test_that("an empty step has an empty table", {
  st <- ast_tab_step("data b; run;")
  tb <- attr(st, "ast_table")
  expect_length(tb$id, 0L)
  expect_identical(ast_table_build(list()), ast_table_empty())
})

test_that("every row's node is the node at its place in its parent", {
  tb <- attr(ast_tab_step(ast_tab_prog), "ast_table")
  inner <- which(tb$parent > 0L)
  got <- lapply(inner, function(i) {
    x <- tb$node[[tb$parent[i]]]
    x <- if (tb$kind[tb$parent[i]] == "dataset") x$options$where else x[[tb$slot[i]]]
    if (tb$pos[i] > 0L) x[[tb$pos[i]]] else x
  })
  expect_identical(got, tb$node[inner])
  expect_identical(
    tb$line[inner],
    vapply(
      tb$node[inner],
      function(x) {
        as.integer(x$line %||% x$span[["line"]] %||% NA_integer_)
      },
      1L
    )
  )
})

test_that("read sets from the table equal the list walk", {
  meta <- list(
    a = descriptor_from_df(data.frame(
      g = 1,
      h = 1,
      v = 1,
      w = 1,
      name = "a",
      x1 = 1,
      x2 = 1,
      x3 = 1
    ))
  )
  st <- sas_analyze(ast_tab_step(ast_tab_prog), meta)$stmts
  ex <- Filter(
    is.list,
    unlist(
      lapply(st, function(s) {
        stmt_collect(s, function(x) Filter(Negate(is.null), stmt_exprs(x)), ptype = list())
      }),
      recursive = FALSE
    )
  )
  # a method call (payload arguments) is read on the list
  ex <- c(
    ex,
    list(list(
      node = "method",
      obj = "h",
      name = "find",
      args = list(list(name = "key", value = list(node = "var", name = "k")))
    ))
  )
  arr <- function(n) paste0(".ta_", n)
  old <- lapply(ex, function(e) {
    out <- expr_reads(e)
    walk_expr(e, function(x) if (x$node == "array_ref") out <<- c(out, arr(x$name)))
    unique(out)
  })
  tb <- ast_table_build(ex)
  top <- which(tb$parent == 0L)
  expect_identical(ast_table_reads(tb, top, "array_ref", arr), old)
  expect_true(any(lengths(old) > 1L))
  expect_true("k" %in% old[[length(old)]])
  # an OF list of several variables
  expect_true(any(vapply(old, function(r) all(c("x1", "x2", "x3") %in% r), NA)))
  has_arr <- vapply(
    ex,
    function(e) {
      hit <- FALSE
      walk_expr(e, function(x) if (x$node == "array_ref") hit <<- TRUE)
      hit
    },
    NA
  )
  expect_identical(ast_table_reaches(tb, top, "array_ref"), has_arr)
  expect_true(any(has_arr))
})

test_that("building the table is linear in the statements", {
  skip_if_not_perf()
  stmts_of <- function(k) {
    body <- paste0("  x", seq_len(k), " = sum(a, b * ", seq_len(k), ") + 1;")
    ast_tab_step(paste(c("data b; set a;", body, "run;"), collapse = "\n"))$stmts
  }
  cost <- function(s) {
    system.time(
      for (i in 1:5) {
        ast_table_build(s)
      }
    )[["elapsed"]]
  }
  s1 <- stmts_of(200L)
  s2 <- stmts_of(800L)
  t1 <- cost(s1)
  t2 <- cost(s2)
  expect_lt(t2 / max(t1, 1e-3), 8)
  # the parser's rows: per statement, then one finish
  emit <- function(s) {
    system.time(
      for (i in 1:5) {
        ast_table_finish(lapply(s, ast_stmt_rows))
      }
    )[["elapsed"]]
  }
  expect_lt(emit(s2) / max(emit(s1), 1e-3), 8)
})
