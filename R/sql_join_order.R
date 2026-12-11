# PROC SQL joins of two tables: the order of their rows without ORDER BY
# (sql_eqjoin_sas_order(), sql_nested_order()).
#
# An inner join on equality keys is a hash join: the larger table (its
# number of observations times the width of the columns the query reads from
# it, a number by its stored length; with the same size the first table) is
# read row by row.  A LEFT JOIN is a merge join of both tables sorted by the
# keys.  A join without equality keys is a nested loop.
#
# The order is known only in these forms (otherwise the join flags its order
# as not known: sql_query_ordered()):
# - the tables are WORK data sets, read whole or filtered by conditions of
#   one table;
# - an inner join: the sizes of the two tables compare the same however the
#   query's expressions and conditions of one table count (a table filtered
#   by a condition of its own counts as any size up to its whole size), and
#   the smaller one reads at most sql_eqjoin_build_max bytes; tables with
#   sort information join as a merge join when both are sorted by the keys;
# - a LEFT JOIN: its keys are columns, the right table is read whole, and a
#   table that sorts rows of equal keys has a size for which their order is
#   known (sort_heap.R);
# - RIGHT and FULL equality joins: no two rows of the result have equal keys.

sql_eqjoin_build_max <- 160016

# The expressions of a query that name the columns its joins read: the SELECT
# items (`*` expanded), GROUP BY, HAVING and ORDER BY bound to the columns
# `cols` of its FROM items, and its WHERE conjuncts (`where`, bound).
sql_join_query_refs <- function(q, cols, where) {
  bind <- function(e) sql_bind_cols(e, cols, sql_new_errs(), "select")
  items <- tryCatch(
    sql_expand_items(q$items, list(cols = cols)),
    sasonr_syntax_error = function(e) NULL
  )
  exprs <- c(
    lapply(items, function(it) bind(it$expr)),
    lapply(q$group, bind),
    list(bind(q$having)),
    lapply(q$order, function(o) bind(o$expr))
  )
  list(
    exprs = Filter(Negate(is.null), exprs),
    where = sql_conjuncts(where),
    ok = !is.null(items)
  )
}

# How a query reads the columns of the two tables of a join (one pass over
# each expression): `bare` the ids of the columns read as they are; `part`
# the ids of the columns read inside an expression or condition of one table;
# `extra` by side the widths of those expressions (NA: a width not known);
# `filtered` the sides with a condition of their own; `ok` FALSE when an
# expression holds a subquery.
sql_join_reads <- function(exprs, conds, l, r, lctx, rctx) {
  ids <- new.env(hash = TRUE, parent = emptyenv())
  for (c in l$cols) {
    ids[[c$id]] <- "l"
  }
  for (c in r$cols) {
    ids[[c$id]] <- "r"
  }
  bare <- new.env(hash = TRUE, parent = emptyenv())
  part <- new.env(hash = TRUE, parent = emptyenv())
  extra <- c(l = 0, r = 0)
  filtered <- c(l = FALSE, r = FALSE)
  ok <- TRUE
  mark_part <- function(e) {
    sql_walk(e, function(x) {
      if (x$node == "col" && !is.null(x$id) && !is.null(ids[[x$id]])) {
        part[[x$id]] <- TRUE
      }
      TRUE
    })
  }
  # an operand read from one side: a column, or an expression of that side
  take <- function(x, s) {
    if (x$node == "col") {
      bare[[x$id]] <- TRUE
      return(invisible())
    }
    t <- tryCatch(
      sql_expr_type(x, if (s == "l") lctx else rctx),
      error = function(err) NULL
    )
    w <- if (is.null(t)) {
      NA_real_
    } else if (t$type == "char") {
      if (is.numeric(t$len)) as.double(t$len) else NA_real_
    } else {
      8
    }
    extra[[s]] <<- extra[[s]] + w
    mark_part(x)
  }
  # the sides an expression names; the operands of one side under a node of
  # both sides are taken
  walk <- function(e) {
    if (!is.list(e) || is.null(e$node)) {
      return(character())
    }
    if (e$node %in% c("subq", "exists", "in_subq", "quant")) {
      ok <<- FALSE
      return(character())
    }
    if (e$node == "col") {
      return(if (is.null(e$id)) character() else ids[[e$id]] %||% character())
    }
    kids <- sql_node_kids(e)
    ks <- lapply(kids, walk)
    s <- unique(unlist(ks))
    if (length(s) == 2L) {
      for (i in seq_along(kids)) {
        if (length(ks[[i]]) == 1L) take(kids[[i]], ks[[i]])
      }
    }
    s
  }
  for (e in exprs) {
    s <- walk(e)
    if (length(s) == 1L) take(e, s)
  }
  for (cnd in conds) {
    s <- walk(cnd)
    if (length(s) == 1L) {
      filtered[[s]] <- TRUE
      mark_part(cnd)
    }
  }
  list(
    bare = names(bare),
    part = names(part),
    extra = extra,
    filtered = filtered,
    ok = ok
  )
}

# The smallest and largest size (bytes) a table of a join can count with
# (sql_join_reads()); a numeric column counts with its stored length (4 or
# 8 bytes; NULL for other lengths, or when the width of one of its
# expressions is not known).
sql_join_side_size <- function(rel, side, rd) {
  id <- vapply(rel$cols, `[[`, "", "id")
  b <- id %in% rd$bare
  p <- id %in% rd$part
  w <- vapply(
    rel$cols,
    function(c) {
      if (c$type == "char") {
        as.double(c$len)
      } else {
        len <- as.integer(c$len %||% 8L)
        if (len %in% c(4L, 8L)) as.double(len) else NA_real_
      }
    },
    1
  )
  if (anyNA(w[b | p]) || is.na(rd$extra[[side]])) {
    return(NULL)
  }
  n <- as.double(rel$base$nobs)
  c(
    lo = if (rd$filtered[[side]]) 0 else n * sum(w[b]),
    hi = n * (sum(w[b | p]) + rd$extra[[side]])
  )
}

sql_eqjoin_unknown <- function(why) list(known = FALSE, why = why)

# The order of the rows (`li`, `ri`, NA on the side of an unmatched row) of
# a join of two tables without equality keys (a nested loop): list(known, o,
# why).
# - inner and cross joins: the table that reads fewer bytes (its rows times
#   the width of the columns the query reads from it) is the outer loop, the
#   first table when both read as many; each outer row with its matching
#   inner rows in their order;
# - LEFT and RIGHT joins: the other table than the one whose rows are all
#   kept is the outer loop, whatever its size; the rows without a match come
#   after the loop, in their order;
# - FULL joins: not known.
sql_nested_order <- function(l, r, li, ri, type, refs, conds, lctx, rctx) {
  unknown <- sql_eqjoin_unknown
  if (type == "left") {
    m <- which(!is.na(ri))
    u <- which(is.na(ri))
    return(list(
      known = TRUE,
      o = c(m[order(ri[m], li[m], method = "radix")], u[order(li[u], method = "radix")])
    ))
  }
  if (type == "right") {
    m <- which(!is.na(li))
    u <- which(is.na(li))
    return(list(
      known = TRUE,
      o = c(m[order(li[m], ri[m], method = "radix")], u[order(ri[u], method = "radix")])
    ))
  }
  if (type == "full") {
    return(unknown("a PROC SQL FULL JOIN without equality keys"))
  }
  why <- "a PROC SQL join without equality keys of tables whose sizes compare differently with their conditions or expressions of one table"
  # both loop orders give the same rows (e.g. one side keeps one row)
  o_l <- order(li, ri, method = "radix")
  if (identical(o_l, order(ri, li, method = "radix"))) {
    return(list(known = TRUE, o = o_l))
  }
  if (is.null(l$base) || is.null(r$base) || is.null(refs) || !isTRUE(refs$ok)) {
    return(unknown("a PROC SQL join without equality keys of a table that is not a WORK data set"))
  }
  # two WORK data sets read whole, with as many observations and the same
  # record length, joined without a condition: the left one is the outer loop
  if (
    length(conds) == 0L &&
      l$base$nobs == r$base$nobs &&
      identical(l$base$recl, r$base$recl) &&
      nrow(l$data) == l$base$nobs &&
      nrow(r$data) == r$base$nobs
  ) {
    return(list(known = TRUE, o = o_l))
  }
  rd <- sql_join_reads(refs$exprs, c(refs$where, conds), l, r, lctx, rctx)
  if (!rd$ok) {
    return(unknown("a PROC SQL join without equality keys in a query with subqueries"))
  }
  sl <- sql_join_side_size(l, "l", rd)
  sr <- sql_join_side_size(r, "r", rd)
  if (is.null(sl) || is.null(sr)) {
    return(unknown(why))
  }
  # a table the query reads no column from: its size for the rule is not
  # known
  if (sl[["hi"]] == 0 || sr[["hi"]] == 0) {
    return(unknown(
      "a PROC SQL join without equality keys of a table the query reads no column from"
    ))
  }
  outer_l <- if (sl[["hi"]] < sr[["lo"]]) {
    TRUE
  } else if (sr[["hi"]] < sl[["lo"]]) {
    FALSE
  } else if (sl[["lo"]] == sl[["hi"]] && sr[["lo"]] == sr[["hi"]] && sl[["lo"]] == sr[["lo"]]) {
    TRUE
  } else {
    return(unknown(why))
  }
  o <- if (outer_l) o_l else order(ri, li, method = "radix")
  list(known = TRUE, o = o)
}

sql_eqjoin_why_several <- "a PROC SQL equality join in which a row matches several rows of the smaller table"
sql_eqjoin_why_equal_keys <- "a PROC SQL outer join with rows of equal keys"

# The static part of the inner join rule: list(known = TRUE, probe = "l" or
# "r", the table read row by row), or list(known = FALSE, why).
sql_eqjoin_inner_static <- function(l, r, refs, conds, lctx, rctx) {
  unknown <- sql_eqjoin_unknown
  if (is.null(l$base) || is.null(r$base) || is.null(refs) || !isTRUE(refs$ok)) {
    return(unknown("a PROC SQL equality join of a table that is not a WORK data set read whole"))
  }
  if (sql_join_sorted(l) || sql_join_sorted(r)) {
    return(unknown("a PROC SQL equality join of a data set with sort information"))
  }
  rd <- sql_join_reads(refs$exprs, c(refs$where, conds), l, r, lctx, rctx)
  if (!rd$ok) {
    return(unknown("a PROC SQL equality join in a query with subqueries"))
  }
  if (
    (nrow(l$data) != l$base$nobs && !rd$filtered[["l"]]) ||
      (nrow(r$data) != r$base$nobs && !rd$filtered[["r"]])
  ) {
    return(unknown("a PROC SQL equality join of a table that is not a WORK data set read whole"))
  }
  sl <- sql_join_side_size(l, "l", rd)
  sr <- sql_join_side_size(r, "r", rd)
  if (is.null(sl) || is.null(sr)) {
    return(unknown(
      "a PROC SQL equality join with expressions of one table or numeric columns of a length other than 4 or 8"
    ))
  }
  probe <- if (sl[["lo"]] > sr[["hi"]]) {
    "l"
  } else if (sr[["lo"]] > sl[["hi"]]) {
    "r"
  } else if (sl[["lo"]] == sl[["hi"]] && sr[["lo"]] == sr[["hi"]] && sl[["lo"]] == sr[["lo"]]) {
    "l"
  } else {
    return(unknown(
      "a PROC SQL equality join of two tables whose sizes compare differently with their conditions or expressions of one table"
    ))
  }
  build <- if (probe == "l") sr[["hi"]] else sl[["hi"]]
  if (build > sql_eqjoin_build_max) {
    return(unknown("a PROC SQL equality join whose smaller table is large"))
  }
  list(known = TRUE, probe = probe)
}

# The static part of the outer join rule: list(known = TRUE), or
# list(known = FALSE, why).
sql_eqjoin_outer_static <- function(l, r, key_cols) {
  unknown <- sql_eqjoin_unknown
  if (
    is.null(l$base) || is.null(r$base) || nrow(l$data) != l$base$nobs || nrow(r$data) != r$base$nobs
  ) {
    return(unknown("a PROC SQL outer join of a table that is not a WORK data set read whole"))
  }
  if (!all(key_cols)) {
    return(unknown("a PROC SQL outer join on expressions"))
  }
  if (sql_join_sorted(l) || sql_join_sorted(r)) {
    return(unknown("a PROC SQL outer join of a data set with sort information"))
  }
  list(known = TRUE)
}

# Does a table of a join carry sort information (PROC SQL then merges it
# without sorting, in an order not implemented here)?
sql_join_sorted <- function(rel) {
  !is.null(rel$src$sortedby) || isTRUE(rel$base$sorted)
}
