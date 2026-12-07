# PROC SQL equality joins: the order of their rows without ORDER BY.
#
# An inner join of two tables on equality keys reads the larger table row by
# row and gives each of its rows with the matching rows of the smaller one.
# The size of a table is its number of observations times the width of the
# columns the query reads from it (a number by its stored length); with the same size
# the first table (FROM order, or the left side of JOIN) is read row by row.
# LEFT, RIGHT and FULL joins give their rows in the order of the key values
# (the keys in the order of the ON conditions).
#
# The order is known, and the joined rows are put in it, only in these forms
# (otherwise the join flags its order as not known: sql_query_ordered()):
# - both tables are WORK data sets read whole, or filtered by conditions of
#   one table (WHERE, or ON of an inner join), without sort information;
# - an inner join: the sizes of the two tables compare the same however the
#   query's expressions and conditions of one table count (a table filtered
#   by a condition of its own counts as any size up to its whole size), every
#   row of the larger table matches at most one row of the smaller one, and
#   the smaller one reads at most sql_eqjoin_build_max bytes;
# - an outer join: its keys are columns, and no two rows of the result have
#   equal keys.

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

# The order of the rows (`li`, `ri`: the matching pairs, in left-row order)
# of an inner equality join: list(known, o = the permutation, why).  The rule
# has a static part (sql_eqjoin_inner_static(), no data) and a data part (each
# row of the larger table matches at most one row), shared with the DuckDB
# path (sql_duck_join_rows()).
sql_eqjoin_inner_order <- function(l, r, li, ri, refs, conds, lctx, rctx) {
  st <- sql_eqjoin_inner_static(l, r, refs, conds, lctx, rctx)
  if (!st$known) {
    return(st)
  }
  pi <- if (st$probe == "l") li else ri
  if (anyDuplicated(pi) > 0L) {
    return(sql_eqjoin_unknown(sql_eqjoin_why_several))
  }
  list(known = TRUE, o = order(pi, method = "radix"))
}

sql_eqjoin_unknown <- function(why) list(known = FALSE, why = why)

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

# The order of the rows of a LEFT, RIGHT or FULL equality join (`li`, `ri`
# with the unmatched rows, NA on the other side): by the key values.  Static
# part sql_eqjoin_outer_static(); data part: no two rows with equal keys.
sql_eqjoin_outer_order <- function(l, r, li, ri, keys_l, keys_r, key_cols) {
  st <- sql_eqjoin_outer_static(l, r, key_cols)
  if (!st$known) {
    return(st)
  }
  n <- length(li)
  miss <- is.na(li)
  keys <- lapply(seq_along(keys_l), function(k) {
    v <- keys_l[[k]][li]
    v[miss] <- keys_r[[k]][ri[miss]]
    v
  })
  if (any(sql_key_dup(sql_key_cols(keys, n)))) {
    return(sql_eqjoin_unknown(sql_eqjoin_why_equal_keys))
  }
  kn <- paste0("k", seq_along(keys))
  df <- vctrs::new_data_frame(stats::setNames(keys, kn), n = n)
  list(known = TRUE, o = sas_order(df, kn))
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
