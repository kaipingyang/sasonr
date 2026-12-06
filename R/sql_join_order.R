# PROC SQL equality joins: the order of their rows without ORDER BY.
#
# An inner join of two tables on equality keys reads the larger table row by
# row and gives each of its rows with the matching rows of the smaller one.
# The size of a table is its number of observations times the width of the
# columns the query reads from it (8 bytes for a number); with the same size
# the first table (FROM order, or the left side of JOIN) is read row by row.
# LEFT, RIGHT and FULL joins give their rows in the order of the key values
# (the keys in the order of the ON conditions).
#
# The order is known, and the joined rows are put in it, only in these forms
# (otherwise the join flags its order as not known: sql_query_ordered()):
# - both tables are WORK data sets read whole, or filtered by conditions of
#   one table (WHERE, or ON of an inner join);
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

# The sides ("l", "r") whose columns an expression names (`ids`: an
# environment from column id to side), and whether it holds a subquery.
sql_join_sides <- function(e, ids) {
  sides <- character()
  subq <- FALSE
  sql_walk(e, function(x) {
    if (x$node %in% c("subq", "exists", "in_subq", "quant")) {
      subq <<- TRUE
    }
    if (x$node == "col" && !is.null(x$id)) {
      s <- ids[[x$id]]
      if (!is.null(s) && !s %in% sides) sides <<- c(sides, s)
    }
    TRUE
  })
  list(sides = sides, subq = subq)
}

# How a query reads the columns of the two tables of a join: `bare` the ids
# of the columns read as they are; `part` the ids of the columns read inside
# an expression or condition of one table; `ex` those expressions by side;
# `filtered` the sides with a condition of their own; `ok` FALSE when an
# expression holds a subquery.
sql_join_reads <- function(exprs, conds, l, r) {
  ids <- new.env(hash = TRUE, parent = emptyenv())
  for (c in l$cols) {
    ids[[c$id]] <- "l"
  }
  for (c in r$cols) {
    ids[[c$id]] <- "r"
  }
  bare <- new.env(hash = TRUE, parent = emptyenv())
  part <- new.env(hash = TRUE, parent = emptyenv())
  ex <- list(l = list(), r = list())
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
  visit <- function(e) {
    sql_walk(e, function(x) {
      if (!ok) {
        return(FALSE)
      }
      if (x$node == "col") {
        if (!is.null(x$id) && !is.null(ids[[x$id]])) {
          bare[[x$id]] <- TRUE
        }
        return(FALSE)
      }
      sd <- sql_join_sides(x, ids)
      if (sd$subq) {
        ok <<- FALSE
        return(FALSE)
      }
      if (length(sd$sides) == 1L) {
        ex[[sd$sides]] <<- c(ex[[sd$sides]], list(x))
        mark_part(x)
        return(FALSE)
      }
      length(sd$sides) == 2L
    })
  }
  for (e in exprs) {
    visit(e)
  }
  for (cnd in conds) {
    sd <- sql_join_sides(cnd, ids)
    if (sd$subq) {
      ok <- FALSE
    } else if (length(sd$sides) == 1L) {
      filtered[[sd$sides]] <- TRUE
      mark_part(cnd)
    } else if (length(sd$sides) == 2L) {
      visit(cnd)
    }
  }
  list(
    bare = names(bare),
    part = names(part),
    ex = ex,
    filtered = filtered,
    ok = ok
  )
}

# The smallest and largest size (bytes) a table of a join can count with
# (sql_join_reads()); NULL when the type of one of its expressions is not
# known.
sql_join_side_size <- function(rel, side, rd, ctx) {
  w <- vapply(
    rel$cols,
    function(c) if (c$type == "char") as.double(c$len) else 8,
    1
  )
  id <- vapply(rel$cols, `[[`, "", "id")
  b <- id %in% rd$bare
  p <- id %in% rd$part
  extra <- 0
  for (e in rd$ex[[side]]) {
    t <- tryCatch(sql_expr_type(e, ctx), error = function(err) NULL)
    if (is.null(t) || (t$type == "char" && !is.numeric(t$len))) {
      return(NULL)
    }
    extra <- extra + if (t$type == "char") as.double(t$len) else 8
  }
  n <- as.double(rel$base$nobs)
  c(
    lo = if (rd$filtered[[side]]) 0 else n * sum(w[b]),
    hi = n * (sum(w[b | p]) + extra)
  )
}

# The order of the rows (`li`, `ri`: the matching pairs, in left-row order)
# of an inner equality join: list(known, o = the permutation, why).
sql_eqjoin_inner_order <- function(l, r, li, ri, refs, conds, lctx, rctx) {
  unknown <- function(why) list(known = FALSE, why = why)
  if (is.null(l$base) || is.null(r$base) || is.null(refs) || !isTRUE(refs$ok)) {
    return(unknown("a PROC SQL equality join of a table that is not a WORK data set read whole"))
  }
  rd <- sql_join_reads(refs$exprs, c(refs$where, conds), l, r)
  if (!rd$ok) {
    return(unknown("a PROC SQL equality join in a query with subqueries"))
  }
  if (
    (nrow(l$data) != l$base$nobs && !rd$filtered[["l"]]) ||
      (nrow(r$data) != r$base$nobs && !rd$filtered[["r"]])
  ) {
    return(unknown("a PROC SQL equality join of a table that is not a WORK data set read whole"))
  }
  sl <- sql_join_side_size(l, "l", rd, lctx)
  sr <- sql_join_side_size(r, "r", rd, rctx)
  if (is.null(sl) || is.null(sr)) {
    return(unknown("a PROC SQL equality join with expressions of one table"))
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
  pi <- if (probe == "l") li else ri
  if (anyDuplicated(pi) > 0L) {
    return(unknown(
      "a PROC SQL equality join in which a row matches several rows of the smaller table"
    ))
  }
  list(known = TRUE, o = order(pi, method = "radix"))
}

# The order of the rows of a LEFT, RIGHT or FULL equality join (`li`, `ri`
# with the unmatched rows, NA on the other side): by the key values.
sql_eqjoin_outer_order <- function(l, r, li, ri, keys_l, keys_r, key_cols) {
  unknown <- function(why) list(known = FALSE, why = why)
  if (
    is.null(l$base) || is.null(r$base) || nrow(l$data) != l$base$nobs || nrow(r$data) != r$base$nobs
  ) {
    return(unknown("a PROC SQL outer join of a table that is not a WORK data set read whole"))
  }
  if (!all(key_cols)) {
    return(unknown("a PROC SQL outer join on expressions"))
  }
  n <- length(li)
  miss <- is.na(li)
  keys <- lapply(seq_along(keys_l), function(k) {
    v <- keys_l[[k]][li]
    v[miss] <- keys_r[[k]][ri[miss]]
    v
  })
  if (any(sql_key_dup(sql_key_cols(keys, n)))) {
    return(unknown("a PROC SQL outer join with rows of equal keys"))
  }
  kn <- paste0("k", seq_along(keys))
  df <- vctrs::new_data_frame(stats::setNames(keys, kn), n = n)
  list(known = TRUE, o = sas_order(df, kn))
}
