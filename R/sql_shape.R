# The output shape of a PROC SQL SELECT query ---------------------------------
# sql_select_shape() computes once per query, from metadata only, what the R
# path and the DuckDB finishing of sql_select() share:
# - the SELECT items (`*` expanded) and, per output column, its name, display
#   name, type, length, format, informat and label; where PROC SQL takes the
#   length of a computed character column from its values, the rule that
#   finishes it (`len_rule`);
# - the source column a plain column item takes (`src_id`);
# - the GROUP BY items resolved (positions, aliases), the summary functions,
#   whether the query is grouped and whether it remerges, and the ORDER BY
#   items (a GROUP BY without summary functions acts as ORDER BY).
# Its input is the query, the columns of its FROM items (names, types,
# lengths, formats, informats, labels: `rel$cols`) and whether the query reads
# an enclosing query; `types = FALSE` leaves every item's type to the
# projection (a route that needs the plan only).  It reads no row and writes nothing (no log, no session
# state, no identifiers).  The type of an item whose lowering reads rows (a
# subquery, or CALCULATED in a query with subqueries) or an enclosing query (a
# correlated query), or fails, is left to the projection (`type` NULL, with
# `len_rule` "type").

sql_select_shape <- function(q, cols, items = NULL, correlated = FALSE, types = TRUE) {
  rel0 <- list(cols = cols)
  if (is.null(items)) {
    items <- sql_expand_items(q$items, rel0)
  }
  group <- lapply(q$group, sql_resolve_item_ref, items = items, rel = rel0)
  order <- q$order
  agg_exprs <- c(lapply(items, `[[`, "expr"), list(q$having))
  aggs <- vctrs::list_unchop(
    lapply(agg_exprs, function(e) if (!is.null(e)) sql_find_aggs(e)),
    ptype = list()
  )
  for (o in order) {
    if (sql_has_agg(o$expr)) {
      abort_syntax(
        "Summary functions are restricted to the SELECT and HAVING clauses only.",
        o$expr$line
      )
    }
  }
  aggs <- aggs[!duplicated(names(aggs))]
  group_order <- FALSE
  if (length(group) > 0 && length(aggs) == 0) {
    # GROUP BY without a summary function acts as ORDER BY
    order <- c(lapply(group, function(g) list(expr = g, desc = FALSE)), order)
    group <- list()
    group_order <- TRUE
  }
  grouped <- length(aggs) > 0
  ctx0 <- sql_shape_ctx(cols, items, allow_alias = FALSE)
  remerge <- FALSE
  if (grouped) {
    for (k in seq_along(items)) {
      if (sql_needs_remerge(items[[k]]$expr, group, ctx0, item_k = k)) {
        remerge <- TRUE
        break
      }
    }
    remerge <- remerge || sql_needs_remerge(q$having, group, ctx0)
  }
  # the items are typed in the context of the projection: the columns of the
  # FROM items and the results of the summary functions (hidden columns), with
  # SELECT aliases allowed after GROUP BY or with HAVING
  typed <- types && !correlated
  tctx <- NULL
  if (typed && grouped) {
    hidden <- vector("list", length(aggs))
    amap <- list()
    for (k in seq_along(aggs)) {
      ty <- sql_shape_agg_type(aggs[[k]], ctx0)
      if (is.null(ty)) {
        typed <- FALSE
        break
      }
      id <- paste0(".shape_a", k)
      hidden[[k]] <- list(
        id = id,
        name = id,
        disp = id,
        quals = character(),
        type = ty$type,
        len = ty$len,
        hidden = TRUE
      )
      amap[[names(aggs)[k]]] <- list(id = id)
    }
    if (typed) {
      tctx <- sql_shape_ctx(c(cols, hidden), items, allow_alias = TRUE)
      tctx$aggs <- amap
    }
  } else if (typed) {
    tctx <- sql_shape_ctx(cols, items, allow_alias = !is.null(q$having))
  }
  # (a query with a subquery: CALCULATED may reach it)
  any_subq <- typed && any(vapply(items, function(it) sql_tree_scan(it$expr)$subq, logical(1)))
  out <- vector("list", length(items))
  for (k in seq_along(items)) {
    out[[k]] <- sql_shape_item(items[[k]], ctx0, if (typed) tctx, any_subq)
  }
  structure(
    list(
      items = items,
      cols = out,
      group = group,
      order = order,
      group_order = group_order,
      aggs = aggs,
      grouped = grouped,
      remerge = remerge
    ),
    class = "sasonr_sql_shape"
  )
}

# A context for lowering and typing expressions over the columns `cols`
# without rows (sql_ctx() without a session).
sql_shape_ctx <- function(cols, items, allow_alias) {
  sql_ctx(NULL, list(cols = cols), items = items, allow_alias = allow_alias)
}

# The type and length of a summary function's result: MIN/MAX keep the type of
# their argument; the other statistics are numeric.  NULL when the type of the
# argument is not known without rows.
sql_shape_agg_type <- function(a, ctx) {
  if (identical(a$args[[1]]$node, "star")) {
    return(list(type = "num", len = 8L))
  }
  ty <- sql_shape_type(a$args[[1]], ctx)
  if (is.null(ty)) {
    return(NULL)
  }
  if (ty$type == "char" && a$name %in% c("min", "max")) {
    list(type = "char", len = ty$len)
  } else {
    list(type = "num", len = 8L)
  }
}

# The type of an expression from metadata, or NULL when lowering it reads rows
# (a subquery) or fails (the projection raises that error in its turn).
sql_shape_type <- function(e, ctx, any_subq = FALSE) {
  scan <- sql_tree_scan(e)
  if (scan$subq || (any_subq && scan$calc)) {
    return(NULL)
  }
  tryCatch(sql_expr_type(e, ctx), error = function(err) NULL)
}

# The output column of one SELECT item.  `tctx`: the typing context (NULL: the
# type is left to the projection).
sql_shape_item <- function(it, ctx0, tctx, any_subq) {
  e <- it$expr
  col <- list(
    name = "",
    disp = "",
    type = NULL,
    len = NULL,
    format = NULL,
    informat = NULL,
    label = NULL,
    src_id = NULL,
    len_rule = "type"
  )
  src <- NULL
  if (e$node == "col") {
    sid <- sql_col_id(e, ctx0)
    src <- if (is.na(sid)) NULL else Find(function(c) identical(c$id, sid), ctx0$rel$cols)
    if (!is.null(src)) {
      col$src_id <- src$id
      col$name <- src$name
      col$disp <- src$disp
      col$format <- src$format
      col$informat <- src$informat
      col$label <- src$label
    }
  }
  nm <- sql_item_name(it)
  if (!is.null(nm)) {
    col$name <- nm$name
    col$disp <- nm$disp
  }
  for (a in c("format", "informat", "label")) {
    if (!is.null(it[[a]])) col[a] <- list(it[[a]])
  }
  ty <- if (!is.null(src)) {
    list(type = src$type, len = src$len)
  } else if (!is.null(tctx)) {
    sql_shape_type(e, tctx, any_subq)
  }
  if (is.null(ty)) {
    return(col)
  }
  col$type <- ty$type
  len <- if (!is.null(src)) src$len else ty$len
  rule <- sql_item_len_rule(e, it, ty$type)
  col$len_rule <- rule$rule
  col$len <- rule$len %||% len
  if (!is.null(it$length)) {
    col$len <- it$length
  }
  col
}

# How PROC SQL sets the length of an item: "fixed" (its type's length, or
# `len`), "first" (calls with constant arguments are evaluated once: the
# length of the value), "max" (a computed character column whose DATA step
# length is the default 200 takes the width of its longest value).
sql_item_len_rule <- function(e, it, type) {
  if (type != "char" || !is.null(it$length) || e$node != "call") {
    return(list(rule = "fixed"))
  }
  const_args <- length(e$args) > 0 &&
    all(vapply(e$args, function(a) a$node %in% c("num", "str", "missing"), logical(1)))
  if (const_args && e$name %in% sql_fold_fns) {
    return(list(rule = "first"))
  }
  if (const_args && identical(fn_table[[e$name]]$len, 200L) && e$name %in% sql_200_fns) {
    return(list(rule = "fixed", len = 200L))
  }
  if (!const_args && e$name %in% sql_200_fixed) {
    # the CAT family keeps its DATA step 200 length in SQL even though the
    # value is built from column arguments
    return(list(rule = "fixed", len = 200L))
  }
  if (identical(fn_table[[e$name]]$len, 200L)) {
    return(list(rule = "max"))
  }
  list(rule = "fixed")
}

# The length of a character item from its values (sql_item_len_rule()).
sql_item_len_from_values <- function(rule, v, len) {
  switch(
    rule,
    first = max(1L, chr_bytes(v[1] %||% "")),
    max = max(1L, chr_bytes_set(chr_rtrim(v))),
    len
  )
}
