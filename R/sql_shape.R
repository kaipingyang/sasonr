# The output shape of a PROC SQL SELECT query ---------------------------------
# sql_select_shape() computes once per query, from metadata only, what the R
# path and the DuckDB finishing of sql_select() share:
# - the SELECT items (`*` expanded) and, per output column, its name, display
#   name, type, length, format, informat and label; where PROC SQL takes the
#   length of a computed character column from its values, the rule that
#   finishes it (`len_rule`);
# - the source column a plain column item takes (`src_id`);
# - the GROUP BY items resolved (positions, aliases), the summary functions
#   and their result types (`agg_types`), whether the query is grouped and
#   whether it remerges, and the ORDER BY
#   items (a GROUP BY without summary functions acts as ORDER BY).
# Its input is the query, the columns of its FROM items (names, types,
# lengths, formats, informats, labels: `rel$cols`) and whether the query reads
# an enclosing query; `types = FALSE` leaves every item's type to the
# projection and the output columns empty (a route that needs the plan only).
# `ctx`: a context over the same columns without aliases (sql_select()'s own,
# whose rows are not read) used for typing instead of a new one.  It reads no row and writes nothing (no log, no session
# state, no identifiers).  The type of an item whose lowering reads rows (a
# subquery, or CALCULATED in a query with subqueries) or an enclosing query (a
# correlated query), or fails, is left to the projection (`type` NULL, with
# `len_rule` "type").

sql_select_shape <- function(
  q,
  cols,
  items = NULL,
  correlated = FALSE,
  types = TRUE,
  ctx = NULL
) {
  rel0 <- list(cols = cols)
  if (is.null(items)) {
    items <- sql_expand_items(q$items, rel0)
  }
  group <- lapply(q$group, sql_resolve_item_ref, items = items, rel = rel0)
  order <- q$order
  agg_exprs <- c(lapply(items, `[[`, "expr"), list(q$having))
  agg_parts <- lapply(agg_exprs[!vapply(agg_exprs, is.null, NA)], sql_find_aggs)
  aggs <- do.call(c, c(list(list()), agg_parts))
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
  # (the columns and items, for column lookups; a context for lowering is
  # made only for typing)
  ctx0 <- new.env(parent = emptyenv())
  ctx0$rel <- rel0
  ctx0$items <- items
  remerge <- FALSE
  if (grouped) {
    g <- sql_group_refs(group, ctx0)
    for (k in seq_along(items)) {
      if (sql_needs_remerge(items[[k]]$expr, group, ctx0, item_k = k, g = g)) {
        remerge <- TRUE
        break
      }
    }
    remerge <- remerge || sql_needs_remerge(q$having, group, ctx0, g = g)
  }
  # the items are typed in the context of the projection: the columns of the
  # FROM items and the results of the summary functions (hidden columns), with
  # SELECT aliases allowed after GROUP BY or with HAVING
  typed <- types && !correlated
  tctx <- NULL
  agg_types <- NULL
  if (typed && grouped) {
    hidden <- vector("list", length(aggs))
    amap <- list()
    for (k in seq_along(aggs)) {
      ty <- sql_shape_agg_type(aggs[[k]], ctx0, cols, items)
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
      agg_types <- lapply(hidden, `[`, c("type", "len"))
      tctx$agg_ty <- stats::setNames(agg_types, names(aggs))
    }
  } else if (typed) {
    tctx <- if (!is.null(ctx) && is.null(q$having)) {
      ctx
    } else {
      sql_shape_ctx(cols, items, allow_alias = !is.null(q$having))
    }
  }
  # (a query with a subquery: CALCULATED may reach it; one scan of the items
  # first, one per item only when there is one)
  any_subq <- typed && sql_tree_scan(lapply(items, `[[`, "expr"))$subq
  scans <- if (any_subq) {
    lapply(items, function(it) sql_tree_scan(it$expr))
  } else {
    rep(list(list(subq = FALSE, calc = FALSE)), length(items))
  }
  out <- vector("list", length(items))
  for (k in seq_along(items)[types]) {
    out[[k]] <- sql_shape_item(items[[k]], ctx0, if (typed) tctx, any_subq, scans[[k]])
  }
  structure(
    list(
      items = items,
      cols = out,
      group = group,
      order = order,
      group_order = group_order,
      aggs = aggs,
      agg_types = agg_types,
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
sql_shape_agg_type <- function(a, ctx, cols, items) {
  if (identical(a$args[[1]]$node, "star") || !a$name %in% c("min", "max")) {
    return(list(type = "num", len = 8L))
  }
  ty <- sql_shape_col_type(a$args[[1]], ctx) %||%
    sql_shape_type(a$args[[1]], sql_shape_ctx(cols, items, allow_alias = FALSE))
  if (is.null(ty)) {
    return(NULL)
  }
  if (ty$type == "char" && a$name %in% c("min", "max")) {
    list(type = "char", len = ty$len)
  } else {
    list(type = "num", len = 8L)
  }
}

# The column of `ctx` with identifier `sid` (the first one), or NULL: one index
# per context, built on the first lookup, so a lookup costs O(1).
sql_shape_col_of <- function(ctx, sid) {
  if (is.null(ctx$col_by_id)) {
    cols <- ctx$rel$cols
    ids <- vapply(cols, function(c) c$id %||% NA_character_, "")
    rev_k <- rev(seq_along(cols))
    ctx$col_by_id <- list2env(
      stats::setNames(cols[rev_k], ids[rev_k]),
      parent = emptyenv()
    )
  }
  get0(sid, envir = ctx$col_by_id, inherits = FALSE)
}

# The type of a column reference of `ctx` as lowering gives it (a number:
# length 8), or NULL when it is not a column of `ctx`.
sql_shape_col_type <- function(e, ctx) {
  if (!identical(e$node, "col")) {
    return(NULL)
  }
  sid <- sql_col_id(e, ctx)
  src <- if (!is.na(sid)) sql_shape_col_of(ctx, sid)
  if (is.null(src)) {
    return(NULL)
  }
  list(type = src$type, len = if (src$type == "char") src$len else 8L)
}

# The type of an expression from metadata, or NULL when lowering it reads rows
# (a subquery) or fails (the projection raises that error in its turn).
sql_shape_type <- function(e, ctx, any_subq = FALSE, scan = sql_tree_scan(e)) {
  if (scan$subq || (any_subq && scan$calc)) {
    return(NULL)
  }
  tryCatch(sql_expr_type(e, ctx), error = function(err) NULL)
}

# The output column of one SELECT item.  `tctx`: the typing context (NULL: the
# type is left to the projection).
sql_shape_item <- function(it, ctx0, tctx, any_subq, scan = NULL) {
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
    src <- if (is.na(sid)) NULL else sql_shape_col_of(ctx0, sid)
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
  } else if (!is.null(tctx$agg_ty) && e$node == "call" && is_sql_agg(e)) {
    # (a summary function: the type of its result, as lowering it gives)
    tctx$agg_ty[[sql_key(e)]] %||% sql_shape_type(e, tctx, any_subq, scan %||% sql_tree_scan(e))
  } else if (!is.null(tctx)) {
    sql_shape_type(e, tctx, any_subq, scan %||% sql_tree_scan(e))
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

# The length of the character result of summary function `k` of a shape, or
# NULL when the shape did not type it.
sql_shape_agg_len <- function(shape, k) {
  t <- shape$agg_types[[k]]
  if (identical(t$type, "char")) t$len
}

# The width in bytes of an output row of a query shape (8 for a number or a
# column whose length is not known without rows, the length of a character
# column): the record PROC SQL sorts (sort_heap.R).
sql_shape_row_width <- function(shape) {
  w <- 0
  for (c in shape$cols) {
    len <- if (identical(c$type, "char")) c$len else NULL
    w <- w + if (is.numeric(len)) as.double(len) else 8
  }
  w
}

# The output shape of a set operation ------------------------------------------
# sql_setop_shape() computes from the columns of the two contributors (`a`,
# `b`: lists of column metadata, as a query result has them) and the
# operation `q` (op, all, corr, line) the output columns and, per output
# column, the column of each contributor it takes (`amap`, `bmap`: positions,
# NA for a column of missing values).  It reads no row.
# - OUTER UNION: the columns of both, not overlaid (a name in both stays
#   twice; the table keeps the first, with a WARNING, when it is created);
# - OUTER UNION CORR: the names of both in order of first appearance, matched
#   by name (a character column as long as its longest counterpart);
# - UNION, EXCEPT, INTERSECT: matched by position; with CORR only the names
#   in both, in the order of the first contributor.  The narrower contributor
#   is extended with columns of missing values (`widened`: the WARNING), whose
#   names, as those of unnamed columns of the first contributor, come from the
#   second; a column of another type than its counterpart is an ERROR; a
#   character column is as long as the longer of the two.
sql_setop_shape <- function(a, b, q) {
  an <- vapply(a, `[[`, "", "name")
  bn <- vapply(b, `[[`, "", "name")
  if (q$op == "outer union") {
    if (!q$corr) {
      return(list(
        cols = c(a, b),
        amap = c(seq_along(a), rep(NA_integer_, length(b))),
        bmap = c(rep(NA_integer_, length(a)), seq_along(b)),
        widened = FALSE
      ))
    }
    cols <- c(a, b[!bn %in% an])
    nm <- vapply(cols, `[[`, "", "name")
    amap <- match(nm, an)
    bmap <- match(nm, bn)
    for (k in seq_along(cols)) {
      for (src in list(list(a, amap[k]), list(b, bmap[k]))) {
        j <- src[[2]]
        if (!is.na(j) && src[[1]][[j]]$type != cols[[k]]$type) {
          abort_syntax("OUTER UNION CORR columns of the same name must have the same type.", q$line)
        }
      }
      if (cols[[k]]$type == "char" && !is.na(bmap[k])) {
        cols[[k]]$len <- max(cols[[k]]$len, b[[bmap[k]]]$len)
      }
    }
    return(list(cols = cols, amap = amap, bmap = bmap, widened = FALSE))
  }
  if (q$corr) {
    common <- intersect(an, bn)
    a <- a[match(common, an)]
    b <- b[match(common, bn)]
    amap <- match(common, an)
    bmap <- match(common, bn)
  } else {
    amap <- seq_along(a)
    bmap <- seq_along(b)
  }
  n <- max(length(a), length(b))
  widened <- length(a) != length(b)
  cols <- vector("list", n)
  for (k in seq_len(n)) {
    ca <- if (k <= length(a)) a[[k]]
    cb <- if (k <= length(b)) b[[k]]
    if (!is.null(ca) && !is.null(cb) && ca$type != cb$type) {
      abort_syntax(
        paste0(
          "Column ",
          k,
          " from the first contributor of ",
          toupper(q$op),
          " is not the same type as its counterpart from the second."
        ),
        q$line
      )
    }
    c <- ca %||% cb
    if (!is.null(ca) && !is.null(cb)) {
      if (c$type == "char") {
        c$len <- max(ca$len, cb$len)
      }
      if (!nzchar(c$name)) {
        c$name <- cb$name
        c$disp <- cb$disp
      }
    }
    cols[[k]] <- c
  }
  list(
    cols = cols,
    amap = c(amap, rep(NA_integer_, n - length(amap)))[seq_len(n)],
    bmap = c(bmap, rep(NA_integer_, n - length(bmap)))[seq_len(n)],
    widened = widened
  )
}
