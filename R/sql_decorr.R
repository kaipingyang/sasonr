# Correlated subqueries evaluated once (decorrelation).
#
# A correlated subquery runs once per distinct values of the enclosing
# columns it reads (sql_corr_values()): each run reads the whole inner table,
# so the time grows with (outer rows) x (inner rows). The shapes below are
# evaluated once for all rows of the enclosing query instead, keyed on the
# correlation columns, with the values of the per-row runs:
#
# * the subquery reads one table (no join, set operation, GROUP BY, HAVING
#   or ORDER BY);
# * its WHERE is a conjunction of conditions on the inner table alone,
#   equalities `inner column = enclosing column` and (EXISTS only)
#   comparisons `inner column <op> enclosing column` (<, <=, >, >=) of one
#   numeric inner column;
# * EXISTS: a SELECT list of `*`, constants or inner columns; IN (not ANY /
#   ALL): one inner column, the operand a column or a constant, equalities
#   only; a scalar subquery: one inner column, or COUNT / N / FREQ /
#   SUM / AVG / MEAN / MIN / MAX of `*` or of an inner column (numeric for
#   MIN / MAX), equalities only.
#
# Equality follows `=` of PROC SQL (sql_key_cols(): missing values equal by
# their missing-value codes, characters without trailing blanks, -0 = 0);
# the comparisons follow the order of the comparison operators (missing
# values lowest, by code). Anything else, a first run that wrote to the log,
# columns of a query further out, or subnormal numbers keep the per-row runs
# (NULL here).

# The values of the correlated subquery `e` for the `n` rows of `ctx`, or
# NULL when its shape is not one of the above. `first`: the run for row 1
# (sql_lower_subquery()).
sql_decorr_values <- function(e, ctx, n, first) {
  if (!isTRUE(first$quiet) || isTRUE(ctx$corr_unknown)) {
    return(NULL)
  }
  q <- e$query
  if (!sql_decorr_query_ok(q, e$node)) {
    return(NULL)
  }
  eng <- ctx$eng
  n0 <- log_mark(eng)
  order_flag <- eng$sql_join_order_unknown
  order_why <- eng$sql_join_order_why
  on.exit(
    {
      eng$sql_join_order_unknown <- order_flag
      eng$sql_join_order_why <- order_why
    },
    add = TRUE
  )
  out <- tryCatch(sql_decorr_eval(e, q, ctx, n, first), sasonr_decorr_bail = function(c) NULL)
  if (is.null(out) || log_mark(eng) != n0) {
    log_rewind(eng, n0)
    return(NULL)
  }
  out
}

sql_decorr_bail <- function() {
  # (a plain condition: built only on the way out of a shape not handled)
  stop(structure(class = c("sasonr_decorr_bail", "condition"), list(message = "", call = NULL)))
}

# The query-level shape (sql_decorr_values()).
sql_decorr_query_ok <- function(q, kind) {
  identical(q$node, "select") &&
    kind %in% c("exists", "in_subq", "subq") &&
    length(q$from) == 1L &&
    identical(q$from[[1]]$kind, "table") &&
    length(q$group) == 0L &&
    is.null(q$having) &&
    length(q$order) == 0L &&
    is.null(q$into) &&
    !is.null(q$where) &&
    (kind != "subq" || !isTRUE(q$distinct))
}

sql_decorr_eval <- function(e, q, ctx, n, first) {
  eng <- ctx$eng
  items <- sql_from_items(q, eng, ctx)
  irel <- items$rels[[1]]
  icols <- irel$cols
  inner_col <- function(x) {
    if (!identical(x$node, "col") || is.null(x$id)) {
      return(NULL)
    }
    Find(function(c) identical(c$id, x$id), icols)
  }
  outer_col <- function(x) {
    if (!identical(x$node, "col") || !is.null(x$id)) {
      return(NULL)
    }
    hit <- sql_col_match(ctx$rel$cols, x$name, x$table, sql_ctx_col_names(ctx))
    if (length(hit) != 1L || !is.null(attr(hit, "missing"))) {
      sql_decorr_bail()
    }
    ctx$rel$cols[[hit]]
  }
  # the conjuncts: on the inner table alone, equalities, comparisons
  pure <- list()
  eq <- list()
  ineq <- list()
  for (cnd in items$rest) {
    refs <- sql_decorr_refs(cnd)
    if (!refs$outer) {
      pure[[length(pure) + 1L]] <- cnd
      next
    }
    if (
      !identical(cnd$node, "compare") ||
        isTRUE(cnd$colon) ||
        !cnd$op %in% c("=", "<", "<=", ">", ">=")
    ) {
      sql_decorr_bail()
    }
    op <- cnd$op
    ic <- inner_col(cnd$lhs)
    oc <- outer_col(cnd$rhs)
    if (is.null(ic) || is.null(oc)) {
      ic <- inner_col(cnd$rhs)
      oc <- outer_col(cnd$lhs)
      op <- switch(op, "<" = ">", "<=" = ">=", ">" = "<", ">=" = "<=", op)
    }
    if (is.null(ic) || is.null(oc) || ic$type != oc$type) {
      sql_decorr_bail()
    }
    pair <- list(inner = ic, outer = oc, op = op)
    if (op == "=") {
      eq[[length(eq) + 1L]] <- pair
    } else {
      ineq[[length(ineq) + 1L]] <- pair
    }
  }
  if (length(eq) + length(ineq) == 0L) {
    sql_decorr_bail()
  }
  if (length(ineq)) {
    ids <- unique(vapply(ineq, function(p) p$inner$id, ""))
    if (e$node != "exists" || length(ids) != 1L || ineq[[1]]$inner$type != "num") {
      sql_decorr_bail()
    }
  }
  # the SELECT list
  its <- q$items
  ctype <- first$res$cols
  sel <- NULL
  if (e$node == "exists") {
    for (it in its) {
      if (isTRUE(it$star)) {
        next
      }
      x <- it$expr
      if (x$node %in% c("num", "str", "missing")) {
        next
      }
      if (!identical(x$node, "col") || length(sql_col_match(icols, x$name, x$table)) != 1L) {
        sql_decorr_bail()
      }
    }
  } else {
    if (length(its) != 1L || isTRUE(its[[1]]$star) || length(ctype) != 1L || length(ineq)) {
      sql_decorr_bail()
    }
    sel <- sql_decorr_item(its[[1]]$expr, icols, e$node)
  }
  # the inner rows that meet the conditions on the inner table alone
  ictx <- sql_ctx(eng, irel, ctx)
  rows <- seq_len(sql_nrow(irel))
  if (length(pure)) {
    rows <- which(sas_true(sql_eval(sql_and_all(pure), ictx)))
  }
  idata <- irel$data
  ivec <- function(c) chr_blank_na(vctrs::vec_slice(idata[[c$id]], rows))
  ovec <- function(c) chr_blank_na(ctx$rel$data[[c$id]])
  ieq <- lapply(eq, function(p) ivec(p$inner))
  oeq <- lapply(eq, function(p) ovec(p$outer))
  sql_decorr_no_subnormal(c(ieq, oeq))
  # the group of each inner row (equal keys) and of each enclosing row
  ni <- length(rows)
  if (length(eq)) {
    ik <- sql_key_cols(ieq, ni)
    gi <- as.integer(vctrs::vec_group_id(ik))
    uk <- vctrs::vec_slice(ik, vctrs::vec_unique_loc(gi))
    m <- vctrs::vec_match(sql_key_cols(oeq, n), uk)
  } else {
    gi <- rep(1L, ni)
    m <- rep(if (ni > 0L) 1L else NA_integer_, n)
  }
  switch(
    e$node,
    exists = {
      hit <- !is.na(m)
      if (length(ineq)) {
        hit <- sql_decorr_range(ivec(ineq[[1]]$inner), gi, m, ineq, ovec)
      }
      as.numeric(hit)
    },
    in_subq = sql_decorr_in(e, ctx, n, ieq, oeq, ivec(sel$col)),
    subq = sql_decorr_scalar(e, sel, ctx, ivec, gi, m, ctype[[1]], irel)
  )
}

# Does an expression read columns of an enclosing query (column references
# that name no column of the inner table)? A subquery or CALCULATED inside
# is not handled.
sql_decorr_refs <- function(e) {
  outer <- FALSE
  sql_walk(e, function(x) {
    if (x$node %in% c("subq", "exists", "in_subq", "quant", "calc")) {
      sql_decorr_bail()
    }
    if (x$node == "col" && is.null(x$id)) {
      outer <<- TRUE
    }
    TRUE
  })
  list(outer = outer)
}

# The one item of an IN or scalar subquery: an inner column, or (scalar) a
# summary function of `*` or of an inner column.
sql_decorr_item <- function(x, icols, kind) {
  col_of <- function(x) {
    if (!identical(x$node, "col")) {
      sql_decorr_bail()
    }
    hit <- sql_col_match(icols, x$name, x$table)
    if (length(hit) != 1L) {
      sql_decorr_bail()
    }
    icols[[hit]]
  }
  if (x$node == "col") {
    return(list(col = col_of(x)))
  }
  if (kind != "subq" || !is_sql_agg(x) || isTRUE(x$distinct)) {
    sql_decorr_bail()
  }
  fn <- if (x$name == "mean") "avg" else x$name
  if (!fn %in% c("count", "n", "freq", "sum", "avg", "min", "max")) {
    sql_decorr_bail()
  }
  star <- identical(x$args[[1]]$node, "star")
  if (star && !fn %in% c("count", "n", "freq")) {
    sql_decorr_bail()
  }
  col <- if (!star) col_of(x$args[[1]])
  if (!is.null(col) && fn %in% c("min", "max") && col$type != "num") {
    sql_decorr_bail()
  }
  list(fn = fn, agg = col, star = star)
}

sql_decorr_no_subnormal <- function(vs) {
  for (v in vs) {
    if (is.double(v) && has_subnormal(v)) sql_decorr_bail()
  }
  invisible()
}

# EXISTS with comparisons on one inner column: is there, in the group `m` of
# each enclosing row, an inner value `v` within all its bounds? The values
# are ranked together in the order of the comparison operators; each bound
# becomes a range of ranks, counted in the group's sorted ranks.
sql_decorr_range <- function(v, gi, m, ineq, ovec) {
  n <- length(m)
  bounds <- lapply(ineq, function(p) ovec(p$outer))
  sql_decorr_no_subnormal(c(list(v), bounds))
  r <- sql_decorr_rank(c(list(v), bounds))
  rv <- r[[1]]
  R <- max(c(0L, unlist(r)))
  lo <- rep(1L, n)
  hi <- rep(R, n)
  for (k in seq_along(ineq)) {
    rb <- r[[k + 1L]]
    switch(
      ineq[[k]]$op,
      ">=" = lo <- pmax(lo, rb),
      ">" = lo <- pmax(lo, rb + 1L),
      "<=" = hi <- pmin(hi, rb),
      "<" = hi <- pmin(hi, rb - 1L)
    )
  }
  # keys group * K + rank, sorted; K above every rank used
  K <- R + 2
  s <- sort(gi * K + rv, method = "radix")
  hit <- logical(n)
  ok <- !is.na(m) & lo <= hi
  if (any(ok)) {
    base <- m[ok] * K
    hit[ok] <- findInterval(base + hi[ok], s) - findInterval(base + lo[ok] - 1, s) > 0L
  }
  hit
}

# Dense ranks of the numbers of `vs` (a list of vectors) together, in the
# order of the comparison operators: ._ . .A-.Z, then the numbers (-0 = 0).
sql_decorr_rank <- function(vs) {
  len <- lengths(vs)
  x <- as.double(unlist(vs, use.names = FALSE))
  na <- is.na(x)
  code <- sas_miss_code(x)
  code[!na] <- 0L
  val <- x + 0
  val[na] <- 0
  key <- vctrs::new_data_frame(list(p = as.integer(!na), c = code, v = val))
  r <- as.integer(vctrs::vec_rank(key, ties = "dense"))
  unname(split(r, factor(rep(seq_along(vs), len), levels = seq_along(vs))))
}

# IN: is the operand of each enclosing row equal to an inner value in its
# group?
sql_decorr_in <- function(e, ctx, n, ieq, oeq, ival) {
  if (!e$lhs$node %in% c("col", "num", "str", "missing")) {
    sql_decorr_bail()
  }
  lhs <- chr_blank_na(sql_eval_lowered(sql_lower(e$lhs, ctx), ctx))
  if (is.character(lhs) != is.character(ival)) {
    sql_decorr_bail()
  }
  sql_decorr_no_subnormal(list(lhs, ival))
  ik <- sql_key_cols(c(ieq, list(ival)), length(ival))
  ok <- sql_key_cols(c(oeq, list(lhs)), n)
  hit <- vctrs::vec_in(ok, ik)
  as.numeric(if (isTRUE(e$negate)) !hit else hit)
}

# A scalar subquery: the one inner value of the group (ERROR for more than
# one), or the summary function over the group.
sql_decorr_scalar <- function(e, sel, ctx, ivec, gi, m, col, irel) {
  n <- length(m)
  ty <- list(type = col$type, len = col$len)
  if (!is.null(sel$col)) {
    size <- tabulate(gi, nbins = max(c(0L, gi)))
    if (any(size[m] > 1L, na.rm = TRUE)) {
      abort_runtime("Subquery evaluated to more than one row.", e$line)
    }
    v <- ivec(sel$col)
    first <- vctrs::vec_unique_loc(gi)
    val <- v[first][m]
    if (col$type == "char") {
      val[is.na(m)] <- strrep(" ", col$len)
      val <- sas_as_char(val, col$len)
    }
    return(structure(val, sql_type = ty))
  }
  # only the groups some enclosing row reads are summarised
  used <- !is.na(m)
  keep <- gi %in% m[used]
  gk <- gi[keep]
  gid <- as.integer(vctrs::vec_group_id(gk))
  G <- if (length(gid)) max(gid) else 0L
  map <- integer(max(c(0L, gi)))
  map[gk] <- gid
  m2 <- rep(NA_integer_, n)
  m2[used] <- map[m[used]]
  count <- sel$fn %in% c("count", "n", "freq")
  val <- rep(if (count) 0 else NA_real_, n)
  if (G > 0L) {
    arg <- if (!sel$star) ivec(sel$agg)[keep]
    spec <- list(
      fn = sel$fn,
      arg = arg,
      distinct = FALSE,
      type = "num",
      len = 8L
    )
    res <- sql_duck_aggregate(
      ctx$eng,
      gid,
      G,
      list(spec),
      order_known = isTRUE(irel$ordered),
      line = e$query$line
    )[[1]]
    val[used] <- res[m2[used]]
  }
  structure(val, sql_type = ty)
}
