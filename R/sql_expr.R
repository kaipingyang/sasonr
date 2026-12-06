# PROC SQL expressions: name resolution, lowering to DATA step expression
# nodes, and vectorised evaluation with the DATA step runtime (so SAS missing
# values, trailing-blank comparison, functions and formats behave exactly as
# in the DATA step).
#
# A relation (`rel`) is list(data, cols): `data` is a data frame whose columns
# are named by internal ids (".c1", ".c2", ...); `cols` describes each column:
# list(id, name, disp, quals, type, len, format, informat, label).
# Character values are stored padded to their SAS length, as in WORK.

sql_agg_fns <- c(
  "count",
  "freq",
  "n",
  "sum",
  "avg",
  "mean",
  "min",
  "max",
  "nmiss",
  "std",
  "var",
  "range",
  "css",
  "uss",
  "cv",
  "stderr",
  "sumwgt",
  "t",
  "prt",
  "median"
)

sql_new_id <- function(eng, prefix = ".c") {
  eng$session$sql$id <- (eng$session$sql$id %||% 0L) + 1L
  paste0(prefix, eng$session$sql$id)
}

# A summary function call (one argument, COUNT(*), or DISTINCT).
is_sql_agg <- function(e) {
  e$node == "call" &&
    e$name %in% sql_agg_fns &&
    (length(e$args) == 1 || isTRUE(e$distinct)) &&
    !identical(e$args[[1]]$node, "omitted")
}

# Canonical text of a node (positions removed) used to match expressions.
sql_key <- function(e) {
  strip <- function(x) {
    if (!is.list(x)) {
      return(x)
    }
    x$line <- NULL
    x$col <- NULL
    x$paren <- NULL
    if (!is.null(x$text) && !is.null(x$node) && x$node == "col") {
      x$text <- NULL
      x$table_text <- NULL
    }
    lapply(x, strip)
  }
  paste(deparse(strip(e), width.cutoff = 500L), collapse = "")
}

# Walk an SQL expression without descending into subqueries.
sql_walk <- function(e, f) {
  if (is.null(e) || !is.list(e) || is.null(e$node)) {
    return(invisible())
  }
  if (isFALSE(f(e))) {
    return(invisible())
  }
  for (k in sql_node_kids(e)) {
    sql_walk(k, f)
  }
  invisible()
}

# The operands of an SQL expression node (not the query of a subquery).
sql_node_kids <- function(e) {
  switch(
    e$node,
    unary = list(e$arg),
    binary = ,
    compare = ,
    contains = list(e$lhs, e$rhs),
    like = list(e$lhs, e$rhs, e$escape),
    between = list(e$lhs, e$lo, e$hi),
    is_missing = ,
    in_subq = ,
    quant = list(e$lhs),
    in_list = c(list(e$lhs), e$items),
    chain = ,
    call = e$args,
    case = c(
      list(e$operand, e$else_),
      vctrs::list_unchop(
        lapply(e$whens, function(w) list(w$cond, w$value)),
        ptype = list(),
        name_spec = rlang::zap()
      )
    ),
    list()
  )
}

sql_find_aggs <- function(e) {
  out <- list()
  sql_walk(e, function(x) {
    if (x$node == "call" && is_sql_agg(x)) {
      out[[sql_key(x)]] <<- x
      return(FALSE)
    }
    TRUE
  })
  out
}

sql_has_agg <- function(e) length(sql_find_aggs(e)) > 0

# Context ---------------------------------------------------------------------

# `qt`: the query-level state shared by the contexts of one query (the ON
# conditions of its joins included), so that a reference to an enclosing
# column anywhere marks the query as correlated.
sql_ctx <- function(eng, rel, outer = NULL, items = NULL, allow_alias = FALSE, qt = NULL) {
  ctx <- new.env(parent = emptyenv())
  ctx$eng <- eng
  ctx$rel <- rel
  ctx$outer <- outer
  ctx$items <- items
  ctx$allow_alias <- allow_alias
  ctx$aggs <- NULL
  ctx$row <- NA_integer_
  ctx$qt <- qt %||% sql_new_qt()
  ctx$calc_stack <- character()
  ctx$env <- new.env(parent = asNamespace("sasonr"))
  # EXIST() looks up WORK members (codegen: sas_f_exist(..., work))
  ctx$env$work <- eng$session$work
  ctx$st <- new_state(list())
  ctx$st$context <- "sql"
  for (c in rel$cols) {
    reg_var(ctx$st, c$id, c$type, if (c$type == "char") c$len else NA_integer_, disp = c$disp)
  }
  for (c in rel$cols) {
    if (!is.null(c$format)) ctx$st$formats[[c$id]] <- c$format
  }
  ctx
}

# per query level: used_outer
sql_new_qt <- function() {
  qt <- new.env(parent = emptyenv())
  qt$used_outer <- FALSE
  qt
}

sql_nrow <- function(rel) nrow(rel$data)

# The columns of `cols` that a reference `table.name` (or `name`) names. A
# qualifier names the table whose correlation name it is (the alias, or the
# table name when the table has no alias); when that table has no such
# column, or no table of `cols` has that correlation name, it names the
# tables whose real name it is (attribute `by` = "name": more than one such
# column is the ERROR "Column t.c was found in more than one table in the
# same scope."). No column, while a table has that correlation name: the
# ERROR "Column c could not be found in the table/view identified with the
# correlation name T." (attribute `missing` = "corr"); while only a table of
# that real name exists: not known (`missing` = "name").
sql_col_match <- function(cols, name, table = NULL, names = NULL) {
  if (is.null(names)) {
    names <- vapply(cols, function(c) c$name, "")
  }
  nm <- which(names == name)
  if (is.null(table)) {
    return(nm)
  }
  hit <- nm[vapply(cols[nm], function(c) table %in% c$quals, logical(1))]
  if (length(hit) > 0) {
    return(hit)
  }
  hit <- nm[vapply(cols[nm], function(c) identical(c$tname, table), logical(1))]
  if (length(hit) > 0) {
    return(structure(hit, by = "name"))
  }
  corr <- Filter(function(c) table %in% c$quals, cols)
  if (length(corr) > 0) {
    inline <- unique(vapply(corr, function(c) isTRUE(c$inline), logical(1)))
    return(structure(integer(), missing = "corr", inline = inline))
  }
  if (any(vapply(cols, function(c) identical(c$tname, table), logical(1)))) {
    return(structure(integer(), missing = "name"))
  }
  integer()
}

# The column names of a context's relation, read once per context (a scan of
# all columns per column reference took time n^2 in a wide SELECT).
sql_ctx_col_names <- function(ctx) {
  if (is.null(ctx$col_names)) {
    ctx$col_names <- vapply(ctx$rel$cols, function(c) c$name, "")
  }
  ctx$col_names
}

# The ERROR (or the fail-loud gate) of a qualified reference whose table has
# no such column (sql_col_match() attribute `missing`).
sql_missing_msg <- function(e, hit) {
  miss <- attr(hit, "missing")
  if (is.null(miss)) {
    return(NULL)
  }
  if (miss == "name") {
    abort_unsupported(
      paste0("column ", e$name, " qualified by the real name ", e$table, " of a table without it"),
      e$line
    )
  }
  txt <- e$text %||% e$name
  tab <- e$table_text %||% e$table
  if (paste0(txt, tab) != tolower(paste0(txt, tab))) {
    abort_unsupported(paste0("the missing column ", tab, ".", txt, " written in uppercase"), e$line)
  }
  # the correlation name of a table is written in uppercase, that of an
  # in-line view as written
  inline <- attr(hit, "inline")
  if (length(inline) != 1) {
    abort_unsupported(
      paste0("the correlation name ", tab, " of a table and of an in-line view"),
      e$line
    )
  }
  paste0(
    "Column ",
    txt,
    " could not be found in the table/view identified with the correlation name ",
    if (inline) tab else toupper(tab),
    "."
  )
}

# The ERROR text of a reference that names more than one column (`hit`, from
# sql_col_match()).
sql_ambiguous_msg <- function(e, hit) {
  if (identical(attr(hit, "by"), "name")) {
    txt <- paste0(e$table_text %||% e$table, ".", e$text %||% e$name)
    # the case of the qualified name in this message is known for lowercase
    # spellings only
    if (txt != tolower(txt)) {
      abort_unsupported(paste0("the ambiguous reference ", txt, " written in uppercase"), e$line)
    }
    return(paste0("Column ", txt, " was found in more than one table in the same scope."))
  }
  paste0("Ambiguous reference, column ", e$text %||% e$name, " is in more than one table.")
}

# Bind a scalar (from an outer row) as a new variable of the context.
sql_bind_scalar <- function(ctx, value, type, len) {
  id <- sql_new_id(ctx$eng, ".o")
  assign(id, value, envir = ctx$env)
  reg_var(ctx$st, id, type, if (type == "char") len else NA_integer_)
  list(node = "var", name = id, text = id)
}

sql_bind_vector <- function(ctx, value, type, len) {
  id <- sql_new_id(ctx$eng, ".q")
  assign(id, value, envir = ctx$env)
  reg_var(ctx$st, id, type, if (type == "char") len else NA_integer_)
  list(node = "var", name = id, text = id)
}

# Resolve a column reference: this query's FROM, then enclosing queries
# (correlated reference), then (where allowed) a SELECT alias.
sql_resolve_col <- function(e, ctx) {
  if (!is.null(e$id)) {
    # a column produced by SELECT * expansion
    for (c in ctx$rel$cols) {
      if (identical(c$id, e$id)) return(list(node = "var", name = c$id, text = c$id))
    }
  }
  hit <- sql_col_match(ctx$rel$cols, e$name, e$table, sql_ctx_col_names(ctx))
  if (length(hit) > 1) {
    abort_syntax(sql_ambiguous_msg(e, hit), e$line)
  }
  miss <- sql_missing_msg(e, hit)
  if (!is.null(miss)) {
    abort_syntax(miss, e$line)
  }
  if (length(hit) == 1) {
    c <- ctx$rel$cols[[hit]]
    return(list(node = "var", name = c$id, text = c$id))
  }
  if (isTRUE(ctx$allow_alias) && is.null(e$table)) {
    it <- sql_find_item(ctx, e$name)
    if (!is.null(it)) return(sql_lower(it$expr, ctx))
  }
  o <- ctx$outer
  path <- list(ctx)
  while (!is.null(o)) {
    hit <- sql_col_match(o$rel$cols, e$name, e$table, sql_ctx_col_names(o))
    if (!is.null(attr(hit, "missing"))) {
      abort_unsupported(
        paste0("column ", e$name, " missing from the table ", e$table, " of an enclosing query"),
        e$line
      )
    }
    if (length(hit) > 1 && identical(attr(hit, "by"), "name")) {
      abort_unsupported(
        paste0("a real-name qualifier ", e$table, " of more than one table of an enclosing query"),
        e$line
      )
    }
    if (length(hit) > 1) {
      abort_syntax(
        paste0("Ambiguous reference, column ", e$name, " is in more than one table."),
        e$line
      )
    }
    if (length(hit) == 1) {
      c <- o$rel$cols[[hit]]
      # every query level between here and the owner of the column is correlated
      for (q in path) {
        q$qt$used_outer <- TRUE
      }
      # (the columns of the enclosing row a subquery reads: sql_lower_subquery())
      if (!c$id %in% o$corr_ids) {
        o$corr_ids <- c(o$corr_ids, c$id)
      }
      v <- if (is.na(o$row)) {
        (if (c$type == "char") strrep(" ", c$len) else NA_real_)
      } else {
        o$rel$data[[c$id]][o$row]
      }
      return(sql_bind_scalar(ctx, v, c$type, c$len))
    }
    path <- c(path, list(o))
    o <- o$outer
  }
  abort_syntax(
    paste0(
      "The following columns were not found in the contributing tables: ",
      e$text %||% e$name,
      "."
    ),
    e$line
  )
}

sql_find_item <- function(ctx, name) {
  for (it in ctx$items) {
    if (!isTRUE(it$star) && identical(it$alias, name)) return(it)
  }
  NULL
}

# Lowering --------------------------------------------------------------------

sql_fn_alias <- c(lower = "lowcase", upper = "upcase")

sql_lower <- function(e, ctx) {
  L <- function(x) sql_lower(x, ctx)
  switch(
    e$node,
    col = sql_resolve_col(e, ctx),
    calc = {
      if (e$name %in% ctx$calc_stack) {
        abort_syntax(paste0("recursive CALCULATED reference to ", e$name), e$line)
      }
      it <- sql_find_item(ctx, e$name)
      if (is.null(it)) {
        abort_syntax(
          paste0(
            "The following columns were not found as CALCULATED references in the immediate query: ",
            e$name,
            "."
          ),
          e$line
        )
      }
      ctx$calc_stack <- c(ctx$calc_stack, e$name)
      on.exit(ctx$calc_stack <- utils::head(ctx$calc_stack, -1L))
      L(it$expr)
    },
    unary = {
      e$arg <- L(e$arg)
      e
    },
    binary = ,
    compare = ,
    contains = {
      e$lhs <- L(e$lhs)
      e$rhs <- L(e$rhs)
      if (e$node == "compare" && isTRUE(e$colon) && sql_type_of(e$lhs, ctx)$type != "char") {
        abort_syntax("Arguments for truncated compares must be strings.", e$line)
      }
      if (e$node == "compare" && isTRUE(e$colon)) {
        # join criteria (columns of two different tables) compare the values
        # without their trailing blanks; otherwise (a subsetting WHERE) a
        # column counts with its length, a literal as written ('ABC' EQT
        # 'AB  ' is false); other operands are not known
        if (!all(c(e$lhs$node, e$rhs$node) %in% c("var", "str"))) {
          abort_unsupported(
            "a truncated comparison (EQT, GTT ...) in PROC SQL of an expression other than a column or a literal",
            e$line
          )
        }
        col_of <- function(x) {
          if (!identical(x$node, "var")) {
            return(NULL)
          }
          Find(function(c) identical(c$id, x$name), ctx$rel$cols)
        }
        lc <- col_of(e$lhs)
        rc <- col_of(e$rhs)
        join <- !is.null(lc) &&
          !is.null(rc) &&
          length(lc$quals) > 0L &&
          length(rc$quals) > 0L &&
          length(intersect(lc$quals, rc$quals)) == 0L
        known <- (!identical(e$lhs$node, "var") || !is.null(lc$len)) &&
          (!identical(e$rhs$node, "var") || !is.null(rc$len))
        if (!known) {
          abort_unsupported(
            "a truncated comparison (EQT, GTT ...) in PROC SQL of this column",
            e$line
          )
        }
        e$sql_trunc <- if (join) "trim" else "pad"
        e$lhs_len <- lc$len
        e$rhs_len <- rc$len
      }
      e
    },
    chain = {
      e$args <- lapply(e$args, L)
      e
    },
    between = {
      e$lhs <- L(e$lhs)
      e$lo <- L(e$lo)
      e$hi <- L(e$hi)
      e
    },
    is_missing = {
      e$lhs <- L(e$lhs)
      e
    },
    like = {
      args <- list(L(e$lhs), L(e$rhs))
      if (
        sql_type_of(args[[1]], ctx)$type != "char" || sql_type_of(args[[2]], ctx)$type != "char"
      ) {
        abort_syntax("LIKE operator requires character operands.", e$line)
      }
      if (!is.null(e$escape)) {
        args <- c(args, list(L(e$escape)))
      }
      out <- list(node = "call", name = "sqllike", args = args, line = e$line, construct = TRUE)
      if (isTRUE(e$negate)) {
        out <- list(node = "unary", op = "not", arg = out, line = e$line)
      }
      out
    },
    in_list = {
      lhs <- L(e$lhs)
      items <- lapply(e$items, L)
      if (all(vapply(items, function(i) i$node %in% c("num", "str", "missing"), logical(1)))) {
        return(list(
          node = "in",
          lhs = lhs,
          items = items,
          negate = isTRUE(e$negate),
          line = e$line
        ))
      }
      out <- list(
        node = "call",
        name = "sqlinlist",
        args = c(list(lhs), items),
        line = e$line,
        construct = TRUE
      )
      if (isTRUE(e$negate)) {
        out <- list(node = "unary", op = "not", arg = out, line = e$line)
      }
      out
    },
    case = sql_lower_case(e, ctx),
    call = sql_lower_call(e, ctx),
    subq = ,
    exists = ,
    in_subq = ,
    quant = sql_lower_subquery(e, ctx),
    star = abort_syntax("'*' is only valid in COUNT(*)", e$line),
    e
  )
}

sql_type_of <- function(x, ctx) expr_type(an_expr(x, ctx$st), ctx$st)

sql_lower_case <- function(e, ctx) {
  op <- if (is.null(e$operand)) NULL else sql_lower(e$operand, ctx)
  args <- list()
  vals <- list()
  for (w in e$whens) {
    cond <- if (is.null(op)) {
      sql_lower(w$cond, ctx)
    } else {
      list(
        node = "compare",
        op = "=",
        colon = FALSE,
        lhs = op,
        rhs = sql_lower(w$cond, ctx),
        line = e$line
      )
    }
    v <- sql_lower(w$value, ctx)
    args <- c(args, list(cond, v))
    vals <- c(vals, list(v))
  }
  els <- if (is.null(e$else_)) NULL else sql_lower(e$else_, ctx)
  types <- lapply(c(vals, if (!is.null(els)) list(els)), sql_type_of, ctx = ctx)
  tt <- unique(vapply(types, `[[`, "", "type"))
  if (length(tt) > 1) {
    abort_syntax(
      "Result of WHEN clause is not the same data type as the preceding results.",
      e$line
    )
  }
  len <- max(vapply(types, function(t) vctrs::vec_cast(t$len, integer()), 1L))
  if (is.null(els)) {
    els <- if (tt == "char") {
      list(node = "str", value = "", line = e$line)
    } else {
      list(node = "missing", code = ".", line = e$line)
    }
  }
  list(
    node = "call",
    name = "sqlcase",
    args = c(args, list(els)),
    line = e$line,
    construct = TRUE,
    sql_type = list(type = tt, len = if (tt == "char") len else 8L)
  )
}

sql_lower_call <- function(e, ctx) {
  if (is_sql_agg(e)) {
    key <- sql_key(e)
    if (is.null(ctx$aggs) || is.null(ctx$aggs[[key]])) {
      abort_syntax(
        "Summary functions are restricted to the SELECT and HAVING clauses only.",
        e$line
      )
    }
    a <- ctx$aggs[[key]]
    return(list(node = "var", name = a$id, text = a$id))
  }
  if (e$name %in% c("put", "input")) {
    e$args <- lapply(e$args, sql_lower, ctx = ctx)
    return(e)
  }
  if (
    !is.null(lag_kind(e$name)) ||
      e$name %in% c("vlength", "vlabel", "vformat", "vtype", "vname", "vinformat")
  ) {
    abort_syntax(
      paste0(
        "The ",
        toupper(e$name),
        " function is not supported in PROC SQL, it is only valid within the DATA step."
      ),
      e$line
    )
  }
  if (e$name == "monotonic") {
    return(list(
      node = "call",
      name = "sqlmonotonic",
      args = list(),
      line = e$line,
      col = e$col,
      construct = TRUE
    ))
  }
  if (isTRUE(e$distinct)) {
    abort_syntax(
      paste0("DISTINCT is only valid in a summary function, not in ", toupper(e$name), "()"),
      e$line
    )
  }
  name <- if (e$name %in% names(sql_fn_alias)) sql_fn_alias[[e$name]] else e$name
  args <- lapply(e$args, function(a) if (a$node == "omitted") a else sql_lower(a, ctx))
  out <- list(node = "call", name = name, args = args, line = e$line, col = e$col)
  if (name == "coalesce") {
    types <- lapply(args, sql_type_of, ctx = ctx)
    if (all(vapply(types, `[[`, "", "type") == "char")) {
      out$name <- "coalescec"
      out$sql_type <- list(
        type = "char",
        len = max(vapply(types, function(t) vctrs::vec_cast(t$len, integer()), 1L))
      )
    }
  }
  out
}

# Subqueries ------------------------------------------------------------------

# Evaluate a subquery for the current context. Uncorrelated subqueries run
# once; correlated ones once per row, or once per distinct values of the
# enclosing columns they read (sql_corr_values()).
sql_lower_subquery <- function(e, ctx) {
  n <- sql_nrow(ctx$rel)
  eng <- ctx$eng
  # the tables the subquery reads are built once for all its runs
  saved_cache <- eng$sql_tab_cache
  eng$sql_tab_cache <- new.env(parent = emptyenv())
  eng$sql_tab_cache$items <- list()
  on.exit(eng$sql_tab_cache <- saved_cache, add = TRUE)
  # a run, and whether it wrote to the log
  run <- function(row) {
    ctx$row <- row
    on.exit(ctx$row <- NA_integer_)
    n0 <- log_mark(eng)
    # the row order of a subquery in an expression does not reach the rows
    # of the enclosing query (sql_query_ordered())
    order_flag <- eng$sql_join_order_unknown
    order_why <- eng$sql_join_order_why
    on.exit(
      {
        eng$sql_join_order_unknown <- order_flag
        eng$sql_join_order_why <- order_why
      },
      add = TRUE
    )
    res <- sql_query(e$query, eng, outer = ctx)
    list(res = res, quiet = log_mark(eng) == n0)
  }
  ctx$corr_ids <- character()
  ctx$corr_unknown <- FALSE
  first <- run(if (n > 0) 1L else NA_integer_)
  correlated <- isTRUE(first$res$used_outer)
  per_row <- correlated || e$node %in% c("in_subq", "quant")
  v <- if (!correlated || n == 0) {
    sql_subq_value(e, first$res, ctx, NULL)
  } else {
    # (shapes evaluated once for all rows: sql_decorr_values())
    sql_decorr_values(e, ctx, n, first) %||% sql_corr_values(e, ctx, n, first, run)
  }
  ty <- attr(v, "sql_type") %||%
    list(
      type = if (is.character(v)) "char" else "num",
      len = if (is.character(v)) max(1L, chr_bytes(v)) else 8L
    )
  v <- as.vector(v)
  if (!per_row) {
    v <- v[1]
  }
  sql_bind_vector(ctx, v, ty$type, ty$len)
}

# The values of a correlated subquery for the `n` rows of `ctx`. Rows with the
# same values of the enclosing columns the subquery has read so far
# (ctx$corr_ids) share one run; when a run reads a further column, the rows
# are grouped again. A run that wrote to the log is not shared, nor any run
# when the columns read are not known (ctx$corr_unknown).
sql_corr_values <- function(e, ctx, n, first, run) {
  # a scalar or EXISTS value depends on the run only; IN and ANY/ALL also on
  # the row's operand
  by_row <- e$node %in% c("in_subq", "quant")
  read <- ctx$corr_ids
  gid <- sql_corr_groups(ctx$rel$data, read, n)
  done <- vector("list", max(gid))
  keep <- function(i, r, val) {
    if (!identical(ctx$corr_ids, read)) {
      read <<- ctx$corr_ids
      gid <<- sql_corr_groups(ctx$rel$data, read, n)
      done <<- vector("list", max(gid))
    }
    if (r$quiet && !isTRUE(ctx$corr_unknown)) {
      done[[gid[i]]] <<- if (by_row) r$res else val
    }
  }
  vals <- vector("list", n)
  vals[[1]] <- sql_subq_value(e, first$res, ctx, 1L)
  keep(1L, first, vals[[1]])
  for (i in seq_len(n)[-1]) {
    hit <- done[[gid[i]]]
    if (!is.null(hit)) {
      vals[[i]] <- if (by_row) sql_subq_value(e, hit, ctx, i) else hit
      next
    }
    r <- run(i)
    vals[[i]] <- sql_subq_value(e, r$res, ctx, i)
    keep(i, r, vals[[i]])
  }
  ty0 <- attr(vals[[1]], "sql_type")
  v <- unlist(vals)
  attr(v, "sql_type") <- ty0
  v
}

# Group ids of the `n` rows by the exact values (bit patterns of numbers) of
# the columns `ids` of `data`.
sql_corr_groups <- function(data, ids, n) {
  if (!length(ids)) {
    return(rep(1L, n))
  }
  keys <- list()
  for (id in ids) {
    x <- data[[id]]
    if (is.character(x)) {
      keys[[length(keys) + 1L]] <- x
    } else {
      b <- matrix(writeBin(as.double(x), raw()), nrow = 8L)
      for (k in 1:8) {
        keys[[length(keys) + 1L]] <- b[k, ]
      }
    }
  }
  names(keys) <- paste0("k", seq_along(keys))
  vctrs::vec_group_id(tibble::as_tibble(keys))
}

# The value of one subquery evaluation: a scalar, an EXISTS flag, or the
# result of IN / a quantified comparison for the (current) row.
sql_subq_value <- function(e, res, ctx, row) {
  d <- res$data
  if (e$node == "exists") {
    return(as.numeric(nrow(d) > 0))
  }
  if (length(res$cols) != 1 && e$node != "exists") {
    abort_syntax("A subquery used as an expression must return a single column.", e$line)
  }
  col <- res$cols[[1]]
  vals <- d[[col$id]]
  if (e$node == "subq") {
    if (length(vals) > 1) {
      abort_runtime("Subquery evaluated to more than one row.", e$line)
    }
    v <- if (length(vals) == 0) {
      (if (col$type == "char") strrep(" ", col$len) else NA_real_)
    } else {
      vals[1]
    }
    return(structure(v, sql_type = list(type = col$type, len = col$len)))
  }
  lhs <- sql_eval_lowered(sql_lower(e$lhs, ctx), ctx, rows = row)
  lt <- if (is.character(lhs)) "char" else "num"
  if (lt != col$type) {
    abort_syntax("The comparison has components that are of different data types.", e$line)
  }
  if (e$node == "in_subq") {
    hit <- sql_in_set(lhs, vals)
    return(as.numeric(if (isTRUE(e$negate)) !hit else hit))
  }
  sas_f_sqlquant(lhs, vals, e$op, e$quant)
}

# Evaluation ------------------------------------------------------------------

# `acc`: an environment that collects the NOTEs of the evaluation (fields
# `notes`, `math`) instead of writing them (sql_join_filter()).
sql_eval_lowered <- function(low, ctx, rows = NULL, acc = NULL) {
  rt <- rt_diag()
  low <- an_expr(low, ctx$st)
  cx <- new_cx("vec", as.list(ctx$st))
  lang <- gen_lang(low, cx)
  env <- new.env(parent = ctx$env)
  d <- ctx$rel$data
  # only the columns the expression names are bound (binding every column for
  # every expression took time n^2 in the columns of a wide SELECT)
  used <- intersect(names(d), pass_used_names(lang))
  n <- if (is.null(rows)) nrow(d) else length(rows)
  for (id in used) {
    v <- d[[id]]
    assign(id, if (is.null(rows)) v else vctrs::vec_slice(v, rows), envir = env)
  }
  assign(".sql_n", n, envir = env)
  saved <- list(err = rt$err, notes = rt$notes, places = log_places_save(rt))
  on.exit(
    {
      rt$err <- saved$err
      rt$notes <- saved$notes
      log_places_restore(rt, saved$places)
    },
    add = TRUE
  )
  rt$err <- FALSE
  rt$notes <- character()
  log_places_reset(rt)
  v <- eval(lang, env)
  if (is.null(acc)) {
    sql_function_notes(rt$notes, ctx)
    sql_count_notes(
      log_places_get(rt, "mv.generated"),
      log_places_get(rt, "math.failed"),
      function_note = length(rt$notes) > 0L
    )
  } else {
    acc$notes <- c(acc$notes, rt$notes)
    acc$math <- acc$math + length(log_places_get(rt, "math.failed"))
  }
  if (length(v) == 1 && n != 1) {
    v <- rep(v, n)
  }
  if (length(v) != n) {
    v <- rep_len(v, n)
  }
  v
}

# "Missing values were generated" / "Mathematical operations could not be
# performed" NOTEs of a PROC SQL expression.  PROC SQL writes no
# missing-value NOTE (`x + 1` of a missing x, `mean(x)+1` over no rows), so
# those are dropped.
# A math error that comes with a function's data-error NOTE (MDY(2,30,2024))
# is covered by that NOTE (only "Invalid argument to function MDY." is
# written); any other math error is not supported in PROC SQL: fail loud.
sql_count_notes <- function(mv, math, function_note = FALSE) {
  if (length(math) && !function_note) {
    abort_unsupported(
      "the PROC SQL NOTE for mathematical operations that could not be performed (not supported)"
    )
  }
  invisible()
}

# Data-error NOTEs of functions evaluated by PROC SQL.  PROC SQL writes
# "NOTE: Invalid argument to function MDY. Missing values may be generated."
# (no arguments, no line) where the DATA step writes "NOTE: Invalid argument to
# function MDY(2,30,2024) at line ..."; other NOTEs, and several failing calls
# or rows, are not supported in PROC SQL: fail loud instead of dropping them.
sql_function_notes <- function(notes, ctx) {
  if (!length(notes)) {
    return(invisible())
  }
  m <- regmatches(notes, regexec("^NOTE: Invalid argument to function ([A-Z0-9_]+)\\(", notes))
  fn <- vapply(m, function(x) if (length(x) == 2L) x[2] else NA_character_, "")
  if (anyNA(fn) || length(notes) > 1L) {
    abort_unsupported(paste0(
      "a function data-error NOTE in PROC SQL (",
      sub("^NOTE: ", "", notes[1]),
      if (length(notes) > 1L) paste0(" and ", length(notes) - 1L, " more"),
      ")"
    ))
  }
  sql_msg(ctx$eng, "sql.invalid_arg", fn = fn)
  invisible()
}

sql_eval <- function(e, ctx) sql_eval_lowered(sql_lower(e, ctx), ctx)

sql_expr_type <- function(e, ctx) sql_type_of(sql_lower(e, ctx), ctx)
