# Single-table GROUP BY and exact DuckDB summary functions --------------------
# Routes non-remerge single-table grouped queries (and whole-table aggregate
# queries without GROUP BY) whose summary functions are exact in DuckDB
# (COUNT, COUNT(DISTINCT), N, FREQ, NMISS, numeric and character MIN/MAX)
# directly over the already-registered table:
#   SELECT min(r0) AS _r0, <agg_1> AS _a1, ...
#   FROM <src_from> [WHERE <where>]
#   [GROUP BY <group_keys> ORDER BY <group_keys>]
# With a HAVING condition or ORDER BY keys it covers, the groups are joined
# with their first rows, filtered and ordered (sql_duck_group_post()):
#   SELECT _g.* FROM (<the query above>) AS _g LEFT JOIN <table>
#   ON <table>.r0 = _g._r0 [WHERE <having>] ORDER BY [<order keys>,] <group keys>
# DuckDB returns G rows (one per group in the documented group order, or in
# the ORDER BY order) with the first row id `_r0` and aggregate values;
# sql_select() then gathers only those and runs SELECT expressions, DISTINCT,
# the HAVING and ORDER BY the query did not cover, INTO, and listing on the
# G-row frame.

sql_duck_group_fns <- c("count", "freq", "n", "nmiss", "min", "max")

# Plan a single-table non-remerge grouped query in DuckDB, or NULL (R path).
sql_duck_route_group <- function(eng, q) {
  if (!identical(q$node, "select") || length(q$from) != 1L) {
    return(NULL)
  }
  src <- q$from[[1]]
  if (!identical(src$kind, "table")) {
    return(NULL)
  }
  if (length(eng$session$sql$pend)) {
    return(NULL)
  }
  # MONOTONIC() or summary function in ORDER BY -> R path
  if (
    sql_has_monotonic(q$where) ||
      sql_has_monotonic(q$having) ||
      any(vapply(
        q$items,
        function(it) !isTRUE(it$star) && sql_has_monotonic(it$expr),
        logical(1)
      )) ||
      any(vapply(q$group, sql_has_monotonic, logical(1))) ||
      any(vapply(q$order, function(o) sql_has_monotonic(o$expr) || sql_has_agg(o$expr), logical(1)))
  ) {
    return(NULL)
  }
  sinfo <- sql_duck_src_info(eng, src)
  if (is.null(sinfo)) {
    return(NULL)
  }
  d <- sinfo$d
  col_map <- sinfo$col_map
  quals <- src$alias %||% src$member %||% src$name
  dn <- names(col_map)
  var_of <- function(e) {
    if (!identical(e$node, "col") || !(is.null(e$table) || identical(e$table, quals))) {
      return(NULL)
    }
    hit <- which(dn == e$name)
    if (length(hit) != 1L) {
      return(NULL)
    }
    unname(col_map[[dn[hit]]])
  }
  # The SELECT items, GROUP BY items, summary functions and remerge decision
  # as sql_select() makes them: the shared shape over the columns of the
  # table (metadata only, sql_shape.R).  A query the shape reports an ERROR
  # for runs on the R path, which reports it.
  tname <- src$member %||% src$name
  mcols <- vector("list", length(dn))
  for (j in seq_along(dn)) {
    v <- unname(col_map[[dn[j]]])
    char <- is.character(d[[v]])
    mcols[[j]] <- list(
      id = paste0(".m", j),
      name = dn[j],
      disp = dn[j],
      quals = quals,
      tname = tname,
      type = if (char) "char" else "num",
      len = sinfo$meta_len[[v]] %||% meta_default(d[[v]])
    )
  }
  shape <- tryCatch(sql_select_shape(q, mcols, types = FALSE), error = function(e) NULL)
  if (is.null(shape) || !shape$grouped || shape$remerge) {
    return(NULL)
  }
  aggs <- shape$aggs
  # Every summary function must be in the DuckDB-exact set
  for (a in aggs) {
    fn <- a$name
    if (!fn %in% sql_duck_group_fns) {
      return(NULL)
    }
    if (isTRUE(a$distinct) && fn == "nmiss") {
      return(NULL)
    }
    star <- identical(a$args[[1]]$node, "star")
    if (star && !fn %in% c("count", "freq", "n")) {
      return(NULL)
    }
  }
  grp_exprs <- shape$group
  if (any(vapply(grp_exprs, sql_has_agg, logical(1)))) {
    return(NULL)
  }
  # (EXISTS, IN and ANY/ALL subqueries outside summary functions: R path)
  if (sql_duck_group_subq(c(lapply(shape$items, `[[`, "expr"), list(q$having)))) {
    return(NULL)
  }
  # Collect all source columns referenced by WHERE, WHERE=, GROUP BY, and agg args
  ds_where_ast <- if (isTRUE(sinfo$has_ds_where)) sql_from_ds_expr(sinfo$opts$where, NULL)
  agg_args <- lapply(aggs, function(a) {
    if (identical(a$args[[1]]$node, "star")) NULL else a$args[[1]]
  })
  all_exprs <- c(
    if (!is.null(q$where)) list(q$where),
    if (!is.null(ds_where_ast)) list(ds_where_ast),
    grp_exprs,
    Filter(Negate(is.null), agg_args)
  )
  cols <- sql_duck_expr_cols(all_exprs, q$items)
  vars <- lapply(cols, var_of)
  if (any(vapply(vars, is.null, logical(1)))) {
    return(NULL)
  }
  vars <- unique(as.character(unlist(vars)))
  e <- sql_duck_reg_entry(eng, sinfo$reg_key, vars, df = if (isTRUE(sinfo$external)) d)
  if (length(vars) && !all(vapply(e$cols[vars], function(i) isTRUE(i$ok), logical(1)))) {
    return(NULL)
  }
  # Build ref() closure over `e`
  refs <- list()
  ref <- function(x) {
    v <- var_of(x)
    if (is.null(v)) {
      return(NULL)
    }
    hit <- refs[[v]]
    if (!is.null(hit)) {
      return(hit)
    }
    info <- e$cols[[v]]
    if (!isTRUE(info$ok)) {
      return(NULL)
    }
    out <- if (info$kind == "char") {
      mlen <- sinfo$meta_len[[v]] %||% meta_default(d[[v]])
      raw <- if (isFALSE(info$has_trail)) {
        paste0("c", info$j)
      } else if (!is.na(info$uniform_len %||% NA_integer_)) {
        sprintf("rpad(c%d, %d, ' ')", info$j, info$uniform_len)
      }
      sql_duck_ref_chr(
        paste0("c", info$j),
        raw = raw,
        pad_len = mlen,
        has_blank = !isFALSE(info$has_blank),
        wide = isTRUE(info$wide)
      )
    } else {
      sql_duck_ref_num(
        paste0("c", info$j),
        if (info$mc) paste0("m", info$j),
        function() sql_duck_col_bounds(e, v, d[[v]])
      )
    }
    refs[[v]] <<- out
    out
  }
  # Compile WHERE, WHERE=, GROUP BY keys, and aggregate expressions in one cx
  cx <- new.env(parent = emptyenv())
  cx$ref <- ref
  cx$items <- q$items
  cx$calc <- character()
  cx$params <- list()
  cx$pidx <- new.env(parent = emptyenv())
  cx$proj <- FALSE
  cx$single_table <- TRUE
  cx$yearcutoff <- eng$session$options$yearcutoff %||% 1940L
  cx$dropped <- FALSE
  cx$depth <- 0L
  wh_sql <- NULL
  if (!is.null(q$where)) {
    # (parts without a DuckDB form: evaluated in R on a member read as it is,
    # sql_duck_rcol())
    if (!isTRUE(sinfo$has_obs) && !isTRUE(sinfo$has_ds_where)) {
      cx$rcol <- sql_duck_rcol_spec(eng, src, d, col_map, sinfo$meta_len, q$items)
      cx$rcol_list <- list()
      cx$rcol_ok <- TRUE
    }
    wr <- tryCatch(sql_duck_x(q$where, cx), sql_duck_uncovered = function(c) NULL)
    cx$rcol_ok <- FALSE
    if (is.null(wr) || !is.null(wr$bad)) {
      return(NULL)
    }
    wh_sql <- sql_duck_bool(wr)
    if (is.null(wh_sql)) {
      return(NULL)
    }
  }
  ds_wh_sql <- NULL
  if (!is.null(ds_where_ast)) {
    dr <- tryCatch(sql_duck_x(ds_where_ast, cx), sql_duck_uncovered = function(c) NULL)
    if (is.null(dr) || !is.null(dr$bad)) {
      return(NULL)
    }
    ds_wh_sql <- sql_duck_bool(dr)
    if (is.null(ds_wh_sql)) {
      return(NULL)
    }
  }
  gkeys <- NULL
  if (length(grp_exprs)) {
    gkeys <- sql_duck_order_keys(
      lapply(grp_exprs, function(g0) list(expr = g0, desc = FALSE)),
      cx,
      prefix = "_g"
    )
    if (is.null(gkeys)) {
      return(NULL)
    }
  }
  agg_sql <- character(length(aggs))
  agg_types <- character(length(aggs))
  ax_wide <- logical(length(aggs))
  for (k in seq_along(aggs)) {
    a <- aggs[[k]]
    fn <- a$name
    dist_flag <- isTRUE(a$distinct)
    if (identical(a$args[[1]]$node, "star")) {
      agg_sql[k] <- "CAST(count(*) AS DOUBLE)"
      agg_types[k] <- "num"
      next
    }
    ax <- tryCatch(sql_duck_x(a$args[[1]], cx), sql_duck_uncovered = function(c) NULL)
    if (is.null(ax) || !is.null(ax$bad)) {
      return(NULL)
    }
    if (ax$t == "chr") {
      ax_wide[k] <- isTRUE(ax$wide)
      no_blank <- isFALSE(ax$has_blank)
      agg_sql[k] <- switch(
        fn,
        count = ,
        freq = ,
        n = if (dist_flag) {
          if (no_blank) {
            sprintf("CAST(count(DISTINCT %s) AS DOUBLE)", ax$s)
          } else {
            sprintf("CAST(count(DISTINCT NULLIF(%s, '')) AS DOUBLE)", ax$s)
          }
        } else if (no_blank) {
          "CAST(count(*) AS DOUBLE)"
        } else {
          sprintf("CAST(count(*) FILTER (WHERE (%s) <> '') AS DOUBLE)", ax$s)
        },
        nmiss = if (no_blank) {
          "0.0::DOUBLE"
        } else {
          sprintf("CAST(count(*) FILTER (WHERE (%s) = '') AS DOUBLE)", ax$s)
        },
        min = if (no_blank) sprintf("min(%s)", ax$s) else sprintf("min(NULLIF(%s, ''))", ax$s),
        max = if (no_blank) sprintf("max(%s)", ax$s) else sprintf("max(NULLIF(%s, ''))", ax$s)
      )
      agg_types[k] <- if (fn %in% c("min", "max")) "chr" else "num"
    } else {
      ax <- sql_duck_num(ax)
      agg_sql[k] <- switch(
        fn,
        count = ,
        freq = ,
        n = if (dist_flag) {
          if (is.null(ax$mc)) {
            sprintf("CAST(count(DISTINCT ((%s) + 0.0)) AS DOUBLE)", ax$v)
          } else {
            sprintf(
              "CAST(count(DISTINCT (CASE WHEN %s THEN NULL ELSE (%s) + 0.0 END)) AS DOUBLE)",
              ax$mc,
              ax$v
            )
          }
        } else if (is.null(ax$mc)) {
          "CAST(count(*) AS DOUBLE)"
        } else {
          sprintf("CAST(count(*) FILTER (WHERE NOT (%s)) AS DOUBLE)", ax$mc)
        },
        nmiss = if (is.null(ax$mc)) {
          "0.0::DOUBLE"
        } else {
          sprintf("CAST(count(*) FILTER (WHERE (%s)) AS DOUBLE)", ax$mc)
        },
        min = if (is.null(ax$mc)) {
          sprintf("min(%s)", ax$v)
        } else {
          sprintf("min(CASE WHEN %s THEN NULL ELSE %s END)", ax$mc, ax$v)
        },
        max = if (is.null(ax$mc)) {
          sprintf("max(%s)", ax$v)
        } else {
          sprintf("max(CASE WHEN %s THEN NULL ELSE %s END)", ax$mc, ax$v)
        }
      )
      agg_types[k] <- "num"
    }
  }
  # Build source FROM applying WHERE=, FIRSTOBS=, OBS=, INOBS=
  has_obs <- isTRUE(sinfo$has_obs)
  has_ds_where <- isTRUE(sinfo$has_ds_where)
  src_from <- e$phys
  rcols <- cx$rcol_list
  if (length(rcols)) {
    src_from <- sprintf("(SELECT * FROM %s JOIN %s USING (r0))", src_from, cx$rcol$name)
  }
  if (has_ds_where && !has_obs) {
    src_from <- sprintf("(SELECT * FROM %s WHERE %s)", e$phys, ds_wh_sql)
  } else if (!has_ds_where && has_obs) {
    obs_rows <- ds_obs_rows(nrow(d), sinfo$opts$firstobs, sinfo$opts$obs)
    inobs <- eng$sql_opts$inobs
    if (!is.null(inobs) && length(obs_rows) > inobs) {
      obs_rows <- obs_rows[seq_len(inobs)]
    }
    if (!length(obs_rows)) {
      return(NULL)
    }
    src_from <- sprintf(
      "(SELECT * FROM %s WHERE r0 BETWEEN %d AND %d)",
      e$phys,
      as.integer(obs_rows[1L]),
      as.integer(obs_rows[length(obs_rows)])
    )
  } else if (has_ds_where && has_obs) {
    lo <- as.integer(sinfo$opts$firstobs %||% 1L)
    hi <- if (is.null(sinfo$opts$obs)) nrow(d) else as.integer(min(sinfo$opts$obs, nrow(d)))
    inobs <- eng$sql_opts$inobs
    if (!is.null(inobs)) {
      hi <- min(hi, lo + as.integer(inobs) - 1L)
    }
    if (hi < lo) {
      return(NULL)
    }
    src_from <- sprintf(
      "(SELECT * FROM (SELECT *, row_number() OVER (ORDER BY r0) AS _dr FROM %s WHERE %s) WHERE _dr BETWEEN %d AND %d)",
      e$phys,
      ds_wh_sql,
      lo,
      hi
    )
  }
  # HAVING and ORDER BY over the groups (sql_duck_group_post()); what is not
  # covered sql_select() does over the rows of the groups
  post <- if (!is.null(q$having) || length(q$order)) {
    sql_duck_group_post(q, cx, ref, aggs, agg_types, ax_wide)
  }
  having_sql <- post$having
  okeys <- post$order
  asel <- paste0(agg_sql, " AS _a", seq_along(agg_sql), collapse = ", ")
  wh_clause <- if (!is.null(wh_sql)) paste0(" WHERE ", wh_sql) else ""
  gexprs <- if (!is.null(gkeys)) paste(unname(gkeys$defs), collapse = ", ")
  sql <- if (is.null(gkeys)) {
    paste0("SELECT min(r0) AS _r0, ", asel, " FROM ", src_from, wh_clause)
  } else {
    paste0(
      "SELECT min(r0) AS _r0, ",
      asel,
      " FROM ",
      src_from,
      wh_clause,
      " GROUP BY ",
      gexprs,
      if (is.null(having_sql) && is.null(okeys)) paste0(" ORDER BY ", gexprs)
    )
  }
  if (!is.null(having_sql) || !is.null(okeys)) {
    # (the columns of a group are those of its first row: the groups joined
    # with their first rows, whose columns the condition and the keys name
    # unqualified; the ORDER BY keys, then the group keys order the groups:
    # R's sort of the groups kept their order for equal keys)
    by <- c(okeys$direct_bare, gexprs)
    sql <- paste0(
      "SELECT _g.* FROM (",
      sql,
      ") AS _g LEFT JOIN ",
      e$phys,
      " ON ",
      e$phys,
      ".r0 = _g._r0",
      if (!is.null(having_sql)) paste0(" WHERE ", having_sql),
      if (length(by)) paste0(" ORDER BY ", paste(by, collapse = ", "))
    )
  }
  if (nchar(sql) > sql_duck_expr_max) {
    return(NULL)
  }
  params <- cx$params
  if (isTRUE(cx$dropped)) {
    rn <- sql_duck_renumber(sql, params)
    sql <- rn$sql
    params <- rn$params
  }
  list(
    kind = "group",
    table = src$name,
    n = nrow(d),
    sql = sql,
    params = params,
    root = e,
    phys = e$phys,
    skip_ds_opts = has_obs || has_ds_where,
    # (parts of WHERE evaluated in R, sql_duck_rcols_put())
    rcols = if (length(rcols)) rcols,
    rx_name = if (length(rcols)) cx$rcol$name,
    agg_keys = names(aggs),
    agg_fns = vapply(aggs, `[[`, "", "name"),
    agg_types = agg_types,
    has_group = length(grp_exprs) > 0L,
    having = !is.null(having_sql),
    ordered = !is.null(okeys)
  )
}

# HAVING and ORDER BY of a grouped query over the groups of its DuckDB query
# (sql_duck_route_group()): list(having, order).  `having`: the condition
# (NULL: none, not covered, or a row on which the R path may give another
# value or a message: sql_select() evaluates it); `order`: the ORDER BY keys
# (sql_duck_order_keys(); NULL: none or not covered, sql_select() sorts the
# groups).  A summary function is its column `_a<k>` (a MIN or MAX without
# values is missing, or blank); a column of the table is the column of the
# group's first row; a name that is no column is the SELECT item of that alias
# (as in sql_lower()); an ORDER BY position or output name is its SELECT item
# (as in sql_select_order_value()).  `cx`, `ref`: those of the plan's other
# parts; `wide`: per summary function, whether its character values may have
# bytes above 0x7F.
sql_duck_group_post <- function(q, cx, ref, aggs, agg_types, wide) {
  keys <- names(aggs)
  cx$agg_ref <- function(e) {
    k <- match(sql_key(e), keys)
    if (is.na(k)) {
      sql_duck_uncov()
    }
    a <- paste0("_g._a", k)
    if (agg_types[k] == "chr") {
      return(sql_duck_ref_chr(sprintf("coalesce(%s, '')", a), wide = wide[k]))
    }
    if (aggs[[k]]$name %in% c("min", "max")) {
      list(
        t = "num",
        v = sprintf("coalesce(%s, 0.0)", a),
        mc = sprintf("(%s IS NULL)", a),
        m = "1",
        bad = NULL,
        bd = sql_duck_bd_any
      )
    } else {
      sql_duck_ref_num(a)
    }
  }
  ref0 <- cx$ref
  cx$ref <- function(x) {
    r <- ref(x)
    if (!is.null(r) || !is.null(x$table)) {
      return(r)
    }
    it <- sql_find_item(list(items = q$items), x$name)
    if (is.null(it)) NULL else sql_duck_x(it$expr, cx)
  }
  on.exit({
    cx$ref <- ref0
    cx$agg_ref <- NULL
  })
  having <- NULL
  if (!is.null(q$having)) {
    r <- tryCatch(sql_duck_x(q$having, cx), sql_duck_uncovered = function(c) NULL)
    if (!is.null(r) && is.null(r$bad)) {
      having <- sql_duck_bool(r)
    }
  }
  order <- NULL
  if (length(q$order) && !isTRUE(q$distinct)) {
    order <- sql_duck_group_order(q, cx)
  }
  list(having = having, order = order)
}

# The ORDER BY keys of a grouped query (sql_duck_group_post()), or NULL.
sql_duck_group_order <- function(q, cx) {
  items <- q$items
  if (any(vapply(items, function(it) isTRUE(it$star) || !is.null(it$length), logical(1)))) {
    return(NULL)
  }
  names_out <- vapply(
    items,
    function(it) it$alias %||% (if (identical(it$expr$node, "col")) it$expr$name else ""),
    ""
  )
  ord <- vector("list", length(q$order))
  for (k in seq_along(q$order)) {
    o <- q$order[[k]]
    e0 <- o$expr
    pos <- sql_item_position(e0, "ORDER BY")
    if (!is.null(pos)) {
      if (pos < 1L || pos > length(items)) {
        return(NULL)
      }
      e0 <- items[[pos]]$expr
    } else if (identical(e0$node, "col") && is.null(e0$table)) {
      hit <- which(names_out == e0$name)
      if (length(hit)) {
        e0 <- items[[hit[1L]]]$expr
      }
    }
    ord[[k]] <- list(expr = e0, desc = isTRUE(o$desc))
  }
  sql_duck_order_keys(ord, cx, prefix = "_o")
}

# Does an expression of `es` have an EXISTS, IN or ANY/ALL subquery outside
# summary functions?
sql_duck_group_subq <- function(es) {
  hit <- FALSE
  for (e in es) {
    sql_walk(e, function(x) {
      if (hit || (x$node == "call" && is_sql_agg(x))) {
        return(FALSE)
      }
      if (x$node %in% c("exists", "in_subq", "quant")) {
        hit <<- TRUE
      }
      !hit
    })
    if (hit) {
      return(TRUE)
    }
  }
  FALSE
}

# Execute a DuckDB GROUP BY plan and return list(G, first, vals) matching
# sql_select()'s grouped branch.
sql_duck_group_run <- function(eng, plan, aggs, line = NULL) {
  sql_duck_check_phys(plan)
  res <- sql_duck_get(eng, plan$sql, plan$params, plan$root)
  G <- nrow(res)
  first <- if (G > 0L) vctrs::vec_cast(res[["_r0"]], integer()) else integer()
  vals <- vector("list", length(aggs))
  for (k in seq_along(aggs)) {
    fn <- plan$agg_fns[k]
    sql_stat_gate(fn, line)
    v <- res[[paste0("_a", k)]]
    if (plan$agg_types[k] == "chr") {
      v <- as.character(v)
    } else {
      v <- stats_finite_check(as.numeric(v), "a PROC SQL summary function result")
      if (has_subnormal(v)) {
        abort_subnormal(paste0("PROC SQL ", sql_stat_name(fn), "()"), line)
      }
      if (fn %in% c("count", "freq", "n", "nmiss")) {
        v[is.na(v)] <- 0
      }
    }
    vals[[k]] <- v
  }
  list(G = G, first = first, vals = vals)
}
