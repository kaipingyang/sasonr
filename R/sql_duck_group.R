# Single-table GROUP BY and exact DuckDB summary functions --------------------
# Routes non-remerge single-table grouped queries (and whole-table aggregate
# queries without GROUP BY) whose summary functions are exact in DuckDB
# (COUNT, COUNT(DISTINCT), N, FREQ, NMISS, numeric and ASCII character MIN/MAX)
# directly over the already-registered table:
#   SELECT min(r0) AS _r0, <agg_1> AS _a1, ...
#   FROM <src_from> [WHERE <where>]
#   [GROUP BY <group_keys> ORDER BY <group_keys>]
# DuckDB returns G rows (one per group in the documented group order) with the
# first row id `_r0` and aggregate values; sql_select() then gathers only those
# and runs HAVING, SELECT expressions, DISTINCT, ORDER BY, INTO, and listing
# on the G-row frame.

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
  # Expand `*` so positions and column checks match sql_select()
  exp_items <- list()
  exp_names <- character()
  for (it in q$items) {
    if (isTRUE(it$star)) {
      if (!is.null(it$table) && !identical(it$table, quals)) {
        return(NULL)
      }
      for (nm in dn) {
        exp_items[[length(exp_items) + 1L]] <- list(
          expr = list(node = "col", table = NULL, name = nm),
          alias = NULL
        )
        exp_names <- c(exp_names, nm)
      }
    } else {
      exp_items[[length(exp_items) + 1L]] <- it
      onm <- it$alias %||% (if (identical(it$expr$node, "col")) it$expr$name else "")
      exp_names <- c(exp_names, onm)
    }
  }
  # Collect summary functions in SELECT and HAVING (same order/keys as sql_select())
  aggs <- list()
  for (e in c(lapply(exp_items, `[[`, "expr"), list(q$having))) {
    if (!is.null(e)) {
      aggs <- c(aggs, sql_find_aggs(e))
    }
  }
  aggs <- aggs[!duplicated(names(aggs))]
  if (!length(aggs)) {
    return(NULL)
  }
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
  # Resolve GROUP BY expressions (integer positions and SELECT aliases),
  # tracking `gitems` (indices of SELECT items matched directly by position or
  # alias) identically to sql_resolve_item_ref() + sql_needs_remerge().
  grp_exprs <- list()
  gitems <- integer()
  if (length(q$group)) {
    grp_exprs <- vector("list", length(q$group))
    for (k in seq_along(q$group)) {
      g0 <- q$group[[k]]
      pos <- sql_item_position(g0, "GROUP BY")
      if (!is.null(pos)) {
        if (pos < 1L || pos > length(exp_items)) {
          return(NULL)
        }
        g0 <- exp_items[[pos]]$expr
        gitems <- c(gitems, pos)
      } else if (identical(g0$node, "col") && is.null(g0$table)) {
        hit <- which(exp_names == g0$name)
        if (length(hit) == 1L) {
          gitems <- c(gitems, hit)
          if (!identical(exp_items[[hit]]$expr$node, "col")) {
            g0 <- exp_items[[hit]]$expr
          }
        }
      }
      if (sql_has_agg(g0)) {
        return(NULL)
      }
      grp_exprs[[k]] <- g0
    }
  }
  # Static non-remerge check mirroring sql_needs_remerge() exactly: every
  # non-aggregated expression in SELECT/HAVING must either be a whole SELECT
  # item matched by GROUP BY (`item_k %in% gitems`), a CALCULATED reference to
  # such an item, or reference only plain GROUP BY columns (`gb_vars`).
  # Sub-expressions inside CASE/etc. over a non-key column remerge in SAS and
  # must stay on the R path (e.g. `SELECT CASE WHEN v>10 ... GROUP BY (v>10)`).
  galias <- unique(unlist(lapply(exp_items[gitems], `[[`, "alias")))
  gb_vars <- unique(unlist(lapply(grp_exprs, function(g0) {
    if (identical(g0$node, "col")) var_of(g0)
  })))
  if (!sql_duck_group_non_remerge(exp_items, q$having, gitems, galias, gb_vars, var_of)) {
    return(NULL)
  }
  # Route by shape: unfiltered GROUP BY without COUNT(DISTINCT) already runs
  # via vctrs::vec_group_id() + sql_duck_aggregate() on the R path and avoids
  # registering group-key columns in DuckDB; route to DuckDB when filtering
  # (WHERE / WHERE= / FIRSTOBS= / OBS= / INOBS=), COUNT(DISTINCT), or
  # whole-table summary without GROUP BY.
  any_distinct <- any(vapply(aggs, function(a) isTRUE(a$distinct), logical(1)))
  if (
    length(grp_exprs) > 0L &&
      is.null(q$where) &&
      !isTRUE(sinfo$has_ds_where) &&
      !isTRUE(sinfo$has_obs) &&
      !any_distinct
  ) {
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
        has_blank = !isFALSE(info$has_blank)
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
    wr <- tryCatch(sql_duck_x(q$where, cx), sql_duck_uncovered = function(c) NULL)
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
  asel <- paste0(agg_sql, " AS _a", seq_along(agg_sql), collapse = ", ")
  wh_clause <- if (!is.null(wh_sql)) paste0(" WHERE ", wh_sql) else ""
  sql <- if (is.null(gkeys)) {
    paste0("SELECT min(r0) AS _r0, ", asel, " FROM ", src_from, wh_clause)
  } else {
    gexprs <- paste(unname(gkeys$defs), collapse = ", ")
    paste0(
      "SELECT min(r0) AS _r0, ",
      asel,
      " FROM ",
      src_from,
      wh_clause,
      " GROUP BY ",
      gexprs,
      " ORDER BY ",
      gexprs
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
    agg_keys = names(aggs),
    agg_fns = vapply(aggs, `[[`, "", "name"),
    agg_types = agg_types,
    has_group = length(grp_exprs) > 0L
  )
}

# Static check mirroring sql_needs_remerge(): no SELECT item or HAVING
# expression may require remerge or contain a subquery outside aggregate calls.
sql_duck_group_non_remerge <- function(exp_items, having, gitems, galias, gb_vars, var_of) {
  ok <- TRUE
  walk <- function(e, allow_alias_ref = FALSE) {
    if (!ok || !is.list(e) || is.null(e$node)) {
      return(invisible())
    }
    if (e$node == "call" && is_sql_agg(e)) {
      return(invisible())
    }
    if (e$node %in% c("subquery", "exists", "in_subq", "quant")) {
      ok <<- FALSE
      return(invisible())
    }
    if (e$node == "col") {
      if (allow_alias_ref && is.null(e$table)) {
        if (length(galias) && e$name %in% galias) {
          return(invisible())
        }
        ah <- Find(function(it) identical(it$alias, e$name), exp_items)
        if (!is.null(ah)) {
          walk(ah$expr, allow_alias_ref = FALSE)
          return(invisible())
        }
      }
      v <- var_of(e)
      if (is.null(v) || !v %in% gb_vars) {
        ok <<- FALSE
      }
      return(invisible())
    }
    if (e$node == "calc") {
      if (length(galias) && e$name %in% galias) {
        return(invisible())
      }
      hit <- Find(function(it) identical(it$alias, e$name), exp_items)
      if (is.null(hit)) {
        ok <<- FALSE
      } else {
        walk(hit$expr, allow_alias_ref = FALSE)
      }
      return(invisible())
    }
    for (k in sql_node_kids(e)) {
      walk(k, allow_alias_ref = allow_alias_ref)
    }
    invisible()
  }
  for (k in seq_along(exp_items)) {
    if (k %in% gitems) {
      # whole SELECT item is a GROUP BY key: still reject subqueries inside it
      has_subq <- FALSE
      sql_walk(exp_items[[k]]$expr, function(x) {
        if (x$node %in% c("subquery", "exists", "in_subq", "quant")) {
          has_subq <<- TRUE
        }
        !has_subq
      })
      if (has_subq) {
        return(FALSE)
      }
      next
    }
    walk(exp_items[[k]]$expr, allow_alias_ref = FALSE)
  }
  if (!is.null(having)) {
    walk(having, allow_alias_ref = TRUE)
  }
  ok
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
