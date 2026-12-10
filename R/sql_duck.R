# PROC SQL in DuckDB: routing and SQL generation --------------------------------
# DuckDB is the main path of PROC SQL; the relational work done in R
# (sql_exec.R) is the fallback for the shapes not covered yet.  One routing
# decision per statement, made before anything runs (sql_duck_route()): the
# statement either gets a plan (generated DuckDB SQL over registered WORK
# data sets) or runs on the R path as a whole; a plan never falls back once it
# runs.  The whitelist grows piece by piece (filters, equality joins, grouping,
# ORDER BY, DISTINCT and set operations, subqueries).
#
# Covered now (CREATE TABLE t AS SELECT <columns> ...):
# - FROM <WORK table> WHERE <column> <op> <constant> [AND ...], op < <= > >=
#   = ^= (and their mnemonics): DuckDB returns the row numbers of the selected
#   rows in the order of the data set (ORDER BY the row number);
# - FROM a, b WHERE a.k = b.k [AND ...], FROM a [INNER] JOIN b ON a.k = b.k
#   [AND ...] and FROM a LEFT JOIN b ON ... of two WORK tables, with column
#   keys: DuckDB returns the matching pairs of row numbers (ORDER BY the left,
#   then the right row number); the unmatched rows of a LEFT JOIN, the order
#   of the joined rows and its fail-loud gate are those of the R path
#   (sql_join_rels(), sql_join_order.R).
# The rows are taken in R from the members, and the columns, attributes and
# NOTEs come from the same code as on the R path.
#
# SAS semantics in the generated SQL (spec 03 route B, encoding red lines):
# - numbers: a missing value is lower than any number, the missing values in
#   the order ._ < . < .A < ... < .Z: their rank from sas_miss_code() in a
#   companion column (NULL for a number), computed once per column and version
#   of the member; -0 equals 0;
# - character values compare as if the shorter one were padded with blanks.
#   Without trailing blanks (removed once per column and version when it has
#   values that end in one), values compare like that byte by byte as long as
#   no byte is below the blank; a column or constant with such a byte, or in
#   another encoding than UTF-8, is not covered (the R path runs).  A
#   character NA is the blank value.  Values with bytes above 0x7F (UTF-8)
#   are compared by their bytes; operations that count characters or bytes
#   are not written for them (sql_duck_wide());
# - join keys: equal values match, a missing value matches the same missing
#   value (. with ., .A with .A), -0 matches 0; character keys without their
#   trailing blanks.
#
# WORK data sets are registered once per version of the member
# (sql_duck_reg_entry(); zero copy), and unregistered when the member is
# dropped or replaced.

sql_duck_ops <- c("<" = "<", "<=" = "<=", ">" = ">", ">=" = ">=", "=" = "=", "^=" = "<>")
sql_duck_flip <- c("<" = ">", "<=" = ">=", ">" = "<", ">=" = "<=", "=" = "=", "^=" = "^=")

# Routing ---------------------------------------------------------------------

# The plan of statement `st` in DuckDB, or NULL (the R path).  A plan:
# list(kind = "where", table, n, sql, params) or list(kind = "join", tables,
# n, nkeys, sql).
sql_duck_route <- function(eng, st) {
  if (!st$kind %in% c("create_table", "select")) {
    return(NULL)
  }
  q <- st$query
  if (sql_duck_shape(q, eng)) {
    return(sql_duck_route_where(eng, q))
  }
  gplan <- sql_duck_route_group(eng, q)
  if (!is.null(gplan)) {
    return(gplan)
  }
  if (!is.null(eng$sql_opts$inobs)) {
    return(NULL)
  }
  sql_duck_route_join(eng, q) %||% sql_duck_route_chain(eng, q)
}

# A FROM item read as a WORK data set as it is: the data set, or NULL.
sql_duck_work_src <- function(eng, src) {
  if (!identical(src$kind, "table")) {
    return(NULL)
  }
  if (!is.null(src$libref) && !identical(tolower(src$libref), "work")) {
    return(NULL)
  }
  if (length(src$options) || !is.null(eng$session$views[[src$name]])) {
    return(NULL)
  }
  d <- get0(src$name, envir = eng$session$work, inherits = FALSE)
  if (is.null(d) || nrow(d) == 0L) NULL else d
}

# Resolve a single-table FROM source (WORK or SASHELP, with optional KEEP=,
# DROP=, RENAME=, FIRSTOBS=, OBS=, WHERE= data set options and INOBS=):
# list(d, reg_key, external, col_map, meta_len, opts, has_opts, has_obs,
# has_ds_where) or NULL.
sql_duck_src_info <- function(eng, src) {
  if (!identical(src$kind, "table")) {
    return(NULL)
  }
  lib <- if (is.null(src$libref)) "work" else tolower(src$libref)
  if (!lib %in% c("work", "sashelp")) {
    return(NULL)
  }
  if (lib == "work" && !is.null(eng$session$views[[src$name]])) {
    return(NULL)
  }
  o <- src$options %||% list()
  if (!is.null(o$in_var)) {
    return(NULL)
  }
  allowed <- c("keep", "drop", "rename", "firstobs", "obs", "where")
  if (length(o) && !all(names(o) %in% allowed)) {
    return(NULL)
  }
  if (lib == "sashelp") {
    d <- tryCatch(sashelp_member(src$name, src$line), error = function(e) NULL)
    if (is.null(d) || nrow(d) == 0L) {
      return(NULL)
    }
    mlen <- list()
    sm <- attr(d, "sashelp_meta")
    if (!is.null(sm)) {
      for (i in seq_len(nrow(sm))) {
        mlen[[tolower(sm$name[i])]] <- vctrs::vec_cast(sm$length[i], integer())
      }
    }
    reg_key <- paste0("sashelp.", src$name)
  } else {
    d <- get0(src$name, envir = eng$session$work, inherits = FALSE)
    if (is.null(d) || nrow(d) == 0L) {
      return(NULL)
    }
    m <- eng$session$meta[[src$name]]
    mlen <- if (!is.null(m)) m$len else list()
    reg_key <- src$name
  }
  if (length(o$keep) || length(o$drop) || length(o$rename)) {
    dp <- tryCatch(ds_in_plan(names(d), o, src$name, src$line, sql = TRUE), error = function(e) {
      NULL
    })
    if (is.null(dp)) {
      return(NULL)
    }
    col_map <- stats::setNames(dp$vars, dp$names)
  } else {
    col_map <- stats::setNames(names(d), names(d))
  }
  has_obs <- !is.null(o$firstobs) || !is.null(o$obs) || !is.null(eng$sql_opts$inobs)
  has_ds_where <- !is.null(o$where)
  list(
    d = d,
    reg_key = reg_key,
    external = (lib == "sashelp"),
    col_map = col_map,
    meta_len = mlen,
    opts = o,
    has_opts = length(o) > 0L || !is.null(eng$sql_opts$inobs),
    has_obs = has_obs,
    has_ds_where = has_ds_where
  )
}

# Whether a computed SELECT item of `items` is written on a line with macro
# references (the lines of its parts).
sql_duck_items_macro_line <- function(items, eng) {
  ml <- eng$session$rt$macro_lines
  if (!length(ml)) {
    return(FALSE)
  }
  lines <- function(x) {
    if (!is.list(x)) {
      return(integer())
    }
    own <- if (is.numeric(x$line) && length(x$line) == 1L) x$line
    c(own, unlist(lapply(x, lines), use.names = FALSE))
  }
  for (it in items) {
    if (!isTRUE(it$star) && !identical(it$expr$node, "col") && any(lines(it$expr) %in% ml)) {
      return(TRUE)
    }
  }
  FALSE
}

# `pred`: the table read is one a statement waiting for the query of its
# run creates (sql_duck_defer.R): list(d, lin), its columns (the columns of
# its root, by name and type) and its lineage.  `defer`: planned for a run
# while other statements wait for it (sql_duck_defer_check()); a statement
# with computed parts is planned too, the query of its run written at the
# flush over the registration its table has then (the columns c<j>, m<j>
# keep their names, sql_duck_reg_entry()).
sql_duck_route_where <- function(eng, q, pred = NULL, proj = TRUE, defer = FALSE) {
  src <- q$from[[1]]
  cte <- if (!is.null(pred)) pred$cte
  sinfo <- if (is.null(pred)) sql_duck_src_info(eng, src)
  d <- if (!is.null(sinfo)) {
    sinfo$d
  } else if (!is.null(pred) && is.null(cte)) {
    pred$d
  }
  if (is.null(cte) && is.null(d)) {
    return(NULL)
  }
  has_opts <- isTRUE(sinfo$has_opts)
  is_ext <- isTRUE(sinfo$external)
  has_obs <- isTRUE(sinfo$has_obs)
  has_ds_where <- isTRUE(sinfo$has_ds_where)
  has_outobs <- !is.null(eng$sql_opts$outobs)
  col_map <- if (!is.null(sinfo)) sinfo$col_map else NULL
  quals <- src$alias %||% src$member %||% src$name
  dn <- if (!is.null(col_map)) {
    names(col_map)
  } else if (is.null(cte)) {
    names(d)
  } else {
    names(cte$cols)
  }
  var_of <- function(e) {
    if (!identical(e$node, "col") || !(is.null(e$table) || identical(e$table, quals))) {
      return(NULL)
    }
    hit <- which(dn == e$name)
    if (length(hit) != 1L) {
      return(NULL)
    }
    nm <- dn[hit]
    if (!is.null(col_map)) unname(col_map[[nm]]) else nm
  }
  # the SELECT list names columns of the table (otherwise the R path reports
  # it), also in its computed items (evaluated in R, sql_duck_expr.R)
  icols <- sql_duck_item_cols(q$items)
  if (is.null(icols) || !all(vapply(icols, function(x) !is.null(var_of(x)), logical(1)))) {
    return(NULL)
  }
  # computed SELECT items: their values come from the query, written with the
  # condition as a computed one (one numbering of the constants, no lineage)
  waiting <- !defer && length(eng$session$sql$pend)
  # (an item on a line with macro references: the R path fails loud where
  # it writes a NOTE place there, log_place_check(); it keeps those items)
  proj <- proj &&
    (is.null(pred) || !is.null(cte)) &&
    !waiting &&
    !sql_duck_items_macro_line(q$items, eng) &&
    any(vapply(
      q$items,
      function(it) !isTRUE(it$star) && !identical(it$expr$node, "col"),
      logical(1)
    ))
  has_ord <- length(q$order) > 0L
  has_dist <- isTRUE(q$distinct)
  ord_items <- NULL
  dist_items <- NULL
  by_row <- FALSE
  if (has_ord || has_dist) {
    if (!is.null(pred) || waiting) {
      return(NULL)
    }
    # Expand SELECT items (with `*` -> table columns) so ORDER BY positions,
    # output aliases, and DISTINCT output columns resolve identically to sql_select().
    exp_items <- list()
    exp_names <- character()
    for (it in q$items) {
      if (isTRUE(it$star)) {
        for (nm in dn) {
          exp_items[[length(exp_items) + 1L]] <- list(
            expr = list(node = "col", table = NULL, name = nm),
            length = NULL
          )
          exp_names <- c(exp_names, nm)
        }
      } else {
        exp_items[[length(exp_items) + 1L]] <- it
        onm <- it$alias %||% (if (identical(it$expr$node, "col")) it$expr$name else "")
        exp_names <- c(exp_names, onm)
      }
    }
    if (has_dist) {
      if (
        !length(exp_items) || any(vapply(exp_items, function(it) !is.null(it$length), logical(1)))
      ) {
        return(NULL)
      }
      dist_items <- lapply(exp_items, function(it) list(expr = it$expr, desc = FALSE))
    }
    if (has_ord) {
      ord_items <- vector("list", length(q$order))
      keys_selected <- TRUE
      any_desc <- FALSE
      for (k in seq_along(q$order)) {
        o <- q$order[[k]]
        e0 <- o$expr
        if (sql_has_agg(e0)) {
          return(NULL)
        }
        if (isTRUE(o$desc)) {
          any_desc <- TRUE
        }
        pos <- sql_item_position(e0, "ORDER BY")
        if (!is.null(pos)) {
          if (pos < 1L || pos > length(exp_items)) {
            return(NULL)
          }
          ref_it <- exp_items[[pos]]
          if (!is.null(ref_it$length)) {
            return(NULL)
          }
          e0 <- ref_it$expr
        } else if (identical(e0$node, "col") && is.null(e0$table)) {
          hit <- which(exp_names == e0$name)
          if (length(hit) > 0L) {
            ref_it <- exp_items[[hit[1L]]]
            if (!is.null(ref_it$length)) {
              return(NULL)
            }
            e0 <- ref_it$expr
          } else {
            keys_selected <- FALSE
          }
        } else {
          keys_selected <- FALSE
        }
        ord_items[[k]] <- list(expr = e0, desc = isTRUE(o$desc))
      }
      by_row <- has_dist && !any_desc && keys_selected && length(exp_items) > 0L
    }
  }
  ds_where_ast <- if (has_ds_where) sql_from_ds_expr(sinfo$opts$where, NULL)
  if (
    !proj && is.null(q$where) && !has_ord && !has_dist && !has_obs && !has_ds_where && !has_outobs
  ) {
    return(NULL)
  }
  conds <- if (
    !proj && is.null(cte) && !has_ord && !has_dist && !has_opts && !is_ext && !is.null(q$where)
  ) {
    sql_duck_conds(q$where, var_of, d)
  }
  if (is.null(conds)) {
    # a computed condition (sql_duck_expr.R), on a table that is a member
    # (or a pending computed table in the same run, via CTE); the columns it
    # names first.
    if ((!is.null(pred) && is.null(cte)) || waiting) {
      return(NULL)
    }
    # (the columns the computed items, WHERE=, DISTINCT, and ORDER BY name)
    cols <- sql_duck_expr_cols(
      c(
        if (!is.null(q$where)) list(q$where),
        if (has_ds_where) list(ds_where_ast),
        if (proj) {
          lapply(
            Filter(function(it) !isTRUE(it$star) && !identical(it$expr$node, "col"), q$items),
            `[[`,
            "expr"
          )
        },
        if (has_dist) lapply(dist_items, `[[`, "expr"),
        if (has_ord) lapply(ord_items, `[[`, "expr")
      ),
      q$items
    )
    vars <- lapply(cols, var_of)
    if (any(vapply(vars, is.null, logical(1)))) {
      return(NULL)
    }
    vars <- unique(as.character(unlist(vars)))
  } else {
    vars <- unique(vapply(conds, `[[`, "", "var"))
  }
  # a table an earlier WHERE statement selected: its conditions and these
  # over the table it comes from (sql_duck_lineage()), no registration of its
  # own; otherwise the table itself
  lin <- if (is.null(conds) || has_opts || is_ext) {
    NULL
  } else if (is.null(pred)) {
    sql_duck_lineage(eng, src$name, d, vars)
  } else if (all(vars %in% pred$lin$vars)) {
    pred$lin
  }
  if (!is.null(pred) && is.null(cte) && is.null(lin)) {
    return(NULL)
  }
  if (!is.null(cte)) {
    root <- cte$root_name
    pass_vars <- unique(unlist(lapply(vars, function(v) {
      cc <- cte$cols[[v]]
      if (isTRUE(cc$pass)) cc$root_var
    })))
    e <- if (length(pass_vars)) {
      sql_duck_reg_entry(eng, root, pass_vars)
    } else {
      cte$root
    }
    if (!identical(e, cte$root) || isTRUE(e$dead) || is.null(e$phys)) {
      return(NULL)
    }
    if (
      length(pass_vars) && !all(vapply(e$cols[pass_vars], function(i) isTRUE(i$ok), logical(1)))
    ) {
      return(NULL)
    }
  } else {
    root <- if (is.null(lin)) (if (!is.null(sinfo)) sinfo$reg_key else src$name) else lin$root_name
    e <- sql_duck_reg_entry(eng, root, vars, df = if (is_ext) d)
    if (!is.null(lin) && !identical(e, lin$root)) {
      rlang::abort("internal error: the PROC SQL DuckDB lineage does not read its table")
    }
    if (length(vars) && !all(vapply(e$cols[vars], function(i) isTRUE(i$ok), logical(1)))) {
      # (a column an item names is not registered: the items in R)
      return(
        if (proj && !is.null(q$where) && !has_opts && !is_ext) {
          sql_duck_route_where(eng, q, pred, proj = FALSE, defer = defer)
        }
      )
    }
  }
  g <- NULL
  if (is.null(conds)) {
    # (each column's value made once per statement)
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
      if (!is.null(cte)) {
        cc <- cte$cols[[v]]
        if (!isTRUE(cc$pass)) {
          out <- if (cc$kind == "char") {
            sql_duck_ref_chr(cc$s, raw = NULL, pad_len = NULL, wide = isTRUE(cc$wide))
          } else {
            sql_duck_ref_num(cc$v, cc$m, cc$bd)
          }
          refs[[v]] <<- out
          return(out)
        }
        rv <- cc$root_var
        info <- e$cols[[rv]]
        if (!isTRUE(info$ok)) {
          return(NULL)
        }
        out <- if (info$kind == "char") {
          meta <- eng$session$meta[[root]]
          mlen <- (if (!is.null(meta)) meta$len[[rv]]) %||% meta_default(e$df[[rv]])
          raw <- if (isFALSE(info$has_trail)) {
            paste0("c", info$j)
          } else if (!is.na(info$uniform_len %||% NA_integer_)) {
            sprintf("rpad(c%d, %d, ' ')", info$j, info$uniform_len)
          }
          sql_duck_ref_chr(
            paste0("c", info$j),
            raw = raw,
            pad_len = mlen,
            min_len = info$min_len %||% NA_integer_,
            wide = isTRUE(info$wide)
          )
        } else {
          sql_duck_ref_num(
            paste0("c", info$j),
            if (info$mc) paste0("m", info$j),
            sql_duck_col_bounds(e, rv, e$df[[rv]])
          )
        }
        refs[[v]] <<- out
        return(out)
      }
      info <- e$cols[[v]]
      if (!isTRUE(info$ok)) {
        # (not registered: not covered)
        return(NULL)
      }
      out <- if (info$kind == "char") {
        mlen <- (if (!is.null(sinfo)) sinfo$meta_len[[v]]) %||% meta_default(d[[v]])
        raw <- if (isFALSE(info$has_trail)) {
          paste0("c", info$j)
        } else if (!is.na(info$uniform_len %||% NA_integer_)) {
          sprintf("rpad(c%d, %d, ' ')", info$j, info$uniform_len)
        }
        sql_duck_ref_chr(
          paste0("c", info$j),
          raw = raw,
          pad_len = mlen,
          min_len = info$min_len %||% NA_integer_,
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
    # (parts of the condition without a DuckDB form: evaluated in R, on a
    # member read as it is, sql_duck_rcol())
    rcols <- if (is.null(pred) && !has_obs && !has_ds_where && !is.null(q$where)) {
      sql_duck_rcol_spec(eng, src, d, col_map, sinfo$meta_len, q$items)
    }
    g <- sql_duck_where_expr(
      q$where,
      ref,
      q$items,
      proj = proj,
      single_table = TRUE,
      yearcutoff = eng$session$options$yearcutoff %||% 1940L,
      order_items = ord_items,
      distinct_items = dist_items,
      ds_where = ds_where_ast,
      rcols = rcols
    )
    # (no item covered: the statement as one without computed items)
    if (
      proj &&
        !has_ord &&
        !has_dist &&
        !has_opts &&
        !is_ext &&
        !has_outobs &&
        (is.null(g) || all(vapply(g$items, is.null, logical(1))))
    ) {
      return(
        if (!is.null(q$where)) sql_duck_route_where(eng, q, pred, proj = FALSE, defer = defer)
      )
    }
    if (is.null(g)) {
      return(NULL)
    }
    # (for DISTINCT with computed items: every computed item must be covered
    # without fallback flags so deduplication sees exact final values)
    if (
      has_dist &&
        proj &&
        any(vapply(
          g$items,
          function(p) !is.null(p) && any(startsWith(names(p$sql), "b")),
          logical(1)
        ))
    ) {
      return(NULL)
    }
    # (the condition with its own constants: those of the items are not
    # part of it, in the lineage of the new table; the first `nw` when every
    # constant is named, sql_duck_where_expr())
    own <- if (!is.null(g$sql)) {
      list(
        if (!proj) {
          list(sql = g$sql, params = g$params)
        } else if (!is.null(g$nw)) {
          list(sql = g$sql, params = g$params[seq_len(g$nw)])
        } else {
          sql_duck_renumber(g$sql, g$params)
        }
      )
    }
    if (length(own)) {
      own[[1]]$key <- sql_duck_cond_key(own[[1]])
    }
  } else {
    cache <- sql_duck_cond_cache(eng$session$sql)
    own <- lapply(conds, function(c) sql_duck_cond_cached(cache, c, e$cols[[c$var]]))
  }
  # the conditions of the lineage and the new ones, each once (by its text
  # and constants: sql_duck_cond_key())
  okeys <- vapply(own, `[[`, "", "key")
  new <- !duplicated(okeys) & !okeys %in% lin$keys
  all_conds <- c(lin$conds, own[new])
  keys <- c(lin$keys, okeys[new])
  csql <- vapply(all_conds, `[[`, "", "sql")
  # (computed items or ORDER BY: the query is numbered as `g$params`, the
  # parameters it binds; the condition's renumbered text is the lineage key only)
  if (
    (proj || has_ord || has_dist || has_opts || is_ext || has_outobs) &&
      !is.null(g$sql) &&
      length(csql) == 1L
  ) {
    csql <- g$sql
  }
  # (a computed condition with rows its value may not be the R path's on:
  # those rows too, and whether there is one, sql_duck_rows())
  # (each written once, in a query of the table, a computed condition being
  # the only condition: no lineage)
  bad <- !is.null(g$bad) && any(new)
  if ((has_dist || has_obs || has_ds_where) && bad) {
    return(NULL)
  }
  # (parts evaluated in R: the R path's evaluation of the condition over the
  # flagged rows would evaluate them again)
  if (length(g$rcols) && bad) {
    return(NULL)
  }
  distinct <- has_dist && !is.null(g$dist)
  ordered <- has_ord && !is.null(g$ord) && !bad
  skip_ds_opts <- has_obs || has_ds_where
  # Build the source FROM expression applying WHERE=, FIRSTOBS=, OBS=, INOBS=
  src_from <- e$phys
  if (has_ds_where && !has_obs) {
    # Merge WHERE= directly into WHERE when no FIRSTOBS=/OBS=/INOBS= precedes it
    csql <- c(g$ds_where, csql)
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
      g$ds_where,
      lo,
      hi
    )
  }
  if (length(g$rcols)) {
    src_from <- sprintf("(SELECT * FROM %s JOIN %s USING (r0))", src_from, rcols$name)
  }
  # (the columns of the computed SELECT items, sql_duck_proj_item())
  isql <- unlist(lapply(g$items, function(p) p$sql))
  inames <- names(isql)
  isel <- if (length(isql)) paste0(", ", paste0(isql, " AS ", inames, collapse = ", ")) else ""
  osel <- if (length(isql)) paste0(", ", paste(inames, collapse = ", ")) else ""
  # Early-stop LIMIT for unordered OUTOBS= relies on the session connection's
  # SET threads = 1 (sql_duck_driver()) and preserve_insertion_order = true
  # (guarded by unit test in test-sql-duck-expr.R).
  lim <- if (has_outobs && !ordered && !bad) {
    sprintf(" LIMIT %d", as.integer(eng$sql_opts$outobs) + 1L)
  } else {
    ""
  }
  sql <- if (bad) {
    paste0(
      "SELECT r0, b",
      osel,
      " FROM (SELECT r0, (",
      csql,
      ") AS w, (",
      g$bad,
      ") AS b",
      isel,
      " FROM ",
      src_from,
      ") WHERE w OR b"
    )
  } else if (distinct) {
    ddefs <- paste0(g$dist$defs, " AS ", names(g$dist$defs), collapse = ", ")
    dnames <- paste(names(g$dist$defs), collapse = ", ")
    wh <- if (length(csql)) paste0(" WHERE ", paste(csql, collapse = " AND ")) else ""
    if (!ordered) {
      if (!length(isql)) {
        dexprs <- paste(unname(g$dist$defs), collapse = ", ")
        paste0(
          "SELECT min(r0) AS r0 FROM ",
          src_from,
          wh,
          " GROUP BY ",
          dexprs,
          " ORDER BY ",
          dexprs,
          lim
        )
      } else {
        paste0(
          "WITH _d AS (SELECT r0",
          isel,
          ", ",
          ddefs,
          " FROM ",
          src_from,
          wh,
          "), _u AS (SELECT r0",
          osel,
          ", ",
          dnames,
          ", row_number() OVER (PARTITION BY ",
          dnames,
          " ORDER BY r0) AS _rn FROM _d) SELECT r0",
          osel,
          " FROM _u WHERE _rn = 1 ORDER BY ",
          g$dist$spec,
          lim
        )
      }
    } else {
      odefs <- paste0(g$ord$defs, " AS ", names(g$ord$defs), collapse = ", ")
      onames <- paste(names(g$ord$defs), collapse = ", ")
      fspec <- if (by_row) {
        paste(c(g$ord$spec_bare, g$dist$spec_bare, "r0"), collapse = ", ")
      } else {
        g$ord$spec
      }
      paste0(
        "WITH _d AS (SELECT r0",
        isel,
        ", ",
        ddefs,
        ", ",
        odefs,
        " FROM ",
        src_from,
        wh,
        "), _u AS (SELECT r0",
        osel,
        ", ",
        dnames,
        ", ",
        onames,
        ", row_number() OVER (PARTITION BY ",
        dnames,
        " ORDER BY r0) AS _rn FROM _d) SELECT r0",
        osel,
        " FROM _u WHERE _rn = 1 ORDER BY ",
        fspec
      )
    }
  } else if (ordered) {
    wh <- if (length(csql)) paste0(" WHERE ", paste(csql, collapse = " AND ")) else ""
    if (!length(isql)) {
      paste0("SELECT r0 FROM ", src_from, wh, " ORDER BY ", g$ord$direct)
    } else {
      kdefs <- paste0(g$ord$defs, " AS ", names(g$ord$defs), collapse = ", ")
      paste0(
        "SELECT r0",
        osel,
        " FROM (SELECT r0",
        isel,
        ", ",
        kdefs,
        " FROM ",
        src_from,
        wh,
        ") ORDER BY ",
        g$ord$spec
      )
    }
  } else if (!length(csql)) {
    paste0("SELECT r0", isel, " FROM ", src_from, lim)
  } else {
    paste0(
      "SELECT r0",
      isel,
      " FROM ",
      src_from,
      " WHERE ",
      paste(csql, collapse = " AND "),
      lim
    )
  }
  has_star <- any(vapply(q$items, function(it) isTRUE(it$star), logical(1)))
  need_cols <- if (!has_star) {
    unique(c(
      vapply(icols, `[[`, "", "name"),
      if (has_ord) {
        vapply(sql_duck_expr_cols(lapply(ord_items, `[[`, "expr"), q$items), `[[`, "", "name")
      }
    ))
  }
  list(
    kind = "where",
    table = src$name,
    n = if (is.null(cte)) nrow(d) else NA_integer_,
    # (a filter of one table keeps the order of its rows in DuckDB, its
    # preserve_insertion_order; sql_duck_rows() sorts them when it did not)
    sql = sql,
    # (a computed condition: the statement is not deferred; `bad`, the query
    # tells whether the R path decides, sql_duck_rows())
    general = !is.null(g),
    # (the SELECT items are columns of the table, sql_duck_reg_adopt())
    plain = sql_duck_items_plain(q$items),
    bad = bad,
    ordered = ordered,
    distinct = distinct,
    by_row = by_row,
    skip_ds_opts = skip_ds_opts,
    has_limit = nzchar(lim),
    need_cols = if (!is.null(need_cols) && length(need_cols) < length(dn)) need_cols,
    params = if (!is.null(g)) {
      g$params
    } else {
      unlist(lapply(all_conds, `[[`, "params"), recursive = FALSE) %||% list()
    },
    # (the computed SELECT items the query gives: per item that is not a
    # star, its columns or NULL; sql_duck_rows())
    proj = if (proj) g$items,
    # (the parts of the query of a computed statement, numbered as `params`:
    # its condition and its item columns, for the query of its run,
    # sql_duck_run_proj())
    wsql = g$sql,
    isql = if (!is.null(g)) isql,
    # (CTE parent step when reading a pending computed table in the same run)
    cte_parent = if (!is.null(cte)) cte$step,
    cte_src_cols = if (!is.null(cte)) cte$cols,
    # the lineage of the new table: the registration its rows are taken
    # from, their positions there and the conditions that select them
    root = e,
    root_name = root,
    pos = lin$pos,
    conds = all_conds,
    keys = keys,
    # (the conditions of the table read, when it comes through its lineage)
    parent_keys = lin$keys,
    # (the registration name `sql` reads: still the root's when it runs,
    # sql_duck_check_phys())
    phys = e$phys,
    # (the columns of the table read its conditions name: their values must
    # be the root's, sql_duck_passthrough())
    vars = vars,
    # (the parts of the condition evaluated in R and the name of their frame,
    # sql_duck_rcols_put())
    rcols = if (length(g$rcols)) g$rcols,
    rx_name = if (length(g$rcols)) rcols$name
  )
}

# The parts of a WHERE condition of one table evaluated in R
# (sql_duck_rcol()): list(name, type_of), the name of the frame of their
# values for this statement and the type of a part from the metadata of the
# columns (sql_select_shape()'s typing).
sql_duck_rcol_spec <- function(eng, src, d, col_map, meta_len, items) {
  s <- eng$session$sql
  s$rx_n <- (s$rx_n %||% 0L) + 1L
  quals <- src$alias %||% src$member %||% src$name
  tname <- src$member %||% src$name
  dn <- if (!is.null(col_map)) names(col_map) else names(d)
  tctx <- NULL
  type_of <- function(e) {
    if (is.null(tctx)) {
      mcols <- vector("list", length(dn))
      for (j in seq_along(dn)) {
        v <- if (!is.null(col_map)) unname(col_map[[dn[j]]]) else dn[j]
        mcols[[j]] <- list(
          id = paste0(".m", j),
          name = dn[j],
          disp = dn[j],
          quals = quals,
          tname = tname,
          type = if (is.character(d[[v]])) "char" else "num",
          len = meta_len[[v]] %||% meta_default(d[[v]])
        )
      }
      tctx <<- sql_shape_ctx(mcols, items, allow_alias = FALSE)
    }
    sql_shape_type(e, tctx)
  }
  list(name = paste0("sasonr_rx_", s$rx_n), type_of = type_of)
}

# Evaluate the parts of a plan's WHERE condition that run in R over the rows
# of `ctx` (every row of the table, in order) and register their values with
# the row numbers as the frame the plan's query joins (sql_duck_rcol()); a
# value DuckDB cannot read as it is fails loud, or with `soft` gives FALSE
# (nothing is registered: the caller evaluates the condition in R).
sql_duck_rcols_put <- function(eng, plan, ctx, n, line = NULL, soft = FALSE) {
  cols <- list(r0 = seq_len(n))
  for (k in seq_along(plan$rcols)) {
    rc <- plan$rcols[[k]]
    v <- sql_eval(rc$expr, ctx)
    if (length(v) == 1L && n != 1L) {
      v <- rep_len(v, n)
    }
    if (length(v) != n || (rc$type == "char") != is.character(v)) {
      rlang::abort(
        "internal error: a part of a PROC SQL WHERE condition evaluated in R has another shape"
      )
    }
    info <- sql_duck_col_info(v)
    if (!isTRUE(info$ok)) {
      if (soft) {
        return(FALSE)
      }
      abort_unsupported(
        paste0(
          "a value of a part of a PROC SQL WHERE condition with a byte below the blank ",
          "or a number below the smallest normal number"
        ),
        line
      )
    }
    cols[[paste0("_rx", k)]] <- info$vec
    if (rc$type == "num") {
      cols[[paste0("_rxm", k)]] <- if (isTRUE(info$mc)) info$rank else rep(NA_integer_, n)
    }
  }
  s <- eng$session$sql
  sql_duck_register(s, sql_duck(eng), plan$rx_name, vctrs::new_data_frame(cols, n = n))
  invisible(TRUE)
}

# Release the frame of sql_duck_rcols_put() and the statements that read it.
sql_duck_rcols_drop <- function(eng, plan) {
  s <- eng$session$sql
  sql_duck_release_stmts(s, plan$rx_name)
  if (!is.null(s$con)) {
    try(sql_duck_unregister(s$con, plan$rx_name, s), silent = TRUE)
  }
  invisible()
}

# A condition as one string: its SQL and its constants (doubles exactly, as
# hexadecimal; character constants are ASCII or UTF-8 text, sql_duck_chr_ok()).
sql_duck_cond_key <- function(c) {
  p <- vapply(c$params, function(v) if (is.character(v)) v else sprintf("%a", v), "")
  paste(c(c$sql, p), collapse = "\001")
}

# The cache of the SQL of WHERE conditions of a session (`sql`: its SQL
# environment), made once per column encoding, operator and constant: the
# SQL of a condition is a
# function of the encoding of its column (kind, missing-value ranks or not,
# its number j: the names c<j> and m<j>) and of its operator and constant
# only (sql_duck_cond_sql()), so an entry is the same for every
# registration with that encoding; a column registered with another
# encoding (another kind, or ranks once it has missing values) has another
# key.  Bounded: past 4096 conditions the cache starts again.
sql_duck_cond_cache <- function(sql) {
  cache <- sql$cond_cache
  if (is.null(cache) || cache$.n >= 4096L) {
    cache <- new.env(parent = emptyenv())
    # (the number of conditions held)
    cache$.n <- 0L
    sql$cond_cache <- cache
  }
  cache
}

# A condition list(var, op, value) on a column with encoding `info`:
# list(sql, params, key), from the cache when it was made before.
sql_duck_cond_cached <- function(cache, c, info) {
  v <- c$value
  vk <- if (is.character(v)) {
    paste0("s", v)
  } else if (is.na(v)) {
    paste0("m", sas_miss_code(v))
  } else {
    sprintf("n%a", v)
  }
  key <- paste(info$kind, info$mc, info$j, c$op, vk, sep = "\001")
  hit <- cache[[key]]
  if (!is.null(hit)) {
    return(hit)
  }
  params <- new.env(parent = emptyenv())
  params$v <- list()
  out <- list(sql = sql_duck_cond_sql(c, info, params), params = unname(params$v))
  out$key <- sql_duck_cond_key(out)
  assign(key, out, envir = cache)
  cache$.n <- cache$.n + 1L
  out
}

# Whether the columns `vars` of the table of registration entry `e` hold the
# values of its root at the rows of its lineage (the rows a condition on them
# selects are then those of the same condition on the root).  Checked once
# per column, when a statement first needs it: a table selected by WHERE
# holds the values of the table read in its pass-through columns, but those
# are compared, not assumed (sql_duck_reg_adopt()).
sql_duck_passthrough <- function(e, vars) {
  src <- e$src
  if (is.null(src) || !all(vars %in% src$vars)) {
    return(FALSE)
  }
  ok <- e$pt
  for (v in setdiff(vars, names(ok))) {
    ok[[v]] <- identical(e$df[[v]], vctrs::vec_slice(src$root$df[[v]], src$pos))
  }
  e$pt <- ok
  all(unlist(ok[vars]))
}

# At most this many conditions select a table from the table it comes from;
# a table selected with more is the start of a new lineage (its own
# registration), so the query of a statement stays bounded however long the
# chain of statements is (§3: no super-linear work).
sql_duck_lineage_max <- 8L

# The lineage of WORK member `name` (data frame `d`) when a WHERE statement
# selected it and the columns `vars` hold the values of the table it comes
# from: list(root, root_name, pos, conds), or NULL.  `root`: the registration
# entry of that table (still its current member), `pos`: the positions there
# of the rows of `d`, `conds`: the conditions (list(sql, params)) that
# selected them.
sql_duck_lineage <- function(eng, name, d, vars) {
  e <- eng$session$sql$reg[[name]]
  lin <- e$lin
  if (is.null(lin) || !identical(e$addr, rlang::obj_address(d))) {
    return(NULL)
  }
  r <- lin$root
  cur <- get0(lin$root_name, envir = eng$session$work, inherits = FALSE)
  if (isTRUE(r$dead) || is.null(cur) || !identical(r$addr, rlang::obj_address(cur))) {
    # (the table it came from was replaced: the lineage goes)
    e$lin <- NULL
    return(NULL)
  }
  if (!sql_duck_passthrough(e, vars)) {
    return(NULL)
  }
  lin
}

# Equality joins of two WORK tables (see the top of the file).
sql_duck_route_join <- function(eng, q) {
  if (
    !identical(q$node, "select") ||
      length(q$group) ||
      !is.null(q$having) ||
      length(q$order) ||
      isTRUE(q$distinct)
  ) {
    return(NULL)
  }
  from <- q$from
  if (length(from) == 2L && !is.null(q$where)) {
    srcs <- from
    conds <- sql_conjuncts(q$where)
  } else if (
    length(from) == 1L &&
      identical(from[[1]]$kind, "join") &&
      from[[1]]$type %in% c("inner", "left") &&
      is.null(q$where) &&
      !is.null(from[[1]]$on)
  ) {
    srcs <- list(from[[1]]$lhs, from[[1]]$rhs)
    conds <- sql_conjuncts(from[[1]]$on)
  } else {
    return(NULL)
  }
  ds <- lapply(srcs, sql_duck_work_src, eng = eng)
  if (any(vapply(ds, is.null, logical(1)))) {
    return(NULL)
  }
  quals <- vapply(srcs, function(s) s$alias %||% s$member %||% s$name, "")
  if (quals[1] == quals[2]) {
    return(NULL)
  }
  # the side (1, 2) and variable a column reference names, or NULL
  side_var <- function(e) {
    if (!identical(e$node, "col")) {
      return(NULL)
    }
    hits <- lapply(ds, function(d) which(names(d) == e$name))
    if (!is.null(e$table)) {
      k <- match(e$table, quals)
      if (is.na(k) || length(hits[[k]]) != 1L) {
        return(NULL)
      }
      return(list(side = k, var = e$name))
    }
    n <- lengths(hits)
    if (sum(n) != 1L) {
      return(NULL)
    }
    list(side = which(n == 1L), var = e$name)
  }
  if (!sql_duck_items_sides(q$items, quals, side_var)) {
    return(NULL)
  }
  keys <- list()
  for (cnd in conds) {
    if (!identical(cnd$node, "compare") || cnd$op != "=" || isTRUE(cnd$colon)) {
      return(NULL)
    }
    a <- side_var(cnd$lhs)
    b <- side_var(cnd$rhs)
    if (is.null(a) || is.null(b) || a$side == b$side) {
      return(NULL)
    }
    if (a$side == 2L) {
      t <- a
      a <- b
      b <- t
    }
    keys[[length(keys) + 1L]] <- c(a$var, b$var)
  }
  if (length(keys) == 0L) {
    return(NULL)
  }
  names <- vapply(srcs, `[[`, "", "name")
  e1 <- sql_duck_reg_entry(eng, names[1], unique(vapply(keys, `[`, "", 1L)))
  e2 <- sql_duck_reg_entry(eng, names[2], unique(vapply(keys, `[`, "", 2L)))
  on <- character(length(keys))
  enc <- list()
  for (k in seq_along(keys)) {
    i1 <- e1$cols[[keys[[k]][1]]]
    i2 <- e2$cols[[keys[[k]][2]]]
    if (!isTRUE(i1$ok) || !isTRUE(i2$ok) || i1$kind != i2$kind) {
      return(NULL)
    }
    on[k] <- sql_duck_key_sql(i1, i2)
    enc <- c(enc, list(sql_duck_key_enc(i1, "l")))
  }
  type <- if (length(from) == 1L) from[[1]]$type else "inner"
  list(
    kind = "join",
    type = type,
    tables = names,
    n = c(nrow(ds[[1]]), nrow(ds[[2]])),
    nkeys = length(keys),
    from = paste0(
      e1$phys,
      if (type == "left") " l LEFT JOIN " else " l JOIN ",
      e2$phys,
      " r ON ",
      paste(on, collapse = " AND ")
    ),
    # the left table's keys in the order of the conditions, encoded for
    # equality and SAS order (sql_duck_key_enc())
    keys = unlist(enc)
  )
}

# A key of the left table (`t`) as the expressions that sort and group it in
# the SAS order: a number by the rank of its missing value (99 for a number, so
# that missing values come first) and its value with -0 as 0; a character
# value without trailing blanks (bytes 0x20-0x7F only: byte order).
sql_duck_key_enc <- function(info, t) {
  col <- sprintf("%s.c%d", t, info$j)
  if (info$kind == "char") {
    return(col)
  }
  if (!info$mc) {
    return(c("99", sprintf("%s + 0", col)))
  }
  m <- sprintf("%s.m%d", t, info$j)
  c(sprintf("coalesce(%s, 99)", m), sprintf("CASE WHEN %s IS NULL THEN %s + 0 ELSE 0 END", m, col))
}

# One equality of join keys (`i1` of the left table, `i2` of the right one).
sql_duck_key_sql <- function(i1, i2, a = "l", b = "r") {
  l <- paste0(a, ".c", i1$j)
  r <- paste0(b, ".c", i2$j)
  if (i1$kind == "char") {
    return(sprintf("%s = %s", l, r))
  }
  # numbers: -0 as 0 (x + 0); missing values by their rank, NULL as value
  val <- function(col, info, t) {
    if (info$mc) {
      sprintf("(CASE WHEN %s.m%d IS NULL THEN %s + 0 END)", t, info$j, col)
    } else {
      sprintf("(%s + 0)", col)
    }
  }
  rank <- function(info, t) if (info$mc) sprintf("coalesce(%s.m%d, -1)", t, info$j) else "-1"
  sprintf(
    "%s IS NOT DISTINCT FROM %s AND %s = %s",
    val(l, i1, a),
    val(r, i2, b),
    rank(i1, a),
    rank(i2, b)
  )
}

# The query shapes covered (see the top of the file).
sql_duck_shape <- function(q, eng = NULL) {
  # (without WHERE: a statement with computed SELECT items, ORDER BY,
  # DISTINCT, FROM options, or INOBS/OUTOBS)
  if (!identical(q$node, "select") || length(q$from) != 1L) {
    return(FALSE)
  }
  src <- q$from[[1]]
  if (!identical(src$kind, "table")) {
    return(FALSE)
  }
  has_extra <- length(src$options) > 0L ||
    (!is.null(eng) && (!is.null(eng$sql_opts$inobs) || !is.null(eng$sql_opts$outobs)))
  if (
    is.null(q$where) &&
      sql_duck_items_plain(q$items) &&
      !length(q$order) &&
      !isTRUE(q$distinct) &&
      !has_extra
  ) {
    return(FALSE)
  }
  if (length(q$group) || !is.null(q$having)) {
    return(FALSE)
  }
  # `*` of the table, its columns and computed items (sql_duck_expr.R)
  star_ok <- vapply(q$items, function(it) !isTRUE(it$star) || is.null(it$table), logical(1))
  all(star_ok) && !is.null(sql_duck_item_cols(q$items))
}

# A constant operand: a number, a missing value, a signed number or a string.
sql_duck_const <- function(e) {
  if (!is.list(e) || is.null(e$node)) {
    return(FALSE)
  }
  switch(
    e$node,
    num = identical(e$kind, "num"),
    missing = TRUE,
    str = is.character(e$value) && length(e$value) == 1L,
    unary = e$op %in% c("-", "+") && identical(e$arg$node, "num") && identical(e$arg$kind, "num"),
    FALSE
  )
}

# The value of a constant operand (sql_duck_const()).
sql_duck_const_value <- function(e) {
  switch(
    e$node,
    num = e$value,
    missing = sas_missing(e$code),
    str = e$value,
    unary = if (e$op == "-") -e$arg$value else e$arg$value
  )
}

# The conditions of `where` as list(var, op, value), or NULL when one is not
# covered.  `var_of`: the member's variable a column reference names.
sql_duck_conds <- function(where, var_of, d) {
  out <- list()
  for (cnd in sql_conjuncts(where)) {
    if (
      !identical(cnd$node, "compare") ||
        isTRUE(cnd$colon) ||
        !cnd$op %in% names(sql_duck_ops)
    ) {
      return(NULL)
    }
    op <- cnd$op
    col <- cnd$lhs
    k <- cnd$rhs
    if (!identical(col$node, "col")) {
      col <- cnd$rhs
      k <- cnd$lhs
      op <- sql_duck_flip[[op]]
    }
    var <- var_of(col)
    if (is.null(var) || !sql_duck_const(k)) {
      return(NULL)
    }
    v <- sql_duck_const_value(k)
    if (length(v) != 1L || is.character(v) != is.character(d[[var]])) {
      return(NULL)
    }
    if (
      if (is.character(v)) !sql_duck_chr_ok(v, wide = TRUE) else !is.double(v) || has_subnormal(v)
    ) {
      return(NULL)
    }
    out[[length(out) + 1L]] <- list(var = var, op = op, value = v)
  }
  out
}

# SQL generation --------------------------------------------------------------

# One condition as DuckDB SQL; `params` collects the constants.
sql_duck_cond_sql <- function(
  c,
  info,
  params,
  col = paste0("c", info$j),
  mc = if (info$mc) paste0("m", info$j)
) {
  op <- sql_duck_ops[[c$op]]
  if (info$kind == "char") {
    params$v <- c(params$v, list(chr_rtrim(c$value)))
    return(sprintf("%s %s ?", col, op))
  }
  v <- as.double(c$value)
  if (is.na(v)) {
    rank <- sas_miss_code(v)
    lhs <- if (!is.null(mc)) sprintf("coalesce(%s, 100)", mc) else "100"
    return(sprintf("(%s %s %d)", lhs, op, rank))
  }
  params$v <- c(params$v, list(v))
  if (is.null(mc)) {
    return(sprintf("%s %s ?", col, op))
  }
  # a missing value is lower than any number
  if (c$op %in% c("<", "<=", "^=")) {
    sprintf("(%s IS NOT NULL OR %s %s ?)", mc, col, op)
  } else {
    sprintf("(%s IS NULL AND %s %s ?)", mc, col, op)
  }
}

# Execution -------------------------------------------------------------------

# The row numbers of the plan's rows (sql_from_where()).
sql_duck_rows <- function(eng, plan, rel) {
  if (nrow(rel$data) != plan$n) {
    rlang::abort("internal error: the PROC SQL DuckDB plan does not read the table it was made for")
  }
  # (the rows the query of its run selected: sql_duck_flush())
  given <- eng$sql_duck_given
  hint <- NULL
  pos_root <- NULL
  eng$sql_duck_vals <- NULL
  if (is.list(given) && isTRUE(given$proj)) {
    # (a computed statement: its rows and the values of its computed items,
    # sql_duck_run_proj())
    eng$sql_duck_vals <- given$vals
    pos_root <- given$pos_root
    given <- given$r
  } else if (is.list(given)) {
    # (the scan gave the places among the rows of the set of the table read
    # too, sql_duck_scan(): they are the places in that table when its rows
    # are those of that set)
    hint <- given
    given <- given$r
  }
  recheck <- FALSE
  eng$sql_duck_ordered <- NULL
  if (is.null(given)) {
    sql_duck_check_phys(plan)
    res <- sql_duck_get(eng, plan$sql, plan$params, plan$root)
    # (a computed condition with a row its value may not be the R path's
    # on: the R path's WHERE decides over the rows returned, sql_from_where())
    recheck <- isTRUE(plan$bad) && any(res$b %in% TRUE)
    r0 <- vctrs::vec_cast(res$r0, integer())
    if ((isTRUE(plan$ordered) || isTRUE(plan$distinct)) && !recheck) {
      # DuckDB already returned rows in exact SAS DISTINCT / ORDER BY order
      o <- NULL
      given <- r0
      if (isTRUE(plan$ordered)) {
        eng$sql_duck_ordered <- list(
          r0 = r0,
          by_row = isTRUE(plan$by_row)
        )
      }
    } else {
      o <- if (is.unsorted(r0)) order(r0, method = "radix")
      given <- if (is.null(o)) r0 else r0[o]
    }
    # the values of the computed SELECT items (sql_select()), in the order of
    # the rows; none when the R path's WHERE decides over the rows
    if (!is.null(plan$proj) && !recheck) {
      eng$sql_duck_vals <- sql_duck_proj_vals(plan$proj, res, o)
    }
    res <- NULL
  }
  r <- given
  # (positions in the table the lineage reads: the rows of the table read
  # are those positions of its own rows)
  keep <- if (is.null(plan$pos)) {
    r
  } else if (!is.null(hint) && identical(plan$pos, hint$pos)) {
    hint$keep
  } else {
    sql_duck_pos_match(r, plan$pos)
  }
  if (anyNA(keep)) {
    rlang::abort(
      "internal error: the PROC SQL DuckDB lineage selects a row its table does not have"
    )
  }
  # (the rows in the root, kept for the new table's entry:
  # sql_duck_reg_adopt(); none when the R path decides or rows were reordered)
  eng$sql_duck_pos <- if (
    !recheck &&
      !isTRUE(plan$ordered) &&
      !isTRUE(plan$distinct) &&
      !isTRUE(plan$skip_ds_opts) &&
      !isTRUE(plan$has_limit) &&
      !isTRUE(plan$root$external)
  ) {
    pos_root %||% r
  }
  if (recheck) {
    attr(keep, "recheck") <- TRUE
  }
  keep
}

# The rows of the join of the plan in their final order (sql_join_rels()):
# list(l, r, dup), the row numbers of the left and right table (NA: an
# unmatched row of a LEFT JOIN).  `st`: the static part of the order rule
# (sql_eqjoin_inner_static() / sql_eqjoin_outer_static()).  When it is known,
# the rows come in the SAS order unless the data part of the rule fails
# (`dup`: a probe row with several matches, an outer join with rows of equal
# keys); otherwise, and then, in the order the R path gives them (left row,
# then right row).
sql_duck_join_rows <- function(eng, plan, l, r, nkeys, nresidual, st) {
  tab <- function(rel) if (length(rel$cols)) rel$cols[[1]]$src_table else NA_character_
  if (
    nkeys != plan$nkeys ||
      nresidual != 0L ||
      nrow(l$data) != plan$n[1] ||
      nrow(r$data) != plan$n[2] ||
      !identical(c(tab(l), tab(r)), plan$tables)
  ) {
    rlang::abort("internal error: the PROC SQL DuckDB plan does not read the join it was made for")
  }
  # One query per join (a window query or a second query to check the data
  # part of the rule cost more to plan than the join itself): the pairs in the
  # SAS order, and the check on the pairs returned (sql_duck_join_check()).
  if (plan$type == "inner" || !isTRUE(st$known)) {
    # (the order of row numbers: the pairs as DuckDB makes them, in any
    # order, put in the total order of (row number, other row number) in R,
    # sql_duck_pair_order(): a sort in DuckDB costs more than one pass that
    # places each pair by its row number when that row number is unique)
    res <- sql_duck_get(eng, paste0("SELECT l.r0 AS lr, r.r0 AS rr FROM ", plan$from))
    lr <- vctrs::vec_cast(res$lr, integer())
    rr <- vctrs::vec_cast(res$rr, integer())
    res <- NULL
    probe_r <- isTRUE(st$known) && identical(st$probe, "r")
    po <- if (probe_r) {
      sql_duck_pair_order(rr, lr, plan$n[2])
    } else {
      sql_duck_pair_order(lr, rr, plan$n[1])
    }
    # (the data part of the rule fails when the probe row number repeats:
    # the order is then not known, a deferred shape, sql_query_ordered())
    dup <- isTRUE(st$known) && po$dup
    if (is.null(po$o)) {
      return(list(l = lr, r = rr, dup = dup))
    }
    return(list(l = lr[po$o], r = rr[po$o], dup = dup))
  }
  # (a LEFT JOIN whose order is known: in the order of its keys)
  sel <- paste0(
    ", ",
    paste(sprintf("%s AS k%d", plan$keys, seq_along(plan$keys)), collapse = ", ")
  )
  o <- paste0(paste(sprintf("k%d", seq_along(plan$keys)), collapse = ", "), ", lr, rr")
  sql <- paste0("SELECT l.r0 AS lr, r.r0 AS rr", sel, " FROM ", plan$from, " ORDER BY ", o)
  res <- sql_duck_get(eng, sql)
  lr <- vctrs::vec_cast(res$lr, integer())
  rr <- vctrs::vec_cast(res$rr, integer())
  # (when the check fails the order is not known: sql_query_ordered())
  list(l = lr, r = rr, dup = sql_duck_join_check(plan, res, lr))
}

# The order of pairs (`a`, `b`: row numbers, `a` of a table of `n` rows, no
# NA in `a`) by `a`, then `b`: list(o, dup), the permutation (NULL: the
# pairs are in that order) and whether `a` repeats.  Each pair is placed by
# its `a` in one pass over the table's rows when no `a` repeats (`b` then
# decides nothing); otherwise a radix sort.
sql_duck_pair_order <- function(a, b, n) {
  if (identical(is.unsorted(a, strictly = TRUE), FALSE)) {
    if (length(a) && (a[1L] < 1L || a[length(a)] > n)) {
      rlang::abort("internal error: a PROC SQL DuckDB join returned a row its table does not have")
    }
    return(list(o = NULL, dup = FALSE))
  }
  if (length(a) && min(a) < 1L) {
    rlang::abort("internal error: a PROC SQL DuckDB join returned a row its table does not have")
  }
  p <- integer(n)
  p[a] <- seq_along(a)
  if (length(p) != n) {
    rlang::abort("internal error: a PROC SQL DuckDB join returned a row its table does not have")
  }
  o <- p[p != 0L]
  p <- NULL
  if (length(o) == length(a)) {
    return(list(o = o, dup = FALSE))
  }
  list(o = order(a, b, na.last = TRUE, method = "radix"), dup = TRUE)
}

# The data part of the order rule of a LEFT JOIN (sql_join_order.R) on its
# pairs: TRUE when it fails, that is rows with equal keys: a left row with
# several matches or two left rows with equal keys (every left row is in the
# result; when each is there once, the keys returned are those of the left
# table).  (An inner join: a probe row with several matches,
# sql_duck_pair_order().)
sql_duck_join_check <- function(plan, res, lr) {
  if (vctrs::vec_duplicate_any(lr)) {
    return(TRUE)
  }
  if (length(lr) != plan$n[1]) {
    rlang::abort("internal error: the PROC SQL DuckDB left join does not return each left row")
  }
  k <- res[sprintf("k%d", seq_along(plan$keys))]
  vctrs::vec_duplicate_any(vctrs::new_data_frame(unclass(k), n = nrow(res)))
}

# Registration of WORK data sets ----------------------------------------------

# The bounds of the numbers of column `v` (values `x`) of registration entry
# `e` (sql_duck_bounds()), computed once per registered version.
sql_duck_col_bounds <- function(e, v, x) {
  bd <- e$bds[[v]]
  if (is.null(bd)) {
    bd <- sql_duck_bounds(x)
    e$bds[[v]] <- bd
  }
  bd
}

# The class of character values `u` (distinct, without NA) in DuckDB:
# "ascii" (printable ASCII), "utf8" (valid UTF-8 with bytes above 0x7F; the
# session encoding is UTF-8, and character values compare by their bytes,
# which is DuckDB's order) or "" (not covered: a byte below the blank, whose order against
# the blank padding the byte order of values without their trailing blanks
# does not give, or values in another encoding).
sql_duck_chr_class <- function(u) {
  if (!length(u)) {
    return("ascii")
  }
  enc <- Encoding(u)
  if (any(enc != "unknown" & enc != "UTF-8")) {
    return("")
  }
  b <- charToRaw(paste(u, collapse = ""))
  if (any(b < as.raw(0x20))) {
    return("")
  }
  if (!any(b > as.raw(0x7f))) {
    return("ascii")
  }
  if (!all(validUTF8(u)) || any(enc == "unknown" & !isTRUE(l10n_info()$`UTF-8`))) {
    return("")
  }
  "utf8"
}

# Character values DuckDB reads as they are, no NA: printable ASCII, or with
# `wide`, also UTF-8 text (sql_duck_chr_class()); `u`: the distinct values of
# `x`.
sql_duck_chr_ok <- function(x, u = kit::funique(x), wide = FALSE) {
  if (!is.character(x) || is.object(x) || anyNA(u)) {
    return(FALSE)
  }
  cl <- sql_duck_chr_class(u)
  identical(cl, "ascii") || (wide && identical(cl, "utf8"))
}

# A column of a registered version: list(ok, kind, mc, vec, rank); `vec`: the
# values registered (character values without their trailing blanks, once per
# version).  A character NA is the blank value (SAS character values are never
# missing, chr_blank_na()); `wide`: values with bytes above 0x7F.
sql_duck_col_info <- function(x) {
  if (is.character(x)) {
    if (is.object(x)) {
      return(list(ok = FALSE))
    }
    if (anyNA(x)) {
      x[is.na(x)] <- ""
    }
    u <- kit::funique(x)
    cl <- sql_duck_chr_class(u)
    if (!nzchar(cl)) {
      return(list(ok = FALSE))
    }
    has_trail <- any(endsWith(u, " "))
    vec <- if (has_trail) chr_rtrim(x) else x
    has_blank <- if (has_trail) any(!nzchar(chr_rtrim(u))) else any(!nzchar(u))
    nc <- if (length(u)) nchar(u) else integer()
    min_len <- if (length(nc)) min(nc) else NA_integer_
    uniform_len <- if (length(nc) && min_len == max(nc)) min_len else NA_integer_
    return(list(
      ok = TRUE,
      kind = "char",
      mc = FALSE,
      vec = vec,
      has_trail = has_trail,
      has_blank = has_blank,
      min_len = min_len,
      uniform_len = uniform_len,
      wide = identical(cl, "utf8")
    ))
  }
  if (!is.double(x) || is.object(x) || has_subnormal(x)) {
    return(list(ok = FALSE))
  }
  if (!anyNA(x)) {
    return(list(ok = TRUE, kind = "num", mc = FALSE, vec = x))
  }
  list(ok = TRUE, kind = "num", mc = TRUE, vec = x, rank = sas_miss_code(x))
}

sql_duck_reg <- function(session) {
  sql <- session$sql
  if (is.null(sql$reg)) {
    sql$reg <- new.env(parent = emptyenv())
    sql$reg_n <- 0L
    # the registered members in the order sql_duck_sweep() visits them
    sql$reg_queue <- character()
    sql$reg_pos <- 1L
    sql$reg_live <- 0L
    sql$sweep_checks <- 0L
  }
  sql$reg
}

# Unregister the version of WORK member `name` (dropped or replaced).
sql_duck_forget <- function(session, name) {
  sql <- session$sql
  reg <- sql$reg
  if (is.null(reg) || is.null(e <- reg[[name]])) {
    return(invisible())
  }
  if (isTRUE(e$on_duck) && !is.null(sql$con)) {
    sql_duck_release_stmts(sql, e$phys)
    try(sql_duck_unregister(sql$con, e$phys, sql), silent = TRUE)
  }
  # (the lineages that read it end: sql_duck_lineage(); the tables selected
  # from it let it go, so that its data frame and encoded columns are freed)
  e$dead <- TRUE
  for (dep in e$deps) {
    de <- reg[[dep]]
    if (!is.null(de) && identical(de$src$root, e)) {
      de$src <- NULL
      de$take <- NULL
      de$lin <- NULL
      de$pt <- NULL
    }
  }
  e$deps <- NULL
  e$df <- NULL
  e$vecs <- NULL
  rm(list = name, envir = reg)
  sql$reg_live <- sql$reg_live - 1L
  invisible()
}

# Forget the registered versions that are no longer the member of WORK (a
# DATA step or another procedure replaced or deleted it), before each step
# (engine_exec_steps()).  Each call looks at `budget` registered members, in
# turn, so the work per step stays constant however many members are
# registered (§3: no super-linear work); a replaced version is released within
# (registered members / budget) steps.  A registration is checked against its
# member anyway when a statement uses it (sql_duck_reg_entry()).
sql_duck_sweep <- function(session, budget = 8L) {
  sql <- session$sql
  reg <- sql$reg
  if (is.null(reg) || !length(sql$reg_queue)) {
    return(invisible())
  }
  # (names of forgotten or registered-again members pile up: compact the
  # queue when it is twice the members registered, amortised O(1) per call)
  if (length(sql$reg_queue) > 2L * max(sql$reg_live, 4L)) {
    sql$reg_queue <- ls(reg, all.names = TRUE, sorted = FALSE)
    sql$reg_pos <- 1L
    if (!length(sql$reg_queue)) {
      return(invisible())
    }
  }
  q <- sql$reg_queue
  n <- length(q)
  pos <- sql$reg_pos
  for (i in seq_len(min(budget, n))) {
    name <- q[[pos]]
    pos <- if (pos >= n) 1L else pos + 1L
    e <- reg[[name]]
    if (is.null(e) || isTRUE(e$external)) {
      next
    }
    sql$sweep_checks <- sql$sweep_checks + 1L
    d <- get0(name, envir = session$work, inherits = FALSE)
    if (is.null(d) || !identical(rlang::obj_address(d), e$addr)) {
      sql_duck_forget(session, name)
    }
  }
  sql$reg_pos <- pos
  invisible()
}

# The registration of the current version of WORK member `name` (or external
# read-only frame `df`, e.g. SASHELP) with (at least) the columns `vars`: an
# environment with `phys` (the DuckDB name) and `cols` (variable -> list(ok,
# kind, mc, j)).  The registered frame holds the member's own vectors (no copy)
# and the row number `r0`; it is registered again (O(1)) only when a column is
# added.
sql_duck_reg_entry <- function(eng, name, vars, df = NULL) {
  session <- eng$session
  reg <- sql_duck_reg(session)
  d <- if (is.null(df)) get(name, envir = session$work, inherits = FALSE) else df
  e <- reg[[name]]
  # (a version the member no longer is: replaced since it was registered)
  if (!is.null(e) && !identical(e$addr, rlang::obj_address(d))) {
    sql_duck_forget(session, name)
    e <- NULL
  }
  if (is.null(e)) {
    e <- new.env(parent = emptyenv())
    e$addr <- rlang::obj_address(d)
    e$external <- !is.null(df)
    # (keeps the version alive, so that its address names it)
    e$df <- d
    e$cols <- list()
    e$vecs <- list(r0 = seq_len(nrow(d)))
    e$phys <- NULL
    assign(name, e, envir = reg)
    sql <- session$sql
    sql$reg_live <- sql$reg_live + 1L
    env_append_vec(sql, "reg_queue", name)
  }
  # (the columns of a table selected by WHERE are taken over from the table
  # it was selected from when it is first registered: sql_duck_reg_adopt())
  if (is.null(e$phys) && !is.null(e$take)) {
    sql_duck_reg_take(e)
  }
  new <- setdiff(vars, names(e$cols))
  if (length(new) == 0L && !is.null(e$phys)) {
    return(e)
  }
  for (v in new) {
    info <- sql_duck_col_info(d[[v]])
    if (isTRUE(info$ok)) {
      info$j <- length(e$cols) + 1L
      e$vecs[[paste0("c", info$j)]] <- info$vec
      if (info$mc) {
        e$vecs[[paste0("m", info$j)]] <- info$rank
      }
      info$rank <- NULL
      info$vec <- NULL
    }
    e$cols[[v]] <- info
  }
  sql <- session$sql
  if (isTRUE(e$on_duck)) {
    if (length(sql$pend)) {
      # (the queries of statements waiting for their run name it: released
      # after the run, sql_duck_flush())
      env_append_vec(sql, "pend_release", e$phys)
    } else {
      sql_duck_release_stmts(sql, e$phys)
      try(sql_duck_unregister(sql_duck(eng), e$phys, sql), silent = TRUE)
    }
  }
  # (registered with DuckDB by the next query, sql_duck_reg_wait(): the
  # statements of a run that add columns to a table register it once)
  sql$reg_n <- sql$reg_n + 1L
  e$phys <- paste0("sasonr_w", sql$reg_n)
  e$on_duck <- FALSE
  env_append(sql, "reg_wait", e)
  e
}

# A WHERE plan whose own query runs reads the registration its root has now:
# a root registered again since the plan was made (a column added by a later
# statement of its run) has another name (sql_duck_reg_entry()), and the
# query would read a name that is no longer registered.
sql_duck_check_phys <- function(plan) {
  if (!identical(plan$phys, plan$root$phys)) {
    rlang::abort(
      "internal error: a PROC SQL DuckDB plan reads a registration its table no longer has"
    )
  }
  invisible()
}

# Register with DuckDB the registration entries that wait for it (named, not
# registered yet, sql_duck_reg_entry()), before a query reads them; an entry
# released in the meantime is not registered.
sql_duck_reg_wait <- function(eng) {
  sql <- eng$session$sql
  wait <- sql$reg_wait
  sql$reg_wait <- NULL
  con <- NULL
  for (e in wait) {
    if (isTRUE(e$on_duck) || isTRUE(e$dead) || is.null(e$vecs) || is.null(e$phys)) {
      next
    }
    con <- con %||% sql_duck(eng)
    sql_duck_register(sql, con, e$phys, vctrs::new_data_frame(e$vecs, n = length(e$vecs$r0)))
    e$on_duck <- TRUE
  }
  invisible()
}

# The table a WHERE statement (`plan`) selected, just stored as WORK member
# `name`: its rows are rows `pos` of the plan's root (the registered table
# the query read).  Its entry records, in one check per column, the columns
# that hold the root's values of those rows unchanged (pass-through columns,
# attributes included):
# - `take`: the root entry, the positions and those columns, from which the
#   encoded columns of the new table are taken when a statement first
#   registers it (sql_duck_reg_take(); the encoding of a subset is the subset
#   of the encoding: trailing blanks removed per value, missing-value ranks
#   per value, no new byte, NA or subnormal);
# - `lin`: its lineage (sql_duck_lineage()), while the conditions that
#   select it stay within sql_duck_lineage_max.
# Nothing is registered with DuckDB here.
sql_duck_reg_adopt <- function(eng, name, plan, pos) {
  session <- eng$session
  d <- get0(name, envir = session$work, inherits = FALSE)
  reg <- sql_duck_reg(session)
  r <- plan$root
  if (
    is.null(d) ||
      !is.null(reg[[name]]) ||
      grepl(".", name, fixed = TRUE) ||
      is.null(r) ||
      is.null(r$df) ||
      !is.integer(pos) ||
      length(pos) != nrow(d)
  ) {
    return(invisible())
  }
  # (the columns that may hold the root's values: compared when a statement
  # needs them, sql_duck_passthrough())
  vars <- intersect(names(d), names(r$df))
  if (!length(vars)) {
    return(invisible())
  }
  e <- new.env(parent = emptyenv())
  e$addr <- rlang::obj_address(d)
  e$df <- d
  e$cols <- list()
  e$vecs <- list(r0 = seq_len(nrow(d)))
  e$phys <- NULL
  e$src <- list(root = r, pos = pos, vars = vars)
  e$take <- TRUE
  # (a column the table read held as the root's values and that this
  # statement passed on with the same type and length holds them too: its
  # values are those of the table read at the rows selected, made again by
  # the same length (an idempotent cut and pad), so they are not compared
  # again; sql_duck_passthrough())
  # (computed SELECT items: every column is compared)
  e$pt <- if (isTRUE(plan$plain)) sql_duck_pt_inherited(session, plan$table, name, r, vars)
  e$lin <- if (
    !isTRUE(r$dead) && !length(plan$rcols) && length(plan$conds) <= sql_duck_lineage_max
  ) {
    list(
      root = r,
      root_name = plan$root_name,
      pos = pos,
      conds = plan$conds,
      keys = plan$keys,
      vars = vars
    )
  }
  assign(name, e, envir = reg)
  # (the root releases it when it goes: sql_duck_forget())
  env_append_vec(r, "deps", name)
  sql <- session$sql
  sql$reg_live <- sql$reg_live + 1L
  env_append_vec(sql, "reg_queue", name)
  invisible()
}

# The pass-through columns (`vars`) table `name` takes over from the table
# `from` it was selected from by WHERE, when `from` holds the values of root
# `r` in them (checked: its `pt`): those of the same type and length in both.
sql_duck_pt_inherited <- function(session, from, name, r, vars) {
  p <- session$sql$reg[[from]]
  if (is.null(p) || !identical(p$src$root, r) || !length(p$pt)) {
    return(NULL)
  }
  d <- get0(from, envir = session$work, inherits = FALSE)
  if (is.null(d) || !identical(p$addr, rlang::obj_address(d))) {
    return(NULL)
  }
  mp <- session$meta[[from]]
  mn <- session$meta[[name]]
  out <- list()
  for (v in vars) {
    if (
      isTRUE(p$pt[[v]]) &&
        identical(mp$type[[v]], mn$type[[v]]) &&
        identical(mp$len[[v]], mn$len[[v]]) &&
        !is.null(mn$type[[v]])
    ) {
      out[[v]] <- TRUE
    }
  }
  if (length(out)) out
}

# Before the first registration of entry `e`: take over the encoded columns
# of its pass-through columns that its root has registered
# (sql_duck_reg_adopt()), once.
sql_duck_reg_take <- function(e) {
  e$take <- NULL
  tk <- e$src
  r <- tk$root
  for (v in intersect(tk$vars, names(r$cols))) {
    info <- r$cols[[v]]
    if (!isTRUE(info$ok) || !sql_duck_passthrough(e, v)) {
      next
    }
    j <- length(e$cols) + 1L
    e$vecs[[paste0("c", j)]] <- vctrs::vec_slice(r$vecs[[paste0("c", info$j)]], tk$pos)
    if (info$mc) {
      e$vecs[[paste0("m", j)]] <- vctrs::vec_slice(r$vecs[[paste0("m", info$j)]], tk$pos)
    }
    info$j <- j
    e$cols[[v]] <- info
  }
  invisible()
}
