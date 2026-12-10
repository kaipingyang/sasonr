# PROC SQL execution: queries (FROM / joins / WHERE / GROUP BY / HAVING /
# SELECT / DISTINCT / ORDER BY / set operations) and statements (SELECT,
# CREATE TABLE/VIEW, INSERT, UPDATE, DELETE, DROP, ALTER).
#
# Scalar expressions are evaluated in R with the DATA step runtime
# (sql_expr.R); DuckDB computes join candidate pairs and grouped aggregates
# (sql_runtime.R). Result rows are in a defined order where the query defines
# one (ORDER BY, DISTINCT, GROUP BY, set operators without ALL, single-table
# scans);
# results of joins without ORDER BY are flagged as unordered.

# Relations -----------------------------------------------------------------------

sql_blank <- function(c, n) if (c$type == "char") rep(strrep(" ", c$len), n) else rep(NA_real_, n)

# The tibble of the columns `cols` (a named list) with `n` rows, as
# tibble::as_tibble(cols, .rows = n) gives it.  Its checks (names, column
# types, recycling) change nothing for vectors of `n` values without names
# or dimensions under distinct names; those columns are put together
# directly (the checks cost a statement more than its rows do).
sql_tibble <- function(cols, n) {
  nm <- names(cols)
  plain <- !is.null(nm) &&
    !anyNA(nm) &&
    all(nzchar(nm)) &&
    !anyDuplicated(nm) &&
    all(vapply(
      cols,
      function(x) is.atomic(x) && length(x) == n && is.null(names(x)) && is.null(dim(x)),
      logical(1),
      USE.NAMES = FALSE
    ))
  if (plain) tibble::new_tibble(cols, nrow = n) else tibble::as_tibble(cols, .rows = n)
}

sql_rel_rows <- function(rel, idx) {
  # (one slice per column: `[` on a tibble checks the index per call)
  cols <- lapply(unclass(rel$data), vctrs::vec_slice, i = idx)
  if (anyNA(idx)) {
    miss <- is.na(idx)
    for (c in rel$cols) {
      if (c$type == "char") cols[[c$id]][miss] <- strrep(" ", c$len)
    }
  }
  d <- tibble::new_tibble(cols, nrow = length(idx))
  list(data = d, cols = rel$cols, ordered = rel$ordered, src = rel$src)
}

sql_empty_rel <- function(n = 1L) {
  list(data = tibble::tibble(.rows = n), cols = list(), ordered = TRUE)
}

# A WORK data set (or view) as a relation, with data set options applied.
# While a subquery runs once per row (eng$sql_tab_cache, sql_lower_subquery()),
# a relation built without writing to the log is kept and used again.
sql_table_rel <- function(src, eng, outer) {
  # (the relation of a table source depends on the source node alone: its
  # WHERE= data set option and a view are evaluated without the enclosing
  # queries, sql_table_rel_build(), so no outer value is part of the key)
  cache <- eng$sql_tab_cache
  if (is.null(cache)) {
    return(sql_table_rel_build(src, eng, outer))
  }
  for (it in cache$items) {
    if (identical(it$src, src)) {
      return(it$rel)
    }
  }
  n0 <- log_mark(eng)
  rel <- sql_table_rel_build(src, eng, outer)
  if (log_mark(eng) == n0) {
    cache$items[[length(cache$items) + 1L]] <- list(src = src, rel = rel)
  }
  rel
}

sql_table_rel_build <- function(src, eng, outer) {
  name <- src$name
  # the correlation name; the member name also qualifies its columns when no
  # table of the scope has it as correlation name (sql_col_match())
  quals <- src$alias %||% src$member %||% name
  dict <- sql_dict_name(src$libref, name)
  if (!is.null(dict)) {
    dd <- sql_dict_data(eng, dict, src$line)
    d <- dd$data
    m <- dd$meta
    o <- src$options
  } else if (identical(src$libref, "sashelp")) {
    # members of the SASHELP store (R/sashelp.R: options(sasonr.sashelp_dir));
    # a missing member fails loud inside sashelp_member()
    d <- sashelp_member(name, src$line)
    m <- meta_from_df(d)
    sm <- attr(d, "sashelp_meta")
    # the declared lengths of the SASHELP columns (DICTIONARY.COLUMNS), not
    # the longest value
    if (!is.null(sm)) {
      for (i in seq_len(nrow(sm))) {
        m$len[[tolower(sm$name[i])]] <- vctrs::vec_cast(sm$length[i], integer())
      }
    }
    o <- src$options
  } else {
    if (!is.null(eng$session$views[[name]])) {
      res <- sql_inner_result(sql_query(eng$session$views[[name]], eng), eng)
      res$cols <- lapply(res$cols, function(c) {
        c$quals <- quals
        c$tname <- name
        c
      })
      return(res)
    }
    d <- get0(name, envir = eng$session$work, inherits = FALSE)
    if (is.null(d)) {
      abort_runtime(paste0("File WORK.", toupper(name), ".DATA does not exist."), src$line)
    }
    m <- eng$session$meta[[name]] %||% meta_from_df(d)
    o <- src$options
  }
  if (!is.null(o$in_var)) {
    abort_unsupported("IN= in PROC SQL", src$line)
  }
  # KEEP=/DROP=/RENAME=: the input role of the data set option component
  plan <- ds_in_plan(names(d), o, name, src$line, sql = TRUE)
  vars <- plan$vars
  out_names <- plan$names
  inobs <- eng$sql_opts$inobs
  cols <- list()
  data <- list()
  for (j in seq_along(vars)) {
    v <- vars[j]
    id <- sql_new_id(eng)
    char <- is.character(d[[v]])
    cols[[j]] <- list(
      id = id,
      name = out_names[j],
      disp = if (out_names[j] == v) (m$disp[[v]] %||% v) else out_names[j],
      quals = quals,
      tname = src$member %||% name,
      type = if (char) "char" else "num",
      len = m$len[[v]] %||% meta_default(d[[v]]),
      format = m$formats[[v]],
      informat = m$informats[[v]],
      label = m$labels[[v]],
      src_table = name
    )
    data[[id]] <- d[[v]]
  }
  # `src`: the single data set read in its stored order, with its sort flag
  # (PROC SQL keeps that order within GROUP BY groups only when the data set
  # is flagged as sorted by the group columns)
  rel <- list(
    data = sql_tibble(data, nrow(d)),
    cols = cols,
    ordered = TRUE,
    src = list(
      name = name,
      sortedby = m[["sortedby", exact = TRUE]],
      # (sql_order_input_sorted())
      sort_trusted = isTRUE(m$sort_trust) && is.null(dict) && length(o) == 0L,
      var_of = stats::setNames(vars, vapply(cols, `[[`, "", "id"))
    )
  )
  if (!isTRUE(eng$sql_duck_skip_ds_opts)) {
    if (!is.null(o$where)) {
      ctx <- sql_ctx(eng, rel)
      keep <- sas_true(sql_eval(sql_from_ds_expr(o$where, rel), ctx))
      rel <- sql_rel_rows(rel, which(keep))
    }
  }
  # a WORK data set read whole, without data set options: its number of
  # observations and record length (sql_join_rels(); any later selection of
  # rows by sql_rel_rows() drops `base`)
  if (
    is.null(dict) &&
      (is.null(src$libref) || identical(tolower(src$libref), "work")) &&
      length(o) == 0L
  ) {
    rel$base <- list(
      nobs = nrow(d),
      recl = sum(vapply(cols, function(c) as.integer(c$len), 1L)),
      # sort information (sql_join_sorted(); `src` is dropped before a join)
      sorted = !is.null(m[["sortedby", exact = TRUE]])
    )
  }
  if (!isTRUE(eng$sql_duck_skip_ds_opts)) {
    # FIRSTOBS=/OBS= on the rows after WHERE=, then INOBS=
    if (!is.null(o$firstobs) || !is.null(o$obs)) {
      rel <- sql_rel_rows(rel, ds_obs_rows(nrow(rel$data), o$firstobs, o$obs))
    }
    if (!is.null(inobs) && nrow(rel$data) > inobs) {
      rel <- sql_rel_rows(rel, seq_len(inobs))
    }
  }
  rel
}

# A WHERE= data set option is a DATA step expression: turn its variables into
# column references.
sql_from_ds_expr <- function(e, rel) {
  if (!is.list(e)) {
    return(e)
  }
  if (identical(e$node, "var")) {
    return(list(node = "col", table = NULL, name = e$name, text = e$text, line = e$line))
  }
  if (identical(e$node, "in")) {
    e$node <- "in_list"
  }
  for (k in names(e)) {
    if (is.list(e[[k]])) e[[k]] <- sql_from_ds_expr(e[[k]], rel)
  }
  e
}

sql_source_rel <- function(src, eng, outer) {
  switch(
    src$kind,
    table = sql_table_rel(src, eng, outer),
    subquery = {
      res <- sql_inner_result(sql_query(src$query, eng), eng)
      quals <- src$alias %||% character()
      res$cols <- lapply(res$cols, function(c) {
        c$quals <- quals
        c$inline <- TRUE
        c
      })
      res
    },
    join = sql_tree_rel(sql_source_tree(src, eng, outer), eng, outer)
  )
}

# A FROM item before any join is built: a table or subquery as `rel`; a join
# as its operands (`lhs`, `rhs`), the join (`join`) and its ON condition.
sql_source_tree <- function(src, eng, outer) {
  if (identical(src$kind, "join")) {
    return(list(
      join = src,
      on = src$on,
      lhs = sql_source_tree(src$lhs, eng, outer),
      rhs = sql_source_tree(src$rhs, eng, outer)
    ))
  }
  list(rel = sql_source_rel(src, eng, outer))
}

sql_tree_cols <- function(t) {
  if (is.null(t$join)) t$rel$cols else c(sql_tree_cols(t$lhs), sql_tree_cols(t$rhs))
}

# Bind the column references of the ON conditions of a FROM item (operands
# first: the order in which the conditions are written).
sql_tree_bind <- function(t, errs) {
  if (is.null(t$join)) {
    return(t)
  }
  t$lhs <- sql_tree_bind(t$lhs, errs)
  t$rhs <- sql_tree_bind(t$rhs, errs)
  t$on <- sql_bind_cols(t$on, sql_named_cols(sql_tree_cols(t)), errs, "on")
  t
}

# `cols` with their names read once (attribute `col_names`, passed to
# sql_col_match() for every reference).
sql_named_cols <- function(cols) {
  structure(cols, col_names = vapply(cols, function(c) c$name, ""))
}

sql_tree_rel <- function(t, eng, outer, qt = NULL) {
  if (is.null(t$join)) {
    return(t$rel)
  }
  l <- sql_tree_rel(t$lhs, eng, outer, qt)
  r <- sql_tree_rel(t$rhs, eng, outer, qt)
  sql_join_rels(l, r, t$join$type, sql_conjuncts(t$on), eng, outer, qt)
}

# Name resolution of one query level, before any join is built. Each column
# reference outside subqueries that names a column of `cols` gets that
# column's id; a reference that names more than one column is an ERROR,
# collected in `errs` (PROC SQL reports every such reference of the
# statement). References that name no column here (columns of an enclosing
# query, SELECT aliases) are left to sql_resolve_col().
sql_bind_cols <- function(e, cols, errs, clause) {
  if (!is.list(e)) {
    return(e)
  }
  if (is.null(e$node)) {
    for (k in seq_along(e)) {
      if (is.list(e[[k]])) e[[k]] <- sql_bind_cols(e[[k]], cols, errs, clause)
    }
    return(e)
  }
  if (e$node == "col") {
    if (!is.null(e$id)) {
      return(e)
    }
    hit <- sql_col_match(cols, e$name, e$table, attr(cols, "col_names"))
    miss <- sql_missing_msg(e, hit)
    if (length(hit) > 1 || !is.null(miss)) {
      errs$n <- errs$n + 1L
      errs$msgs[[errs$n]] <- list(
        msg = miss %||% sql_ambiguous_msg(e, hit),
        line = e$line,
        clause = clause,
        kind = if (is.null(miss)) "ambiguous" else "missing"
      )
    } else if (length(hit) == 1) {
      e$id <- cols[[hit]]$id
    } else {
      # not a column of this level: of an enclosing query, a SELECT alias, or
      # not found (sql_raise_errs())
      errs$unres[[length(errs$unres) + 1L]] <- list(e = e, clause = clause)
    }
    return(e)
  }
  if (e$node == "calc") {
    return(e)
  }
  if (e$node %in% c("subq", "exists")) {
    errs$subq <- TRUE
    return(e)
  }
  if (e$node %in% c("in_subq", "quant")) {
    errs$subq <- TRUE
    e$lhs <- sql_bind_cols(e$lhs, cols, errs, clause)
    return(e)
  }
  for (k in names(e)) {
    if (is.list(e[[k]])) e[[k]] <- sql_bind_cols(e[[k]], cols, errs, clause)
  }
  e
}

sql_new_errs <- function() {
  errs <- new.env(parent = emptyenv())
  errs$n <- 0L
  errs$msgs <- list()
  errs$subq <- FALSE
  errs$unres <- list()
  errs
}

# The references of the SELECT list, GROUP BY, HAVING and ORDER BY of `q`
# (checked only: they are resolved again when they are evaluated).
sql_check_refs <- function(q, cols, errs) {
  # a `t.*` that names no table is reported later, where it was before
  items <- tryCatch(
    sql_expand_items(q$items, list(cols = cols)),
    sasonr_syntax_error = function(e) NULL
  )
  if (is.null(items)) {
    return(invisible())
  }
  item_errs <- integer(length(items))
  for (k in seq_along(items)) {
    n0 <- errs$n
    sql_bind_cols(items[[k]]$expr, cols, errs, "select")
    item_errs[k] <- errs$n - n0
  }
  # the SELECT item a GROUP BY / ORDER BY item names (position, alias, or for
  # ORDER BY the name of a result column); NA when it names none
  named_item <- function(e, result_names) {
    if (identical(e$node, "num")) {
      k <- e$value
      return(
        if (is.numeric(k) && k == trunc(k) && k >= 1 && k <= length(items)) as.integer(k) else 0L
      )
    }
    if (identical(e$node, "unary") && identical(e$arg$node, "num")) {
      return(0L)
    }
    if (identical(e$node, "calc")) {
      k <- which(vapply(items, function(it) identical(it$alias, e$name), logical(1)))
      return(if (length(k)) k[1] else 0L)
    }
    if (identical(e$node, "col") && is.null(e$table)) {
      if (!result_names && length(sql_col_match(cols, e$name)) > 0) {
        return(NA_integer_)
      }
      k <- which(vapply(
        items,
        function(it) {
          identical(it$alias, e$name) ||
            (result_names &&
              is.null(it$alias) &&
              identical(it$expr$node, "col") &&
              identical(it$expr$name, e$name))
        },
        logical(1)
      ))
      return(if (length(k)) k[1] else NA_integer_)
    }
    NA_integer_
  }
  check_item <- function(e, clause, result_names) {
    k <- named_item(e, result_names)
    if (is.na(k)) {
      sql_bind_cols(e, cols, errs, clause)
    } else if (k > 0 && item_errs[k] > 0) {
      abort_unsupported(
        paste0(
          "a ",
          toupper(clause),
          " item naming a SELECT item with an ambiguous column reference"
        ),
        e$line
      )
    }
  }
  for (g in q$group) {
    check_item(g, "group by", result_names = FALSE)
  }
  sql_bind_cols(q$having, cols, errs, "having")
  for (o in q$order) {
    check_item(o$expr, "order by", result_names = TRUE)
  }
  invisible()
}

# Raise the collected ERRORs of a query level: the first as the condition,
# the others as further ERROR lines.
sql_raise_errs <- function(errs, q, outer) {
  if (errs$n == 0) {
    return(invisible())
  }
  m <- errs$msgs
  line <- m[[1]]$line
  missing <- vapply(m, `[[`, "", "kind") == "missing"
  if (any(missing & vapply(m, `[[`, "", "clause") %in% c("on", "group by", "having"))) {
    abort_unsupported("a column missing from a correlation name in ON, GROUP BY or HAVING", line)
  }
  if (any(missing) && length(m) > 1) {
    abort_unsupported("a column missing from a correlation name beside other column ERRORs", line)
  }
  # a reference found nowhere is reported after the ambiguous ones
  notfound <- character()
  aliases <- unlist(lapply(q$items, `[[`, "alias"))
  for (u in errs$unres) {
    e <- u$e
    o <- outer
    found <- FALSE
    while (!is.null(o) && !found) {
      hit <- sql_col_match(o$rel$cols, e$name, e$table)
      if (!is.null(attr(hit, "missing"))) {
        abort_unsupported(
          "a column missing from a table of an enclosing query beside column ERRORs",
          line
        )
      }
      found <- length(hit) > 0
      o <- o$outer
    }
    if (found) {
      next
    }
    if (!is.null(e$table) || !u$clause %in% c("select", "where") || e$name %in% aliases) {
      abort_unsupported("a column reference that is not found beside ambiguous references", line)
    }
    notfound <- union(notfound, e$text %||% e$name)
  }
  if (length(notfound) > 1) {
    abort_unsupported("several columns that are not found beside ambiguous references", line)
  }
  # the ERRORs that subqueries of the statement would add, and the order of
  # the ERRORs of different GROUP BY / HAVING / ORDER BY clauses, are not known
  if (errs$subq) {
    abort_unsupported("an ambiguous column reference in a query with subqueries", line)
  }
  late <- Filter(function(x) x$clause %in% c("group by", "having", "order by"), m)
  if (
    length(unique(vapply(late, `[[`, "", "clause"))) > 1 &&
      length(unique(vapply(late, `[[`, "", "msg"))) > 1
  ) {
    abort_unsupported(
      "ambiguous column references in more than one of GROUP BY, HAVING and ORDER BY",
      line
    )
  }
  sasonr_abort(
    paste("Syntax error:", m[[1]]$msg),
    "sasonr_syntax_error",
    line,
    sas_also = c(
      if (length(m) > 1) paste0("ERROR: ", vapply(m[-1], `[[`, "", "msg")),
      if (length(notfound)) {
        paste0(
          "ERROR: The following columns were not found in the contributing tables: ",
          notfound,
          "."
        )
      }
    )
  )
}

sql_conjuncts <- function(e) {
  if (is.null(e)) {
    return(list())
  }
  if (e$node == "binary" && e$op == "and" && !isTRUE(e$paren)) {
    return(c(sql_conjuncts(e$lhs), sql_conjuncts(e$rhs)))
  }
  if (e$node == "binary" && e$op == "and") {
    return(c(sql_conjuncts(e$lhs), sql_conjuncts(e$rhs)))
  }
  list(e)
}

sql_and_all <- function(es) {
  if (length(es) == 0) {
    return(NULL)
  }
  Reduce(function(a, b) list(node = "binary", op = "and", lhs = a, rhs = b, line = a$line), es)
}

# Which side (l / r / both / none) the columns of an expression come from.
sql_expr_side <- function(e, lcols, rcols) {
  lids <- vapply(lcols, `[[`, "", "id")
  rids <- vapply(rcols, `[[`, "", "id")
  sides <- character()
  ok <- TRUE
  sql_walk(e, function(x) {
    if (x$node %in% c("subq", "exists", "in_subq", "quant", "calc")) {
      ok <<- FALSE
    }
    if (x$node == "col") {
      if (!is.null(x$id)) {
        hl <- x$id %in% lids
        hr <- x$id %in% rids
      } else {
        hl <- length(sql_col_match(lcols, x$name, x$table)) > 0
        hr <- length(sql_col_match(rcols, x$name, x$table)) > 0
      }
      if (hl && hr) {
        ok <<- FALSE
      }
      if (hl) {
        sides <<- c(sides, "l")
      }
      if (hr) {
        sides <<- c(sides, "r")
      }
      if (!hl && !hr) ok <<- FALSE
    }
    TRUE
  })
  if (!ok) {
    return("other")
  }
  sides <- unique(sides)
  if (length(sides) == 0) {
    "none"
  } else if (length(sides) == 2) {
    "both"
  } else {
    sides
  }
}

# Join two relations. `conds` are the ON conjuncts (or pushed-down WHERE
# conjuncts for inner/cross joins).
sql_join_rels <- function(l, r, type, conds, eng, outer, qt = NULL) {
  keys_l <- list()
  keys_r <- list()
  key_cols <- logical()
  key_ids <- character()
  residual <- list()
  lctx <- sql_ctx(eng, l, outer, qt = qt)
  rctx <- sql_ctx(eng, r, outer, qt = qt)
  for (cnd in conds) {
    if (cnd$node == "compare" && cnd$op == "=" && !isTRUE(cnd$colon)) {
      sl <- sql_expr_side(cnd$lhs, l$cols, r$cols)
      sr <- sql_expr_side(cnd$rhs, l$cols, r$cols)
      pair <- NULL
      if (sl == "l" && sr == "r") {
        pair <- list(cnd$lhs, cnd$rhs)
      }
      if (sl == "r" && sr == "l") {
        pair <- list(cnd$rhs, cnd$lhs)
      }
      if (!is.null(pair)) {
        kl <- sql_eval(pair[[1]], lctx)
        kr <- sql_eval(pair[[2]], rctx)
        if (is.character(kl) != is.character(kr)) {
          abort_syntax(
            "Expression using equals (=) has components that are of different data types.",
            cnd$line
          )
        }
        keys_l <- c(keys_l, list(kl))
        keys_r <- c(keys_r, list(kr))
        key_cols <- c(key_cols, pair[[1]]$node == "col" && pair[[2]]$node == "col")
        key_ids <- c(
          key_ids,
          if (pair[[1]]$node == "col") pair[[1]]$id %||% NA_character_ else NA_character_
        )
        next
      }
    }
    residual <- c(residual, list(cnd))
  }
  nl <- nrow(l$data)
  nr <- nrow(r$data)
  # the columns a LEFT JOIN (a merge join) leaves its rows sorted by: the
  # left table's keys (sql_order_presorted())
  merge_ids <- function(known) {
    if (known && type == "left" && length(key_ids) && !anyNA(key_ids)) key_ids
  }
  # the SAS order of the rows of an equality join (sql_join_order.R)
  sas_order_of <- function(li, ri, li0 = li, ri0 = ri) {
    sql_eqjoin_sas_order(
      l,
      r,
      li,
      ri,
      type,
      keys_l,
      keys_r,
      key_cols,
      qt$join_refs,
      conds,
      lctx,
      rctx,
      li0,
      ri0
    )
  }
  # a statement routed to DuckDB: one query gives the pairs (sql_duck.R),
  # put in the SAS order here
  if (!is.null(eng$sql_duck_join) && length(keys_l) > 0) {
    rows <- sql_duck_join_rows(eng, eng$sql_duck_join, l, r, length(keys_l), length(residual))
    ord <- sas_order_of(rows$l, rows$r)
    known <- sql_eqjoin_apply(eng, ord)
    li <- rows$l
    ri <- rows$r
    if (known) {
      li <- li[ord$o]
      ri <- ri[ord$o]
    }
    return(sql_joined_rel(l, r, li, ri, ordered = known, sorted_ids = merge_ids(known)))
  }
  # `pr`: the candidate pairs (NULL: every pair, left row by left row)
  pr <- if (length(keys_l) > 0) sql_duck_pairs(eng, keys_l, keys_r)
  pr0 <- pr
  if (length(residual) > 0) {
    pr <- sql_join_filter(l, r, pr, sql_and_all(residual), eng, outer, qt)
  } else if (is.null(pr)) {
    pr <- list(l = rep(seq_len(nl), each = nr), r = rep(seq_len(nr), times = nl))
  }
  li <- pr$l
  ri <- pr$r
  if (type %in% c("left", "full")) {
    miss <- setdiff(seq_len(nl), li)
    li <- c(li, miss)
    ri <- c(ri, rep(NA_integer_, length(miss)))
  }
  if (type %in% c("right", "full")) {
    miss <- setdiff(seq_len(nr), ri)
    li <- c(li, rep(NA_integer_, length(miss)))
    ri <- c(ri, miss)
  }
  # the SAS order: an equality join (sql_eqjoin_sas_order()), or a nested
  # loop (sql_nested_order())
  ord <- if (length(keys_l) > 0) {
    sas_order_of(li, ri, pr0$l, pr0$r)
  } else {
    sql_nested_order(l, r, li, ri, type, qt$join_refs, conds, lctx, rctx)
  }
  known <- sql_eqjoin_apply(eng, ord)
  if (known) {
    li <- li[ord$o]
    ri <- ri[ord$o]
  }
  sql_joined_rel(l, r, li, ri, ordered = known, sorted_ids = merge_ids(known))
}

# Flag the order of an equality join as not known (sql_query_ordered()), or
# TRUE when it is.
sql_eqjoin_apply <- function(eng, ord) {
  if (!ord$known) {
    eng$sql_join_order_unknown <- TRUE
    eng$sql_join_order_why <- ord$why
  }
  ord$known
}

sql_joined_rel <- function(l, r, li, ri, ordered = FALSE, sorted_ids = NULL) {
  a <- sql_rel_rows(l, li)
  b <- sql_rel_rows(r, ri)
  data <- tibble::new_tibble(c(unclass(a$data), unclass(b$data)), nrow = length(li))
  list(data = data, cols = c(l$cols, r$cols), ordered = ordered, sas_sorted_ids = sorted_ids)
}

# The candidate pairs `pr` of a join (NULL: all nl x nr pairs in left-row
# order) that satisfy `cond`. The pairs are evaluated in blocks of at most
# getOption("sasonr.sql_join_block") rows, so the product is never built as
# a whole; a condition with subqueries or MONOTONIC(), or one whose
# evaluation writes a NOTE, is evaluated over all pairs at once.
sql_join_filter <- function(l, r, pr, cond, eng, outer, qt = NULL) {
  nl <- nrow(l$data)
  nr <- nrow(r$data)
  total <- if (is.null(pr)) nl * nr else length(pr$l)
  all_pairs <- function() {
    pr %||% list(l = rep(seq_len(nl), each = nr), r = rep(seq_len(nr), times = nl))
  }
  block <- getOption("sasonr.sql_join_block", 1048576)
  if (total == 0 || total <= block || !sql_cond_blockable(cond)) {
    return(sql_join_filter_all(l, r, all_pairs(), cond, eng, outer, qt))
  }
  res <- sql_join_filter_blocks(l, r, pr, cond, eng, outer, block, qt)
  # the NOTEs are those of one evaluation over all pairs
  res %||% sql_join_filter_all(l, r, all_pairs(), cond, eng, outer, qt)
}

# Can a join condition be evaluated block by block (no subquery, no
# MONOTONIC())?
sql_cond_blockable <- function(cond) {
  ok <- TRUE
  sql_walk(cond, function(x) {
    if (
      x$node %in%
        c("subq", "exists", "in_subq", "quant") ||
        (x$node == "call" && x$name == "monotonic")
    ) {
      ok <<- FALSE
    }
    ok
  })
  ok
}

# The pairs `p` that satisfy `cond`, evaluated at once. Without pairs the
# condition is not evaluated; its references to the columns of an enclosing
# query are still resolved (sql_note_outer_refs()).
sql_join_filter_all <- function(l, r, p, cond, eng, outer, qt = NULL) {
  if (!length(p$l)) {
    sql_note_outer_refs(
      cond,
      sql_ctx(eng, sql_joined_rel(l, r, integer(), integer()), outer, qt = qt)
    )
    return(p)
  }
  cand <- sql_joined_rel(l, r, p$l, p$r)
  keep <- sas_true(sql_eval(cond, sql_ctx(eng, cand, outer, qt = qt)))
  list(l = p$l[keep], r = p$r[keep])
}

# The pairs that satisfy `cond`, block by block; NULL when an evaluation
# writes a NOTE (the caller evaluates all pairs at once instead).
sql_join_filter_blocks <- function(l, r, pr, cond, eng, outer, block, qt = NULL) {
  nl <- nrow(l$data)
  nr <- nrow(r$data)
  acc <- new.env(parent = emptyenv())
  acc$notes <- character()
  acc$math <- 0L
  per <- max(1L, block %/% nr)
  starts <- if (is.null(pr)) seq.int(1L, nl, by = per) else seq.int(1L, length(pr$l), by = block)
  out_l <- vector("list", length(starts))
  out_r <- vector("list", length(starts))
  for (k in seq_along(starts)) {
    if (is.null(pr)) {
      rows <- seq.int(starts[k], min(nl, starts[k] + per - 1L))
      li <- rep(rows, each = nr)
      ri <- rep(seq_len(nr), times = length(rows))
    } else {
      idx <- seq.int(starts[k], min(length(pr$l), starts[k] + block - 1L))
      li <- pr$l[idx]
      ri <- pr$r[idx]
    }
    ctx <- sql_ctx(eng, sql_joined_rel(l, r, li, ri), outer, qt = qt)
    keep <- sas_true(sql_eval_lowered(sql_lower(cond, ctx), ctx, acc = acc))
    if (length(acc$notes) || acc$math > 0L) {
      return(NULL)
    }
    out_l[[k]] <- li[keep]
    out_r[[k]] <- ri[keep]
  }
  list(
    l = vctrs::list_unchop(out_l, ptype = integer()),
    r = vctrs::list_unchop(out_r, ptype = integer())
  )
}

# A condition that is not evaluated (no rows): its references to the
# columns of enclosing queries are resolved all the same, so that a subquery
# knows it is correlated and which columns it reads (sql_corr_values()). A
# subquery inside the condition is not run: whether it reads enclosing
# columns is not known.
sql_note_outer_refs <- function(cond, ctx) {
  if (is.null(ctx$outer)) {
    return(invisible())
  }
  sql_walk(cond, function(x) {
    if (x$node %in% c("subq", "exists", "in_subq", "quant")) {
      o <- ctx$outer
      while (!is.null(o)) {
        o$corr_unknown <- TRUE
        o <- o$outer
      }
    }
    if (x$node == "col") {
      # (ambiguous names were reported before any join was built,
      # sql_from_items(); a name found nowhere is only an ERROR when the
      # condition is evaluated, which it is not here: such errors are dropped)
      tryCatch(sql_resolve_col(x, ctx), error = function(e) NULL)
    }
    TRUE
  })
  invisible()
}

# FROM, in two parts (sql_from_where()): the FROM items and the WHERE
# conjuncts; then the items joined. The column references of the query are
# resolved, and the ambiguous ones reported, before any join is built: the ON
# conditions first, then the SELECT list, WHERE, GROUP BY, HAVING and ORDER BY.

# The FROM items of a query as relations (joins inside an item built) and the
# WHERE conjuncts, after name resolution.
sql_from_items <- function(q, eng, outer, qt = NULL) {
  from <- q$from
  where <- q$where
  trees <- lapply(from, sql_source_tree, eng = eng, outer = outer)
  errs <- sql_new_errs()
  trees <- lapply(trees, sql_tree_bind, errs = errs)
  cols <- sql_named_cols(vctrs::list_unchop(
    lapply(trees, sql_tree_cols),
    ptype = list(),
    name_spec = rlang::zap()
  ))
  sql_check_refs(q, cols, errs)
  where <- sql_bind_cols(where, cols, errs, "where")
  # WHERE is reported after the SELECT list, before GROUP BY
  clause <- vapply(errs$msgs, `[[`, "", "clause")
  rank <- match(clause, c("on", "select", "where", "group by", "having", "order by"))
  errs$msgs <- errs$msgs[order(rank, seq_along(clause))]
  sql_raise_errs(errs, q, outer)
  # the columns the query reads from each table (the order of the rows of
  # its equality joins, sql_eqjoin_sas_order())
  if (!is.null(qt)) {
    qt$join_refs <- sql_join_query_refs(q, cols, where)
  }
  # a statement routed to DuckDB as a chain of joins (sql_duck_chain.R): one
  # query gives its rows, the WHERE applied
  if (
    !is.null(eng$sql_duck_chain) &&
      is.null(outer) &&
      length(trees) == 1L &&
      !is.null(trees[[1]]$join)
  ) {
    rel <- sql_duck_chain_rel(eng, eng$sql_duck_chain, trees[[1]], qt, outer)
    # (a computed WHERE with rows its value may not be the R path's on: the
    # WHERE over the rows returned, sql_duck_expr.R)
    rest <- if (isTRUE(rel$recheck)) sql_conjuncts(where) else list()
    rel$recheck <- NULL
    return(list(rels = list(rel), rest = rest))
  }
  rels <- lapply(trees, sql_tree_rel, eng = eng, outer = outer, qt = qt)
  list(rels = rels, rest = sql_conjuncts(where))
}

# The FROM items joined (equality conjuncts between them as join keys) and the
# remaining WHERE conjuncts.
# `move`: other WHERE conjuncts on the items joined so far are evaluated as
# conditions of that join (sql_join_filter(), in blocks of row pairs); only
# for conjuncts that cannot write a message (sql_push_down()).
sql_from_join <- function(rels, rest, from, eng, outer, move = FALSE, qt = NULL) {
  rel <- rels[[1]]
  # (a JOIN item has the order its joins give it, sql_join_rels())
  if (length(from) > 1) {
    rel$ordered <- FALSE
    rel$src <- NULL
  }
  for (k in seq_along(rels)[-1]) {
    r <- rels[[k]]
    use <- vapply(
      rest,
      function(cnd) {
        cnd$node == "compare" &&
          cnd$op == "=" &&
          !isTRUE(cnd$colon) &&
          setequal(
            c(sql_expr_side(cnd$lhs, rel$cols, r$cols), sql_expr_side(cnd$rhs, rel$cols, r$cols)),
            c("l", "r")
          )
      },
      logical(1)
    )
    if (move) {
      ids <- c(vapply(rel$cols, `[[`, "", "id"), vapply(r$cols, `[[`, "", "id"))
      use <- use | vapply(rest, sql_cond_within, logical(1), ids = ids)
    }
    rel <- sql_join_rels(rel, r, "inner", rest[use], eng, outer, qt)
    rest <- rest[!use]
  }
  list(rel = rel, where = sql_and_all(rest))
}

# Does a conjunct name columns of `ids` only (and at least one)?
sql_cond_within <- function(cnd, ids) {
  ok <- TRUE
  any_col <- FALSE
  sql_walk(cnd, function(x) {
    if (x$node == "col") {
      any_col <<- TRUE
      if (is.null(x$id) || !x$id %in% ids) ok <<- FALSE
    }
    ok
  })
  ok && any_col
}

# WHERE conjuncts that name the columns of one FROM item only (no subquery,
# CALCULATED, MONOTONIC() or column of an enclosing query) filter that item
# before the join. All or nothing: every such conjunct must evaluate on its
# item without a NOTE or an ERROR, and every other conjunct must be one that
# cannot write a message on fewer rows (comparisons and logical operators on
# columns and constants, no subnormal number in its columns); otherwise
# nothing is pushed (`pushed` FALSE).
sql_push_down <- function(rels, conds, eng, outer) {
  none <- list(rels = rels, rest = conds, pushed = FALSE)
  owner <- sql_col_owner(rels)
  own <- integer(length(conds))
  for (k in seq_along(conds)) {
    o <- sql_cond_owner(conds[[k]], owner)
    if (!is.na(o)) {
      own[k] <- o
    } else if (!sql_cond_quiet(conds[[k]], rels, owner)) {
      return(none)
    }
  }
  # (equality conjuncts between items are join keys in any case)
  if (!any(own > 0L) && all(vapply(conds, sql_is_col_key, logical(1)))) {
    return(none)
  }
  for (k in which(own > 0L)) {
    j <- own[k]
    hit <- sql_eval_quiet(conds[[k]], rels[[j]], eng, outer)
    if (is.null(hit)) {
      return(none)
    }
    base <- rels[[j]]$base
    rels[[j]] <- sql_rel_rows(rels[[j]], which(hit))
    # (the table filtered by conditions of its own: sql_eqjoin_sas_order())
    rels[[j]]$base <- base
  }
  list(rels = rels, rest = conds[own == 0L], pushed = TRUE)
}

# The FROM item index of each column id.
sql_col_owner <- function(rels) {
  ids <- lapply(rels, function(r) vapply(r$cols, `[[`, "", "id"))
  stats::setNames(
    vctrs::list_unchop(
      lapply(seq_along(rels), function(j) rep(j, length(ids[[j]]))),
      ptype = integer()
    ),
    vctrs::list_unchop(ids, ptype = character())
  )
}

# `column = column`
sql_is_col_key <- function(cnd) {
  cnd$node == "compare" &&
    cnd$op == "=" &&
    !isTRUE(cnd$colon) &&
    identical(cnd$lhs$node, "col") &&
    identical(cnd$rhs$node, "col")
}

# A condition evaluated on `rel` (TRUE / FALSE per row), or NULL when the
# evaluation writes a NOTE or raises an ERROR.
sql_eval_quiet <- function(cond, rel, eng, outer) {
  acc <- new.env(parent = emptyenv())
  acc$notes <- character()
  acc$math <- 0L
  ctx <- sql_ctx(eng, rel, outer)
  hit <- tryCatch(
    sas_true(sql_eval_lowered(sql_lower(cond, ctx), ctx, acc = acc)),
    error = function(e) NULL
  )
  if (is.null(hit) || length(acc$notes) || acc$math > 0L) NULL else hit
}

# The FROM item (index) whose columns a conjunct names, NA when it names
# none, several, or other things than columns of this query level, or has a
# subquery, CALCULATED or MONOTONIC().
sql_cond_owner <- function(cnd, owner) {
  ok <- TRUE
  own <- integer()
  sql_walk(cnd, function(x) {
    if (x$node %in% c("subq", "exists", "in_subq", "quant", "calc")) {
      ok <<- FALSE
    } else if (x$node == "call" && identical(x$name, "monotonic")) {
      ok <<- FALSE
    } else if (x$node == "col") {
      if (is.null(x$id) || is.na(owner[x$id])) {
        ok <<- FALSE
      } else {
        own <<- c(own, owner[[x$id]])
      }
    }
    ok
  })
  own <- unique(own)
  if (ok && length(own) == 1L) own else NA_integer_
}

# Can a conjunct write a message or raise an ERROR on some rows only? Not
# when it compares columns of this query level and constants (with AND, OR,
# NOT, IN lists, BETWEEN, IS MISSING) and no subnormal number is in those
# columns.
sql_cond_quiet <- function(cnd, rels, owner) {
  ok <- TRUE
  sql_walk(cnd, function(x) {
    quiet <- switch(
      x$node,
      col = !is.null(x$id) &&
        !is.na(owner[x$id]) &&
        {
          d <- rels[[owner[[x$id]]]]$data[[x$id]]
          # (sums and differences of numbers below 1e300 cannot overflow)
          !has_subnormal(d) && !(is.double(d) && any(abs(d) >= 1e300, na.rm = TRUE))
        },
      num = ,
      str = ,
      missing = ,
      compare = ,
      chain = ,
      in_list = ,
      between = ,
      is_missing = TRUE,
      binary = x$op %in% c("and", "or", "+", "-"),
      unary = x$op %in% c("not", "-", "+"),
      FALSE
    )
    if (!quiet) {
      ok <<- FALSE
    }
    ok
  })
  ok
}

# Queries ---------------------------------------------------------------------------

#' @noRd
sql_query <- function(q, eng, outer = NULL) {
  res <- if (q$node == "setop") sql_setop(q, eng, outer) else sql_select(q, eng, outer)
  if (q$node == "setop" && length(q$order) > 0) {
    res <- sql_order_result(res, q$order, q$line, eng, sql_query_has_join(q, eng))
  }
  res
}

# Does a query join tables (also in a FROM subquery, a view or a branch of a
# set operation)?  The rows of equal ORDER BY keys of a join come in an order
# not implemented (sql_order_ties_differ()).
sql_query_has_join <- function(q, eng) {
  if (identical(q$node, "setop")) {
    return(sql_query_has_join(q$lhs, eng) || sql_query_has_join(q$rhs, eng))
  }
  from <- q$from
  if (length(from) > 1L) {
    return(TRUE)
  }
  for (f in from) {
    if (identical(f$kind, "join")) {
      return(TRUE)
    }
    if (identical(f$kind, "subquery") && sql_query_has_join(f$query, eng)) {
      return(TRUE)
    }
    if (identical(f$kind, "table") && is.null(f$libref)) {
      v <- eng$session$views[[f$name]]
      if (!is.null(v) && sql_query_has_join(v, eng)) {
        return(TRUE)
      }
    }
  }
  FALSE
}

# The result of a query in FROM (or of a view) read by an enclosing query:
# rows whose order is not known (ORDER BY keys leaving different rows of a
# join equal) are unordered there (sql_query_ordered()).
sql_inner_result <- function(res, eng) {
  if (isTRUE(res$order_ties_unknown)) {
    res$ordered <- FALSE
    res$order_ties_unknown <- NULL
    eng$sql_join_order_unknown <- TRUE
    eng$sql_join_order_why <- "a PROC SQL query in FROM or a view whose ORDER BY keys leave different rows of a join equal"
  }
  if (!isTRUE(res$ordered) && isTRUE(res$remerge_order_unknown)) {
    res$remerge_order_unknown <- NULL
    eng$sql_join_order_unknown <- TRUE
    eng$sql_join_order_why <- "a PROC SQL query in FROM or a view that remerges a group of three rows or more"
  }
  res
}

sql_item_name <- function(it) {
  if (!is.null(it$alias)) {
    return(list(name = it$alias, disp = it$alias_text %||% it$alias))
  }
  if (it$expr$node == "col") {
    return(NULL)
  }
  list(name = "", disp = "")
}

# The columns of `t.*`: those of the table whose correlation name is `t`, else
# those of the table whose real name is `t` (sql_col_match()).
sql_star_cols <- function(cols, it) {
  corr <- Filter(function(c) it$table %in% c$quals, cols)
  if (length(corr) > 0) {
    return(corr)
  }
  real <- Filter(function(c) identical(c$tname, it$table), cols)
  if (length(unique(lapply(real, `[[`, "quals"))) > 1) {
    abort_unsupported(paste0(it$table, ".* naming more than one table by its real name"), it$line)
  }
  real
}

sql_expand_items <- function(items, rel) {
  out <- list()
  for (it in items) {
    if (!isTRUE(it$star)) {
      out <- c(out, list(it))
      next
    }
    cols <- if (is.null(it$table)) rel$cols else sql_star_cols(rel$cols, it)
    if (!is.null(it$table) && length(cols) == 0) {
      abort_syntax(
        paste0("Unresolved reference to table/correlation name ", it$table, "."),
        it$line
      )
    }
    for (c in cols) {
      out <- c(
        out,
        list(list(
          star = FALSE,
          expr = list(
            node = "col",
            table = NULL,
            name = c$name,
            text = c$disp,
            line = it$line,
            id = c$id
          ),
          alias = NULL,
          line = it$line,
          from_star = TRUE
        ))
      )
    }
  }
  out
}

# Columns referenced outside summary functions that are not GROUP BY items
# (they make the query remerge).
sql_col_id <- function(x, ctx) {
  if (!is.null(x$id)) {
    return(x$id)
  }
  m <- sql_col_match(ctx$rel$cols, x$name, x$table, sql_ctx_col_names(ctx))
  if (length(m) == 1) ctx$rel$cols[[m]]$id else NA_character_
}

# SAS decides by column: an item is a group key only when it is a GROUP BY
# column, or the GROUP BY names it (alias, CALCULATED or position); a GROUP BY
# expression does not make an identical SELECT expression a group key.
# `g`: the GROUP BY references (sql_group_refs()), made once per query.
sql_needs_remerge <- function(e, group, ctx, item_k = NULL, g = sql_group_refs(group, ctx)) {
  if (is.null(e)) {
    return(FALSE)
  }
  if (!is.null(item_k) && item_k %in% g$items) {
    return(FALSE)
  }
  galias <- g$alias
  gids <- g$ids
  hit <- FALSE
  sql_walk(e, function(x) {
    if (hit) {
      return(FALSE)
    }
    if (x$node == "call" && is_sql_agg(x)) {
      return(FALSE)
    }
    if (x$node == "col") {
      id <- sql_col_id(x, ctx)
      if (!is.na(id) && !id %in% gids) hit <<- TRUE
    }
    if (x$node == "calc") {
      if (x$name %in% galias) {
        return(FALSE)
      }
      it <- sql_find_item(ctx, x$name)
      if (!is.null(it) && sql_needs_remerge(it$expr, group, ctx, g = g)) {
        hit <<- TRUE
      }
      return(FALSE)
    }
    TRUE
  })
  hit
}

# The SELECT items GROUP BY names (position, alias), their aliases, and the
# ids of the columns GROUP BY names (sql_needs_remerge()).
sql_group_refs <- function(group, ctx) {
  items <- vctrs::list_unchop(
    lapply(group, attr, "item"),
    ptype = integer(),
    name_spec = rlang::zap()
  )
  list(
    items = items,
    alias = vctrs::list_unchop(
      lapply(ctx$items[items], `[[`, "alias"),
      ptype = character(),
      name_spec = rlang::zap()
    ),
    ids = vctrs::list_unchop(
      lapply(group, function(g) if (g$node == "col") sql_col_id(g, ctx)),
      ptype = character(),
      name_spec = rlang::zap()
    )
  )
}

# A GROUP BY / ORDER BY item that is a number: its column position, or NULL
# when the item is not a number.  A number with a fraction (1.5) or a
# negated number (-1) is the ERROR "<clause> clause requires a positive
# column number."; other spellings of a whole number (1.0, 1e0) fail loud.
# This ERROR does not start syntax-check mode at QUIT (sql_timing "syntax",
# errors.R).
sql_item_position <- function(e, clause) {
  bad <- function() {
    rlang::abort(
      paste0(
        "Syntax error: ",
        clause,
        " clause requires a positive column number. (SAS line ",
        e$line,
        ")"
      ),
      class = c("sasonr_syntax_error", "sasonr_error"),
      sas_line = e$line,
      sql_timing = "syntax"
    )
  }
  is_num <- function(x) identical(x$node, "num") && identical(x$kind, "num")
  if (identical(e$node, "unary") && identical(e$op, "-") && is_num(e$arg) && !isTRUE(e$arg$paren)) {
    bad()
  }
  if (!is_num(e)) {
    return(NULL)
  }
  txt <- e$text %||% ""
  if (grepl("^[0-9]+$", txt)) {
    return(as.integer(e$value))
  }
  if (e$value != trunc(e$value)) {
    bad()
  }
  abort_unsupported(paste0(clause, " column position written as ", txt), e$line)
}

# Resolve a GROUP BY / ORDER BY item that is a position or a SELECT alias.
sql_resolve_item_ref <- function(e, items, rel) {
  item <- function(k) structure(items[[k]]$expr, item = k)
  k <- sql_item_position(e, "GROUP BY")
  if (!is.null(k)) {
    if (k < 1 || k > length(items)) {
      abort_syntax(paste0("Invalid column position ", k, "."), e$line)
    }
    return(item(k))
  }
  alias <- NULL
  if (e$node == "col" && is.null(e$table) && length(sql_col_match(rel$cols, e$name)) == 0) {
    alias <- e$name
  }
  if (e$node == "calc") {
    alias <- e$name
  }
  if (!is.null(alias)) {
    for (k in seq_along(items)) {
      if (identical(items[[k]]$alias, alias)) return(item(k))
    }
  }
  e
}

# FROM and WHERE of a query: the rows and their context. WHERE conjuncts on
# one FROM item filter that item before the join (sql_push_down()). When the
# join and the rest of WHERE then write a log message or raise an ERROR, they
# are evaluated again over the unfiltered items, so that the messages are
# those of WHERE over the joined rows.
sql_from_where <- function(q, eng, outer) {
  # (one query-level state for WHERE, the joins and their ON conditions)
  qt <- sql_new_qt()
  prune_rel <- function(rel, need) {
    if (is.null(need) || length(rel$cols) <= length(need)) {
      return(rel)
    }
    keep_c <- vapply(rel$cols, function(c) c$name %in% need, logical(1))
    if (all(keep_c)) {
      return(rel)
    }
    cols <- rel$cols[keep_c]
    ids <- vapply(cols, `[[`, "", "id")
    list(
      data = tibble::new_tibble(unclass(rel$data)[ids], nrow = nrow(rel$data)),
      cols = cols,
      ordered = rel$ordered,
      src = rel$src
    )
  }
  finish <- function(fr) {
    rel <- fr$rel
    ctx <- sql_ctx(eng, rel, outer, items = q$items, qt = qt)
    if (identical(q$sql_duck$kind, "group")) {
      # (WHERE, FROM options, INOBS, and GROUP BY are evaluated together by
      # DuckDB in sql_select())
      return(list(rel = rel, ctx = ctx))
    }
    if (!is.null(fr$where)) {
      # (a statement routed to DuckDB: its plan chooses the rows, sql_duck.R)
      rechecked <- FALSE
      keep <- if (sql_has_monotonic(fr$where)) {
        sql_where_in_turn(fr$where, rel, ctx)
      } else if (!is.null(q$sql_duck)) {
        rcols_ok <- TRUE
        if (length(q$sql_duck$rcols)) {
          # (the parts of the condition evaluated in R, over every row; a
          # plan that only chooses rows gives the condition to R when a value
          # of a part is one DuckDB cannot read as it is)
          on.exit(sql_duck_rcols_drop(eng, q$sql_duck), add = TRUE)
          rows_only <- !any(vapply(
            c("proj", "ordered", "distinct", "skip_ds_opts", "has_limit"),
            function(f) !is.null(q$sql_duck[[f]]) && !isFALSE(q$sql_duck[[f]]),
            NA
          ))
          rcols_ok <- sql_duck_rcols_put(
            eng,
            q$sql_duck,
            ctx,
            nrow(rel$data),
            q$line,
            soft = rows_only
          )
        }
        k <- if (rcols_ok) sql_duck_rows(eng, q$sql_duck, rel)
        if (!rcols_ok) {
          which(sas_true(sql_eval(fr$where, ctx)))
        } else if (isTRUE(attr(k, "recheck"))) {
          # (rows on which a computed condition may not have the R path's
          # value: the WHERE over the rows returned, sql_duck_expr.R)
          rechecked <- TRUE
          k <- as.vector(k)
          k[sas_true(sql_eval(fr$where, sql_new_rows(ctx, sql_rel_rows(rel, k))))]
        } else {
          k
        }
      } else {
        which(sas_true(sql_eval(fr$where, ctx)))
      }
      if (!is.null(q$sql_duck$need_cols) && !rechecked) {
        rel <- prune_rel(rel, q$sql_duck$need_cols)
      }
      rel <- sql_rel_rows(rel, keep)
      ctx <- sql_new_rows(ctx, rel)
    } else if (
      !is.null(q$sql_duck$proj) ||
        isTRUE(q$sql_duck$ordered) ||
        isTRUE(q$sql_duck$distinct) ||
        isTRUE(q$sql_duck$skip_ds_opts) ||
        isTRUE(q$sql_duck$has_limit)
    ) {
      # (no WHERE: the query gives the filtered/deduplicated/ordered rows
      # and/or values of computed SELECT items)
      k <- sql_duck_rows(eng, q$sql_duck, rel)
      if (
        isTRUE(q$sql_duck$ordered) ||
          isTRUE(q$sql_duck$distinct) ||
          isTRUE(q$sql_duck$skip_ds_opts) ||
          isTRUE(q$sql_duck$has_limit)
      ) {
        if (!is.null(q$sql_duck$need_cols)) {
          rel <- prune_rel(rel, q$sql_duck$need_cols)
        }
        rel <- sql_rel_rows(rel, k)
        ctx <- sql_new_rows(ctx, rel)
      } else if (!identical(as.vector(k), seq_len(nrow(rel$data)))) {
        rlang::abort("internal error: a PROC SQL DuckDB projection does not read every row")
      }
    }
    list(rel = rel, ctx = ctx)
  }
  if (length(q$from) == 0) {
    return(finish(list(rel = sql_empty_rel(1L), where = q$where)))
  }
  if (isTRUE(q$sql_duck$skip_ds_opts)) {
    eng$sql_duck_skip_ds_opts <- TRUE
    on.exit(eng$sql_duck_skip_ds_opts <- NULL, add = TRUE)
  }
  items <- sql_from_items(q, eng, outer, qt)
  eng$sql_duck_skip_ds_opts <- NULL
  # (a join in DuckDB: its WHERE conjuncts are its equality keys, which are
  # never evaluated before the join, sql_duck_route_join())
  pd <- if (length(items$rels) > 1 && is.null(eng$sql_duck_join)) {
    sql_push_down(items$rels, items$rest, eng, outer)
  }
  if (!isTRUE(pd$pushed)) {
    return(finish(sql_from_join(items$rels, items$rest, q$from, eng, outer, qt = qt)))
  }
  n0 <- log_mark(eng)
  res <- tryCatch(
    finish(sql_from_join(pd$rels, pd$rest, q$from, eng, outer, move = TRUE, qt = qt)),
    error = function(e) NULL
  )
  if (!is.null(res) && log_mark(eng) == n0) {
    return(res)
  }
  log_rewind(eng, n0)
  finish(sql_from_join(items$rels, items$rest, q$from, eng, outer, qt = qt))
}

# Does an expression call MONOTONIC() (outside subqueries)?
sql_has_monotonic <- function(e) {
  hit <- FALSE
  sql_walk(e, function(x) {
    if (x$node == "call" && identical(x$name, "monotonic")) {
      hit <<- TRUE
    }
    !hit
  })
  hit
}

# The rows of `rel` (indices) that satisfy a WHERE condition that calls
# MONOTONIC(): the AND conditions are evaluated in turn, each only for the
# rows that satisfied the ones before it, so MONOTONIC() counts only those
# rows (the form of the condition with MONOTONIC(): sql_mono_gate()).
sql_where_in_turn <- function(where, rel, ctx) {
  keep <- seq_len(nrow(rel$data))
  for (cnd in sql_conjuncts(where)) {
    sub_ctx <- sql_new_rows(ctx, sql_rel_rows(rel, keep))
    keep <- keep[sas_true(sql_eval(cnd, sub_ctx))]
  }
  keep
}

sql_select <- function(q, eng, outer) {
  for (f in q$from) {
    k <- if (identical(f$kind, "table")) sql_dict_name(f$libref, f$name)
    if (!is.null(k)) sql_dict_check(q, k, f$line %||% q$line)
  }
  # whether the joins of this query leave their row order unknown
  # (sql_eqjoin_apply(); ties of ORDER BY below)
  order_flag <- isTRUE(eng$sql_join_order_unknown)
  eng$sql_join_order_unknown <- FALSE
  fw <- sql_from_where(q, eng, outer)
  join_unknown <- isTRUE(eng$sql_join_order_unknown)
  eng$sql_join_order_unknown <- order_flag || join_unknown
  rel <- fw$rel
  ctx <- fw$ctx
  qt <- ctx$qt
  items <- sql_expand_items(q$items, rel)
  ctx$items <- items
  # MONOTONIC() numbers the rows in the order in which they are read (only in
  # the query of a statement that reads one WORK table: sql_mono_gate())
  mono <- sql_has_monotonic(q$where) ||
    any(vapply(items, function(it) sql_has_monotonic(it$expr), logical(1)))
  # MONOTONIC() after other WHERE conditions, in a query without MONOTONIC()
  # in its SELECT list, does not start again at 1 in a later query of the
  # PROC SQL step without MONOTONIC() in its SELECT list: the values there are
  # not known (a query with MONOTONIC() in its SELECT list starts again)
  sel_mono <- any(vapply(items, function(it) sql_has_monotonic(it$expr), logical(1)))
  if (mono && !sel_mono && isTRUE(eng$sql_mono_carry)) {
    abort_unsupported(
      "PROC SQL MONOTONIC() in a query after one in the same step that called MONOTONIC() after other WHERE conditions",
      q$line
    )
  }
  where_conds <- sql_conjuncts(q$where)
  if (sel_mono) {
    eng$sql_mono_carry <- FALSE
  } else if (
    length(where_conds) > 1L &&
      any(vapply(where_conds[-1L], sql_has_monotonic, logical(1)))
  ) {
    eng$sql_mono_carry <- TRUE
  }
  # the output columns and the plan of the query, from metadata (sql_shape.R)
  shape <- sql_select_shape(q, rel$cols, items = items, correlated = !is.null(outer), ctx = ctx)
  duck <- !is.null(q$sql_duck)
  grouped <- shape$grouped
  remerge <- FALSE
  # a remerged GROUP BY with a group of three rows or more: the order of the
  # rows within the group follows a rule not implemented (a group of two rows
  # keeps the input order)
  remerge_big <- FALSE
  sorted_ids <- fw$rel$sas_sorted_ids
  if (grouped) {
    g <- if (duck && identical(q$sql_duck$kind, "group")) {
      sql_select_group_duck(q, eng, rel, ctx, shape)
    } else {
      sql_select_group_r(q, eng, rel, ctx, shape, mono)
    }
    rel <- g$rel
    remerge <- g$remerge
    remerge_big <- g$remerge_big
    sorted_ids <- g$sorted_ids
    aggs <- shape$aggs
    agg_map <- list()
    for (k in seq_along(aggs)) {
      id <- sql_new_id(eng, ".a")
      v <- g$vals[[k]][g$rows_gid]
      s <- g$specs[[k]]
      if (s$type == "char") {
        v <- sas_as_char(ifelse(is.na(v), "", v), s$len)
      }
      rel$data[[id]] <- v
      rel$cols <- c(
        rel$cols,
        list(list(
          id = id,
          name = id,
          disp = id,
          quals = character(),
          type = s$type,
          len = s$len,
          hidden = TRUE
        ))
      )
      agg_map[[names(aggs)[k]]] <- list(id = id)
    }
    ctx <- sql_ctx(eng, rel, outer, items = items, allow_alias = TRUE)
    ctx$qt <- qt
    ctx$aggs <- agg_map
    # (a DuckDB group plan may have applied HAVING already, sql_duck_group.R)
    if (!is.null(q$having) && !isTRUE(q$sql_duck$having)) {
      keep <- sas_true(sql_eval(q$having, ctx))
      rel <- sql_rel_rows(rel, which(keep))
      ctx <- sql_new_rows(ctx, rel)
    }
  } else if (!is.null(q$having)) {
    ctx$allow_alias <- TRUE
    keep <- sas_true(sql_eval(q$having, ctx))
    rel <- sql_rel_rows(rel, which(keep))
    ctx <- sql_new_rows(ctx, rel)
  }
  # SELECT list (the values of computed items the DuckDB query gave, per item
  # of the statement that is not a star: sql_duck_rows())
  pr <- sql_select_project(shape, ctx, eng, duck, if (duck) eng$sql_duck_vals)
  out_cols <- pr$cols
  out <- list(
    data = sql_tibble(pr$data, nrow(rel$data)),
    cols = out_cols,
    ordered = isTRUE(rel$ordered) || (grouped && !remerge)
  )
  # the order within a remerged group of three rows or more (counted before
  # HAVING) matters only when its output rows differ
  if (remerge_big) {
    g <- rel$data[[".sql_remerge_gid"]]
    big <- rel$data[[".sql_remerge_n"]] >= 3L
    remerge_big <- any(big) &&
      vctrs::vec_unique_count(vctrs::vec_cbind(
        .g = g[big],
        vctrs::vec_slice(out$data, big),
        .name_repair = "minimal"
      )) >
        length(unique(g[big]))
  }
  # DISTINCT and ORDER BY: the rows DuckDB returned deduplicated and in their
  # exact order are finished as they are (the ties of the ORDER BY keys
  # checked); otherwise the R path deduplicates and sorts
  ord <- list(
    q = q,
    eng = eng,
    rel = c(rel, list(sas_sorted_ids = sorted_ids)),
    ctx = ctx,
    order = shape$order,
    out_cols = out_cols,
    stable_ok = !join_unknown && !shape$group_order && !grouped
  )
  duck_ord <- if (duck && isTRUE(q$sql_duck$ordered)) eng$sql_duck_ordered
  okeys <- NULL
  if (length(ord$order) > 0 && is.null(duck_ord)) {
    okeys <- sql_select_order_keys(ord, out)
  }
  if (isTRUE(q$distinct)) {
    if (duck && isTRUE(q$sql_duck$distinct)) {
      out$ordered <- TRUE
    } else {
      d <- sql_select_distinct_r(out, okeys)
      out <- d$out
      okeys <- d$okeys
    }
  }
  if (!is.null(duck_ord)) {
    out <- sql_select_ties_duck(ord, out, duck_ord)
  } else if (!is.null(okeys)) {
    out <- sql_select_sort_r(ord, out, okeys)
  }
  out$used_outer <- isTRUE(qt$used_outer)
  # GROUP BY that remerges (sql_sort_info())
  out$remerge <- isTRUE(remerge)
  out$remerge_order_unknown <- remerge_big && !isTRUE(out$ordered)
  out
}

# The summary functions of a grouped query the DuckDB group plan computed
# (sql_duck_group.R): one row per group, the first row of each group, and the
# values; the plan covers queries that do not remerge.  The plan may have
# applied HAVING and ORDER BY to the groups.
sql_select_group_duck <- function(q, eng, rel, ctx, shape) {
  aggs <- shape$aggs
  if (shape$remerge) {
    rlang::abort("internal error: a PROC SQL DuckDB group plan for a query that remerges")
  }
  if (length(q$sql_duck$rcols)) {
    # (the parts of WHERE evaluated in R, over every row of the table)
    on.exit(sql_duck_rcols_drop(eng, q$sql_duck), add = TRUE)
    sql_duck_rcols_put(eng, q$sql_duck, ctx, nrow(rel$data), q$line)
  }
  gd <- sql_duck_group_run(eng, q$sql_duck, aggs, line = q$line)
  # (groups DuckDB returned in their ORDER BY order: sql_select_ties_duck())
  eng$sql_duck_ordered <- if (isTRUE(q$sql_duck$ordered)) {
    list(r0 = gd$first, by_row = FALSE, group = TRUE)
  }
  specs <- lapply(seq_along(aggs), function(k) {
    a <- aggs[[k]]
    char <- identical(q$sql_duck$agg_types[k], "chr")
    list(
      fn = a$name,
      distinct = isTRUE(a$distinct),
      type = if (char) "char" else "num",
      len = if (char) sql_shape_agg_len(shape, k) %||% sql_expr_type(a$args[[1]], ctx)$len else 8L
    )
  })
  G <- gd$G
  list(
    rel = if (G == 0L) sql_rel_rows(rel, integer()) else sql_rel_rows(rel, gd$first),
    vals = gd$vals,
    specs = specs,
    rows_gid = seq_len(G),
    remerge = FALSE,
    remerge_big = FALSE
  )
}

# The groups and summary functions of a grouped query in R: group ids in the
# order of the group keys, the statistics (sql_duck_aggregate()), and the
# rows of the result (one per group, or every row when the query remerges).
sql_select_group_r <- function(q, eng, rel, ctx, shape, mono) {
  group <- shape$group
  aggs <- shape$aggs
  remerge_big <- FALSE
  n <- nrow(rel$data)
  if (length(group) > 0) {
    raw <- lapply(group, function(g) sql_eval(g, ctx))
    kn <- paste0("k", seq_along(raw))
    gid <- vctrs::vec_group_id(sql_key_cols(raw, n))
    G <- attr(gid, "n")
    first <- match(seq_len(G), gid)
    rdf <- tibble::as_tibble(stats::setNames(lapply(raw, function(x) x[first]), kn))
    gorder <- sas_order(rdf, kn)
    rank <- integer(G)
    rank[gorder] <- seq_len(G)
    gid <- rank[gid]
    first <- first[gorder]
  } else {
    gid <- rep(1L, n)
    G <- 1L
    first <- if (n > 0) 1L else NA_integer_
  }
  specs <- lapply(seq_along(aggs), function(k) {
    a <- aggs[[k]]
    star <- identical(a$args[[1]]$node, "star")
    if (star && !a$name %in% c("count", "freq", "n")) {
      abort_syntax(paste0("'*' is not valid in ", toupper(a$name), "()"), a$line)
    }
    arg <- if (star) NULL else sql_eval(a$args[[1]], ctx)
    # MIN/MAX keep the type of their argument; the other statistics are numeric
    char <- !is.null(arg) && is.character(arg) && a$name %in% c("min", "max")
    list(
      fn = if (a$name == "mean") "avg" else a$name,
      arg = arg,
      distinct = isTRUE(a$distinct),
      type = if (char) "char" else "num",
      len = if (char) sql_shape_agg_len(shape, k) %||% sql_expr_type(a$args[[1]], ctx)$len else 8L
    )
  })
  if (n == 0 && length(group) == 0) {
    # (no rows and no GROUP BY: one row; the counts are 0, and MEDIAN in a
    # query that is not a subquery)
    zero <- c("count", "freq", "n", "nmiss", if (is.null(ctx$outer)) "median")
    vals <- lapply(specs, function(s) {
      if (s$fn %in% zero) {
        0
      } else if (s$type == "char") {
        NA_character_
      } else {
        NA_real_
      }
    })
  } else {
    vals <- sql_duck_aggregate(
      eng,
      gid,
      G,
      specs,
      order_known = sql_group_order_known(rel, group, ctx),
      line = q$line
    )
  }
  remerge <- shape$remerge
  sorted_ids <- NULL
  if (remerge) {
    ord <- if (length(group) > 0) order(gid, seq_len(n), method = "radix") else seq_len(n)
    # GROUP BY sorts the rows by the group keys (rows of equal keys in the
    # order of that sort, sort_heap.R), unless the table is sorted by them
    sorted_in <- length(group) > 0 && sql_group_order_known(rel, group, ctx)
    heap <- length(group) > 0 &&
      !sorted_in &&
      sort_heap_exact(n * sql_shape_row_width(shape))
    if (heap) {
      ord <- sort_heap_perm(ord, sql_key_cols(raw, n))
    }
    # (no rows and no GROUP BY: the one row of the statistics, its other
    # columns missing)
    if (n == 0 && length(group) == 0) {
      ord <- NA_integer_
      gid <- 1L
    } else {
      gid <- gid[ord]
    }
    rel <- sql_rel_rows(rel, ord)
    rows_gid <- gid
    sql_msg(eng, "sql.remerge")
    if (length(group) > 0) {
      gids <- vapply(
        group,
        function(g) if (identical(g$node, "col")) sql_col_id(g, ctx) else NA_character_,
        ""
      )
      if (!anyNA(gids)) sorted_ids <- unname(gids)
    }
    # MONOTONIC() in a remerge with a group of three rows or more: which rows
    # it numbers in which order is not known (also when the order of the
    # sorted rows is)
    if (length(group) > 0 && mono && any(tabulate(gid) >= 3L)) {
      abort_unsupported(
        "PROC SQL MONOTONIC() in a remerged query with a group of three rows or more (the order of the rows within a group is not known)",
        q$line
      )
    }
    # remerging does not keep the input order within a group
    if (length(group) > 0 && !heap && !sorted_in) {
      rel$ordered <- FALSE
      remerge_big <- any(tabulate(gid) >= 3L)
      if (remerge_big) {
        rel$data[[".sql_remerge_gid"]] <- gid
        # the size of each row's group before HAVING: PROC SQL sorts the
        # whole group, HAVING then keeps some of its rows
        rel$data[[".sql_remerge_n"]] <- tabulate(gid)[gid]
      }
    }
  } else {
    rel <- sql_rel_rows(rel, first)
    rows_gid <- seq_len(G)
  }
  list(
    rel = rel,
    vals = vals,
    specs = specs,
    rows_gid = rows_gid,
    remerge = remerge,
    remerge_big = remerge_big,
    sorted_ids = sorted_ids
  )
}

# The output columns of the SELECT list (`shape`, sql_select_shape()) over the
# rows of `ctx`: list(cols, data).  `duck`: the statement runs in DuckDB (a
# column item takes its source column as it is); `dvals`: the values of its
# computed items DuckDB gave, per item that is not from a star.
sql_select_project <- function(shape, ctx, eng, duck, dvals = NULL) {
  items <- shape$items
  n_items <- length(items)
  n_rows <- nrow(ctx$rel$data)
  out_cols <- vector("list", n_items)
  out_data <- vector("list", n_items)
  ids <- character(n_items)
  ji <- 0L
  for (k in seq_len(n_items)) {
    it <- items[[k]]
    sc <- shape$cols[[k]]
    e <- it$expr
    dv <- NULL
    if (!isTRUE(it$from_star)) {
      ji <- ji + 1L
      if (ji <= length(dvals)) dv <- dvals[[ji]]
    }
    # a statement in DuckDB (sql_duck.R) selects columns of its one table
    # only (its route checked them): the column itself, with its type and
    # length, without lowering and evaluating the reference
    if (duck && !is.null(sc$src_id)) {
      v <- ctx$rel$data[[sc$src_id]]
    } else if (!is.null(dv)) {
      # (a character value padded or cut to the length once per distinct
      # value below)
      v <- dv
    } else {
      v <- sql_eval(e, ctx)
    }
    type <- sc$type
    len <- sc$len
    rule <- sc$len_rule
    if (is.null(type)) {
      ty <- sql_expr_type(e, ctx)
      type <- ty$type
      r <- sql_item_len_rule(e, it, type)
      rule <- r$rule
      len <- it$length %||% r$len %||% ty$len
    }
    if (!is.null(dv) && (length(v) != n_rows || type == "char" && !is.character(v))) {
      rlang::abort("internal error: a PROC SQL DuckDB item value does not fit its rows")
    }
    id <- sql_new_id(eng)
    col <- list(
      id = id,
      name = sc$name,
      disp = sc$disp,
      quals = character(),
      type = type,
      len = len
    )
    for (a in c("format", "informat", "label")) {
      if (!is.null(sc[[a]])) col[[a]] <- sc[[a]]
    }
    if (type == "char") {
      col$len <- sql_item_len_from_values(rule, v, col$len)
      if (!is.null(dv)) {
        u <- kit::funique(v)
        v <- sas_as_char(u, col$len)[data.table::chmatch(v, u)]
      } else {
        v <- sas_as_char(v, col$len)
      }
    }
    out_cols[[k]] <- col
    out_data[[k]] <- v
    ids[k] <- id
  }
  names(out_data) <- ids
  list(cols = out_cols, data = out_data)
}

# The values of an ORDER BY item `e` over the output rows: a column position,
# an output column named by an unqualified column reference, or the
# expression evaluated over the rows before the projection.
sql_select_order_value <- function(e, ord, out) {
  out_cols <- ord$out_cols
  k <- sql_item_position(e, "ORDER BY")
  if (!is.null(k)) {
    if (k < 1 || k > length(out_cols)) {
      abort_syntax(paste0("ORDER BY item ", k, " is out of range."), e$line)
    }
    return(out$data[[out_cols[[k]]$id]])
  }
  if (e$node == "col" && is.null(e$table)) {
    hit <- which(vapply(out_cols, function(c) identical(c$name, e$name), logical(1)))
    if (length(hit) > 0) return(out$data[[out_cols[[hit[1]]]$id]])
  }
  sql_eval(e, ord$ctx)
}

# The ORDER BY keys over the rows before DISTINCT (R path).
sql_select_order_keys <- function(ord, out) {
  ord$ctx$allow_alias <- TRUE
  lapply(ord$order, function(o) sql_select_order_value(o$expr, ord, out))
}

# SELECT DISTINCT in R: the rows sorted by every column (unless ORDER BY sorts
# them), one row per set of equal values.
sql_select_distinct_r <- function(out, okeys) {
  keyd <- sql_key_cols(unname(as.list(out$data)), nrow(out$data))
  if (is.null(okeys)) {
    o <- if (ncol(out$data) > 0) {
      sas_order(out$data, names(out$data))
    } else {
      seq_len(nrow(out$data))
    }
    out <- sql_rel_rows(out, o)
    keyd <- vctrs::vec_slice(keyd, o)
  }
  dup <- sql_key_dup(keyd)
  out <- sql_rel_rows(out, which(!dup))
  if (!is.null(okeys)) {
    okeys <- lapply(okeys, function(k) k[!dup])
  }
  out$ordered <- TRUE
  list(out = out, okeys = okeys)
}

# Is the order of rows of equal ORDER BY keys known: one table sorted by the
# keys (sql_order_input_sorted()), read without a join?
sql_select_stable <- function(ord, desc, o) {
  ord$stable_ok &&
    !sql_query_has_join(ord$q, ord$eng) &&
    sql_order_input_sorted(ord$rel, ord$order, desc, ord$ctx, ord$q, o)
}

# ORDER BY of rows DuckDB returned in their exact order: only the check of
# rows of equal keys that differ (their order is not known).
sql_select_ties_duck <- function(ord, out, duck_ord) {
  order <- ord$order
  desc <- vapply(order, function(x) isTRUE(x$desc), logical(1))
  out$ordered <- TRUE
  stable <- sql_select_stable(ord, desc, duck_ord$r0)
  if (!isTRUE(duck_ord$by_row) && !stable && nrow(out$data) > 1L) {
    # Detect adjacent equal-key rows directly on the already-sorted relation
    # (avoids a second DuckDB WINDOW sort and avoids sql_key_cols when unique).
    ord$ctx$allow_alias <- TRUE
    n_ord <- nrow(out$data)
    same <- rep(TRUE, n_ord - 1L)
    for (o_it in order) {
      if (!any(same)) {
        break
      }
      kv <- sql_select_order_value(o_it$expr, ord, out)
      if (is.character(kv)) {
        # (trimmed ASCII comparison: only trim the sparse adjacent rows where
        # raw values differ while prior keys still tie)
        eq <- kv[-1L] == kv[-n_ord]
        chk <- which(same & !eq)
        if (length(chk)) {
          eq[chk] <- chr_rtrim(kv[chk]) == chr_rtrim(kv[chk + 1L])
        }
        same <- same & eq
      } else {
        a <- kv[-1L]
        b <- kv[-n_ord]
        na_a <- is.na(a)
        na_b <- is.na(b)
        eq <- !na_a & !na_b & (a == b)
        both_na <- which(na_a & na_b)
        if (length(both_na)) {
          eq[both_na] <- sas_miss_code(a[both_na]) == sas_miss_code(b[both_na])
        }
        same <- same & eq
      }
    }
    if (any(same)) {
      tie <- c(FALSE, same)
      tmask <- tie | c(tie[-1L], FALSE)
      gid <- cumsum(!tie)[tmask]
      nk <- length(unique(gid))
      rows_t <- sql_key_cols(unname(as.list(vctrs::vec_slice(out$data, tmask))), sum(tmask))
      out$order_ties_unknown <- vctrs::vec_unique_count(vctrs::vec_cbind(.g = gid, rows_t)) > nk
    } else {
      out$order_ties_unknown <- FALSE
    }
    # rows of a table (not groups) sorted by DuckDB with equal keys in the
    # order they were read: the rows of equal keys in the order of PROC
    # SQL's sort of the rows in that order (sort_heap.R)
    if (out$order_ties_unknown && !isTRUE(duck_ord$group)) {
      kv <- lapply(order, function(o_it) sql_select_order_value(o_it$expr, ord, out))
      inpos <- order(order(duck_ord$r0, method = "radix"), method = "radix")
      kc <- sql_key_cols(kv, n_ord)
      heap <- sql_order_heap(ord, inpos, vctrs::vec_slice(kc, order(inpos, method = "radix")))
      if (!is.null(heap)) {
        out <- sql_rel_rows(out, match(heap, inpos))
        out$ordered <- TRUE
        out$order_ties_unknown <- FALSE
      }
    }
  }
  out
}

# The order of the rows of an ORDER BY sort (sort_heap.R): `o` the stable
# sort by the keys of the positions of the rows in the order they reach the
# sort, `kc` the keys (sql_key_cols()) in that order; NULL when the order of
# rows of equal keys is not known for the size of the sorted rows (the
# selected columns and the keys that are not selected).
sql_order_heap <- function(ord, o, kc) {
  # (DISTINCT sorts the rows before ORDER BY: not known)
  if (isTRUE(ord$q$distinct)) {
    return(NULL)
  }
  n <- length(o)
  w <- 0
  for (c in ord$out_cols) {
    w <- w + if (identical(c$type, "char")) as.double(c$len %||% NA) else 8
  }
  for (it in ord$order) {
    e <- it$expr
    sel <- !is.null(sql_item_position(e, "ORDER BY")) ||
      (identical(e$node, "col") &&
        is.null(e$table) &&
        any(vapply(ord$out_cols, function(c) identical(c$name, e$name), logical(1))))
    if (!sel) {
      w <- w + 8
    }
  }
  if (!sort_heap_exact(n * w)) {
    return(NULL)
  }
  sort_heap_perm(o, kc)
}

# ORDER BY in R: the rows sorted by the keys `okeys`, and the check of rows of
# equal keys that differ.
sql_select_sort_r <- function(ord, out, okeys) {
  order <- ord$order
  out_cols <- ord$out_cols
  desc <- vapply(order, function(x) isTRUE(x$desc), logical(1))
  kd <- as.data.frame(
    stats::setNames(okeys, paste0("k", seq_along(okeys))),
    stringsAsFactors = FALSE
  )
  # DISTINCT with ascending keys: rows of equal keys by the selected columns
  # (the keys are selected columns, by position or name)
  keys_selected <- all(vapply(
    order,
    function(o) {
      e <- o$expr
      !is.null(sql_item_position(e, "ORDER BY")) ||
        (e$node == "col" &&
          is.null(e$table) &&
          any(vapply(out_cols, function(c) identical(c$name, e$name), logical(1))))
    },
    logical(1)
  ))
  by_row <- isTRUE(ord$q$distinct) && !any(desc) && keys_selected && ncol(out$data) > 0
  if (by_row) {
    rows <- stats::setNames(as.list(out$data), paste0("c", seq_along(out$data)))
    kd <- vctrs::vec_cbind(kd, vctrs::new_data_frame(rows, n = nrow(out$data)))
    o <- sas_order(kd, names(kd))
  } else {
    o <- sas_order(kd, names(kd), desc)
  }
  pre <- out
  out <- sql_rel_rows(out, o)
  out$ordered <- TRUE
  # PROC SQL's sort does not keep the order of rows of equal keys, except
  # for one table sorted (its sort information) by the ORDER BY keys, or rows
  # that its GROUP BY or merge join already sorted by them: they take the
  # order of that sort (sort_heap.R), known for some sizes of the sorted rows
  # only (sql_query_ordered())
  stable <- sql_select_stable(ord, desc, o) || sql_order_presorted(ord, desc)
  if (!by_row && !stable && sql_order_ties_differ(okeys, out$data, o)) {
    heap <- sql_order_heap(ord, o, sql_key_cols(unname(okeys), nrow(pre$data)))
    if (is.null(heap)) {
      out$order_ties_unknown <- TRUE
    } else {
      out <- sql_rel_rows(pre, heap)
      out$ordered <- TRUE
    }
  }
  out
}

# Are the rows already in the order of the ORDER BY keys from a sort of
# PROC SQL itself (a remerging GROUP BY or a merge join by those keys, the
# column ids `rel$sas_sorted_ids`)?  PROC SQL then does not sort them again.
sql_order_presorted <- function(ord, desc) {
  ids <- ord$rel$sas_sorted_ids
  if (is.null(ids) || any(desc) || length(ord$order) > length(ids)) {
    return(FALSE)
  }
  items <- ord$ctx$items
  got <- vapply(
    ord$order,
    function(o) {
      e <- o$expr
      # (a column position or a name of the SELECT list: its item)
      k <- sql_item_position(e, "ORDER BY")
      if (is.null(k) && identical(e$node, "col") && is.null(e$table)) {
        k <- which(vapply(ord$out_cols, function(c) identical(c$name, e$name), logical(1)))[1]
      }
      if (!is.null(k) && !is.na(k)) {
        if (k < 1L || k > length(items) || isTRUE(items[[k]]$star)) {
          return(NA_character_)
        }
        e <- items[[k]]$expr
      }
      if (!identical(e$node, "col")) {
        return(NA_character_)
      }
      tryCatch(sql_col_id(e, ord$ctx), error = function(err) NULL) %||% NA_character_
    },
    ""
  )
  !anyNA(got) && identical(unname(got), ids[seq_along(got)])
}

# Is the one table of a query read in an order sorted by the ORDER BY keys
# (sort information that PROC SORT or PROC SQL ORDER BY wrote and that no
# change of the table has dropped, read without data set options, without
# NODUPKEY or NODUPRECS; the keys are its first sort columns, in the same
# directions; the rows are in that order: `o`, the sort permutation, is the
# identity)?
sql_order_input_sorted <- function(rel, order, desc, ctx, q, o) {
  sb <- rel$src$sortedby
  if (
    length(q$from) != 1L ||
      !identical(q$from[[1]]$kind, "table") ||
      !isTRUE(rel$src$sort_trusted) ||
      is.null(sb$vars) ||
      isTRUE(sb$nodupkey) ||
      isTRUE(sb$noduprec) ||
      is.unsorted(o, strictly = TRUE)
  ) {
    return(FALSE)
  }
  if (length(order) > length(sb$vars) || any(desc != sb$descending[seq_along(order)])) {
    return(FALSE)
  }
  ids <- vapply(
    order,
    function(o) if (identical(o$expr$node, "col")) sql_col_id(o$expr, ctx) else NA_character_,
    ""
  )
  if (anyNA(ids)) {
    return(FALSE)
  }
  identical(tolower(unname(rel$src$var_of[ids])), tolower(sb$vars[seq_along(order)]))
}

# Do rows of equal ORDER BY keys (`okeys`, before the permutation `o` that
# sorted the rows `data`) differ?
sql_order_ties_differ <- function(okeys, data, o) {
  n <- nrow(data)
  if (n <= 1L) {
    return(FALSE)
  }
  ks <- vctrs::vec_slice(sql_key_cols(unname(okeys), n), o)
  nk <- vctrs::vec_unique_count(ks)
  if (nk == n) {
    return(FALSE)
  }
  rows <- sql_key_cols(unname(as.list(data)), n)
  names(rows) <- paste0("r", names(rows))
  vctrs::vec_unique_count(vctrs::vec_cbind(ks, rows)) > nk
}

# Does PROC SQL read the rows of each group in the order of `rel`?  Without
# GROUP BY it reads a single table in its stored order; with GROUP BY it sorts
# the rows (not stably) unless the data set is flagged as sorted by the group
# columns.
sql_group_order_known <- function(rel, group, ctx) {
  if (!isTRUE(rel$ordered)) {
    return(FALSE)
  }
  if (length(group) == 0) {
    return(TRUE)
  }
  sb <- rel$src$sortedby
  if (is.null(sb) || length(group) > length(sb$vars) || any(sb$descending[seq_along(group)])) {
    return(FALSE)
  }
  ids <- vapply(
    group,
    function(g) if (identical(g$node, "col")) sql_col_id(g, ctx) else NA_character_,
    ""
  )
  if (anyNA(ids)) {
    return(FALSE)
  }
  identical(tolower(unname(rel$src$var_of[ids])), tolower(sb$vars[seq_along(group)]))
}

sql_new_rows <- function(ctx, rel) {
  c2 <- sql_ctx(ctx$eng, rel, ctx$outer, items = ctx$items, allow_alias = ctx$allow_alias)
  c2$aggs <- ctx$aggs
  c2$qt <- ctx$qt
  c2
}

sql_order_result <- function(res, order, line, eng = NULL, joined = FALSE) {
  keys <- lapply(order, function(o) {
    e <- o$expr
    k <- sql_item_position(e, "ORDER BY") %||% NA_integer_
    if (e$node == "col") {
      k <- which(vapply(res$cols, function(c) identical(c$name, e$name), logical(1)))[1]
    }
    if (is.na(k) || k < 1 || k > length(res$cols)) {
      abort_syntax("ORDER BY items of a set operation must be result columns or positions.", line)
    }
    res$data[[res$cols[[k]]$id]]
  })
  kd <- as.data.frame(stats::setNames(keys, paste0("k", seq_along(keys))), stringsAsFactors = FALSE)
  o <- sas_order(kd, names(kd), vapply(order, function(x) isTRUE(x$desc), logical(1)))
  res <- sql_rel_rows(res, o)
  res$ordered <- TRUE
  # PROC SQL's sort does not keep the order of rows of equal keys
  # (sql_select())
  res$order_ties_unknown <- sql_order_ties_differ(keys, res$data, o)
  res
}

# Set operations ----------------------------------------------------------------------

sql_setop <- function(q, eng, outer) {
  a <- sql_query(q$lhs, eng, outer)
  b <- sql_query(q$rhs, eng, outer)
  used <- isTRUE(a$used_outer) || isTRUE(b$used_outer)
  # UNION ALL and OUTER UNION concatenate their contributors: the rows have
  # the order of each contributor, known or not (sql_query_ordered())
  # (taken before CORR keeps only the common columns)
  parts_ordered <- isTRUE(a$ordered) && isTRUE(b$ordered)
  parts_remerge <- isTRUE(a$remerge_order_unknown) || isTRUE(b$remerge_order_unknown)
  parts_ties <- isTRUE(a$order_ties_unknown) || isTRUE(b$order_ties_unknown)
  keep_order <- function(res) {
    res$ordered <- parts_ordered
    res$remerge_order_unknown <- parts_remerge
    res$order_ties_unknown <- parts_ties
    res
  }
  if (q$op == "outer union") {
    res <- keep_order(sql_outer_union(a, b, q, eng))
    res$used_outer <- used
    return(res)
  }
  if (q$corr) {
    common <- intersect(vapply(a$cols, `[[`, "", "name"), vapply(b$cols, `[[`, "", "name"))
    pick <- function(r) {
      k <- match(common, vapply(r$cols, `[[`, "", "name"))
      list(data = r$data[vapply(r$cols[k], `[[`, "", "id")], cols = r$cols[k])
    }
    a <- c(pick(a), ordered = TRUE)
    b <- c(pick(b), ordered = TRUE)
  }
  if (length(a$cols) != length(b$cols)) {
    # the narrower contributor is extended with missing columns
    widen <- function(r, other) {
      for (k in seq(length(r$cols) + 1L, length(other$cols))) {
        c <- other$cols[[k]]
        c$id <- sql_new_id(eng)
        r$data[[c$id]] <- sql_blank(c, nrow(r$data))
        r$cols <- c(r$cols, list(c))
      }
      r
    }
    if (length(a$cols) < length(b$cols)) {
      a <- widen(a, b)
    } else {
      b <- widen(b, a)
    }
    sql_msg(eng, "sql.null_columns", op = toupper(q$op))
  }
  cols <- a$cols
  for (k in seq_along(cols)) {
    if (a$cols[[k]]$type != b$cols[[k]]$type) {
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
    if (cols[[k]]$type == "char") {
      cols[[k]]$len <- max(a$cols[[k]]$len, b$cols[[k]]$len)
    }
    if (!nzchar(cols[[k]]$name)) {
      cols[[k]]$name <- b$cols[[k]]$name
      cols[[k]]$disp <- b$cols[[k]]$disp
    }
  }
  ids <- vapply(cols, `[[`, "", "id")
  norm <- function(r) {
    d <- r$data
    names(d) <- ids
    for (k in seq_along(cols)) {
      if (cols[[k]]$type == "char") {
        d[[ids[k]]] <- sas_as_char(chr_rtrim(d[[ids[k]]]), cols[[k]]$len)
      }
    }
    d
  }
  da <- norm(a)
  db <- norm(b)
  keyof <- function(d) sql_key_cols(unname(as.list(d)), nrow(d))
  # exact keys of the rows of both operands as group ids over both
  ids <- sql_key_ids(vctrs::vec_rbind(keyof(da), keyof(db)))
  na <- nrow(da)
  ka <- ids[seq_len(na)]
  kb <- ids[na + seq_len(nrow(db))]
  G <- max(0L, ids)
  d <- switch(
    q$op,
    union = dplyr::bind_rows(da, db),
    except = if (q$all) {
      occ <- stats::ave(seq_along(ka), ka, FUN = seq_along)
      da[occ > tabulate(kb, nbins = G)[ka], , drop = FALSE]
    } else {
      da[!ka %in% kb, , drop = FALSE]
    },
    intersect = if (q$all) {
      occ <- stats::ave(seq_along(ka), ka, FUN = seq_along)
      da[occ <= tabulate(kb, nbins = G)[ka], , drop = FALSE]
    } else {
      da[ka %in% kb, , drop = FALSE]
    }
  )
  res <- list(data = tibble::as_tibble(d), cols = cols, ordered = TRUE)
  if (!q$all) {
    if (ncol(d) > 0 && nrow(d) > 0) {
      res <- sql_rel_rows(res, sas_order(res$data, names(res$data)))
      res <- sql_rel_rows(res, which(!sql_key_dup(keyof(res$data))))
    }
  } else if (q$op != "union") {
    # EXCEPT ALL and INTERSECT ALL give their rows sorted by every column
    if (ncol(d) > 0 && nrow(d) > 1) {
      res <- sql_rel_rows(res, sas_order(res$data, names(res$data)))
    }
  } else {
    res <- keep_order(res)
  }
  res$used_outer <- used
  res
}

sql_outer_union <- function(a, b, q, eng) {
  if (!q$corr) {
    cols <- c(a$cols, b$cols)
    n1 <- nrow(a$data)
    n2 <- nrow(b$data)
    d1 <- a$data
    d2 <- b$data
    for (c in b$cols) {
      d1[[c$id]] <- sql_blank(c, n1)
    }
    for (c in a$cols) {
      d2[[c$id]] <- sql_blank(c, n2)
    }
    return(list(data = dplyr::bind_rows(d1, d2[names(d1)]), cols = cols, ordered = TRUE))
  }
  an <- vapply(a$cols, `[[`, "", "name")
  bn <- vapply(b$cols, `[[`, "", "name")
  cols <- a$cols
  for (k in seq_along(b$cols)) {
    if (!bn[k] %in% an) cols <- c(cols, list(b$cols[[k]]))
  }
  ids <- vapply(cols, `[[`, "", "id")
  part <- function(r, rn) {
    d <- list()
    for (c in cols) {
      j <- match(c$name, rn)
      if (is.na(j)) {
        d[[c$id]] <- sql_blank(c, nrow(r$data))
      } else {
        if (r$cols[[j]]$type != c$type) {
          abort_syntax("OUTER UNION CORR columns of the same name must have the same type.", q$line)
        }
        d[[c$id]] <- r$data[[r$cols[[j]]$id]]
      }
    }
    tibble::as_tibble(d, .rows = nrow(r$data))
  }
  for (k in seq_along(cols)) {
    if (cols[[k]]$type == "char") {
      j <- match(cols[[k]]$name, bn)
      if (!is.na(j)) cols[[k]]$len <- max(cols[[k]]$len, b$cols[[j]]$len)
    }
  }
  d <- dplyr::bind_rows(part(a, an), part(b, bn))
  for (c in cols) {
    if (c$type == "char") d[[c$id]] <- sas_as_char(chr_rtrim(d[[c$id]]), c$len)
  }
  list(data = d, cols = cols, ordered = TRUE)
}

# PROC SQL lengths of calls with constant arguments: the value's length, or
# the DATA step default of 200
sql_fold_fns <- c("cat", "strip", "trim", "compbl", "compress", "scan", "substr")
sql_200_fns <- c("tranwrd")
# functions whose DATA step length is the fixed 200, also in SQL
sql_200_fixed <- c("cat", "cats", "catt", "catx")
