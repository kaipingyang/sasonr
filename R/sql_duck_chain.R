# Chains of equality joins and the WHERE after them ------------------------------
# CREATE TABLE t AS SELECT <columns> FROM a {LEFT|INNER} JOIN b ON <keys>
#   [{LEFT|INNER} JOIN c ON <keys of a and c>] [WHERE <condition>]
# of WORK tables, with column keys (the keys of the second join from the first
# table), and a WHERE of comparisons of a column with a constant, IN lists of
# constants, AND, OR and NOT.  One query gives the row numbers of the three
# tables in the order of the R path: the first join as sql_duck_join_rows()
# orders it, the second join by the position in the first and its own row
# (the order of a join whose left side is a join is not known), the WHERE
# keeping that order.  The columns of an unmatched side read as missing values
# (a blank, `.`), compared with the encodings of sql_duck_cond_sql().

sql_duck_route_chain <- function(eng, q) {
  if (
    !identical(q$node, "select") ||
      length(q$group) ||
      !is.null(q$having) ||
      length(q$order) ||
      isTRUE(q$distinct) ||
      !is.null(q$into) ||
      length(q$from) != 1L
  ) {
    return(NULL)
  }
  t <- q$from[[1]]
  if (!identical(t$kind, "join") || !t$type %in% c("inner", "left") || is.null(t$on)) {
    return(NULL)
  }
  if (identical(t$lhs$kind, "join")) {
    j1 <- t$lhs
    if (!j1$type %in% c("inner", "left") || is.null(j1$on)) {
      return(NULL)
    }
    srcs <- list(j1$lhs, j1$rhs, t$rhs)
    types <- c(j1$type, t$type)
    ons <- list(j1$on, t$on)
  } else {
    # one join: only with a WHERE (without one, sql_duck_route_join())
    if (is.null(q$where)) {
      return(NULL)
    }
    srcs <- list(t$lhs, t$rhs)
    types <- t$type
    ons <- list(t$on)
  }
  K <- length(srcs)
  ds <- lapply(srcs, sql_duck_work_src, eng = eng)
  if (any(vapply(ds, is.null, logical(1)))) {
    return(NULL)
  }
  quals <- vapply(srcs, function(s) s$alias %||% s$member %||% s$name, "")
  if (anyDuplicated(quals)) {
    return(NULL)
  }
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
  # join keys: (left side, var, right side, var); the left side of the
  # second join is the first table
  keys <- list()
  for (k in seq_along(ons)) {
    keys[[k]] <- list()
    for (cnd in sql_conjuncts(ons[[k]])) {
      if (!identical(cnd$node, "compare") || cnd$op != "=" || isTRUE(cnd$colon)) {
        return(NULL)
      }
      a <- side_var(cnd$lhs)
      b <- side_var(cnd$rhs)
      if (is.null(a) || is.null(b) || a$side == b$side) {
        return(NULL)
      }
      if (a$side > b$side) {
        tmp <- a
        a <- b
        b <- tmp
      }
      if (b$side != k + 1L || a$side != 1L) {
        return(NULL)
      }
      keys[[k]][[length(keys[[k]]) + 1L]] <- c(a$var, b$var)
    }
    if (!length(keys[[k]])) {
      return(NULL)
    }
  }
  # the columns the WHERE reads (a computed WHERE, sql_duck_expr.R: those
  # its parts name)
  wcols <- list()
  if (!is.null(q$where)) {
    walk_ok <- sql_duck_where_cols(q$where, side_var)
    if (is.null(walk_ok)) {
      probe <- function(x) {
        sv <- side_var(x)
        if (is.null(sv)) {
          return(NULL)
        }
        walk_ok[[length(walk_ok) + 1L]] <<- sv
        v <- ds[[sv$side]][[sv$var]]
        if (is.character(v)) {
          sql_duck_ref_chr("c")
        } else if (is.double(v)) {
          sql_duck_ref_num("c", "m")
        }
      }
      walk_ok <- list()
      if (is.null(sql_duck_where_expr(q$where, probe, q$items))) {
        return(NULL)
      }
    }
    wcols <- walk_ok
  }
  names_ <- vapply(srcs, `[[`, "", "name")
  vars <- vector("list", K)
  vars[[1]] <- unlist(lapply(keys, function(kk) vapply(kk, `[`, "", 1L)))
  for (k in seq_along(keys)) {
    vars[[k + 1L]] <- c(vars[[k + 1L]], vapply(keys[[k]], `[`, "", 2L))
  }
  for (w in wcols) {
    vars[[w$side]] <- c(vars[[w$side]], w$var)
  }
  e <- lapply(seq_len(K), function(k) sql_duck_reg_entry(eng, names_[k], unique(vars[[k]])))
  for (k in seq_len(K)) {
    if (!all(vapply(e[[k]]$cols[unique(vars[[k]])], function(i) isTRUE(i$ok), logical(1)))) {
      return(NULL)
    }
  }
  # the first join (as sql_duck_route_join() plans it)
  on1 <- character()
  enc <- list()
  for (kk in keys[[1]]) {
    i1 <- e[[1]]$cols[[kk[1]]]
    i2 <- e[[2]]$cols[[kk[2]]]
    if (i1$kind != i2$kind) {
      return(NULL)
    }
    on1 <- c(on1, sql_duck_key_sql(i1, i2))
    enc <- c(enc, list(sql_duck_key_enc(i1, "l")))
  }
  j1plan <- list(
    type = types[1],
    n = c(nrow(ds[[1]]), nrow(ds[[2]])),
    from = paste0(
      e[[1]]$phys,
      if (types[1] == "left") " l LEFT JOIN " else " l JOIN ",
      e[[2]]$phys,
      " r ON ",
      paste(on1, collapse = " AND ")
    ),
    keys = unlist(enc)
  )
  # the second join, over the first table (t1) and the third (t3)
  join2 <- ""
  if (K == 3L) {
    on2 <- character()
    for (kk in keys[[2]]) {
      i1 <- e[[1]]$cols[[kk[1]]]
      i3 <- e[[3]]$cols[[kk[2]]]
      if (i1$kind != i3$kind) {
        return(NULL)
      }
      on2 <- c(on2, sql_duck_key_sql(i1, i3, "t1", "t3"))
    }
    join2 <- paste0(
      if (types[2] == "left") " LEFT JOIN " else " JOIN ",
      e[[3]]$phys,
      " t3 ON ",
      paste(on2, collapse = " AND ")
    )
  }
  # the WHERE, with the encodings of each column
  # (the condition under which a table's row is missing: NA, never)
  nullcond <- c(
    NA,
    if (types[1] == "left") "j.rr IS NULL" else NA,
    if (K == 3L && types[2] == "left") "t3.r0 IS NULL" else NA
  )
  ref <- function(side, var) {
    info <- e[[side]]$cols[[var]]
    col <- sprintf("t%d.c%d", side, info$j)
    m <- if (info$mc) sprintf("t%d.m%d", side, info$j)
    nc <- nullcond[side]
    if (!is.na(nc)) {
      if (info$kind == "char") {
        col <- sprintf("coalesce(%s, '')", col)
      } else {
        m <- sprintf("CASE WHEN %s THEN 1%s END", nc, if (is.null(m)) "" else paste0(" ELSE ", m))
      }
    }
    list(info = info, col = col, mc = if (info$kind == "char") NULL else m)
  }
  params <- new.env(parent = emptyenv())
  params$v <- list()
  where <- NULL
  bad <- NULL
  if (!is.null(q$where)) {
    where <- sql_duck_where_sql(q$where, side_var, ref, params)
    if (is.null(where)) {
      # a computed WHERE (sql_duck_expr.R)
      g <- sql_duck_where_expr(
        q$where,
        function(x) {
          sv <- side_var(x)
          r <- ref(sv$side, sv$var)
          if (r$info$kind == "char") {
            sql_duck_ref_chr(r$col)
          } else {
            sql_duck_ref_num(
              r$col,
              r$mc,
              sql_duck_col_bounds(e[[sv$side]], sv$var, ds[[sv$side]][[sv$var]])
            )
          }
        },
        q$items
      )
      if (is.null(g)) {
        return(NULL)
      }
      # (its constants are the parameters $1, $2, ...: none of the attempt
      # above)
      params$v <- g$params
      where <- g$sql
      bad <- g$bad
      if (!is.null(bad)) {
        where <- sprintf("(%s OR %s)", where, bad)
      }
    }
  }
  list(
    kind = "chain",
    K = K,
    types = types,
    tables = names_,
    n = vapply(ds, nrow, 1L),
    nkeys = vapply(keys, length, 1L),
    j1 = j1plan,
    # (the first join's SQL goes in place of {J1}: sql_duck_chain_rel())
    body = paste0(
      " FROM ({J1}) j JOIN ",
      e[[1]]$phys,
      " t1 ON t1.r0 = j.lr LEFT JOIN ",
      e[[2]]$phys,
      " t2 ON t2.r0 = j.rr",
      join2,
      if (!is.null(where)) paste0(" WHERE ", where) else ""
    ),
    params = unname(params$v),
    where = !is.null(q$where),
    # (the rows on which a computed WHERE may not have the R path's value)
    bad = bad
  )
}

# The SELECT items of a join: `*` (of a table of the join), its columns and
# computed items naming its columns (sql_duck_expr.R).  `side_var`: the
# table and variable a column reference names, or NULL.
sql_duck_items_sides <- function(items, quals, side_var) {
  for (it in items) {
    if (isTRUE(it$star) && !(is.null(it$table) || it$table %in% quals)) {
      return(FALSE)
    }
  }
  cols <- sql_duck_item_cols(items)
  !is.null(cols) && all(vapply(cols, function(x) !is.null(side_var(x)), logical(1)))
}

# The columns a WHERE names (list of list(side, var)), or NULL when a part of
# it is not covered (sql_duck_where_sql() decides the rest).
sql_duck_where_cols <- function(e, side_var) {
  out <- list()
  ok <- TRUE
  walk <- function(x) {
    if (!ok || !is.list(x) || is.null(x$node)) {
      return(invisible())
    }
    if (x$node == "col") {
      sv <- side_var(x)
      if (is.null(sv)) {
        ok <<- FALSE
      } else {
        out[[length(out) + 1L]] <<- sv
      }
      return(invisible())
    }
    if (x$node %in% c("subq", "exists", "in_subq", "quant", "calc", "call")) {
      ok <<- FALSE
      return(invisible())
    }
    # (the operands of every node, CASE included: sql_node_kids())
    for (k in sql_node_kids(x)) {
      walk(k)
    }
  }
  walk(e)
  if (ok) out else NULL
}

# A WHERE as DuckDB SQL over the chain's tables, or NULL when it is not
# covered: AND, OR, NOT, comparisons of a column with a constant, IN lists of
# constants of the column's type (no missing value; strings of one length).
sql_duck_where_sql <- function(e, side_var, ref, params) {
  W <- function(x) sql_duck_where_sql(x, side_var, ref, params)
  cond <- function(col, op, k) {
    sv <- side_var(col)
    if (is.null(sv) || !sql_duck_const(k)) {
      return(NULL)
    }
    v <- sql_duck_const_value(k)
    r <- ref(sv$side, sv$var)
    if (length(v) != 1L || is.character(v) != (r$info$kind == "char")) {
      return(NULL)
    }
    if (if (is.character(v)) !sql_duck_chr_ok(v) else !is.double(v) || has_subnormal(v)) {
      return(NULL)
    }
    sql_duck_cond_sql(list(op = op, value = v), r$info, params, col = r$col, mc = r$mc)
  }
  switch(
    e$node,
    binary = {
      if (!e$op %in% c("and", "or")) {
        return(NULL)
      }
      a <- W(e$lhs)
      b <- W(e$rhs)
      if (is.null(a) || is.null(b)) NULL else sprintf("(%s %s %s)", a, toupper(e$op), b)
    },
    unary = {
      if (!identical(e$op, "not")) {
        return(NULL)
      }
      a <- W(e$arg)
      if (is.null(a)) NULL else sprintf("(NOT %s)", a)
    },
    compare = {
      if (isTRUE(e$colon) || !e$op %in% names(sql_duck_ops)) {
        return(NULL)
      }
      if (identical(e$lhs$node, "col")) {
        cond(e$lhs, e$op, e$rhs)
      } else {
        cond(e$rhs, sql_duck_flip[[e$op]], e$lhs)
      }
    },
    in_list = {
      if (!identical(e$lhs$node, "col") || !length(e$items)) {
        return(NULL)
      }
      if (any(vapply(e$items, function(i) identical(i$node, "missing"), logical(1)))) {
        return(NULL)
      }
      strs <- vapply(e$items, function(i) identical(i$node, "str"), logical(1))
      if (
        any(strs) && length(unique(nchar(vapply(e$items[strs], `[[`, "", "value"), "bytes"))) > 1L
      ) {
        return(NULL)
      }
      parts <- lapply(e$items, function(i) cond(e$lhs, "=", i))
      if (any(vapply(parts, is.null, logical(1)))) {
        return(NULL)
      }
      s <- sprintf("(%s)", paste(unlist(parts), collapse = " OR "))
      if (isTRUE(e$negate)) sprintf("(NOT %s)", s) else s
    },
    NULL
  )
}

# The first join of a chain as one plain query (a window query costs more to
# plan than the join itself): list(sql, sel, okeys, order, dup).  `sql` gives
# lr, rr (and the left table's keys k1, ... for an outer join of known order);
# `sel` and `order` select and sort the rows of the chain (r1, r2) in the
# order sql_duck_join_rows() gives when the data part of the rule holds;
# `dup` (NULL when the order is not known) is the query of that data part on
# the first join's rows, j1: a probe row with several matches, or (outer join)
# a left row with several matches or two left rows with equal keys (every left
# row is in j1; when each is there once, the keys are those of the left
# table).  `st`: the static part of the rule.
sql_duck_j1_sql <- function(plan, st) {
  base <- paste0("SELECT l.r0 AS lr, r.r0 AS rr")
  if (!isTRUE(st$known)) {
    return(list(
      sql = paste0(base, " FROM ", plan$from),
      sel = "",
      okeys = character(),
      order = "r1, r2",
      dup = NULL
    ))
  }
  if (plan$type == "inner") {
    p <- if (identical(st$probe, "r")) "rr" else "lr"
    return(list(
      sql = paste0(base, " FROM ", plan$from),
      sel = "",
      okeys = character(),
      order = if (p == "rr") "r2, r1" else "r1, r2",
      dup = sprintf("SELECT count(*) > count(DISTINCT %s) FROM j1", p)
    ))
  }
  k <- sprintf("k%d", seq_along(plan$keys))
  list(
    sql = paste0(
      base,
      ", ",
      paste(sprintf("%s AS %s", plan$keys, k), collapse = ", "),
      " FROM ",
      plan$from
    ),
    sel = paste0(", ", paste(sprintf("j.%s AS %s", k, k), collapse = ", ")),
    okeys = k,
    order = paste0(paste(k, collapse = ", "), ", r1, r2"),
    dup = paste0(
      "SELECT count(*) > count(DISTINCT lr) OR count(*) > (SELECT count(*) FROM (SELECT DISTINCT ",
      paste(k, collapse = ", "),
      " FROM j1)) FROM j1"
    )
  )
}

# The relation of a chain (sql_from_items()): `t` the bound FROM tree, `qt`
# the query-level state (join_refs).  Raises the order flags of each join as
# sql_join_rels() does, and applies the WHERE.
sql_duck_chain_rel <- function(eng, plan, t, qt, outer) {
  if (plan$K == 3L) {
    l1 <- t$lhs$lhs$rel
    l2 <- t$lhs$rhs$rel
    l3 <- t$rhs$rel
    on1 <- t$lhs$on
  } else {
    l1 <- t$lhs$rel
    l2 <- t$rhs$rel
    l3 <- NULL
    on1 <- t$on
  }
  rels <- Filter(Negate(is.null), list(l1, l2, l3))
  tab <- function(rel) if (length(rel$cols)) rel$cols[[1]]$src_table else NA_character_
  if (
    !identical(vapply(rels, tab, ""), plan$tables) ||
      !identical(vapply(rels, function(r) nrow(r$data), 1L), plan$n)
  ) {
    rlang::abort("internal error: the PROC SQL DuckDB plan does not read the join it was made for")
  }
  conds1 <- sql_conjuncts(on1)
  st1 <- if (plan$types[1] == "inner") {
    sql_eqjoin_inner_static(
      l1,
      l2,
      qt$join_refs,
      conds1,
      sql_ctx(eng, l1, outer, qt = qt),
      sql_ctx(eng, l2, outer, qt = qt)
    )
  } else {
    sql_eqjoin_outer_static(l1, l2, rep(TRUE, length(conds1)))
  }
  q1 <- sql_duck_j1_sql(plan$j1, st1)
  r3 <- if (plan$K == 3L) ", r3" else ""
  # (a computed WHERE: whether a row returned is one its value may not be
  # the R path's on, `b`)
  has_b <- !is.null(plan$bad)
  sql <- paste0(
    "WITH j1 AS (",
    q1$sql,
    ") SELECT r1, r2",
    r3,
    if (has_b) ", b",
    ", d FROM (SELECT j.lr AS r1, j.rr AS r2",
    if (plan$K == 3L) ", t3.r0 AS r3" else "",
    q1$sel,
    if (has_b) paste0(", (", plan$bad, ") AS b"),
    ", NULL::BOOLEAN AS d, 0 AS s",
    sub("{J1}", "SELECT * FROM j1", plan$body, fixed = TRUE),
    if (!is.null(q1$dup)) {
      paste0(
        " UNION ALL SELECT NULL, NULL",
        if (plan$K == 3L) ", NULL" else "",
        strrep(", NULL", length(q1$okeys)),
        if (has_b) ", NULL",
        ", (",
        q1$dup,
        "), 1"
      )
    },
    ") ORDER BY s, ",
    q1$order,
    r3
  )
  res <- sql_duck_get(eng, sql, plan$params)
  # the first join's data check (on its rows before the WHERE): the last row
  dup <- FALSE
  if (!is.null(q1$dup)) {
    n <- nrow(res)
    dup <- isTRUE(res$d[n])
    res <- vctrs::vec_slice(res, -n)
    if (dup) {
      # the order of the first join's rows when the check fails: left row,
      # then right row (then the third table's row)
      i <- if (plan$K == 3L) {
        order(res$r1, res$r2, res$r3, na.last = TRUE, method = "radix")
      } else {
        order(res$r1, res$r2, na.last = TRUE, method = "radix")
      }
      res <- vctrs::vec_slice(res, i)
    }
  }
  if (st1$known && dup) {
    st1 <- sql_eqjoin_unknown(
      if (plan$types[1] == "inner") sql_eqjoin_why_several else sql_eqjoin_why_equal_keys
    )
  }
  ordered <- sql_eqjoin_apply(eng, st1)
  cols <- c(l1$cols, l2$cols)
  parts <- list(
    sql_rel_rows(l1, vctrs::vec_cast(res$r1, integer())),
    sql_rel_rows(l2, vctrs::vec_cast(res$r2, integer()))
  )
  if (plan$K == 3L) {
    # the second join reads a join: its order is not known (the static rule)
    jr <- list(cols = cols, data = tibble::tibble(.rows = 0L), ordered = ordered)
    st2 <- if (plan$types[2] == "inner") {
      sql_eqjoin_inner_static(jr, l3, qt$join_refs, sql_conjuncts(t$on), NULL, NULL)
    } else {
      sql_eqjoin_outer_static(jr, l3, rep(TRUE, plan$nkeys[2]))
    }
    ordered <- sql_eqjoin_apply(eng, st2)
    cols <- c(cols, l3$cols)
    parts[[3]] <- sql_rel_rows(l3, vctrs::vec_cast(res$r3, integer()))
  }
  data <- tibble::new_tibble(
    unlist(lapply(parts, function(p) unclass(p$data)), recursive = FALSE),
    nrow = nrow(res)
  )
  if (plan$where) {
    # (the R path's WHERE decides over these rows, sql_from_items())
    recheck <- has_b && any(res$b %in% TRUE)
    list(data = data, cols = cols, ordered = ordered, src = NULL, recheck = recheck)
  } else {
    list(data = data, cols = cols, ordered = ordered)
  }
}
