# PROC SQL expressions in DuckDB: computed WHERE conditions and SELECT items ---
# A WHERE condition that is not a list of comparisons of a column with a
# constant (sql_duck_conds()) is written as one DuckDB condition when every
# part of it is covered:
# - column references and constants (numbers, date, time and datetime
#   constants, missing values, strings), CALCULATED references to a SELECT
#   item;
# - the arithmetic operators + - * / and the unary minus, the comparisons
#   (not the truncated ones), AND, OR, NOT, IN with a list, BETWEEN-AND,
#   IS [NOT] MISSING / IS [NOT] NULL, CASE (simple and searched).
# Anything else (functions, ||, **, LIKE, CONTAINS, a value of the wrong
# type, subqueries ...) keeps the statement on the R path.
#
# A value is written with the SAS semantics of the R path (values.R):
# - a number as two expressions: `v`, its value, and `m`, the rank of its
#   missing value (._ 0, . 1, .A-.Z 2-27; NULL for a number; no `m` at all
#   when it is never missing); missing values are lower than any number and
#   ordered by that rank, -0 equals 0;
# - the result of + - * / and of the unary minus is the missing value `.`
#   when an operand is missing, and of / also when the divisor is 0;
# - a character value without its trailing blanks (then the byte order of
#   DuckDB is the order of blank-padded values, sql_duck.R);
# - a condition as a boolean that is never NULL (a missing value and 0 are
#   false); a comparison, AND, OR and NOT give 1 or 0 when used as a number.
# A row on which the R path would write a log message, raise an error or
# give another value is flagged by the condition `bad` (an operation whose
# operands are not missing with a result that is not finite, a number below
# the smallest normal number (flushed to zero by the R path, or an error) or
# a division by 0); every operand is evaluated on every row there, so every
# part's `bad` counts.  The query returns the rows where the condition or
# `bad` holds and whether `bad` held on one of them; when it did, the R path's
# evaluation of the WHERE decides over those rows (it gives the same rows,
# messages and errors as over all rows: the other rows are false without a
# message).

# The largest SQL text of a computed condition (deep nesting writes operands
# more than once); a longer one keeps the R path.
sql_duck_expr_max <- 20000L

# A computed condition `e` (a parsed WHERE expression) as list(sql, bad,
# params), its constants the parameters $1, $2, ... (sql_duck_param()), or
# NULL when it is not covered.  `ref(e)`: the value of a column
# reference (sql_duck_ref_num() / sql_duck_ref_chr()) or NULL; `items`: the
# SELECT items (CALCULATED references).
sql_duck_where_expr <- function(e, ref, items) {
  cx <- new.env(parent = emptyenv())
  cx$ref <- ref
  cx$items <- items
  cx$calc <- character()
  cx$params <- list()
  cx$pkeys <- character()
  r <- tryCatch(sql_duck_x(e, cx), sql_duck_uncovered = function(c) NULL)
  b <- if (!is.null(r)) sql_duck_bool(r)
  if (is.null(b)) {
    return(NULL)
  }
  if (nchar(b) + nchar(r$bad %||% "") > sql_duck_expr_max) {
    return(NULL)
  }
  # (the parameters the text names, numbered again in order: a part of a
  # value IS MISSING does not read is not in the text)
  txt <- c(b, r$bad %||% "")
  used <- unique(as.integer(unlist(regmatches(txt, gregexpr("(?<=\\$)[0-9]+", txt, perl = TRUE)))))
  used <- sort(used)
  if (!identical(used, seq_along(cx$params))) {
    map <- integer(length(cx$params))
    map[used] <- seq_along(used)
    txt <- vapply(
      txt,
      function(t) {
        m <- gregexpr("\\$[0-9]+", t)
        regmatches(t, m) <- lapply(regmatches(t, m), function(s) {
          paste0("$", map[as.integer(substring(s, 2L))])
        })
        t
      },
      "",
      USE.NAMES = FALSE
    )
    b <- txt[1]
    if (!is.null(r$bad)) {
      r$bad <- txt[2]
    }
    cx$params <- cx$params[used]
  }
  list(sql = b, bad = r$bad, params = cx$params)
}

# A constant as the parameter $<k> of the query (the same value once): the
# text of a condition is the same for other constants, so its prepared
# statement is made once (sql_duck_get()).
sql_duck_param <- function(cx, v, type) {
  key <- if (is.character(v)) paste0("s", v) else sprintf("n%a", v)
  k <- match(key, cx$pkeys)
  if (is.na(k)) {
    cx$pkeys <- c(cx$pkeys, key)
    cx$params <- c(cx$params, list(v))
    k <- length(cx$params)
  }
  sprintf("CAST($%d AS %s)", k, type)
}

# A number of a registered column: `col` its value, `m` its rank column
# (NULL: never missing).
sql_duck_ref_num <- function(col, m = NULL) list(t = "num", v = col, m = m, bad = NULL)

# A character value of a registered column (without trailing blanks).
sql_duck_ref_chr <- function(col) list(t = "chr", s = col, bad = NULL)

# (a plain condition object: no call stack is captured)
sql_duck_uncov <- function() {
  stop(structure(
    class = c("sql_duck_uncovered", "error", "condition"),
    list(message = "not covered", call = NULL)
  ))
}

# The value of node `e`: list(t = "num", v, m, bad), list(t = "chr", s, bad)
# or list(t = "bool", b, bad); not covered: the condition sql_duck_uncovered.
sql_duck_x <- function(e, cx) {
  X <- function(x) sql_duck_x(x, cx)
  if (!is.list(e) || is.null(e$node)) {
    sql_duck_uncov()
  }
  switch(
    e$node,
    col = cx$ref(e) %||% sql_duck_uncov(),
    calc = {
      it <- Find(function(i) !isTRUE(i$star) && identical(i$alias, e$name), cx$items)
      if (is.null(it) || e$name %in% cx$calc) {
        sql_duck_uncov()
      }
      cx$calc <- c(cx$calc, e$name)
      on.exit(cx$calc <- utils::head(cx$calc, -1L))
      X(it$expr)
    },
    num = {
      v <- e$value
      if (
        !identical(e$kind, "num") &&
          !e$kind %in% c("date", "time", "datetime") ||
          !is.double(v) ||
          length(v) != 1L ||
          !is.finite(v) ||
          has_subnormal(v)
      ) {
        sql_duck_uncov()
      }
      list(t = "num", v = sql_duck_param(cx, v, "DOUBLE"), m = NULL, bad = NULL)
    },
    missing = {
      code <- sas_miss_code(sas_missing(e$code))
      if (length(code) != 1L || is.na(code)) {
        sql_duck_uncov()
      }
      list(t = "num", v = "0.0", m = as.character(code), bad = NULL)
    },
    str = {
      v <- e$value
      if (!is.character(v) || length(v) != 1L || !sql_duck_chr_ok(v)) {
        sql_duck_uncov()
      }
      list(t = "chr", s = sql_duck_param(cx, chr_rtrim(v), "VARCHAR"), bad = NULL)
    },
    unary = {
      a <- X(e$arg)
      switch(
        e$op,
        "-" = {
          a <- sql_duck_num(a)
          list(
            t = "num",
            v = sprintf("(-%s)", a$v),
            m = if (!is.null(a$m)) sprintf("(CASE WHEN %s IS NOT NULL THEN 1 END)", a$m),
            # (a missing operand: the R path's missing-value bookkeeping of
            # the unary minus decides, sas_rt_neg())
            bad = sql_duck_or(a$bad, if (!is.null(a$m)) sprintf("(%s IS NOT NULL)", a$m))
          )
        },
        not = list(t = "bool", b = sprintf("(NOT %s)", sql_duck_bool_or_stop(a)), bad = a$bad),
        sql_duck_uncov()
      )
    },
    binary = {
      if (e$op %in% c("and", "or")) {
        a <- X(e$lhs)
        b <- X(e$rhs)
        return(list(
          t = "bool",
          b = sprintf(
            "(%s %s %s)",
            sql_duck_bool_or_stop(a),
            toupper(e$op),
            sql_duck_bool_or_stop(b)
          ),
          bad = sql_duck_or(a$bad, b$bad)
        ))
      }
      if (!e$op %in% c("+", "-", "*", "/")) {
        sql_duck_uncov()
      }
      sql_duck_arith(e$op, sql_duck_num(X(e$lhs)), sql_duck_num(X(e$rhs)))
    },
    compare = {
      if (isTRUE(e$colon) || !e$op %in% names(sql_duck_ops)) {
        sql_duck_uncov()
      }
      a <- X(e$lhs)
      b <- X(e$rhs)
      list(t = "bool", b = sql_duck_cmp(a, b, e$op), bad = sql_duck_or(a$bad, b$bad))
    },
    is_missing = {
      a <- X(e$lhs)
      b <- switch(
        a$t,
        chr = sprintf("(%s = '')", a$s),
        bool = "FALSE",
        num = if (is.null(a$m)) "FALSE" else sprintf("(%s IS NOT NULL)", a$m)
      )
      list(t = "bool", b = if (isTRUE(e$negate)) sprintf("(NOT %s)", b) else b, bad = a$bad)
    },
    in_list = {
      if (!length(e$items)) {
        sql_duck_uncov()
      }
      a <- X(e$lhs)
      bad <- a$bad
      parts <- character(length(e$items))
      for (k in seq_along(e$items)) {
        v <- X(e$items[[k]])
        parts[k] <- sql_duck_cmp(a, v, "=")
        bad <- sql_duck_or(bad, v$bad)
      }
      b <- paste0("(", paste(parts, collapse = " OR "), ")")
      list(t = "bool", b = if (isTRUE(e$negate)) sprintf("(NOT %s)", b) else b, bad = bad)
    },
    between = {
      a <- X(e$lhs)
      lo <- X(e$lo)
      hi <- X(e$hi)
      # the bounds in either order (sas_between())
      b <- sprintf(
        "(CASE WHEN %s THEN %s AND %s ELSE %s AND %s END)",
        sql_duck_cmp(lo, hi, ">"),
        sql_duck_cmp(a, hi, ">="),
        sql_duck_cmp(a, lo, "<="),
        sql_duck_cmp(a, lo, ">="),
        sql_duck_cmp(a, hi, "<=")
      )
      list(
        t = "bool",
        b = if (isTRUE(e$negate)) sprintf("(NOT %s)", b) else b,
        bad = sql_duck_or(a$bad, lo$bad, hi$bad)
      )
    },
    case = sql_duck_case(e, cx),
    sql_duck_uncov()
  )
}

# CASE: the first WHEN whose condition holds gives the value, else ELSE (a
# missing value or a blank without one); every condition and value is
# evaluated on every row (sas_f_sqlcase()).
sql_duck_case <- function(e, cx) {
  X <- function(x) sql_duck_x(x, cx)
  op <- if (!is.null(e$operand)) X(e$operand)
  if (!length(e$whens)) {
    sql_duck_uncov()
  }
  bad <- op$bad
  conds <- character(length(e$whens))
  vals <- vector("list", length(e$whens))
  for (k in seq_along(e$whens)) {
    w <- e$whens[[k]]
    c <- X(w$cond)
    conds[k] <- if (is.null(op)) sql_duck_bool_or_stop(c) else sql_duck_cmp(op, c, "=")
    vals[[k]] <- X(w$value)
    bad <- sql_duck_or(bad, c$bad, vals[[k]]$bad)
  }
  els <- if (!is.null(e$else_)) X(e$else_)
  bad <- sql_duck_or(bad, els$bad)
  types <- vapply(
    c(vals, if (!is.null(els)) list(els)),
    function(v) {
      if (v$t == "chr") "chr" else "num"
    },
    ""
  )
  if (length(unique(types)) != 1L) {
    sql_duck_uncov()
  }
  sel <- function(parts, other) {
    paste0(
      "(CASE",
      paste0(" WHEN ", conds, " THEN ", parts, collapse = ""),
      " ELSE ",
      other,
      " END)"
    )
  }
  if (types[1] == "chr") {
    s <- vapply(vals, `[[`, "", "s")
    return(list(t = "chr", s = sel(s, if (is.null(els)) "''" else els$s), bad = bad))
  }
  vals <- lapply(vals, sql_duck_num)
  els <- if (is.null(els)) list(v = "0.0", m = "1") else sql_duck_num(els)
  v <- sel(vapply(vals, `[[`, "", "v"), els$v)
  ms <- lapply(vals, `[[`, "m")
  m <- if (all(vapply(ms, is.null, logical(1))) && is.null(els$m)) {
    NULL
  } else {
    sel(vapply(ms, function(x) x %||% "NULL", ""), els$m %||% "NULL")
  }
  list(t = "num", v = v, m = m, bad = bad)
}

# + - * / of two numbers (op_arith(), op_div()).
sql_duck_arith <- function(op, a, b) {
  v <- sprintf("(%s %s %s)", a$v, op, b$v)
  ms <- c(a$m, b$m)
  miss <- if (length(ms)) paste0(ms, " IS NOT NULL", collapse = " OR ")
  # (both operands are numbers)
  both <- if (length(ms)) paste0("(", paste0(ms, " IS NULL", collapse = " AND "), ") AND ")
  odd <- sprintf("(NOT isfinite(%s) OR (%s <> 0 AND abs(%s) < 2.2250738585072014e-308))", v, v, v)
  if (op == "/") {
    zero <- sprintf("%s = 0", b$v)
    m <- sprintf("(CASE WHEN %s THEN 1 END)", paste(c(miss, zero), collapse = " OR "))
    own <- sprintf("coalesce(%s(%s OR %s), FALSE)", both %||% "", zero, odd)
  } else {
    m <- if (!is.null(miss)) sprintf("(CASE WHEN %s THEN 1 END)", miss)
    own <- sprintf("coalesce(%s%s, FALSE)", both %||% "", odd)
  }
  list(t = "num", v = v, m = m, bad = sql_duck_or(a$bad, b$bad, own))
}

# A comparison of two values of one type (sas_cmp()), as a boolean that is
# never NULL.
sql_duck_cmp <- function(a, b, op) {
  sop <- sql_duck_ops[[op]]
  if (a$t == "chr" || b$t == "chr") {
    if (a$t != b$t) {
      sql_duck_uncov()
    }
    return(sprintf("(%s %s %s)", a$s, sop, b$s))
  }
  a <- sql_duck_num(a)
  b <- sql_duck_num(b)
  if (is.null(a$m) && is.null(b$m)) {
    return(sprintf("(%s %s %s)", a$v, sop, b$v))
  }
  # (the rank of the missing value, 100 for a number; then the number)
  key <- function(x) {
    if (is.null(x$m)) {
      return(c("100", x$v))
    }
    c(
      sprintf("coalesce(%s, 100)", x$m),
      sprintf("(CASE WHEN %s IS NULL THEN %s ELSE 0.0 END)", x$m, x$v)
    )
  }
  ka <- key(a)
  kb <- key(b)
  eq <- sprintf("(%s = %s AND %s = %s)", ka[1], kb[1], ka[2], kb[2])
  switch(
    op,
    "=" = eq,
    "^=" = sprintf("(NOT %s)", eq),
    sprintf(
      "(%s %s %s OR (%s = %s AND %s %s %s))",
      ka[1],
      substr(sop, 1L, 1L),
      kb[1],
      ka[1],
      kb[1],
      ka[2],
      sop,
      kb[2]
    )
  )
}

# A value as a number (a condition is 1 or 0); a character value is not.
sql_duck_num <- function(x) {
  switch(
    x$t,
    num = x,
    bool = list(
      t = "num",
      v = sprintf("(CASE WHEN %s THEN 1.0 ELSE 0.0 END)", x$b),
      m = NULL,
      bad = x$bad
    ),
    sql_duck_uncov()
  )
}

# A value as a condition (sas_true(): a missing value and 0 are false), or
# NULL for a character value (the R path fails on it).
sql_duck_bool <- function(x) {
  switch(
    x$t,
    bool = x$b,
    num = if (is.null(x$m)) {
      sprintf("coalesce(%s <> 0, FALSE)", x$v)
    } else {
      sprintf("coalesce(%s IS NULL AND %s <> 0, FALSE)", x$m, x$v)
    },
    NULL
  )
}

sql_duck_bool_or_stop <- function(x) sql_duck_bool(x) %||% sql_duck_uncov()

# OR of the `bad` conditions that are there (NULL: none).
sql_duck_or <- function(...) {
  b <- c(...)
  if (!length(b)) {
    return(NULL)
  }
  if (length(b) == 1L) b else paste0("(", paste(b, collapse = " OR "), ")")
}


# SELECT items computed in R --------------------------------------------------
# The SELECT items of a statement in DuckDB are evaluated by the R path's
# code over the rows DuckDB selected (sql_select()): their values, types,
# lengths, attributes and NOTEs are those of the R path.  Covered: the
# operands and operators of the conditions above, ** and ||, and calls of the
# SAS functions that have a DuckDB macro (sql_macro_registry()).

# The column references of the SELECT items `items` (list of col nodes), or
# NULL when an item is not covered.  A star item is not looked at.
sql_duck_item_cols <- function(items) {
  aliases <- unlist(lapply(items, function(i) if (!isTRUE(i$star)) i$alias))
  out <- list()
  ok <- TRUE
  walk <- function(x) {
    if (!ok) {
      return(invisible())
    }
    if (!is.list(x) || is.null(x$node)) {
      ok <<- FALSE
      return(invisible())
    }
    kids <- switch(
      x$node,
      col = {
        out[[length(out) + 1L]] <<- x
        list()
      },
      calc = {
        if (!x$name %in% aliases) {
          ok <<- FALSE
        }
        list()
      },
      num = ,
      str = ,
      missing = list(),
      unary = if (x$op %in% c("-", "+", "not")) list(x$arg),
      binary = if (x$op %in% c("+", "-", "*", "/", "**", "and", "or", "||")) list(x$lhs, x$rhs),
      compare = if (!isTRUE(x$colon)) list(x$lhs, x$rhs),
      between = list(x$lhs, x$lo, x$hi),
      is_missing = list(x$lhs),
      in_list = if (length(x$items)) c(list(x$lhs), x$items),
      case = sql_node_kids(x),
      call = if (sql_duck_item_fn_ok(x)) x$args,
      NULL
    )
    if (is.null(kids)) {
      ok <<- FALSE
      return(invisible())
    }
    for (k in kids) {
      if (!is.null(k)) walk(k)
    }
    invisible()
  }
  for (it in items) {
    if (!isTRUE(it$star)) walk(it$expr)
  }
  if (ok) out else NULL
}

# A call of a SAS function with a DuckDB macro (not a summary function, no
# DISTINCT, no omitted argument).
sql_duck_item_fn_ok <- function(e) {
  if (is_sql_agg(e) || isTRUE(e$distinct) || !length(e$args)) {
    return(FALSE)
  }
  if (
    any(vapply(e$args, function(a) !is.list(a) || a$node %in% c("omitted", "star"), logical(1)))
  ) {
    return(FALSE)
  }
  name <- if (e$name %in% names(sql_fn_alias)) sql_fn_alias[[e$name]] else e$name
  name %in% sql_duck_macro_fns()
}

# The SAS functions with a DuckDB macro (lowercase), read once.
sql_duck_macro_fns <- function() {
  fns <- sql_duck_db$macro_fns
  if (is.null(fns)) {
    fns <- unique(tolower(sql_macro_registry()$fn[sql_macro_registry()$status == "exact"]))
    sql_duck_db$macro_fns <- fns
  }
  fns
}

# Whether the SELECT items are columns of the table (or `*`) only: a
# statement that may wait for the query of its run (sql_duck_defer.R).
sql_duck_items_plain <- function(items) {
  all(vapply(
    items,
    function(it) {
      isTRUE(it$star) &&
        is.null(it$table) ||
        !isTRUE(it$star) && is.null(it$alias) && identical(it$expr$node, "col")
    },
    logical(1)
  ))
}
