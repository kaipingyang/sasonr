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

# The deepest nesting of a computed condition written as SQL; a deeper one
# keeps the R path (the writing recurses once per level, and R's limit on
# nested evaluation is reached far earlier without the byte compiler).
sql_duck_depth_max <- 100L

# A computed condition `e` (a parsed WHERE expression, or NULL: none) as
# list(sql, bad, params, items), its constants the parameters $1, $2, ...
# (sql_duck_param()), or NULL when it is not covered.  `ref(e)`: the value of
# a column reference (sql_duck_ref_num() / sql_duck_ref_chr()) or NULL;
# `items`: the SELECT items (CALCULATED references).  With `proj`, the
# computed SELECT items too: `items`, per item that is not a star, its
# columns in the query (sql_duck_proj_item()) or NULL (a column, or an item
# the R path evaluates).
sql_duck_where_expr <- function(e, ref, items, proj = FALSE) {
  cx <- new.env(parent = emptyenv())
  cx$ref <- ref
  cx$items <- items
  cx$calc <- character()
  cx$params <- list()
  cx$pidx <- new.env(parent = emptyenv())
  cx$proj <- proj
  # (whether a part made constants its text does not name: IS MISSING of a
  # value never missing, an item not covered; then the constants are
  # numbered again below)
  cx$dropped <- FALSE
  cx$depth <- 0L
  b <- NULL
  r <- NULL
  if (!is.null(e)) {
    r <- tryCatch(sql_duck_x(e, cx), sql_duck_uncovered = function(c) NULL)
    b <- if (!is.null(r)) sql_duck_bool(r)
    if (is.null(b)) {
      return(NULL)
    }
  }
  # (the constants of the condition: the first ones)
  nw <- length(cx$params)
  pi <- list()
  if (proj) {
    plain <- Filter(function(it) !isTRUE(it$star), items)
    pi <- vector("list", length(plain))
    for (j in seq_along(plain)) {
      if (!identical(plain[[j]]$expr$node, "col")) {
        pi[j] <- list(sql_duck_proj_item(plain[[j]]$expr, cx, j))
        if (is.null(pi[[j]])) {
          cx$dropped <- TRUE
        }
      }
    }
  }
  sel <- unlist(lapply(pi, function(p) p$sql))
  if (nchar(b %||% "") + nchar(r$bad %||% "") + sum(nchar(sel)) > sql_duck_expr_max) {
    return(NULL)
  }
  if (!cx$dropped) {
    # (every constant is named, those of the condition first)
    return(list(sql = b, bad = r$bad, params = cx$params, items = pi, nw = nw))
  }
  # (the parameters the text names, numbered again in order: a part of a
  # value IS MISSING does not read, or an item not covered, is not in the
  # text)
  txt <- c(b %||% "", r$bad %||% "", sel)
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
    if (!is.null(b)) {
      b <- txt[1]
    }
    if (!is.null(r$bad)) {
      r$bad <- txt[2]
    }
    k <- 2L
    for (j in seq_along(pi)) {
      if (!is.null(pi[[j]])) {
        nn <- length(pi[[j]]$sql)
        pi[[j]]$sql[] <- txt[k + seq_len(nn)]
        k <- k + nn
      }
    }
    cx$params <- cx$params[used]
  }
  list(sql = b, bad = r$bad, params = cx$params, items = pi, nw = NULL)
}

# Text `sql` with the parameters $<k> of `params` it names only, numbered
# again from 1: list(sql, params).
sql_duck_renumber <- function(sql, params) {
  m <- gregexpr("\\$[0-9]+", sql)
  k <- as.integer(substring(regmatches(sql, m)[[1]], 2L))
  used <- sort(unique(k))
  regmatches(sql, m) <- list(paste0("$", match(k, used)))
  list(sql = sql, params = params[used])
}

# The values of the computed SELECT items of a query (`proj`: per item that
# is not a star its columns, sql_duck_proj_item(); `res`: the result, `o`:
# the order of its rows or NULL): per item its values (numbers with their
# missing values, character values without trailing blanks) or NULL, also
# for an item with a row the R path decides (its `b<j>`): the R path
# evaluates it.
sql_duck_proj_vals <- function(proj, res, o) {
  out <- vector("list", length(proj))
  for (j in seq_along(proj)) {
    p <- proj[[j]]
    if (is.null(p)) {
      next
    }
    b <- res[[paste0("b", j)]]
    # (no row: the R path evaluates the constant parts of the item once, and
    # may write a message or fail on them)
    if (!is.null(b) && (any(b %in% TRUE) || !length(b))) {
      next
    }
    if (p$t == "chr") {
      v <- res[[paste0("s", j)]]
    } else {
      v <- as.double(res[[paste0("v", j)]])
      m <- res[[paste0("m", j)]]
      if (!is.null(m)) {
        at <- which(!is.na(m))
        v[at] <- NA_real_
        sp <- at[m[at] != 1L]
        if (length(sp)) {
          # (rank 0 ._, 2..27 .A-.Z)
          v[sp] <- sas_missing_vec(c("_", "", LETTERS)[m[sp] + 1L])
        }
      }
    }
    out[j] <- list(if (is.null(o)) v else v[o])
  }
  out
}

# The columns of computed SELECT item `e` (the `j`th item that is not a
# star) in the query, or NULL when it is not covered (the R path evaluates
# it): list(t, sql), `sql` the select expressions by their names: `v<j>` the
# value (a number; not read where it is missing), `m<j>` the rank of its
# missing value (NULL for a number; none when it is never missing), `s<j>` a
# character value without its trailing blanks, `b<j>` whether the R path may
# give another value or a message on the row (none when it may not on any).
sql_duck_proj_item <- function(e, cx, j) {
  cx$in_item <- TRUE
  d0 <- cx$depth
  on.exit({
    cx$in_item <- FALSE
    cx$depth <- d0
  })
  x <- tryCatch(sql_duck_x(e, cx), sql_duck_uncovered = function(c) NULL)
  if (is.null(x)) {
    return(NULL)
  }
  if (x$t == "chr") {
    out <- c(s = x$s)
  } else {
    x <- sql_duck_num(x)
    out <- c(v = x$v)
    if (!is.null(x$mc)) {
      out <- c(out, m = sprintf("(CASE WHEN %s THEN %s END)", x$mc, x$m))
    }
  }
  if (!is.null(x$bad)) {
    out <- c(out, b = sprintf("coalesce(%s, FALSE)", x$bad))
  }
  list(
    t = if (x$t == "chr") "chr" else "num",
    sql = stats::setNames(unname(out), paste0(names(out), j))
  )
}

# A constant as the parameter $<k> of the query (the same value once): the
# text of a condition is the same for other constants, so its prepared
# statement is made once (sql_duck_get()).
sql_duck_param <- function(cx, v, type) {
  key <- if (is.character(v)) paste0("s", v) else sprintf("n%a", v)
  k <- cx$pidx[[key]]
  if (is.null(k)) {
    k <- length(cx$params) + 1L
    env_append(cx, "params", v)
    assign(key, k, envir = cx$pidx)
  }
  paste0("CAST($", k, " AS ", type, ")")
}

# The column references of expression `e` (list of col nodes), those of the
# SELECT items its CALCULATED references name included (each item once).
# `e` may be a list of expressions (one walk over all of them).
sql_duck_expr_cols <- function(e, items) {
  out <- list()
  done <- character()
  stack <- if (is.list(e) && is.null(e$node)) e else list(e)
  while (length(stack)) {
    x <- stack[[length(stack)]]
    stack[[length(stack)]] <- NULL
    if (!is.list(x) || is.null(x$node)) {
      next
    }
    if (x$node == "col") {
      out[[length(out) + 1L]] <- x
    } else if (x$node == "calc") {
      if (!x$name %in% done) {
        done <- c(done, x$name)
        it <- Find(function(i) !isTRUE(i$star) && identical(i$alias, x$name), items)
        if (!is.null(it)) stack[[length(stack) + 1L]] <- it$expr
      }
    } else {
      for (k in sql_node_kids(x)) {
        stack[[length(stack) + 1L]] <- k
      }
    }
  }
  out
}

# A number of a registered column: `col` its value, `m` its rank column
# (NULL: never missing).  A number is list(t = "num", v, mc, m, bad): `mc`
# the condition that it is missing (NULL: never), `m` the rank of its missing
# value where `mc` holds.
# `bd`: the bounds of its numbers (sql_duck_bounds()).
sql_duck_ref_num <- function(col, m = NULL, bd = NULL) {
  list(
    t = "num",
    v = col,
    mc = if (!is.null(m)) paste0(m, " IS NOT NULL"),
    m = m,
    bad = NULL,
    bd = bd %||% sql_duck_bd_any
  )
}

# Bounds of the numbers of a value (its missing values aside): c(hi, lo, z),
# `hi` an upper bound of their magnitude, `lo` a lower bound of the magnitude
# of those that are not 0, `z` whether one may be 0.  With them a result of
# + - * / is known to be 0 or a finite normal number, so its row needs no
# check (sql_duck_arith()).
sql_duck_bd_any <- c(hi = Inf, lo = 0, z = 1)

# The bounds of the numbers of column `x`, from its values (once per
# registered column).
sql_duck_bounds <- function(x) {
  a <- abs(x[is.finite(x)])
  nz <- a[a != 0]
  c(
    hi = if (length(a)) max(a) else 0,
    lo = if (length(nz)) min(nz) else Inf,
    z = as.numeric(any(a == 0))
  )
}

# The bounds of a result (`op` of operands with bounds `a`, `b`): for + and
# -, a value that is not 0 is at least the unit in the last place of the
# smaller lower bound; the bounds are loose, never tight.
sql_duck_bd_op <- function(op, a, b) {
  out <- switch(
    op,
    "+" = ,
    "-" = c(a[["hi"]] + b[["hi"]], min(a[["lo"]], b[["lo"]]) * 2^-53, 1),
    "*" = c(a[["hi"]] * b[["hi"]], a[["lo"]] * b[["lo"]], max(a[["z"]], b[["z"]])),
    "/" = c(
      if (b[["lo"]] > 0) a[["hi"]] / b[["lo"]] else Inf,
      if (is.finite(b[["hi"]])) a[["lo"]] / b[["hi"]] else 0,
      a[["z"]]
    )
  )
  out[is.na(out)] <- c(Inf, 0, 1)[is.na(out)]
  stats::setNames(out, c("hi", "lo", "z"))
}

# Whether every result with bounds `bd` is 0 or a finite normal number (with
# a margin for the rounding of the bounds).
sql_duck_bd_ok <- function(bd) bd[["hi"]] < 1e300 && bd[["lo"]] > 1e-300

# A character value of a registered column (without trailing blanks).
sql_duck_ref_chr <- function(col) list(t = "chr", s = col, bad = NULL)

# (a plain condition object: no call stack is captured)
sql_duck_uncov <- function() {
  stop(structure(
    class = c("sql_duck_uncovered", "error", "condition"),
    list(message = "not covered", call = NULL)
  ))
}

# The value of node `e`: list(t = "num", v, mc, m, bad), list(t = "chr", s, bad)
# or list(t = "bool", b, bad); not covered: the condition sql_duck_uncovered.
sql_duck_x <- function(e, cx) {
  cx$depth <- cx$depth + 1L
  if (cx$depth > sql_duck_depth_max) {
    sql_duck_uncov()
  }
  r <- sql_duck_x1(e, cx)
  cx$depth <- cx$depth - 1L
  # (the text of a part is part of its parent's, repeated in some operators:
  # a part over the limit stops the writing at once, not after the whole
  # tree is written)
  if (is.list(r) && sum(nchar(unlist(r[names(r) != "t"]), keepNA = FALSE)) > sql_duck_expr_max) {
    sql_duck_uncov()
  }
  r
}

sql_duck_x1 <- function(e, cx) {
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
      list(
        t = "num",
        v = sql_duck_param(cx, v, "DOUBLE"),
        mc = NULL,
        m = NULL,
        bad = NULL,
        bd = c(hi = abs(v), lo = if (v != 0) abs(v) else Inf, z = as.numeric(v == 0))
      )
    },
    missing = {
      code <- sas_miss_code(sas_missing(e$code))
      if (length(code) != 1L || is.na(code)) {
        sql_duck_uncov()
      }
      list(
        t = "num",
        v = "0.0",
        mc = "TRUE",
        m = as.character(code),
        bad = NULL,
        bd = c(hi = 0, lo = Inf, z = 0)
      )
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
            mc = a$mc,
            m = if (!is.null(a$mc)) "1",
            bd = a$bd,
            # (a missing operand: the R path's missing-value bookkeeping of
            # the unary minus decides, sas_rt_neg())
            bad = sql_duck_or(a$bad, a$mc)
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
      if (e$op == "**" && isTRUE(cx$in_item)) {
        return(sql_duck_pow(sql_duck_num(X(e$lhs)), sql_duck_num(X(e$rhs))))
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
      if (a$t != "chr") {
        # (the value's text is not all named)
        cx$dropped <- TRUE
      }
      b <- switch(
        a$t,
        chr = sprintf("(%s = '')", a$s),
        bool = "FALSE",
        num = if (is.null(a$mc)) "FALSE" else sprintf("(%s)", a$mc)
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
  els <- if (is.null(els)) {
    list(v = "0.0", mc = "TRUE", m = "1", bd = c(hi = 0, lo = Inf, z = 0))
  } else {
    sql_duck_num(els)
  }
  all_v <- c(vals, list(els))
  v <- sel(vapply(vals, `[[`, "", "v"), els$v)
  # (the hull of the bounds of the values)
  bds <- vapply(all_v, function(x) x$bd, c(hi = 0, lo = 0, z = 0))
  bd <- c(hi = max(bds["hi", ]), lo = min(bds["lo", ]), z = max(bds["z", ]))
  if (all(vapply(all_v, function(x) is.null(x$mc), logical(1)))) {
    return(list(t = "num", v = v, mc = NULL, m = NULL, bad = bad, bd = bd))
  }
  mcs <- vapply(all_v, function(x) x$mc %||% "FALSE", "")
  ms <- vapply(all_v, function(x) x$m %||% "NULL", "")
  n <- length(vals)
  list(
    t = "num",
    v = v,
    mc = sel(mcs[seq_len(n)], mcs[n + 1L]),
    m = sel(ms[seq_len(n)], ms[n + 1L]),
    bad = bad,
    bd = bd
  )
}

# + - * / of two numbers (op_arith(), op_div()).
sql_duck_arith <- function(op, a, b) {
  v <- sprintf("(%s %s %s)", a$v, op, b$v)
  mcs <- c(a$mc, b$mc)
  miss <- if (length(mcs)) paste0("(", paste(mcs, collapse = " OR "), ")")
  # (both operands are numbers)
  both <- if (!is.null(miss)) paste0("NOT ", miss, " AND ")
  bd <- sql_duck_bd_op(op, a$bd, b$bd)
  # (a result that is not 0 or a finite normal number; NaN compares false;
  # none when the bounds of the operands exclude it)
  odd <- if (!sql_duck_bd_ok(bd)) {
    sprintf(
      "NOT (%s = 0 OR abs(%s) BETWEEN 2.2250738585072014e-308 AND 1.7976931348623157e308)",
      v,
      v
    )
  }
  if (op == "/") {
    zero <- if (b$bd[["z"]] > 0) sprintf("%s = 0", b$v)
    mc <- if (length(c(mcs, zero))) paste0("(", paste(c(mcs, zero), collapse = " OR "), ")")
  } else {
    zero <- NULL
    mc <- miss
  }
  chk <- c(zero, odd)
  own <- if (length(chk)) {
    sprintf("coalesce(%s(%s), FALSE)", both %||% "", paste(chk, collapse = " OR "))
  }
  list(
    t = "num",
    v = v,
    mc = mc,
    m = if (!is.null(mc)) "1",
    bad = sql_duck_or(a$bad, b$bad, own),
    bd = bd
  )
}

# ** of two numbers (op_pow()): the value of R's `^` (x * x for the power 2;
# 1 for the base 1 or the power 0; 0 for the base 0), missing when an
# operand is missing.  The rows where the R path writes a message or fails
# (0 to a power that is not positive, a negative base to a power that is not
# an integer, a result that is not 0 or a finite normal number) are `bad`.
sql_duck_pow <- function(a, b) {
  v <- sprintf(
    "(CASE WHEN %2$s = 2.0 THEN %1$s * %1$s WHEN %1$s = 1.0 OR %2$s = 0.0 THEN 1.0 WHEN %1$s = 0.0 THEN 0.0 ELSE pow(%1$s, %2$s) END)",
    a$v,
    b$v
  )
  mcs <- c(a$mc, b$mc)
  miss <- if (length(mcs)) paste0("(", paste(mcs, collapse = " OR "), ")")
  both <- if (!is.null(miss)) paste0("NOT ", miss, " AND ")
  chk <- sprintf(
    "(%1$s = 0.0 AND %2$s <= 0.0) OR (%1$s < 0.0 AND %2$s <> trunc(%2$s)) OR NOT (%3$s = 0 OR abs(%3$s) BETWEEN 2.2250738585072014e-308 AND 1.7976931348623157e308)",
    a$v,
    b$v,
    v
  )
  list(
    t = "num",
    v = v,
    mc = miss,
    m = if (!is.null(miss)) "1",
    bad = sql_duck_or(a$bad, b$bad, sprintf("coalesce(%s(%s), FALSE)", both %||% "", chk)),
    bd = sql_duck_bd_any
  )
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
  if (is.null(a$mc) && is.null(b$mc)) {
    return(sprintf("(%s %s %s)", a$v, sop, b$v))
  }
  # one side never missing: a missing value is lower than any number
  if (is.null(a$mc) || is.null(b$mc)) {
    if (is.null(a$mc)) {
      t <- a
      a <- b
      b <- t
      op <- sql_duck_flip[[op]]
      sop <- sql_duck_ops[[op]]
    }
    low <- op %in% c("<", "<=", "^=")
    return(sprintf(
      "(%s %s %s %s %s)",
      if (low) a$mc else paste0("NOT ", a$mc),
      if (low) "OR" else "AND",
      a$v,
      sop,
      b$v
    ))
  }
  # (the rank of the missing value, 100 for a number; then the number)
  key <- function(x) {
    c(
      if (identical(x$mc, paste0(x$m, " IS NOT NULL"))) {
        sprintf("coalesce(%s, 100)", x$m)
      } else {
        sprintf("(CASE WHEN %s THEN %s ELSE 100 END)", x$mc, x$m)
      },
      sprintf("(CASE WHEN %s THEN 0.0 ELSE %s END)", x$mc, x$v)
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
      mc = NULL,
      m = NULL,
      bd = c(hi = 1, lo = 1, z = 1),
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
    num = if (is.null(x$mc)) {
      sprintf("coalesce(%s <> 0, FALSE)", x$v)
    } else {
      sprintf("(NOT %s AND coalesce(%s <> 0, FALSE))", x$mc, x$v)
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
