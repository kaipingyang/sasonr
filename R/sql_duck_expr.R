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
sql_duck_where_expr <- function(
  e,
  ref,
  items,
  proj = FALSE,
  single_table = FALSE,
  yearcutoff = 1940L,
  order_items = NULL,
  distinct_items = NULL,
  ds_where = NULL,
  rcols = NULL
) {
  cx <- new.env(parent = emptyenv())
  # (parts of the condition evaluated in R: sql_duck_rcol())
  cx$rcol <- rcols
  cx$rcol_list <- list()
  cx$ref <- ref
  cx$items <- items
  cx$calc <- character()
  cx$params <- list()
  cx$pidx <- new.env(parent = emptyenv())
  cx$proj <- proj
  cx$single_table <- single_table
  cx$yearcutoff <- yearcutoff
  # (whether a part made constants its text does not name: IS MISSING of a
  # value never missing, an item not covered; then the constants are
  # numbered again below)
  cx$dropped <- FALSE
  cx$depth <- 0L
  b <- NULL
  r <- NULL
  if (!is.null(e)) {
    cx$rcol_ok <- !is.null(rcols)
    r <- tryCatch(sql_duck_x(e, cx), sql_duck_uncovered = function(c) NULL)
    cx$rcol_ok <- FALSE
    b <- if (!is.null(r)) sql_duck_bool(r)
    if (is.null(b)) {
      return(NULL)
    }
  }
  ds_b <- NULL
  if (!is.null(ds_where)) {
    dr <- tryCatch(sql_duck_x(ds_where, cx), sql_duck_uncovered = function(c) NULL)
    if (is.null(dr) || !is.null(dr$bad)) {
      return(NULL)
    }
    ds_b <- sql_duck_bool(dr)
    if (is.null(ds_b)) {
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
  # DISTINCT key encodings (optional): every output item must be covered without `bad`
  dist <- NULL
  if (length(distinct_items)) {
    dist <- sql_duck_order_keys(distinct_items, cx, prefix = "_d")
    if (is.null(dist)) {
      return(NULL)
    }
  }
  # ORDER BY key encodings (optional): each key must be covered without `bad`
  ord <- NULL
  if (length(order_items)) {
    ord <- sql_duck_order_keys(order_items, cx, prefix = "_o")
    if (is.null(ord)) {
      return(NULL)
    }
  }
  sel <- unlist(lapply(pi, function(p) p$sql))
  dsql <- if (!is.null(dist)) dist$defs else character()
  osql <- if (!is.null(ord)) ord$defs else character()
  if (
    nchar(b %||% "") +
      nchar(r$bad %||% "") +
      nchar(ds_b %||% "") +
      sum(nchar(sel)) +
      sum(nchar(dsql)) +
      sum(nchar(osql)) >
      sql_duck_expr_max
  ) {
    return(NULL)
  }
  if (!cx$dropped) {
    # (every constant is named, those of the condition first)
    return(list(
      sql = b,
      bad = r$bad,
      ds_where = ds_b,
      params = cx$params,
      items = pi,
      nw = nw,
      ord = ord,
      dist = dist,
      rcols = cx$rcol_list
    ))
  }
  # (the parameters the text names, numbered again in order: a part of a
  # value IS MISSING does not read, or an item not covered, is not in the
  # text)
  txt <- c(b %||% "", r$bad %||% "", ds_b %||% "", sel, dsql, osql, if (!is.null(ord)) ord$direct)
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
    if (!is.null(ds_b)) {
      ds_b <- txt[3]
    }
    k <- 3L
    for (j in seq_along(pi)) {
      if (!is.null(pi[[j]])) {
        nn <- length(pi[[j]]$sql)
        pi[[j]]$sql[] <- txt[k + seq_len(nn)]
        k <- k + nn
      }
    }
    if (!is.null(dist) && length(dsql)) {
      dist$defs[] <- txt[k + seq_len(length(dsql))]
      k <- k + length(dsql)
    }
    if (!is.null(ord) && length(osql)) {
      ord$defs[] <- txt[k + seq_len(length(osql))]
      k <- k + length(osql)
      ord$direct <- txt[k + 1L]
    }
    cx$params <- cx$params[used]
  }
  list(
    sql = b,
    bad = r$bad,
    ds_where = ds_b,
    params = cx$params,
    items = pi,
    nw = NULL,
    ord = ord,
    dist = dist,
    rcols = cx$rcol_list
  )
}

# Build SAS-ordered DuckDB sort-key definitions and ORDER BY clause for
# `order_items` (list of list(expr, desc)).
sql_duck_order_keys <- function(order_items, cx, prefix = "_o") {
  defs <- character()
  spec <- character()
  direct <- character()
  for (k in seq_along(order_items)) {
    oi <- order_items[[k]]
    x <- tryCatch(sql_duck_x(oi$expr, cx), sql_duck_uncovered = function(c) NULL)
    if (is.null(x) || !is.null(x$bad)) {
      return(NULL)
    }
    dir <- if (isTRUE(oi$desc)) " DESC" else ""
    if (x$t == "chr") {
      nm <- paste0(prefix, "k", k)
      defs <- c(defs, stats::setNames(x$s, nm))
      spec <- c(spec, paste0(nm, dir))
      direct <- c(direct, paste0(x$s, dir))
    } else {
      x <- sql_duck_num(x)
      if (is.null(x$mc)) {
        nm <- paste0(prefix, "k", k)
        ex <- sprintf("((%s) + 0.0)", x$v)
        defs <- c(defs, stats::setNames(ex, nm))
        spec <- c(spec, paste0(nm, dir))
        direct <- c(direct, paste0(ex, dir))
      } else {
        mnm <- paste0(prefix, "m", k)
        vnm <- paste0(prefix, "k", k)
        mexpr <- if (identical(x$mc, paste0(x$m, " IS NOT NULL"))) {
          sprintf("coalesce(%s, 100)", x$m)
        } else {
          sprintf("(CASE WHEN %s THEN %s ELSE 100 END)", x$mc, x$m)
        }
        vexpr <- sprintf("(CASE WHEN %s THEN 0.0 ELSE (%s) + 0.0 END)", x$mc, x$v)
        defs <- c(defs, stats::setNames(c(mexpr, vexpr), c(mnm, vnm)))
        spec <- c(spec, paste0(mnm, dir), paste0(vnm, dir))
        direct <- c(direct, paste0(mexpr, dir), paste0(vexpr, dir))
      }
    }
  }
  list(
    defs = defs,
    spec_bare = paste(spec, collapse = ", "),
    spec = paste(c(spec, "r0"), collapse = ", "),
    direct = paste(c(direct, "r0"), collapse = ", "),
    direct_bare = paste(direct, collapse = ", ")
  )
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
    sql = stats::setNames(unname(out), paste0(names(out), j)),
    bd = if (x$t != "chr") x$bd,
    has_m = if (x$t != "chr") !is.null(x$mc) else FALSE,
    wide = isTRUE(x$wide)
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

# Resolve bounds of value `x` (supporting lazy thunk functions so comparisons
# and sort/group keys never scan numeric columns for arithmetic bounds).
sql_duck_get_bd <- function(x) {
  bd <- x$bd
  if (is.function(bd)) bd() else (bd %||% sql_duck_bd_any)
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
# `raw`: SQL expression yielding the column's exact untrimmed text (when known:
# either the column itself if it has no trailing blanks, or rpad to its uniform
# length); `pad_len`: declared SAS length for padded truncated comparisons;
# `wide`: values with bytes above 0x7F (sql_duck_wide()).
sql_duck_ref_chr <- function(
  col,
  raw = NULL,
  pad_len = NULL,
  has_blank = TRUE,
  min_len = NA_integer_,
  wide = FALSE
) {
  list(
    t = "chr",
    s = col,
    raw = raw,
    pad_len = pad_len,
    has_blank = has_blank,
    min_len = min_len,
    wide = wide,
    bad = NULL
  )
}

# Exact untrimmed SQL text of a character value `x`, or NULL when unknown.
sql_duck_chr_raw <- function(x, cx) {
  raw <- x[["raw"]]
  if (!is.null(raw)) {
    return(raw)
  }
  lit <- x[["lit_raw"]]
  if (!is.null(lit)) {
    if (identical(lit, chr_rtrim(lit))) {
      return(x$s)
    }
    cx$dropped <- TRUE
    return(sql_duck_param(cx, lit, "VARCHAR"))
  }
  NULL
}

# Values with bytes above 0x7F (UTF-8 text) are compared, ordered, grouped
# and tested for blanks, CONTAINS and IN in DuckDB by their bytes, as SAS
# does in a UTF-8 session.  Operations that count characters or bytes (the
# character functions, ||, LIKE, truncated comparisons) are not written for
# them: in a SELECT item the item, in a WHERE condition of one table the
# operation is evaluated in R (the function layer, sql_duck_rcol());
# anywhere else the statement fails loud.  `what`: the operation; `...`: its
# operands.
sql_duck_wide <- function(cx, what, ...) {
  if (!any(vapply(list(...), function(a) isTRUE(a$wide), logical(1)))) {
    return(invisible())
  }
  # (not covered: the statement is not routed, the R evaluation (the function
  # layer) decides)
  sql_duck_uncov()
}

# A part `e` of the WHERE condition of one table that has no DuckDB form
# (a function without an exact DuckDB form, PUT and INPUT, an
# operation on UTF-8 text ...) as a column evaluated in R: the function layer
# gives its values over every row of the table before the query, in the order
# of the parts in the condition (as the R evaluation of the whole condition
# would), and they are registered with the row numbers (sql_duck_rcols_put()).
# `cx$rcol`: list(name, type_of): the name of the registered frame, and the
# type of a part (list(type, len) or NULL: not known, not covered).  A part
# with a subquery, a summary function, MONOTONIC() or CALCULATED is not
# covered; nor is one whose type is not known without rows.
sql_duck_rcol <- function(e, cx) {
  rc <- cx$rcol
  if (is.null(rc) || !is.list(e) || identical(e$node, "col")) {
    sql_duck_uncov()
  }
  sc <- sql_tree_scan(e)
  if (sc$subq || sc$calc || sc$mono > 0L || sql_has_agg(e)) {
    sql_duck_uncov()
  }
  ty <- rc$type_of(e)
  if (is.null(ty) || !ty$type %in% c("num", "char")) {
    sql_duck_uncov()
  }
  k <- length(cx$rcol_list) + 1L
  cx$rcol_list[[k]] <- list(expr = e, type = ty$type)
  if (ty$type == "char") {
    # (its values may have bytes above 0x7F)
    sql_duck_ref_chr(paste0("_rx", k), wide = TRUE)
  } else {
    sql_duck_ref_num(paste0("_rx", k), paste0("_rxm", k))
  }
}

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
  w0 <- cx$nwide %||% 0L
  r <- if (isTRUE(cx$rcol_ok)) {
    d0 <- cx$depth
    n0 <- length(cx$rcol_list)
    tryCatch(sql_duck_x1(e, cx), sql_duck_uncovered = function(c) {
      cx$depth <- d0
      # (the parts of `e` evaluated in R are part of it)
      cx$rcol_list <- cx$rcol_list[seq_len(n0)]
      # (the constants the part wrote are not in the text)
      cx$dropped <- TRUE
      sql_duck_rcol(e, cx)
    })
  } else {
    sql_duck_x1(e, cx)
  }
  cx$depth <- cx$depth - 1L
  # (a character value made from a value with bytes above 0x7F is one too)
  if (is.list(r)) {
    if (isTRUE(r$wide)) {
      cx$nwide <- (cx$nwide %||% 0L) + 1L
    } else if (identical(r$t, "chr") && (cx$nwide %||% 0L) > w0) {
      r$wide <- TRUE
    }
  }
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
        const = v,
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
      if (!is.character(v) || length(v) != 1L || !sql_duck_chr_ok(v, wide = TRUE)) {
        sql_duck_uncov()
      }
      list(
        t = "chr",
        s = sql_duck_param(cx, chr_rtrim(v), "VARCHAR"),
        lit_raw = if (nzchar(v)) v else " ",
        wide = !sql_duck_chr_ok(v),
        bad = NULL
      )
    },
    unary = {
      a <- X(e$arg)
      switch(
        e$op,
        "+" = sql_duck_num(a),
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
      if (e$op == "||") {
        a <- X(e$lhs)
        b <- X(e$rhs)
        if (a$t != "chr" || b$t != "chr") {
          sql_duck_uncov()
        }
        sql_duck_wide(cx, "the concatenation operator ||", a, b)
        raw_l <- sql_duck_chr_raw(a, cx)
        if (is.null(raw_l)) {
          sql_duck_uncov()
        }
        raw_r <- sql_duck_chr_raw(b, cx)
        return(list(
          t = "chr",
          s = sprintf("rtrim((%s || %s), ' ')", raw_l, b$s),
          raw = if (!is.null(raw_r)) sprintf("(%s || %s)", raw_l, raw_r),
          bad = sql_duck_or(a$bad, b$bad)
        ))
      }
      if (e$op == "**") {
        return(sql_duck_pow(sql_duck_num(X(e$lhs)), sql_duck_num(X(e$rhs))))
      }
      if (!e$op %in% c("+", "-", "*", "/")) {
        sql_duck_uncov()
      }
      sql_duck_arith(e$op, sql_duck_num(X(e$lhs)), sql_duck_num(X(e$rhs)))
    },
    compare = {
      if (!e$op %in% names(sql_duck_ops)) {
        sql_duck_uncov()
      }
      if (isTRUE(e$colon)) {
        return(sql_duck_cmp_trunc(e, cx))
      }
      a <- X(e$lhs)
      b <- X(e$rhs)
      list(t = "bool", b = sql_duck_cmp(a, b, e$op), bad = sql_duck_or(a$bad, b$bad))
    },
    contains = {
      a <- X(e$lhs)
      b <- X(e$rhs)
      if (a$t != "chr" || b$t != "chr") {
        sql_duck_uncov()
      }
      # (CONTAINS trims trailing blanks of rhs, then tests INDEX > 0;
      # both operands are already rtrimmed printable ASCII)
      sql_duck_wide(cx, "CONTAINS", a, b)
      b_sql <- sprintf("(strpos(%s, %s) > 0)", a$s, b$s)
      list(
        t = "bool",
        b = if (isTRUE(e$negate)) sprintf("(NOT %s)", b_sql) else b_sql,
        bad = sql_duck_or(a$bad, b$bad)
      )
    },
    like = sql_duck_like(e, cx),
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
    call = sql_duck_call(e, cx),
    # (subqueries, MONOTONIC() ...: the transpiler's own nodes, sql_to_duck())
    if (!is.null(cx$hook)) cx$hook(e, cx) else sql_duck_uncov()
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
  conds_x <- vector("list", length(e$whens))
  vals <- vector("list", length(e$whens))
  for (k in seq_along(e$whens)) {
    w <- e$whens[[k]]
    c <- X(w$cond)
    conds_x[[k]] <- c
    conds[k] <- if (is.null(op)) sql_duck_bool_or_stop(c) else sql_duck_cmp(op, c, "=")
    vals[[k]] <- X(w$value)
    bad <- sql_duck_or(bad, c$bad, vals[[k]]$bad)
  }
  els <- if (!is.null(e$else_)) X(e$else_)
  bad <- sql_duck_or(bad, els$bad)
  # (the function layer does not cover CASE on UTF-8 text)
  do.call(sql_duck_wide, c(list(cx, "CASE", op), conds_x, vals, list(els)))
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
  bds <- vapply(all_v, sql_duck_get_bd, c(hi = 0, lo = 0, z = 0))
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
  bd <- sql_duck_bd_op(op, sql_duck_get_bd(a), sql_duck_get_bd(b))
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
    zero <- if (sql_duck_get_bd(b)[["z"]] > 0) sprintf("%s = 0", b$v)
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

# LIKE / NOT LIKE (with optional constant 1-byte ESCAPE).  Operands are
# rtrimmed printable ASCII (sas_f_sqllike()).
sql_duck_like <- function(e, cx) {
  a <- sql_duck_x(e$lhs, cx)
  b <- sql_duck_x(e$rhs, cx)
  if (a$t != "chr" || b$t != "chr") {
    sql_duck_uncov()
  }
  sql_duck_wide(cx, "LIKE", a, b)
  esc <- NULL
  if (!is.null(e$escape)) {
    if (!identical(e$escape$node, "str") || !sql_duck_chr_ok(e$escape$value)) {
      sql_duck_uncov()
    }
    ev <- chr_rtrim(e$escape$value)
    if (nchar(ev) > 1L) {
      sql_duck_uncov()
    }
    if (nzchar(ev)) {
      # a dangling trailing escape character is treated as literal in SAS,
      # whereas DuckDB raises an error: cover constant patterns without one
      if (!identical(e$rhs$node, "str") || !sql_duck_chr_ok(e$rhs$value)) {
        sql_duck_uncov()
      }
      pat <- chr_rtrim(e$rhs$value)
      cps <- strsplit(pat, "", fixed = TRUE)[[1]]
      k <- 1L
      while (k <= length(cps)) {
        if (cps[k] == ev) {
          if (k == length(cps)) {
            sql_duck_uncov()
          }
          k <- k + 2L
        } else {
          k <- k + 1L
        }
      }
      esc <- sql_duck_param(cx, ev, "VARCHAR")
    }
  }
  expr <- if (is.null(esc)) {
    sprintf("(%s LIKE %s)", a$s, b$s)
  } else {
    sprintf("(%s LIKE %s ESCAPE %s)", a$s, b$s, esc)
  }
  list(
    t = "bool",
    b = if (isTRUE(e$negate)) sprintf("(NOT %s)", expr) else expr,
    bad = sql_duck_or(a$bad, b$bad)
  )
}

# Truncated comparison (EQT, NET, LTT, LET, GTT, GET) on a single table:
# columns count with their declared length, literals as written; both are cut
# to the shorter length and compared ignoring trailing blanks (sql_trunc_operand()).
sql_duck_cmp_trunc <- function(e, cx) {
  if (!isTRUE(cx$single_table)) {
    sql_duck_uncov()
  }
  if (!all(c(e$lhs$node, e$rhs$node) %in% c("col", "str"))) {
    sql_duck_uncov()
  }
  a <- sql_duck_x(e$lhs, cx)
  b <- sql_duck_x(e$rhs, cx)
  if (a$t != "chr" || b$t != "chr") {
    sql_duck_uncov()
  }
  sql_duck_wide(cx, "a truncated comparison", a, b)
  side <- function(node, val) {
    if (identical(node$node, "col")) {
      if (is.null(val$pad_len) || is.na(val$pad_len)) {
        sql_duck_uncov()
      }
      sprintf("rpad(%s, %d, ' ')", val$s, as.integer(val$pad_len))
    } else {
      raw <- sql_duck_chr_raw(val, cx)
      if (is.null(raw)) sql_duck_uncov() else raw
    }
  }
  sa <- side(e$lhs, a)
  sb <- side(e$rhs, b)
  sop <- sql_duck_ops[[e$op]]
  # (printable ASCII: character length equals byte length)
  klen <- sprintf("least(length(%s), length(%s))", sa, sb)
  list(
    t = "bool",
    b = sprintf("(rtrim(left(%s, %s), ' ') %s rtrim(left(%s, %s), ' '))", sa, klen, sop, sb, klen),
    bad = sql_duck_or(a$bad, b$bad)
  )
}

# Flat native DuckDB SAS scalar functions -------------------------------------
# Functions emitted directly as flat DuckDB SQL expressions in the (v, m, s,
# bad) model: no nested list_transform lambdas, no STRUCT boxing.  Rows where
# the R path writes a data-error NOTE, fails loud, or hits a floating-point
# fuzz or boundary condition set `bad = TRUE` and fall back to sql_eval().
# Only functions whose registry contexts include `sql` are listed here;
# `data where`-only functions (SIGN, INTZ, FLOORZ, CEILZ, SQRT, LOG, LOG2,
# DIVIDE, TRIMN, LENGTHC, HOUR, MINUTE, SECOND, BOR, BXOR, BNOT, BLSHIFT,
# BRSHIFT) stay on the R path so context gates and approximate NOTEs match.

sql_duck_flat_fns <- c(
  "abs",
  "int",
  "floor",
  "ceil",
  "missing",
  "mod",
  "coalesce",
  "ifn",
  "min",
  "max",
  "sum",
  "mean",
  "n",
  "nmiss",
  "upcase",
  "lowcase",
  "strip",
  "trim",
  "left",
  "length",
  "lengthn",
  "index",
  "substr",
  "cats",
  "catt",
  "catx",
  "coalescec",
  "ifc",
  "reverse",
  "year",
  "month",
  "day",
  "weekday",
  "qtr",
  "mdy",
  "datepart",
  "timepart",
  "hms",
  "dhms",
  "band"
)

# Whether SAS function `name` (lowercase) is allowed to run in DuckDB without
# triggering a strict-mode gate, context gate, or approximate-feature NOTE.
sql_duck_fn_allowed <- function(name) {
  key <- paste0(name, "|", precision_level(), "|", isTRUE(getOption("sasonr.strict", TRUE)))
  cache <- sql_duck_db$fn_ok
  if (is.null(cache)) {
    cache <- new.env(parent = emptyenv())
    sql_duck_db$fn_ok <- cache
  }
  hit <- cache[[key]]
  if (!is.null(hit)) {
    return(hit)
  }
  reg <- sas_feature_registry("functions")
  i <- registry_row("functions", "function", name)
  if (is.null(i)) {
    i <- match(toupper(name), toupper(reg$name))
  }
  ctxs <- if (!is.na(i)) reg$contexts[[i]] else ""
  in_sql <- is.na(ctxs) || !nzchar(ctxs) || grepl("\\bsql\\b", ctxs)
  ok <- !is.na(i) && in_sql && !feature_gated(reg$status[[i]], reg$precision[[i]])
  assign(key, ok, envir = cache)
  ok
}

# A non-finite or subnormal guard for expression `v` when not missing (`both`).
sql_duck_num_finite_bad <- function(v, both = NULL) {
  sprintf(
    "coalesce(%sNOT (%s = 0 OR abs(%s) BETWEEN 2.2250738585072014e-308 AND 1.7976931348623157e308), FALSE)",
    both %||% "",
    v,
    v
  )
}

sql_duck_call <- function(e, cx) {
  if (is_sql_agg(e) && !is.null(cx$agg_ref)) {
    # (a summary function in HAVING or ORDER BY: sql_duck_group_post())
    return(cx$agg_ref(e))
  }
  if (!is.null(cx$call_hook)) {
    # (PUT/INPUT with a format, MONOTONIC(): the transpiler, sql_to_duck())
    r <- cx$call_hook(e, cx)
    if (!is.null(r)) {
      return(r)
    }
  }
  if (is_sql_agg(e) || isTRUE(e$distinct) || !length(e$args)) {
    sql_duck_uncov()
  }
  if (
    any(vapply(e$args, function(a) !is.list(a) || a$node %in% c("omitted", "star"), logical(1)))
  ) {
    sql_duck_uncov()
  }
  name <- if (e$name %in% names(sql_fn_alias)) sql_fn_alias[[e$name]] else e$name
  if (!name %in% sql_duck_flat_fns || !sql_duck_fn_allowed(name)) {
    sql_duck_uncov()
  }
  args <- lapply(e$args, sql_duck_x, cx = cx)
  if (name != "missing") {
    do.call(sql_duck_wide, c(list(cx, toupper(name)), args))
  }
  na <- length(args)
  all_bad <- do.call(sql_duck_or, lapply(args, `[[`, "bad"))
  need_num <- function(x) sql_duck_num(x)
  need_chr <- function(x) {
    if (x$t != "chr") sql_duck_uncov() else x
  }
  # helper: 1-arg numeric returning regular missing `.` on any missing input
  num1 <- function(a, v, bd = sql_duck_bd_any, own_bad = NULL) {
    list(
      t = "num",
      v = v,
      mc = a$mc,
      m = if (!is.null(a$mc)) "1",
      bd = bd,
      bad = sql_duck_or(a$bad, own_bad)
    )
  }
  switch(
    name,
    abs = {
      if (na != 1L) {
        sql_duck_uncov()
      }
      a <- need_num(args[[1]])
      num1(a, sprintf("abs(%s)", a$v), bd = a$bd)
    },
    int = ,
    floor = ,
    ceil = {
      if (na != 1L) {
        sql_duck_uncov()
      }
      a <- need_num(args[[1]])
      fn <- switch(name, int = "trunc", floor = "floor", ceil = "ceil")
      # SAS INT/FLOOR/CEIL apply 1e-12 fuzz near integers; rows within a safe
      # margin of an integer (when not already exact integers) fall back to R.
      # In SELECT projections, missing rows also defer to R so missing NaN bit
      # patterns match sas_f_int()/sas_f_floor()/sas_f_ceil() unchanged.
      not_m <- if (!is.null(a$mc)) paste0("NOT (", a$mc, ") AND ") else ""
      fuzz <- sprintf(
        "coalesce(%1$s((%2$s <> trunc(%2$s) AND abs(%2$s - round(%2$s)) < 1e-11 * greatest(1.0, abs(%2$s))) OR abs(%2$s) >= 4503599627370496.0), FALSE)",
        not_m,
        a$v
      )
      own <- if (isTRUE(cx$in_item)) sql_duck_or(fuzz, a$mc) else fuzz
      num1(
        a,
        sprintf("%s(%s)", fn, a$v),
        bd = c(hi = sql_duck_get_bd(a)[["hi"]] + 1, lo = 1, z = 1),
        own_bad = own
      )
    },
    missing = {
      if (na != 1L) {
        sql_duck_uncov()
      }
      a <- args[[1]]
      if (a$t != "chr") {
        cx$dropped <- TRUE
      }
      b <- switch(
        a$t,
        chr = sprintf("(%s = '')", a$s),
        bool = "FALSE",
        num = if (is.null(a$mc)) "FALSE" else sprintf("(%s)", a$mc)
      )
      list(t = "bool", b = b, bad = a$bad)
    },
    mod = {
      if (na != 2L) {
        sql_duck_uncov()
      }
      a <- need_num(args[[1]])
      b <- need_num(args[[2]])
      mcs <- c(a$mc, b$mc)
      miss <- if (length(mcs)) paste0("(", paste(mcs, collapse = " OR "), ")")
      both <- if (!is.null(miss)) paste0("NOT ", miss, " AND ") else ""
      # exact integer fast path (with -0 preserved when dividend < 0 and rem == 0);
      # non-integer / huge / zero-divisor rows fall back to R's sas_f_mod()
      bc <- b[["const"]]
      const_b <- !is.null(bc) && bc != 0 && bc == trunc(bc) && abs(bc) <= 1e15
      if (const_b) {
        cx$dropped <- TRUE
        bv <- sprintf("%.17g::DOUBLE", bc)
        raw_r <- sprintf("(%1$s - %2$s * trunc(%1$s / %2$s))", a$v, bv)
        own <- sprintf(
          "coalesce(%1$s(%2$s <> trunc(%2$s) OR abs(%2$s) > 1e15), FALSE)",
          both,
          a$v
        )
      } else {
        raw_r <- sprintf(
          "(%1$s - %2$s * trunc(%1$s / CASE WHEN %2$s <> 0.0 THEN %2$s ELSE NULL END))",
          a$v,
          b$v
        )
        own <- sprintf(
          "coalesce(%1$s(%3$s = 0.0 OR %2$s <> trunc(%2$s) OR %3$s <> trunc(%3$s) OR abs(%2$s) > 1e15 OR abs(%3$s) > 1e15), FALSE)",
          both,
          a$v,
          b$v
        )
      }
      v <- sprintf(
        "(CASE WHEN %s = 0.0 AND %s < 0.0 THEN -0.0::DOUBLE ELSE %s END)",
        raw_r,
        a$v,
        raw_r
      )
      list(
        t = "num",
        v = v,
        mc = miss,
        m = if (!is.null(miss)) "1",
        bd = if (const_b) c(hi = abs(bc), lo = 1, z = 1) else sql_duck_bd_any,
        bad = sql_duck_or(a$bad, b$bad, own)
      )
    },
    coalesce = {
      na_args <- lapply(args, need_num)
      # first non-missing argument; `.` (rank 1) when all are missing
      if (na == 1L) {
        a <- na_args[[1]]
        return(list(
          t = "num",
          v = a$v,
          mc = a$mc,
          m = if (!is.null(a$mc)) "1",
          bd = a$bd,
          bad = a$bad
        ))
      }
      w_parts <- vapply(
        na_args,
        function(a) {
          if (is.null(a$mc)) {
            paste0("WHEN TRUE THEN ", a$v)
          } else {
            sprintf("WHEN NOT (%s) THEN %s", a$mc, a$v)
          }
        },
        ""
      )
      v <- paste0("(CASE ", paste(w_parts, collapse = " "), " ELSE 0.0 END)")
      mcs <- lapply(na_args, `[[`, "mc")
      mc <- if (all(!vapply(mcs, is.null, logical(1)))) {
        paste0("(", paste(unlist(mcs), collapse = " AND "), ")")
      }
      bds <- vapply(na_args, sql_duck_get_bd, c(hi = 0, lo = 0, z = 0))
      bd <- c(hi = max(bds["hi", ]), lo = min(bds["lo", ]), z = max(bds["z", ]))
      list(t = "num", v = v, mc = mc, m = if (!is.null(mc)) "1", bd = bd, bad = all_bad)
    },
    coalescec = {
      ca <- lapply(args, need_chr)
      if (na == 1L) {
        return(ca[[1]])
      }
      w_parts <- vapply(ca, function(a) sprintf("WHEN %1$s <> '' THEN %1$s", a$s), "")
      list(
        t = "chr",
        s = paste0("(CASE ", paste(w_parts, collapse = " "), " ELSE '' END)"),
        bad = all_bad
      )
    },
    ifn = {
      if (!na %in% c(3L, 4L)) {
        sql_duck_uncov()
      }
      cnd <- need_num(args[[1]])
      tv <- need_num(args[[2]])
      fv <- need_num(args[[3]])
      mv <- if (na == 4L) need_num(args[[4]]) else fv
      # cond missing -> mv; cond != 0 -> tv; else fv (preserving special missings)
      c_miss <- cnd$mc %||% "FALSE"
      c_true <- sprintf("(NOT (%s) AND coalesce(%s <> 0.0, FALSE))", c_miss, cnd$v)
      pick <- function(a, b, c) {
        if (is.null(cnd$mc)) {
          sprintf("(CASE WHEN %s THEN %s ELSE %s END)", c_true, a, b)
        } else {
          sprintf("(CASE WHEN %s THEN %s WHEN %s THEN %s ELSE %s END)", c_miss, c, c_true, a, b)
        }
      }
      v <- pick(tv$v, fv$v, mv$v)
      all_v <- list(tv, fv, mv)
      bds <- vapply(all_v, sql_duck_get_bd, c(hi = 0, lo = 0, z = 0))
      bd <- c(hi = max(bds["hi", ]), lo = min(bds["lo", ]), z = max(bds["z", ]))
      if (all(vapply(all_v, function(x) is.null(x$mc), logical(1)))) {
        list(t = "num", v = v, mc = NULL, m = NULL, bd = bd, bad = all_bad)
      } else {
        list(
          t = "num",
          v = v,
          mc = pick(tv$mc %||% "FALSE", fv$mc %||% "FALSE", mv$mc %||% "FALSE"),
          m = pick(tv$m %||% "NULL", fv$m %||% "NULL", mv$m %||% "NULL"),
          bd = bd,
          bad = all_bad
        )
      }
    },
    ifc = {
      if (!na %in% c(3L, 4L)) {
        sql_duck_uncov()
      }
      cnd <- need_num(args[[1]])
      tv <- need_chr(args[[2]])
      fv <- need_chr(args[[3]])
      mv <- if (na == 4L) need_chr(args[[4]]) else fv
      c_miss <- cnd$mc %||% "FALSE"
      c_true <- sprintf("(NOT (%s) AND coalesce(%s <> 0.0, FALSE))", c_miss, cnd$v)
      s <- if (is.null(cnd$mc)) {
        sprintf("(CASE WHEN %s THEN %s ELSE %s END)", c_true, tv$s, fv$s)
      } else {
        sprintf(
          "(CASE WHEN %s THEN %s WHEN %s THEN %s ELSE %s END)",
          c_miss,
          mv$s,
          c_true,
          tv$s,
          fv$s
        )
      }
      list(t = "chr", s = s, bad = all_bad)
    },
    n = ,
    nmiss = {
      if (na < 2L) {
        sql_duck_uncov()
      }
      na_args <- lapply(args, need_num)
      terms <- vapply(
        na_args,
        function(a) {
          if (is.null(a$mc)) {
            if (name == "n") "1.0" else "0.0"
          } else if (name == "n") {
            sprintf("(CASE WHEN %s THEN 0.0 ELSE 1.0 END)", a$mc)
          } else {
            sprintf("(CASE WHEN %s THEN 1.0 ELSE 0.0 END)", a$mc)
          }
        },
        ""
      )
      list(
        t = "num",
        v = paste0("(", paste(terms, collapse = " + "), ")"),
        mc = NULL,
        m = NULL,
        bd = c(hi = na, lo = 1, z = 1),
        bad = all_bad
      )
    },
    min = ,
    max = ,
    sum = ,
    mean = {
      if (na < 2L || na > 4L) {
        sql_duck_uncov()
      }
      na_args <- lapply(args, need_num)
      sql_duck_call_stats(name, na_args, all_bad)
    },
    upcase = {
      if (na != 1L) {
        sql_duck_uncov()
      }
      a <- need_chr(args[[1]])
      raw <- sql_duck_chr_raw(a, cx)
      list(
        t = "chr",
        s = sprintf("upper(%s)", a$s),
        raw = if (!is.null(raw)) sprintf("upper(%s)", raw),
        bad = a$bad
      )
    },
    lowcase = {
      if (na != 1L) {
        sql_duck_uncov()
      }
      a <- need_chr(args[[1]])
      raw <- sql_duck_chr_raw(a, cx)
      list(
        t = "chr",
        s = sprintf("lower(%s)", a$s),
        raw = if (!is.null(raw)) sprintf("lower(%s)", raw),
        bad = a$bad
      )
    },
    strip = {
      if (na != 1L) {
        sql_duck_uncov()
      }
      a <- need_chr(args[[1]])
      # (already rtrimmed, so ltrim removes leading blanks)
      s <- sprintf("ltrim(%s, ' ')", a$s)
      list(t = "chr", s = s, raw = s, bad = a$bad)
    },
    trim = {
      if (na != 1L) {
        sql_duck_uncov()
      }
      a <- need_chr(args[[1]])
      list(
        t = "chr",
        s = a$s,
        raw = sprintf("(CASE WHEN %1$s = '' THEN ' ' ELSE %1$s END)", a$s),
        bad = a$bad
      )
    },
    left = {
      if (na != 1L) {
        sql_duck_uncov()
      }
      a <- need_chr(args[[1]])
      list(t = "chr", s = sprintf("ltrim(%s, ' ')", a$s), bad = a$bad)
    },
    length = {
      if (na != 1L) {
        sql_duck_uncov()
      }
      a <- need_chr(args[[1]])
      list(
        t = "num",
        v = sprintf("(CASE WHEN %1$s = '' THEN 1.0 ELSE CAST(length(%1$s) AS DOUBLE) END)", a$s),
        mc = NULL,
        m = NULL,
        bd = c(hi = 32767, lo = 1, z = 0),
        bad = a$bad
      )
    },
    lengthn = {
      if (na != 1L) {
        sql_duck_uncov()
      }
      a <- need_chr(args[[1]])
      list(
        t = "num",
        v = sprintf("CAST(length(%s) AS DOUBLE)", a$s),
        mc = NULL,
        m = NULL,
        bd = c(hi = 32767, lo = 1, z = 1),
        bad = a$bad
      )
    },
    index = {
      if (na != 2L) {
        sql_duck_uncov()
      }
      a <- need_chr(args[[1]])
      b <- need_chr(args[[2]])
      ra <- sql_duck_chr_raw(a, cx)
      rb <- sql_duck_chr_raw(b, cx)
      if (is.null(ra) || is.null(rb)) {
        sql_duck_uncov()
      }
      list(
        t = "num",
        v = sprintf("CAST(strpos(%s, %s) AS DOUBLE)", ra, rb),
        mc = NULL,
        m = NULL,
        bd = c(hi = 32767, lo = 1, z = 1),
        bad = all_bad
      )
    },
    substr = {
      if (!na %in% c(2L, 3L)) {
        sql_duck_uncov()
      }
      a <- need_chr(args[[1]])
      ra <- sql_duck_chr_raw(a, cx)
      if (is.null(ra)) {
        sql_duck_uncov()
      }
      p <- need_num(args[[2]])
      pc <- p[["const"]]
      const_p <- !is.null(pc) && is.null(p$mc) && trunc(pc) >= 1 && abs(pc) <= 32767
      if (na == 2L) {
        if (const_p) {
          cx$dropped <- TRUE
          pi <- as.integer(trunc(pc))
          p_bad <- if (!is.na(a$min_len %||% NA_integer_) && a$min_len >= pi) {
            NULL
          } else {
            sprintf("(length(%s) < %d)", ra, pi)
          }
          s <- sprintf("rtrim(substring(%s, %d), ' ')", ra, pi)
          list(t = "chr", s = s, bad = sql_duck_or(all_bad, p_bad))
        } else {
          p_bad <- sql_duck_or(
            p$mc,
            sprintf(
              "coalesce((trunc(%1$s) < 1.0 OR trunc(%1$s) > length(%2$s) OR abs(%1$s) > 32767.0), TRUE)",
              p$v,
              ra
            )
          )
          s <- sprintf(
            "rtrim(substring(%s, CASE WHEN %s THEN 1 ELSE CAST(trunc(%s) AS INTEGER) END), ' ')",
            ra,
            p_bad,
            p$v
          )
          list(t = "chr", s = s, bad = sql_duck_or(all_bad, p_bad))
        }
      } else {
        l <- need_num(args[[3]])
        lc <- l[["const"]]
        const_l <- !is.null(lc) && is.null(l$mc) && trunc(lc) >= 1 && abs(lc) <= 32767
        if (const_p && const_l) {
          cx$dropped <- TRUE
          pi <- as.integer(trunc(pc))
          li <- as.integer(trunc(lc))
          need_n <- pi + li - 1L
          both_bad <- if (!is.na(a$min_len %||% NA_integer_) && a$min_len >= need_n) {
            NULL
          } else {
            sprintf("(length(%s) < %d)", ra, need_n)
          }
          s <- sprintf("rtrim(substring(%s, %d, %d), ' ')", ra, pi, li)
          list(t = "chr", s = s, bad = sql_duck_or(all_bad, both_bad))
        } else {
          p_bad <- sql_duck_or(
            p$mc,
            sprintf(
              "coalesce((trunc(%1$s) < 1.0 OR trunc(%1$s) > length(%2$s) OR abs(%1$s) > 32767.0), TRUE)",
              p$v,
              ra
            )
          )
          l_bad <- sql_duck_or(
            l$mc,
            sprintf(
              "coalesce((trunc(%1$s) < 1.0 OR (trunc(%2$s) + trunc(%1$s) - 1.0) > length(%3$s) OR abs(%1$s) > 32767.0), TRUE)",
              l$v,
              p$v,
              ra
            )
          )
          both_bad <- sql_duck_or(p_bad, l_bad)
          s <- sprintf(
            "rtrim(substring(%s, CASE WHEN %s THEN 1 ELSE CAST(trunc(%s) AS INTEGER) END, CASE WHEN %s THEN 0 ELSE CAST(trunc(%s) AS INTEGER) END), ' ')",
            ra,
            both_bad,
            p$v,
            both_bad,
            l$v
          )
          list(t = "chr", s = s, bad = sql_duck_or(all_bad, both_bad))
        }
      }
    },
    cats = {
      ca <- lapply(args, need_chr)
      parts <- vapply(ca, function(a) sprintf("ltrim(%s, ' ')", a$s), "")
      s <- paste0("concat(", paste(parts, collapse = ", "), ")")
      list(t = "chr", s = s, raw = s, bad = all_bad)
    },
    catt = {
      ca <- lapply(args, need_chr)
      parts <- vapply(ca, `[[`, "", "s")
      s <- paste0("concat(", paste(parts, collapse = ", "), ")")
      list(t = "chr", s = s, raw = s, bad = all_bad)
    },
    catx = {
      if (na < 2L) {
        sql_duck_uncov()
      }
      ca <- lapply(args, need_chr)
      sep <- sql_duck_chr_raw(ca[[1]], cx)
      if (is.null(sep)) {
        sql_duck_uncov()
      }
      items <- vapply(ca[-1], function(a) sprintf("NULLIF(ltrim(%s, ' '), '')", a$s), "")
      s <- paste0("rtrim(concat_ws(", sep, ", ", paste(items, collapse = ", "), "), ' ')")
      list(t = "chr", s = s, raw = s, bad = all_bad)
    },
    reverse = {
      if (na != 1L) {
        sql_duck_uncov()
      }
      a <- need_chr(args[[1]])
      ra <- sql_duck_chr_raw(a, cx)
      if (is.null(ra)) {
        sql_duck_uncov()
      }
      list(
        t = "chr",
        s = sprintf("rtrim(reverse(%s), ' ')", ra),
        raw = sprintf("reverse(%s)", ra),
        bad = a$bad
      )
    },
    year = ,
    month = ,
    day = ,
    weekday = ,
    qtr = {
      if (na != 1L) {
        sql_duck_uncov()
      }
      a <- need_num(args[[1]])
      lo_d <- if (name == "weekday") -137774 else -138061
      hi_d <- 6589335
      not_m <- if (!is.null(a$mc)) paste0("NOT (", a$mc, ") AND ") else ""
      bad_d <- sprintf(
        "coalesce(%s(floor(%2$s) < %3$d OR floor(%2$s) > %4$d), FALSE)",
        not_m,
        a$v,
        lo_d,
        hi_d
      )
      safe_d <- sprintf(
        "(DATE '1960-01-01' + CASE WHEN floor(%1$s) BETWEEN %2$d AND %3$d THEN CAST(floor(%1$s) AS INTEGER) ELSE 0 END)",
        a$v,
        lo_d,
        hi_d
      )
      v <- switch(
        name,
        year = sprintf("CAST(year(%s) AS DOUBLE)", safe_d),
        month = sprintf("CAST(month(%s) AS DOUBLE)", safe_d),
        day = sprintf("CAST(day(%s) AS DOUBLE)", safe_d),
        weekday = sprintf("CAST(dayofweek(%s) + 1 AS DOUBLE)", safe_d),
        qtr = sprintf("CAST(quarter(%s) AS DOUBLE)", safe_d)
      )
      num1(a, v, bd = c(hi = 20000, lo = 1, z = 0), own_bad = bad_d)
    },
    mdy = {
      if (na != 3L) {
        sql_duck_uncov()
      }
      if (!identical(as.integer(cx$yearcutoff %||% 1940L), 1940L)) {
        sql_duck_uncov()
      }
      m <- need_num(args[[1]])
      d <- need_num(args[[2]])
      y <- need_num(args[[3]])
      mcs <- c(m$mc, d$mc, y$mc)
      miss <- if (length(mcs)) paste0("(", paste(mcs, collapse = " OR "), ")")
      both <- if (!is.null(miss)) paste0("NOT ", miss, " AND ") else ""
      # Constant-fold literal m/d/y and use try_cast(floor(...) AS INTEGER)
      # inside try(make_date(...)) so out-of-range values >= 2^31 never abort
      # and compound expressions are not duplicated exponentially.
      yc <- y[["const"]]
      yr_range_bad <- NULL
      if (!is.null(yc) && is.null(y$mc)) {
        cx$dropped <- TRUE
        yi <- floor(yc)
        if (yi >= 0 && yi < 100) {
          yi <- if (yi < 40) 2000 + yi else 1900 + yi
        }
        if (yi < 1582 || yi > 3999) {
          # constant out-of-range or >=4000 (SAS skips year-4000 leap day) -> R
          yr <- "0"
          yr_range_bad <- "TRUE"
        } else {
          yr <- as.character(as.integer(yi))
        }
      } else {
        yr <- sprintf(
          "(CASE WHEN floor(%1$s) >= 0.0 AND floor(%1$s) < 100.0 THEN CASE WHEN floor(%1$s) < 40.0 THEN 2000 + CAST(floor(%1$s) AS INTEGER) ELSE 1900 + CAST(floor(%1$s) AS INTEGER) END WHEN floor(%1$s) >= 1582.0 AND floor(%1$s) <= 3999.0 THEN CAST(floor(%1$s) AS INTEGER) ELSE NULL END)",
          y$v
        )
      }
      mc_v <- m[["const"]]
      if (!is.null(mc_v) && is.null(m$mc) && floor(mc_v) >= 1 && floor(mc_v) <= 12) {
        cx$dropped <- TRUE
        mi <- as.character(as.integer(floor(mc_v)))
      } else {
        mi <- sprintf("try_cast(floor(%s) AS INTEGER)", m$v)
      }
      dc_v <- d[["const"]]
      if (!is.null(dc_v) && is.null(d$mc) && floor(dc_v) >= 1 && floor(dc_v) <= 31) {
        cx$dropped <- TRUE
        di <- as.character(as.integer(floor(dc_v)))
      } else {
        di <- sprintf("try_cast(floor(%s) AS INTEGER)", d$v)
      }
      dt <- sprintf("try(make_date(%s, %s, %s))", yr, mi, di)
      v <- sprintf("CAST(datediff('day', DATE '1960-01-01', %s) AS DOUBLE)", dt)
      # try(make_date(...)) returns NULL for any invalid month/day/year or
      # non-leap Feb 29 or try_cast overflow; yr_range_bad catches constant
      # out-of-range years directly.
      chk <- if (!is.null(yr_range_bad)) yr_range_bad else sprintf("(%s IS NULL)", dt)
      own <- sprintf("coalesce(%s%s, FALSE)", both, chk)
      list(
        t = "num",
        v = v,
        mc = miss,
        m = if (!is.null(miss)) "1",
        bd = c(hi = 6589335, lo = 1, z = 1),
        bad = sql_duck_or(all_bad, own)
      )
    },
    datepart = ,
    timepart = {
      if (na != 1L) {
        sql_duck_uncov()
      }
      a <- need_num(args[[1]])
      not_m <- if (!is.null(a$mc)) paste0("NOT (", a$mc, ") AND ") else ""
      dp <- sprintf("floor(%s / 86400.0)", a$v)
      bad_d <- sprintf("coalesce(%s(%2$s < -138061.0 OR %2$s > 6589335.0), FALSE)", not_m, dp)
      if (name == "datepart") {
        num1(a, dp, bd = c(hi = 6589335, lo = 1, z = 1), own_bad = bad_d)
      } else {
        tp <- sprintf("(%s - %s * 86400.0)", a$v, dp)
        bad_t <- sql_duck_or(
          bad_d,
          sprintf("coalesce(%s(%s >= 86400.0 OR %s < 0.0), FALSE)", not_m, tp, tp)
        )
        num1(a, tp, bd = c(hi = 86400, lo = 0, z = 1), own_bad = bad_t)
      }
    },
    hms = {
      if (na != 3L) {
        sql_duck_uncov()
      }
      h <- need_num(args[[1]])
      m <- need_num(args[[2]])
      s <- need_num(args[[3]])
      mcs <- c(h$mc, m$mc, s$mc)
      miss <- if (length(mcs)) paste0("(", paste(mcs, collapse = " OR "), ")")
      both <- if (!is.null(miss)) paste0("NOT ", miss, " AND ") else ""
      v <- sprintf("(%s * 3600.0 + %s * 60.0 + %s)", h$v, m$v, s$v)
      own <- sprintf(
        "coalesce(%s(abs(%s) >= 1e15 OR abs(%s) >= 1e15 OR abs(%s) >= 1e15 OR %s < 0.0), FALSE)",
        both,
        h$v,
        m$v,
        s$v,
        v
      )
      list(
        t = "num",
        v = v,
        mc = miss,
        m = if (!is.null(miss)) "1",
        bd = sql_duck_bd_any,
        bad = sql_duck_or(all_bad, own)
      )
    },
    dhms = {
      if (na != 4L) {
        sql_duck_uncov()
      }
      d <- need_num(args[[1]])
      h <- need_num(args[[2]])
      m <- need_num(args[[3]])
      s <- need_num(args[[4]])
      mcs <- c(d$mc, h$mc, m$mc, s$mc)
      miss <- if (length(mcs)) paste0("(", paste(mcs, collapse = " OR "), ")")
      both <- if (!is.null(miss)) paste0("NOT ", miss, " AND ") else ""
      v <- sprintf("(%s * 86400.0 + %s * 3600.0 + %s * 60.0 + %s)", d$v, h$v, m$v, s$v)
      own <- sprintf(
        "coalesce(%s(abs(%s) > 6589335.0 OR abs(%s) >= 1e15 OR abs(%s) >= 1e15 OR abs(%s) >= 1e15), FALSE)",
        both,
        d$v,
        h$v,
        m$v,
        s$v
      )
      list(
        t = "num",
        v = v,
        mc = miss,
        m = if (!is.null(miss)) "1",
        bd = sql_duck_bd_any,
        bad = sql_duck_or(all_bad, own)
      )
    },
    band = {
      if (na != 2L) {
        sql_duck_uncov()
      }
      a <- need_num(args[[1]])
      b <- need_num(args[[2]])
      mcs <- c(a$mc, b$mc)
      miss <- if (length(mcs)) paste0("(", paste(mcs, collapse = " OR "), ")")
      both <- if (!is.null(miss)) paste0("NOT ", miss, " AND ") else ""
      sa <- sprintf(
        "CASE WHEN %1$s >= 0.0 AND %1$s < 4294967296.0 AND %1$s = trunc(%1$s) THEN CAST(%1$s AS UINTEGER) ELSE 0::UINTEGER END",
        a$v
      )
      sb <- sprintf(
        "CASE WHEN %1$s >= 0.0 AND %1$s < 4294967296.0 AND %1$s = trunc(%1$s) THEN CAST(%1$s AS UINTEGER) ELSE 0::UINTEGER END",
        b$v
      )
      v <- sprintf("CAST((%s & %s) AS DOUBLE)", sa, sb)
      own <- sprintf(
        "coalesce(%s(%2$s < 0.0 OR %2$s >= 4294967296.0 OR %2$s <> trunc(%2$s) OR %3$s < 0.0 OR %3$s >= 4294967296.0 OR %3$s <> trunc(%3$s)), FALSE)",
        both,
        a$v,
        b$v
      )
      list(
        t = "num",
        v = v,
        mc = miss,
        m = if (!is.null(miss)) "1",
        bd = c(hi = 4294967295, lo = 1, z = 1),
        bad = sql_duck_or(all_bad, own)
      )
    },
    sql_duck_uncov()
  )
}

# Flat multi-argument numeric MIN, MAX, SUM, MEAN (2..4 arguments).
sql_duck_call_stats <- function(name, na_args, all_bad) {
  mcs <- lapply(na_args, `[[`, "mc")
  all_miss <- if (all(!vapply(mcs, is.null, logical(1)))) {
    paste0("(", paste(unlist(mcs), collapse = " AND "), ")")
  }
  bds <- vapply(na_args, sql_duck_get_bd, c(hi = 0, lo = 0, z = 0))
  if (name %in% c("min", "max")) {
    op <- if (name == "min") "least" else "greatest"
    # DuckDB least()/greatest() ignore NULL arguments, skipping missing values
    vals <- vapply(
      na_args,
      function(a) {
        if (is.null(a$mc)) a$v else sprintf("(CASE WHEN %s THEN NULL ELSE %s END)", a$mc, a$v)
      },
      ""
    )
    v <- paste0("coalesce(", op, "(", paste(vals, collapse = ", "), "), 0.0)")
    bd <- c(hi = max(bds["hi", ]), lo = min(bds["lo", ]), z = max(bds["z", ]))
    return(list(
      t = "num",
      v = v,
      mc = all_miss,
      m = if (!is.null(all_miss)) "1",
      bd = bd,
      bad = all_bad
    ))
  }
  # SUM and MEAN: left-to-right IEEE-754 accumulation skipping missing values
  terms <- vapply(
    na_args,
    function(a) {
      if (is.null(a$mc)) a$v else sprintf("(CASE WHEN %s THEN 0.0 ELSE %s END)", a$mc, a$v)
    },
    ""
  )
  acc <- terms[1]
  for (k in seq_along(terms)[-1]) {
    acc <- sprintf("(%s + %s)", acc, terms[k])
  }
  # SUM with all-missing inputs preserves equal special missings and fails loud on distinct ones
  sp_bad <- if (name == "sum" && !is.null(all_miss)) {
    sp <- vapply(na_args, function(a) sprintf("(%s <> 1)", a$m), "")
    sprintf("(%s AND (%s))", all_miss, paste(sp, collapse = " OR "))
  }
  bd <- c(hi = sum(bds["hi", ]), lo = min(bds["lo", ]) * 2^-53, z = 1)
  if (name == "sum") {
    not_all <- if (!is.null(all_miss)) paste0("NOT ", all_miss, " AND ") else ""
    own <- if (!sql_duck_bd_ok(bd)) sql_duck_num_finite_bad(acc, not_all)
    return(list(
      t = "num",
      v = acc,
      mc = all_miss,
      m = if (!is.null(all_miss)) "1",
      bd = bd,
      bad = sql_duck_or(all_bad, sp_bad, own)
    ))
  }
  # MEAN
  cnt_terms <- vapply(
    na_args,
    function(a) if (is.null(a$mc)) "1.0" else sprintf("(CASE WHEN %s THEN 0.0 ELSE 1.0 END)", a$mc),
    ""
  )
  cnt <- paste0("(", paste(cnt_terms, collapse = " + "), ")")
  v <- sprintf("(%s / CASE WHEN %s > 0.0 THEN %s ELSE NULL END)", acc, cnt, cnt)
  not_all <- if (!is.null(all_miss)) paste0("NOT ", all_miss, " AND ") else ""
  own <- if (!sql_duck_bd_ok(bd)) sql_duck_num_finite_bad(v, not_all)
  list(
    t = "num",
    v = v,
    mc = all_miss,
    m = if (!is.null(all_miss)) "1",
    bd = bd,
    bad = sql_duck_or(all_bad, own)
  )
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
      compare = if (!isTRUE(x$colon) || all(c(x$lhs$node, x$rhs$node) %in% c("col", "str"))) {
        list(x$lhs, x$rhs)
      },
      contains = list(x$lhs, x$rhs),
      like = c(list(x$lhs, x$rhs), if (!is.null(x$escape)) list(x$escape)),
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

# A scalar function call in a SELECT item whose arguments can be evaluated over
# the rows DuckDB selects (not a summary aggregate, not DISTINCT, no omitted or
# star argument, not row-position or session-dependent).
sql_duck_item_fn_ok <- function(e) {
  if (is_sql_agg(e) || isTRUE(e$distinct) || !length(e$args)) {
    return(FALSE)
  }
  if (
    any(vapply(e$args, function(a) !is.list(a) || a$node %in% c("omitted", "star"), logical(1)))
  ) {
    return(FALSE)
  }
  if (
    !is.null(lag_kind(e$name)) ||
      e$name %in%
        c(
          "monotonic",
          "vlength",
          "vlabel",
          "vformat",
          "vtype",
          "vname",
          "vinformat",
          "exist",
          "symget"
        )
  ) {
    return(FALSE)
  }
  TRUE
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
