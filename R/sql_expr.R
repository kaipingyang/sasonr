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
  eng$s$sql$id <- (eng$s$sql$id %||% 0L) + 1L
  paste0(prefix, eng$s$sql$id)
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
  # EXIST() looks up WORK members (codegen: sas_rt_exist(..., work))
  ctx$env$work <- eng$s$work
  # column type and length by column id for SQL type inference and AST
  # evaluation (plain hash environment, no DATA step analysis state)
  ctx$col_info <- new.env(parent = emptyenv(), hash = TRUE)
  for (c in rel$cols) {
    assign(
      c$id,
      list(type = c$type, len = if (c$type == "char") c$len else NA_integer_),
      envir = ctx$col_info
    )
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

# Bind a scalar (from an outer row) as a new variable of the context. A
# typing context has no engine (sqt_rctx()): its ids come from its own
# counter, so that two outer references never share one id (and one type).
sql_bind_scalar <- function(ctx, value, type, len) {
  id <- if (is.null(ctx$eng)) {
    ctx$n_bound <- (ctx$n_bound %||% 0L) + 1L
    paste0(".o", ctx$n_bound)
  } else {
    sql_new_id(ctx$eng, ".o")
  }
  assign(id, value, envir = ctx$env)
  assign(
    id,
    list(type = type, len = if (type == "char") len else NA_integer_),
    envir = ctx$col_info
  )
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
      # (the columns of the enclosing row a subquery reads)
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
      if (e$node == "compare" && isTRUE(e$colon) && sql_lower_type(e$lhs, ctx)$type != "char") {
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
        sql_lower_type(args[[1]], ctx)$type != "char" ||
          sql_lower_type(args[[2]], ctx)$type != "char"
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
    # (a subquery is written as DuckDB SQL by the transpiler, sql_to_duck();
    # the R evaluation never runs one)
    subq = ,
    exists = ,
    in_subq = ,
    quant = abort_unsupported("a PROC SQL subquery evaluated in R", e$line),
    star = abort_syntax("'*' is only valid in COUNT(*)", e$line),
    e
  )
}

# SQL-local type and length of a lowered SQL expression (`sql_lower()` output):
# computed from the lowered AST and column types without the DATA step
# analyser (an_expr/expr_type/new_state).  Carries the PROC SQL type ERRORs
# of the expression (concatenation operands, equals and comparison component
# types, arithmetic on character values, unknown functions, argument counts
# and the function registry context gate) and reads function return lengths
# from the shared sasonr.functions fn_result_type() table.

sql_is_lag_dif <- function(name) {
  sp <- split_trailing_digits(name)
  sp$base %in% c("lag", "dif")
}

# Non-NA c(line, col) place for operator and conversion NOTEs in PROC SQL.
sql_at_of <- function(x) {
  ln <- as.integer(x$line %||% 1L)
  c(ln, as.integer(x$col %||% ln))
}

# YRDIF(..., 'AGE') whose age whole part FLOOR/INT/CEIL can use directly.
sql_is_yrdif_age <- function(e) {
  if (!identical(e$node, "call") || !identical(e$name, "yrdif") || !is.null(e$lag)) {
    return(FALSE)
  }
  n <- length(e$args)
  if (n == 2L) {
    return(all(vapply(e$args, function(a) !identical(a$node, "of"), logical(1))))
  }
  n == 3L &&
    identical(e$args[[3]]$node, "str") &&
    identical(toupper(trimws(e$args[[3]]$value)), "AGE") &&
    !identical(e$args[[1]]$node, "of") &&
    !identical(e$args[[2]]$node, "of")
}

# Blank-name numeric/character format swap shared by PUT type and PUT value.
sql_put_fmt <- function(f, is_char) {
  if (
    identical(f$name, "") &&
      !is.na(f$w) &&
      is.na(f$d) &&
      f$char != is_char &&
      is.null(user_fmt("", TRUE))
  ) {
    fmt_spec("", f$w, NA_integer_, is_char)
  } else {
    f
  }
}

# Format, informat width, function and format registry gates of PUT/INPUT
# (same checks and ERROR classes as the analyser's put/input branch).
sql_put_input_checks <- function(x, ctx) {
  f <- x$fmt
  known <- if (x$name == "put") fmt_known(f) else infmt_known(f)
  if (!known) {
    k <- if (x$name == "put") "format" else "informat"
    if (
      is.null(user_fmt(f$name, f$char, if (k == "informat") "invalue" else "value")) &&
        nzchar(f$name) &&
        !sas_known_format(f, k)
    ) {
      abort_syntax(
        sprintf(
          "The %s %s was not found or could not be loaded. (ERROR 48-59)",
          k,
          toupper(paste0(if (f$char) "$" else "", f$name))
        ),
        x$line
      )
    }
    if (f$char || x$name == "input") {
      abort_unsupported(paste0(if (x$name == "put") "format " else "informat ", f$text), x$line)
    }
    abort_unsupported(paste0("format ", f$text), x$line)
  }
  if (x$name == "put") {
    check_format_width(f, x$line)
  }
  feature_check("function", x$name, x$line, "sql")
  if (
    is.null(
      if (x$name == "put") user_fmt(f$name, f$char) else user_fmt(f$name, f$char, "invalue")
    )
  ) {
    feature_check(if (x$name == "put") "format" else "informat", fmt_registry_name(f), x$line)
  }
  f
}

# Type and length of PUT/INPUT from the already computed argument type `a`.
sql_put_input_type <- function(x, ctx, a) {
  f <- sql_put_input_checks(x, ctx)
  num <- list(type = "num", len = 8L)
  if (x$name == "put") {
    f <- sql_put_fmt(f, a$type == "char")
    if (a$type == "num" && f$char && is.null(user_fmt(f$name, TRUE))) {
      abort_syntax(
        paste0("The format $", toupper(f$name), " was not found or could not be loaded"),
        x$line
      )
    }
    w <- fmt_width(f, a$type == "char")
    if (is.na(w)) {
      if (a$type == "char") {
        kind <- chr_buf_kind(x$args[[1]], "put")
        if (kind == "unknown" || (kind == "max" && identical(f$name, "quote"))) {
          abort_unsupported(
            paste0("PUT with the default width of ", f$text, " for this character expression"),
            x$line
          )
        }
        dw <- if (kind == "max") 32767L else (x$put_default_w %||% a$len)
        w <- dw + if (identical(f$name, "quote")) 2L else 0L
      } else {
        w <- 12L
      }
    }
    return(list(type = "char", len = vctrs::vec_cast(w, integer())))
  }
  uf <- user_fmt(f$name, f$char, "invalue")
  if (f$char || isTRUE(uf$char)) {
    w <- if (!is.null(uf) && is.na(f$w)) uf$default_w else f$w
    if (is.na(w) && is.null(uf)) {
      w <- registry_defw("informat", f)
    }
    if (is.na(w)) {
      w <- if (a$type == "char") a$len else 12L
    }
    len <- if (identical(f$name, "hex")) {
      vctrs::vec_cast(w %/% 2L, integer())
    } else {
      vctrs::vec_cast(w, integer())
    }
    return(list(type = "char", len = len))
  }
  num
}

# LENGTHM of a single argument: max-buffer working length is 32767 (returned
# by the evaluator as a constant); other non-plain results fail loud.
sql_lengthm_max <- function(x) {
  length(x$args) == 1L && identical(chr_buf_kind(x$args[[1]], "lengthm"), "max")
}

sql_lengthm_check <- function(x) {
  if (length(x$args) == 1L) {
    kind <- chr_buf_kind(x$args[[1]], "lengthm")
    if (identical(kind, "max")) {
      return(invisible(TRUE))
    }
    a1 <- x$args[[1]]
    if (
      kind == "unknown" ||
        (identical(a1$node, "call") &&
          !isTRUE(a1$construct) &&
          !(a1$name %in% c("put", "input") && !is.na(a1$fmt$w %||% NA)))
    ) {
      abort_unsupported("LENGTHM of a function result", x$line)
    }
  }
  invisible(TRUE)
}

# Pre-child checks of a function call: construct_fns gate, function existence,
# registry context gate and argument counts (an_call() order).
sql_call_precheck <- function(x, ctx) {
  name <- x$name
  if (!isTRUE(x$construct) && name %in% construct_fns) {
    abort_syntax(paste0("Function ", toupper(name), " could not be located."), x$line)
  }
  if (name %in% c("put", "input")) {
    return(invisible(TRUE))
  }
  if (sql_is_lag_dif(name)) {
    return(invisible(TRUE))
  }
  spec <- fn_table[[name]]
  if (!isTRUE(x$construct)) {
    if (is.null(spec)) {
      if (!sas_known_function(name)) {
        abort_syntax(paste0("Function ", toupper(name), " could not be located."), x$line)
      }
      abort_unsupported(paste0("function ", toupper(name), "()"), x$line)
    }
    feature_check("function", name, x$line, "sql")
    sas_n <- registry_arg_counts(name)
    n_args <- length(x$args)
    if (!is.null(sas_n) && !is.na(sas_n[1L]) && n_args < sas_n[1L]) {
      abort_syntax(
        paste0(
          "The ",
          toupper(name),
          " function call does not have enough arguments (ERROR 71-185)"
        ),
        x$line
      )
    }
    if (
      (!is.null(sas_n) && !is.na(sas_n[2L]) && n_args > sas_n[2L]) ||
        (n_args > spec$max && name %in% fn_max_exact)
    ) {
      abort_syntax(
        paste0(
          "The ",
          toupper(name),
          " function call has too many arguments (ERROR 72-185)"
        ),
        x$line
      )
    }
    if (!is.null(spec$max) && is.finite(spec$max) && n_args > spec$max) {
      abort_unsupported(
        paste0("more than ", spec$max, " arguments to ", toupper(name)),
        x$line
      )
    }
    if (!is.null(spec$min) && n_args < spec$min) {
      abort_syntax(paste0("wrong number of arguments to ", toupper(name)), x$line)
    }
  }
  invisible(TRUE)
}

sql_type_leaf <- function(x, ctx) {
  num <- list(type = "num", len = 8L)
  switch(
    x$node,
    str = list(type = "char", len = max(1L, chr_bytes(x$value))),
    var = {
      inf <- ctx$col_info[[x$name]]
      if (!is.null(inf) && identical(inf$type, "char")) {
        list(type = "char", len = inf$len)
      } else {
        num
      }
    },
    num
  )
}

# Type of one node from its evaluated child types `ct` (computed once).
sql_type_apply_node <- function(x, ct, ctx) {
  num <- list(type = "num", len = 8L)
  switch(
    x$node,
    binary = {
      lt <- ct[[1L]]
      rt <- ct[[2L]]
      if (x$op == "||") {
        if (lt$type != "char" || rt$type != "char") {
          abort_syntax("Concatenation (||) requires character operands.", x$line)
        }
        # child lengths are already computed, so concatenation length is O(1)
        list(type = "char", len = as.integer(lt$len) + as.integer(rt$len))
      } else {
        if (
          x$op %in%
            c("+", "-", "*", "/", "**", "min", "max", "and", "or") &&
            (lt$type == "char" || rt$type == "char")
        ) {
          abort_unsupported("automatic character-to-numeric conversion", x$line)
        }
        num
      }
    },
    compare = {
      lt <- ct[[1L]]
      rt <- ct[[2L]]
      if (lt$type != rt$type) {
        if (identical(x$op, "=") && !isTRUE(x$colon)) {
          abort_syntax(
            "Expression using equals (=) has components that are of different data types.",
            x$line
          )
        } else {
          abort_unsupported("comparison between character and numeric values", x$line)
        }
      }
      num
    },
    contains = {
      lt <- ct[[1L]]
      rt <- ct[[2L]]
      if (lt$type != "char" || rt$type != "char") {
        abort_syntax("CONTAINS operator requires character operands.", x$line)
      }
      num
    },
    call = {
      name <- x$name
      if (name %in% c("put", "input")) {
        return(sql_put_input_type(x, ctx, ct[[1L]] %||% num))
      }
      if (sql_is_lag_dif(name)) {
        if (identical(split_trailing_digits(name)$base, "dif")) {
          return(num)
        }
        return(ct[[1L]] %||% num)
      }
      if (name == "lengthm") {
        sql_lengthm_check(x)
      }
      fn_result_type(name, ct)
    },
    num
  )
}

# SQL-local type and length of a lowered SQL expression: one explicit
# post-order pass over the tree, computing each node's (type, len) once and
# never recursing in R. With validate = FALSE, nodes carrying a precomputed
# sql_type return it directly (pure type lookup); with validate = TRUE (the
# pre-evaluation check of sql_eval_ast()), every child node is also checked.
sql_lower_type <- function(x, ctx, validate = FALSE) {
  stack <- vector("list", 64L)
  vals <- vector("list", 64L)
  top <- 1L
  vtop <- 0L
  stack[1L] <- list(list(e = x, ch = NULL, i = 0L))
  while (top > 0L) {
    fr <- stack[[top]]
    if (is.null(fr$ch)) {
      kids <- if (!isTRUE(validate) && !is.null(fr$e$sql_type)) {
        NULL
      } else if (
        fr$e$node %in% c("num", "str", "missing", "var", "method", "obj_attr", "omitted")
      ) {
        NULL
      } else {
        sql_ast_children(fr$e)
      }
      fr$ch <- kids
      fr$i <- 1L
      if (is.null(kids)) {
        res <- if (!isTRUE(validate) && !is.null(fr$e$sql_type)) {
          fr$e$sql_type
        } else {
          sql_type_leaf(fr$e, ctx)
        }
        vtop <- vtop + 1L
        if (vtop > length(vals)) {
          length(vals) <- 2L * vtop
        }
        vals[vtop] <- list(res)
        stack[top] <- list(NULL)
        top <- top - 1L
        next
      }
      if (fr$e$node == "call") {
        sql_call_precheck(fr$e, ctx)
      }
      stack[top] <- list(fr)
    }
    if (fr$i <= length(fr$ch)) {
      k <- fr$i
      fr$i <- k + 1L
      stack[top] <- list(fr)
      child <- fr$ch[[k]]
      is_leaf_child <- (!isTRUE(validate) && !is.null(child$sql_type)) ||
        (child$node %in% c("num", "str", "missing", "var", "method", "obj_attr", "omitted"))
      if (is_leaf_child) {
        res <- if (!isTRUE(validate) && !is.null(child$sql_type)) {
          child$sql_type
        } else {
          sql_type_leaf(child, ctx)
        }
        vtop <- vtop + 1L
        if (vtop > length(vals)) {
          length(vals) <- 2L * vtop
        }
        vals[vtop] <- list(res)
      } else {
        if (top == length(stack)) {
          length(stack) <- 2L * top
        }
        top <- top + 1L
        stack[top] <- list(list(e = child, ch = NULL, i = 1L))
      }
      next
    }
    nch <- length(fr$ch)
    if (nch) {
      cvals <- vals[(vtop - nch + 1L):vtop]
      vtop <- vtop - nch
    } else {
      cvals <- list()
    }
    # node keeps its precomputed sql_type when set, also in validate mode
    # (children were still walked and checked for that node)
    res <- if (!is.null(fr$e$sql_type)) fr$e$sql_type else sql_type_apply_node(fr$e, cvals, ctx)
    vtop <- vtop + 1L
    if (vtop > length(vals)) {
      length(vals) <- 2L * vtop
    }
    vals[vtop] <- list(res)
    stack[top] <- list(NULL)
    top <- top - 1L
  }
  vals[[vtop]]
}

sql_lower_case <- function(e, ctx) {
  op <- if (is.null(e$operand)) NULL else sql_lower(e$operand, ctx)
  nw <- length(e$whens)
  args <- vector("list", 2L * nw + 1L)
  types <- vector("list", nw + 1L)
  for (i in seq_len(nw)) {
    w <- e$whens[[i]]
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
    args[2L * i - 1L] <- list(cond)
    args[2L * i] <- list(v)
    types[i] <- list(sql_lower_type(v, ctx))
  }
  els <- if (is.null(e$else_)) NULL else sql_lower(e$else_, ctx)
  if (!is.null(els)) {
    types[nw + 1L] <- list(sql_lower_type(els, ctx))
  } else {
    length(types) <- nw
  }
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
  args[2L * nw + 1L] <- list(els)
  list(
    node = "call",
    name = "sqlcase",
    args = args,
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
    if (e$name == "put") {
      f <- e$fmt
      if (
        !f$char &&
          nzchar(f$name) &&
          is.null(user_fmt(f$name, FALSE)) &&
          !is.null(user_fmt(f$name, TRUE)) &&
          sql_lower_type(e$args[[1]], ctx)$type == "char"
      ) {
        f$char <- TRUE
        f$text <- paste0("$", f$text)
        e$fmt <- f
      }
    }
    return(e)
  }
  if (
    sql_is_lag_dif(e$name) ||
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
    types <- lapply(args, sql_lower_type, ctx = ctx)
    if (all(vapply(types, `[[`, "", "type") == "char")) {
      out$name <- "coalescec"
      out$sql_type <- list(
        type = "char",
        len = max(vapply(types, function(t) vctrs::vec_cast(t$len, integer()), 1L))
      )
    }
  }
  if (
    name %in% c("floor", "int", "ceil") && length(out$args) == 1L && sql_is_yrdif_age(out$args[[1]])
  ) {
    out$args[[1]]$age_whole <- TRUE
  }
  out
}

# Evaluation ------------------------------------------------------------------

# `acc`: an environment that collects the NOTEs of the evaluation (fields
# `notes`, `math`) instead of writing them (sql_join_filter()).

# AST node kinds evaluated directly by sql_eval_ast() without going through a
# child frame of their own.
sql_ast_leaf_nodes <- c("num", "str", "missing", "var", "omitted", "range")

sql_ast_children <- function(x) {
  switch(
    x$node,
    unary = list(x$arg),
    binary = ,
    compare = ,
    contains = list(x$lhs, x$rhs),
    chain = x$args,
    between = list(x$lhs, x$lo, x$hi),
    is_missing = list(x$lhs),
    `in` = c(list(x$lhs), x$items),
    call = {
      args <- x$args
      if (!any(vapply(args, function(a) identical(a$node, "of"), logical(1)))) {
        args
      } else {
        out <- vector("list", 16L)
        n <- 0L
        for (a in args) {
          if (identical(a$node, "of") && !is.null(a$vars)) {
            for (v in a$vars) {
              n <- n + 1L
              if (n > length(out)) {
                length(out) <- 2L * n
              }
              out[n] <- list(list(node = "var", name = v))
            }
          } else {
            n <- n + 1L
            if (n > length(out)) {
              length(out) <- 2L * n
            }
            out[n] <- list(a)
          }
        }
        length(out) <- n
        out
      }
    },
    list()
  )
}

sql_eval_leaf <- function(x, env) {
  switch(
    x$node,
    num = as.numeric(x$value),
    str = if (nzchar(x$value)) x$value else " ",
    missing = if (identical(x$code, ".")) NA_real_ else sas_na(x$code),
    var = get(x$name, envir = env, inherits = TRUE),
    omitted = NULL,
    range = {
      if (x$to - x$from > 10000) {
        abort_unsupported("IN range wider than 10000 values", x$line)
      }
      as.numeric(seq(x$from, x$to))
    }
  )
}

sql_cmp_funs <- list(
  "=" = sas_eq,
  "^=" = sas_ne,
  "<>" = sas_ne,
  "<" = sas_lt,
  "<=" = sas_le,
  ">" = sas_gt,
  ">=" = sas_ge
)

sql_negate_if <- function(v, negate) {
  if (isTRUE(negate)) sas_not(v) else v
}

sql_eval_call <- function(x, ch, args, ctx, n) {
  nm <- x$name
  if (nm == "put") {
    f <- sql_put_fmt(x$fmt, is.character(args[[1L]]))
    ftxt <- f$text
    if (!is.null(x$align)) {
      return(sas_fn_put(args[[1L]], ftxt, align = x$align))
    }
    return(sas_fn_put(args[[1L]], ftxt))
  }
  if (nm == "input") {
    qq <- x$qq %||% ""
    if (nzchar(qq)) {
      return(sas_fn_input(args[[1L]], x$fmt$text, qq = qq))
    }
    return(sas_fn_input(args[[1L]], x$fmt$text))
  }
  if (nm == "sqlmonotonic") {
    # MONOTONIC(): row numbers over the evaluated rows, independent of frames
    return(as.numeric(seq_len(n)))
  }
  if (nm == "lengthm" && sql_lengthm_max(x)) {
    # max-buffer working length is a constant 32767 (an_call() folded it)
    return(32767)
  }
  if (nm == "exist") {
    a2 <- if (length(args) > 1L) args[[2L]] else NULL
    return(sas_fn_exist(args[[1L]], a2, members = fn_exist_work_members(ctx$env$work)))
  }
  if (nm == "symget") {
    # PROC SQL R evaluation has no macro symbol table bound to this frame
    abort_unsupported("SYMGET without a macro symbol table in PROC SQL", x$line)
  }
  # argument type conversions of convert_fn_args() (numeric<->character)
  types <- fn_arg_types[[nm]] %||% registry_arg_types(nm, length(args))
  if (!is.null(types)) {
    for (k in seq_along(args)) {
      want <- if (k <= length(types)) types[k] else NA_character_
      a_node <- ch[[k]]$node
      if (is.na(want) || a_node %in% c("of", "omitted")) {
        next
      }
      have <- if (is.character(args[[k]])) "char" else "num"
      if (have != want) {
        args[k] <- list(
          if (want == "char") {
            sas_rt_cvt_n2c(args[[k]])
          } else {
            sas_rt_cvt_c2n(args[[k]], .at = sql_at_of(x))
          }
        )
      }
    }
  }
  if (isTRUE(x$age_whole)) {
    args[".whole"] <- list(TRUE)
  }
  rname <- fn_r_name(nm)
  if (nm %in% names(fn_policy)) {
    args[".at"] <- list(sql_at_of(x))
    wrap <- get0(rname, envir = asNamespace("sasonr.functions"), mode = "function")
    return(do.call(fn_call, c(list(nm, wrap), args)))
  }
  wrap <- get0(rname, envir = asNamespace("sasonr"), mode = "function")
  if (is.null(wrap)) {
    wrap <- getExportedValue("sasonr.functions", rname)
  }
  if (nm %in% c("catx", "cat", "cats", "catt")) {
    len <- x$buf_len %||% 32767L
    args[".len"] <- list(as.integer(len))
    if (isTRUE(x$buf_self)) {
      args[".self"] <- list(TRUE)
    }
  } else if (nm == "cvt_c2n") {
    args[".at"] <- list(sql_at_of(x))
  }
  out <- do.call(wrap, args)
  if (nm %in% c("abs", "min", "max", "sum", "mean")) {
    attr(out, "sasonr_inv") <- NULL
  }
  out
}

# Apply one non-leaf node to its evaluated child values.
sql_ast_apply <- function(x, ch, cvals, ctx, n) {
  switch(
    x$node,
    unary = {
      v <- cvals[[1L]]
      switch(x$op, "-" = sas_neg(v, .at = sql_at_of(x)), "+" = v, not = sas_not(v))
    },
    binary = {
      a <- cvals[[1L]]
      b <- cvals[[2L]]
      at <- sql_at_of(x)
      switch(
        x$op,
        "+" = sas_add(a, b, .at = at),
        "-" = sas_sub(a, b, .at = at),
        "*" = sas_mul(a, b, .at = at),
        "/" = sas_div(a, b, .at = at),
        "**" = sas_pow(a, b, .at = at),
        "||" = sas_concat(a, b),
        and = sas_and(a, b),
        or = sas_or(a, b),
        min = sas_min_op(a, b),
        max = sas_max_op(a, b),
        abort_unsupported(paste("expression operator", x$op), x$line)
      )
    },
    compare = {
      cmp <- sql_cmp_funs[[x$op]]
      if (is.null(cmp)) {
        abort_unsupported(paste("comparison operator", x$op), x$line)
      }
      a <- cvals[[1L]]
      b <- cvals[[2L]]
      if (!is.null(x$sql_trunc)) {
        if (identical(x$lhs$node, "var")) {
          a <- sql_trunc_operand(a, x$sql_trunc, x$lhs_len, x$line %||% NA)
        }
        if (identical(x$rhs$node, "var")) {
          b <- sql_trunc_operand(b, x$sql_trunc, x$rhs_len, x$line %||% NA)
        }
        return(cmp(a, b, colon = TRUE))
      }
      if (isTRUE(x$colon)) cmp(a, b, colon = TRUE) else cmp(a, b)
    },
    chain = sas_rt_chain(cvals, x$ops),
    `in` = {
      set_vals <- if (length(cvals) > 1L) cvals[-1L] else list()
      set <- if (!length(set_vals)) character() else do.call(c, unname(set_vals))
      sql_negate_if(sas_in(cvals[[1L]], set), x$negate)
    },
    between = sql_negate_if(sas_between(cvals[[1L]], cvals[[2L]], cvals[[3L]]), x$negate),
    contains = sql_negate_if(
      as.numeric(sas_fn_index(cvals[[1L]], sas_fn_trimn(cvals[[2L]])) > 0),
      x$negate
    ),
    is_missing = sql_negate_if(sas_fn_missing(cvals[[1L]]), x$negate),
    call = sql_eval_call(x, ch, cvals, ctx, n),
    omitted = NULL,
    abort_unsupported(paste("expression node", x$node), x$line)
  )
}

# Vectorised evaluation of a lowered SQL AST (`sql_lower()` output): each node
# maps whole column vectors through sasonr.functions operators and function
# wrappers, without DATA step analysis or R code generation. Uses an explicit
# post-order stack so deep expression chains do not recurse in R, and stores
# values via `vals[k] <- list(v)` so NULL results (omitted arguments) do not
# drop list elements.
sql_eval_ast <- function(e, env, ctx, n) {
  # validate types, argument counts and feature gates on every node once per
  # evaluation, raising the same PROC SQL ERRORs the analyser raised
  invisible(sql_lower_type(e, ctx, validate = TRUE))
  stack <- vector("list", 64L)
  vals <- vector("list", 64L)
  top <- 1L
  vtop <- 0L
  stack[1L] <- list(list(e = e, ch = NULL, i = 0L))
  leaf_re <- sql_ast_leaf_nodes
  while (top > 0L) {
    fr <- stack[[top]]
    if (is.null(fr$ch)) {
      kids <- sql_ast_children(fr$e)
      fr$ch <- kids
      fr$i <- 1L
      if (!length(kids) && fr$e$node %in% leaf_re) {
        v <- sql_eval_leaf(fr$e, env)
        vtop <- vtop + 1L
        if (vtop > length(vals)) {
          length(vals) <- 2L * vtop
        }
        vals[vtop] <- list(v)
        stack[top] <- list(NULL)
        top <- top - 1L
        next
      }
      stack[top] <- list(fr)
    }
    if (fr$i <= length(fr$ch)) {
      k <- fr$i
      fr$i <- k + 1L
      stack[top] <- list(fr)
      child <- fr$ch[[k]]
      cnode_kids <- sql_ast_children(child)
      if (!length(cnode_kids) && child$node %in% leaf_re) {
        v <- sql_eval_leaf(child, env)
        vtop <- vtop + 1L
        if (vtop > length(vals)) {
          length(vals) <- 2L * vtop
        }
        vals[vtop] <- list(v)
      } else {
        if (top == length(stack)) {
          length(stack) <- 2L * top
        }
        top <- top + 1L
        stack[top] <- list(list(e = child, ch = cnode_kids, i = 1L))
      }
      next
    }
    nch <- length(fr$ch)
    if (nch) {
      cvals <- vals[(vtop - nch + 1L):vtop]
      vtop <- vtop - nch
    } else {
      cvals <- list()
    }
    res <- sql_ast_apply(fr$e, fr$ch, cvals, ctx, n)
    vtop <- vtop + 1L
    if (vtop > length(vals)) {
      length(vals) <- 2L * vtop
    }
    vals[vtop] <- list(res)
    stack[top] <- list(NULL)
    top <- top - 1L
  }
  vals[[vtop]]
}

# Names of relation columns referenced by a lowered SQL AST (explicit stack).
sql_lower_used_vars <- function(low) {
  seen <- new.env(parent = emptyenv(), hash = TRUE)
  stack <- list(low)
  top <- 1L
  while (top > 0L) {
    x <- stack[[top]]
    stack[top] <- list(NULL)
    top <- top - 1L
    if (!is.list(x)) {
      next
    }
    if (identical(x$node, "var") && is.character(x$name)) {
      assign(x$name, TRUE, envir = seen)
    }
    kids <- sql_ast_children(x)
    if (length(kids)) {
      nadd <- length(kids)
      if (top + nadd > length(stack)) {
        length(stack) <- max(2L * top, top + nadd + 8L)
      }
      for (k in seq_len(nadd)) {
        top <- top + 1L
        stack[top] <- list(kids[[k]])
      }
    }
  }
  ls(seen, all.names = TRUE)
}

sql_eval_lowered <- function(low, ctx, rows = NULL, acc = NULL) {
  # isolate function NOTEs and places in a fresh diagnostic state of the
  # active function sink; the session's log store and pending places are not
  # touched, and binding is restored on exit (A1-c: no log_places_* calls)
  diag_st <- .fn_sink$state_new()
  old_diag <- .fn_sink$bind(diag_st)
  on.exit(.fn_sink$bind(old_diag), add = TRUE)
  env <- new.env(parent = ctx$env)
  d <- ctx$rel$data
  # only the columns the expression names are bound (binding every column for
  # every expression took time n^2 in the columns of a wide SELECT)
  used <- intersect(names(d), sql_lower_used_vars(low))
  n <- if (is.null(rows)) nrow(d) else length(rows)
  for (id in used) {
    v <- d[[id]]
    assign(id, if (is.null(rows)) v else vctrs::vec_slice(v, rows), envir = env)
  }
  v <- sql_eval_ast(low, env, ctx, n)
  notes <- diag_st$notes %||% character()
  n_events <- diag_st$event_n %||% 0L
  if (n_events) {
    ev_notes <- character(n_events)
    for (k in seq_len(n_events)) {
      rec <- diag_st$event_buf[[k]]
      line <- paste0(rec$info$severity, ": ", fn_message_body(rec))
      if (!is.na(rec$info$wrap_indent)) {
        line <- log_wrap(
          line,
          indent = rec$info$wrap_indent,
          ls = ctx$eng$s$options$linesize %||% 132L
        )
      }
      ev_notes[[k]] <- line
    }
    n0 <- length(notes)
    notes[n0 + seq_along(ev_notes)] <- ev_notes
  }
  math <- .fn_sink$places(diag_st, "math.failed")
  if (is.null(acc)) {
    sql_function_notes(notes, ctx)
    sql_count_notes(math, function_note = length(notes) > 0L)
  } else {
    n0 <- length(acc$notes)
    acc$notes[n0 + seq_along(notes)] <- notes
    acc$math <- acc$math + length(math)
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
sql_count_notes <- function(math, function_note = FALSE) {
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
  sql_event_msg(ctx$eng, "sql.invalid_arg", fn = fn)
  invisible()
}

sql_eval <- function(e, ctx) sql_eval_lowered(sql_lower(e, ctx), ctx)

sql_expr_type <- function(e, ctx) sql_lower_type(sql_lower(e, ctx), ctx)
