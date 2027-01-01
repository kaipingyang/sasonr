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

# `cols` with their names read once (attribute `col_names`, passed to
# sql_col_match() for every reference).
sql_named_cols <- function(cols) {
  structure(cols, col_names = vapply(cols, function(c) c$name, ""))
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

# FROM, in two parts (sql_from_where()): the FROM items and the WHERE
# conjuncts; then the items joined. The column references of the query are
# resolved, and the ambiguous ones reported, before any join is built: the ON
# conditions first, then the SELECT list, WHERE, GROUP BY, HAVING and ORDER BY.

# Queries ---------------------------------------------------------------------------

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

# Set operations ----------------------------------------------------------------------

# PROC SQL lengths of calls with constant arguments: the value's length, or
# the DATA step default of 200
sql_fold_fns <- c("cat", "strip", "trim", "compbl", "compress", "scan", "substr")
sql_200_fns <- c("tranwrd")
# functions whose DATA step length is the fixed 200, also in SQL
sql_200_fixed <- c("cat", "cats", "catt", "catx")

sql_empty_rel <- function(n = 1L) {
  list(data = tibble::tibble(.rows = n), cols = list(), ordered = TRUE)
}

# Execute parsed PROC SQL statements on data, without a session (spec 29
# §5.7.1).  `stmts` is a list of parsed SQL statements, `tables` is the G5
# lookup (a named list of data frames or a lookup function plus its members
# metadata), `options` holds the PROC SQL options and the notes/step_notes
# flags, `settings` the linesize/format settings, `con` the DuckDB handle
# (connection and registration cache; NULL makes a temporary one).
#
# The execution keeps a local WORK store (data, metadata, views, unordered)
# and returns one sas_sql_result.  It touches no core session state.  When a
# table is missing or a statement is this implementation's SQL error, the
# error is an event and execution stops with @status set; the caller decides
# whether to continue in NOEXEC or raise it.
sas_sql_execute <- function(
  stmts,
  tables,
  options = list(),
  settings = NULL,
  con = NULL
) {
  if (!is.list(stmts) || is.data.frame(stmts)) {
    rlang::abort("`stmts` must be a list of parsed SQL statements.", class = "sasonr_error")
  }
  if (!is.list(options)) {
    rlang::abort("`options` must be a list.", class = "sasonr_error")
  }
  if (!is.null(settings) && !S7::S7_inherits(settings, sas_settings)) {
    rlang::abort("`settings` must be sas_settings() or NULL.", class = "sasonr_error")
  }
  if (!is.null(con) && !is.environment(con)) {
    rlang::abort("`con` must be a DuckDB handle environment or NULL.", class = "sasonr_error")
  }
  if (is.null(settings)) {
    settings <- sas_settings()
  }
  members <- sql_dict_members(tables)
  views <- sql_tables_prop(tables, "views") %||% list()
  s <- new.env(parent = emptyenv())
  s$work <- new.env(parent = emptyenv())
  s$sashelp <- new.env(parent = emptyenv())
  s$data <- new.env(parent = emptyenv())
  s$meta <- list()
  s$views <- list()
  s$unordered <- character()
  s$work_out <- sql_tables_prop(tables, "work_out") %||% new.env(parent = emptyenv())
  s$sql <- con %||% new.env(parent = emptyenv())
  s$options <- list(
    yearcutoff = options$yearcutoff %||% 1940L,
    nosqlremerge = isTRUE(options$nosqlremerge),
    linesize = settings@linesize %||% options$linesize %||% 132L
  )
  temporary_con <- is.null(con)
  if (temporary_con) {
    on.exit(sql_duck_close(s$sql, reuse = FALSE), add = TRUE)
  }
  # the input lookup, in the key form the SQL code uses
  base_lookup <- if (S7::S7_inherits(tables, sas_sql_tables)) {
    tables@lookup
  } else {
    NULL
  }
  if (!is.null(base_lookup)) {
    lookup <- function(key, mem) {
      d <- base_lookup(key)
      if (is.null(d)) {
        d <- base_lookup(tolower(mem))
      }
      if (is.null(d)) {
        d <- base_lookup(mem)
      }
      d
    }
  } else if (
    is.list(tables) && !S7::S7_inherits(tables, sas_sql_tables) && !is.data.frame(tables)
  ) {
    nms <- names(tables)
    if (is.null(nms) || anyNA(nms) || any(!nzchar(nms))) {
      rlang::abort("`tables` must name every member.", class = "sasonr_error")
    }
    parts <- strsplit(nms, ".", fixed = TRUE)
    lib <- vapply(parts, function(p) if (length(p) > 1L) p[1] else "WORK", "")
    mem <- vapply(parts, function(p) if (length(p) > 1L) paste(p[-1], collapse = ".") else p[1], "")
    keys <- ifelse(toupper(lib) == "WORK", tolower(mem), paste0(tolower(lib), ".", tolower(mem)))
    map <- stats::setNames(tables, keys)
    lookup <- function(key, mem) {
      d <- map[[tolower(key)]]
      if (is.null(d)) {
        d <- map[[tolower(mem)]]
      }
      d
    }
  } else {
    rlang::abort(
      "`tables` must be a sas_sql_tables object or a named list of data frames.",
      class = "sasonr_error"
    )
  }
  # SASHELP members arrive as data frames on the `sashelp` property of the
  # `tables` input (supplied by the caller).
  sashelp_in <- sql_tables_prop(tables, "sashelp")
  if (is.list(sashelp_in)) {
    for (nm in names(sashelp_in)) {
      assign(tolower(nm), sashelp_in[[nm]], envir = s$sashelp)
    }
  }
  # The local WORK store and its metadata;
  # the WORK, permanent-library and view members of the lookup are loaded.
  # Members are active bindings in the local WORK store: the data is read
  # from the lookup on first use, not once per member for every segment.
  lazy_member <- function(key, mem) {
    force(key)
    force(mem)
    function(value) {
      if (missing(value)) {
        if (exists(key, envir = s$data, inherits = FALSE)) {
          return(get(key, envir = s$data, inherits = FALSE))
        }
        d <- lookup(key, mem)
        if (is.null(d)) {
          rlang::abort(
            paste0("WORK member ", toupper(mem), " is not in the tables lookup."),
            .internal = TRUE
          )
        }
        assign(key, d, envir = s$data)
        return(d)
      }
      assign(key, value, envir = s$data)
      invisible()
    }
  }
  member_keys <- character(nrow(members))
  member_unordered <- vapply(members$unordered, isTRUE, NA)
  for (i in seq_len(nrow(members))) {
    lib <- toupper(members$libname[[i]])
    mem <- as.character(members$memname[[i]])
    if (identical(lib, "SASHELP")) {
      next
    }
    key <- if (identical(lib, "WORK")) tolower(mem) else paste0(tolower(lib), ".", tolower(mem))
    member_keys[i] <- key
    m <- members$meta[[i]]
    if (is.null(m)) {
      m <- sql_dict_descriptor(members$descriptor[[i]], lib, mem)
    }
    ml <- members$memlabel[[i]]
    if (length(ml) && !is.na(ml) && nzchar(ml)) {
      m@memlabel <- ml
    }
    tp <- members$typemem[[i]]
    if (length(tp) && !is.na(tp) && nzchar(tp)) {
      m@typemem <- tp
    }
    if (isTRUE(members$sort_trust[[i]]) && !is.null(m@sortedby)) {
      m@sort_validated <- TRUE
    }
    if (isTRUE(members$sortedby_unknown[[i]])) {
      m@sort_validated <- FALSE
      m@sortedby <- NULL
      m@sort_known <- FALSE
    }
    if (identical(toupper(as.character(members$memtype[[i]])), "VIEW")) {
      v <- views[[key]] %||% views[[mem]]
      if (!is.null(v)) {
        s$views[[key]] <- v
      }
    } else {
      makeActiveBinding(key, lazy_member(key, mem), s$work)
    }
    s$meta[[key]] <- m
  }
  s$unordered <- union(s$unordered, member_keys[member_unordered])
  # The views travel as their query ASTs (not as evaluated data); a view is
  # evaluated only when a statement reads it.
  for (nm in names(views)) {
    s$views[[tolower(nm)]] <- views[[nm]]
  }
  eng <- new.env(parent = emptyenv())
  eng$s <- s
  eng$tables <- tables
  eng$tables_lookup <- function() sql_tables_from_store(eng$s, eng = eng)
  keep_opts <- intersect(names(options), sql_option_names())
  eng$sql_opts <- if (length(keep_opts)) options[keep_opts] else list()
  eng$notes <- !identical(options$notes, FALSE)
  eng$step_notes <- !identical(options$step_notes, FALSE)
  eng$sql_mono_carry <- isTRUE(options$state$mono_carry %||% options$mono_carry)
  eng$sql_events <- list()
  eng$into <- new.env(parent = emptyenv())
  eng$counts <- rep(NA_real_, length(stmts))
  eng$ods <- list()
  eng$views <- list()
  eng$removed <- character()
  eng$last <- NULL
  eng$changed <- list()
  eng$status <- "ok"
  eng$stmt_no <- 0L
  eng$sql_line <- 1L
  eng$diag <- local({
    d <- new.env(parent = emptyenv())
    d$err <- FALSE
    d$notes <- character()
    d$event_buf <- list()
    d$event_n <- 0L
    d$event_cap <- 0L
    d$places <- list()
    d$cat_warn <- list()
    d$stop_step <- FALSE
    d$prx <- list()
    d$prx_cache <- list()
    d
  })
  # Deduplicate approximate features locally so the strict-warning handler
  # below records each feature once as a `sql.approx` event; session log
  # bookkeeping from those events is done by the core adapter.
  approx_seen <- new.env(parent = emptyenv())
  approx_dedup <- function(rt, feature) {
    if (exists(feature, envir = approx_seen, inherits = FALSE)) {
      return(FALSE)
    }
    assign(feature, TRUE, envir = approx_seen)
    TRUE
  }
  old_sink <- as.list(.fn_sink)
  old_diag <- .fn_state$diag
  .fn_state$diag <- eng$diag
  fn_sink_use(utils::modifyList(old_sink, list(approx = approx_dedup)))
  on.exit(
    {
      fn_sink_use(old_sink)
      .fn_state$diag <- old_diag
    },
    add = TRUE
  )
  caught_error <- NULL
  lay_opts <- options$layout_inputs
  for (i in seq_along(stmts)) {
    st <- stmts[[i]]
    eng$stmt_no <- i
    eng$layout_inputs <- if (is.list(lay_opts) && i <= length(lay_opts)) lay_opts[[i]] else NULL
    eng$sql_line <- as.integer(st$line %||% 1L)
    err <- tryCatch(
      {
        withCallingHandlers(
          engine_sql(eng, st),
          sasonr_strict_warning = function(w) {
            sql_event_add(
              eng,
              "sql.approx",
              "warning",
              args = list(text = conditionMessage(w), feature = w$feature %||% ""),
              text = paste0("WARNING: ", conditionMessage(w))
            )
          }
        )
        NULL
      },
      sasonr_syntax_error = function(e) e,
      sasonr_runtime_error = function(e) e
    )
    if (!is.null(err)) {
      if (identical(options$catch_errors, FALSE)) {
        stop(err)
      }
      caught_error <- err
      kind <- if (isTRUE(err$sql_missing)) {
        "missing_table"
      } else if (identical(err$sql_timing, "run")) {
        "runtime"
      } else if (identical(err$sql_timing, "syntax")) {
        "syntax"
      } else if (!is.null(err$sql_timing)) {
        "unclassified"
      } else if (inherits(err, "sasonr_syntax_error")) {
        "syntax"
      } else if (inherits(err, "sasonr_runtime_error")) {
        "runtime"
      } else {
        "unclassified"
      }
      eng$status <- kind
      sql_event_add(
        eng,
        id = "sql.error",
        level = "error",
        args = list(
          text = err_message_lines(err),
          class = class(err)[[1L]],
          line = as.integer(err$sas_line %||% eng$sql_line),
          timing = err$sql_timing %||% NA_character_
        ),
        text = err_message_lines(err),
        line = err$sas_line %||% eng$sql_line
      )
      if (identical(kind, "missing_table")) {
        eng$into[["sqlobs"]] <- "0"
        eng$into[["sqlrc"]] <- "8"
        eng$counts[[i]] <- 0
      }
      break
    }
  }
  tables_out <- list()
  descriptors_out <- list()
  work_out_out <- list()
  if (length(eng$changed)) {
    for (nm in names(eng$changed)) {
      if (!exists(nm, envir = s$work, inherits = FALSE)) {
        next
      }
      d <- get(nm, envir = s$work, inherits = FALSE)
      m <- s$meta[[nm]]
      if (is.null(m)) {
        next
      }
      tables_out[[nm]] <- tibble::as_tibble(d)
      if (nzchar(m@memlabel)) {
        attr(tables_out[[nm]], "label") <- m@memlabel
      }
      if (nzchar(m@typemem)) {
        attr(tables_out[[nm]], "sasonr.typemem") <- m@typemem
      }
      attr(tables_out[[nm]], "sasonr.sortedby_unknown") <- !isTRUE(m@sort_known)
      attr(tables_out[[nm]], "sasonr.sort_trust") <- isTRUE(m@sort_validated)
      attr(tables_out[[nm]], "sasonr.unordered") <- nm %in% s$unordered
      descriptors_out[[nm]] <- m
      out <- eng$changed[[nm]]$out %||% NULL
      if (!is.null(out)) {
        work_out_out[[nm]] <- out
      }
    }
  }
  out <- new_sas_sql_result(
    tables = tables_out,
    descriptors = descriptors_out,
    ods = eng$ods,
    events = sql_event_data(eng$sql_events),
    into = sql_into_vector(eng$into),
    counts = eng$counts,
    status = eng$status,
    removed = eng$removed,
    views = eng$views,
    last = eng$last,
    state = list(options = eng$sql_opts, mono_carry = isTRUE(eng$sql_mono_carry)),
    work_out = work_out_out
  )
  if (!is.null(caught_error)) {
    attr(out, "sql_error_condition") <- caught_error
  }
  out
}
