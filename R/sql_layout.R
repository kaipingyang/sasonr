# The layout of a PROC SQL CREATE TABLE without its rows (spec 20, D11) -------
# A CREATE TABLE ... AS statement is described by a `sql_create_ir` (the
# table and the query as parsed).  proc_plan() gives the layout of the table
# from the query and the layouts of the tables it reads (no rows): the plan
# the run uses itself, sql_select_shape() types the SELECT items,
# sql_setop_shape() the set operations, sql_table_names() and
# sql_table_meta() name the columns and give the metadata, sql_sort_info()
# the sort information.  A layout that needs rows is undetermined: a
# character column whose length PROC SQL takes from its values (rule "max":
# a computed column whose DATA step length is the default 200; rule "first";
# a column of a query in FROM whose length is not known), an item the
# shape cannot type (a subquery, a correlated reference), or a table read
# whose layout is not known (a view, a dictionary table, SASHELP, a member
# without metadata).
#
# sas_translate() gives the table the planned layout (sql_layout_stmt()), so
# that the steps that read it translate before the program runs; when the
# statement runs, sql_stmt_create() checks the table made against the same
# plan and fails loud when they differ.

#' @noRd
sql_create_ir <- S7::new_class(
  "sql_create_ir",
  package = "sasonr",
  parent = sas_proc_ir,
  properties = list(
    # the table made (lower case; `libref.member` for a permanent library)
    table = S7::class_character,
    # the query (sql_parse.R)
    query = S7::class_list
  )
)

# The layout of the table: list(<table> = sas_descriptor or
# sas_layout_undetermined).  `input_layout`: the layouts of the tables the
# query reads, named as in the query (sql_layout_refs()); a table without
# one makes the layout undetermined.
S7::method(proc_plan, sql_create_ir) <- function(ir, input_layout, ...) {
  p <- sql_create_plan(ir@query, input_layout)
  stats::setNames(list(p$layout), ir@table)
}

# The plan of query `q` over the layouts `inputs`: list(layout, sort_unknown)
# (`sort_unknown`: sql_sort_info() gives "unknown").
sql_create_plan <- function(q, inputs) {
  und <- function(why) list(layout = sas_layout_undetermined(reason = why), sort_unknown = FALSE)
  ids <- new.env(parent = emptyenv())
  ids$n <- 0L
  res <- tryCatch(sql_layout_query(q, inputs, ids), error = function(e) NULL)
  if (is.null(res)) {
    return(und("the layout of the PROC SQL result needs its rows"))
  }
  tn <- sql_table_names(res$cols)
  m <- tryCatch(sql_table_meta(tn$cols, tn$names), error = function(e) NULL)
  if (is.null(m)) {
    return(und("the layout of the PROC SQL result needs its rows"))
  }
  sorted <- lapply(inputs, function(l) list(sortedby = l@sortedby))
  sb <- tryCatch(
    sql_sort_info(sorted, q, vapply(res$cols, `[[`, "", "name"), isTRUE(res$remerge)),
    error = function(e) "unknown"
  )
  if (!identical(sb, "unknown")) {
    m$sortedby <- sb
  }
  lay <- tryCatch(descriptor_from_meta(m), error = function(e) NULL)
  if (is.null(lay)) {
    return(und("the layout of the PROC SQL result is not valid"))
  }
  list(layout = lay, sort_unknown = identical(sb, "unknown"))
}

# The names of the tables query `q` reads in FROM (its joins, its queries in
# FROM and the branches of its set operations), as the query names them.
sql_layout_refs <- function(q) {
  out <- character()
  stack <- list(q)
  while (length(stack)) {
    x <- stack[[length(stack)]]
    stack[[length(stack)]] <- NULL
    if (identical(x$node, "setop")) {
      stack <- c(stack, list(x$lhs, x$rhs))
      next
    }
    if (!is.null(x$node)) {
      stack <- c(stack, x$from)
      next
    }
    switch(
      x$kind %||% "",
      table = out <- c(out, x$name),
      join = stack <- c(stack, list(x$lhs, x$rhs)),
      subquery = stack <- c(stack, list(x$query))
    )
  }
  unique(out)
}

# The result columns of query `q` (list(cols, remerge)) as the projection
# (sqt_project(), sqt_setop()) gives them, or NULL when one of them needs
# rows.
sql_layout_query <- function(q, inputs, ids) {
  if (identical(q$node, "setop")) {
    a <- sql_layout_query(q$lhs, inputs, ids)
    b <- if (!is.null(a)) sql_layout_query(q$rhs, inputs, ids)
    if (is.null(b)) {
      return(NULL)
    }
    return(list(cols = sql_setop_shape(a$cols, b$cols, q)$cols, remerge = FALSE))
  }
  if (!identical(q$node, "select") || !is.null(q$into) || !length(q$from)) {
    return(NULL)
  }
  parts <- lapply(q$from, sql_layout_source, inputs = inputs, ids = ids)
  if (any(vapply(parts, is.null, NA))) {
    return(NULL)
  }
  cols <- sql_named_cols(vctrs::list_unchop(parts, ptype = list(), name_spec = rlang::zap()))
  items <- sql_expand_items(q$items, list(cols = cols))
  shape <- sql_select_shape(q, cols, items = items)
  by_id <- stats::setNames(cols, vapply(cols, function(c) c$id, ""))
  out <- vector("list", length(items))
  for (k in seq_along(items)) {
    s <- shape$cols[[k]]
    src <- if (!is.null(s$src_id)) by_id[[s$src_id]]
    if (!is.null(src)) {
      type <- src$type
      len <- s$len %||% src$len
    } else {
      if (is.null(s$type)) {
        return(NULL)
      }
      type <- s$type
      if (type == "char") {
        # (a length PROC SQL takes from the values, rule "first" or "max")
        if (!identical(s$len_rule, "fixed")) {
          return(NULL)
        }
        len <- s$len %||% items[[k]]$length
      } else {
        len <- s$len %||% 8L
      }
    }
    if (length(len) != 1L || is.na(len)) {
      return(NULL)
    }
    col <- list(
      id = sql_layout_id(ids),
      name = s$name,
      disp = s$disp,
      quals = character(),
      type = type,
      len = len
    )
    for (a in c("format", "informat", "label")) {
      if (!is.null(s[[a]])) col[[a]] <- s[[a]]
    }
    out[[k]] <- col
  }
  list(cols = out, remerge = shape$remerge)
}

sql_layout_id <- function(ids) {
  ids$n <- ids$n + 1L
  paste0(".p", ids$n)
}

# The columns of FROM item `src` from the layouts known, or NULL.
sql_layout_source <- function(src, inputs, ids) {
  switch(
    src$kind %||% "",
    table = sql_layout_table(src, inputs, ids),
    join = {
      l <- sql_layout_source(src$lhs, inputs, ids)
      r <- if (!is.null(l)) sql_layout_source(src$rhs, inputs, ids)
      if (!is.null(r)) c(l, r)
    },
    subquery = {
      r <- sql_layout_query(src$query, inputs, ids)
      if (!is.null(r)) {
        quals <- src$alias %||% character()
        lapply(r$cols, function(c) {
          c$quals <- quals
          c$inline <- TRUE
          c
        })
      }
    },
    NULL
  )
}

# The columns of table `src` as sqt_table() gives them, from its layout.
sql_layout_table <- function(src, inputs, ids) {
  name <- src$name
  if (!is.null(sql_dict_name(src$libref, name)) || identical(src$libref, "sashelp")) {
    return(NULL)
  }
  lay <- inputs[[name]]
  o <- src$options
  if (!descriptor_known(lay) || !is.null(o$in_var)) {
    return(NULL)
  }
  plan <- ds_in_plan(lay@names, o, name, src$line, sql = TRUE)
  quals <- src$alias %||% src$member %||% name
  lapply(seq_along(plan$vars), function(j) {
    v <- plan$vars[j]
    on <- plan$names[j]
    k <- match(v, lay@names)
    list(
      id = sql_layout_id(ids),
      name = on,
      disp = if (on == v) lay@disp[[k]] else on,
      quals = quals,
      tname = src$member %||% name,
      type = lay@types[[k]],
      len = lay@lengths[[k]],
      format = lay@formats[[k]],
      informat = lay@informats[[k]],
      label = lay@labels[[k]],
      src_table = name
    )
  })
}

# The layouts of the tables query `q` reads, from the session's metadata
# (views and tables without metadata have none).  `header`: a member of a
# permanent library the session holds no metadata for is described by its
# file's header (sas_translate(), lib_header_meta()).
sql_layout_inputs <- function(eng, q, header = FALSE) {
  ses <- eng$session %||% eng$s
  out <- list()
  for (nm in sql_layout_refs(q)) {
    if (!is.null(ses$views[[nm]])) {
      next
    }
    m <- ses$meta[[nm]]
    if (is.null(m) && header && lib_is_key(nm) && !nm %in% eng$lib_written) {
      m <- lib_header_meta(ses, nm)
    }
    if (is.null(m)) {
      next
    }
    lay <- tryCatch(descriptor_from_meta(m), error = function(e) NULL)
    if (!is.null(lay)) out[[nm]] <- lay
  }
  out
}

# The planned layout of CREATE TABLE statement `st` over the session's tables
# (list(layout, sort_unknown)).
sql_create_plan_of <- function(eng, st, header = FALSE) {
  sql_create_plan(st$query, sql_layout_inputs(eng, st$query, header = header))
}

# sas_translate(): the effect of PROC SQL statement `st` on the layouts the
# translation knows (the session's metadata): a CREATE TABLE gives its table
# the planned layout or none; a statement that changes a table in a way the
# plan does not follow (ALTER, INSERT, UPDATE, DELETE, a view, column
# definitions) leaves it without a layout, so that the steps that read it
# are kept as SAS text.  The metadata planned, by table (list() for none).
sql_layout_stmt <- function(eng, st) {
  ses <- eng$session %||% eng$s
  made <- list()
  forget <- function(t) {
    for (x in t) {
      ses$meta[[x]] <- NULL
      if (lib_is_key(x)) eng$lib_written <- union(eng$lib_written, x)
    }
  }
  switch(
    st$kind %||% "",
    select = sql_layout_into(eng, st$query$into),
    create_table = {
      forget(st$table)
      if (is.null(st$target)) {
        p <- sql_create_plan_of(eng, st, header = TRUE)
        if (descriptor_known(p$layout)) {
          m <- descriptor_meta(p$layout)
          if (!is.null(m[["sortedby", exact = TRUE]])) {
            m$sort_trust <- TRUE
          }
          if (p$sort_unknown) {
            m$sortedby_unknown <- TRUE
          }
          ses$meta[[st$table]] <- m
          ses$unordered <- setdiff(ses$unordered, st$table)
          made <- stats::setNames(list(m), st$table)
        }
      }
      session_set_last(ses, st$table)
    },
    create_like = {
      m <- ses$meta[[st$source]]
      forget(st$table)
      ses$meta[[st$table]] <- m
      session_set_last(ses, st$table)
    },
    create_view = ,
    create_cols = {
      forget(st$table)
      session_set_last(ses, st$table, view = identical(st$kind, "create_view"))
    },
    drop = forget(st$tables),
    alter = ,
    insert_values = ,
    insert_set = ,
    insert_query = ,
    update = ,
    delete = forget(st$table),
    NULL
  )
  made
}

# sas_translate(): the macro variables a SELECT ... INTO statement sets are
# known only at run time (mv_rt_read(); spec 20, D12).
sql_layout_into <- function(eng, into) {
  ses <- (eng$session %||% eng$s)$macro
  for (tg in into) {
    if (isTRUE(tg$open)) {
      ses$rt_prefixes <- union(ses$rt_prefixes, split_trailing_digits(tg$name)$base)
    } else if (!is.null(tg$to)) {
      base <- split_trailing_digits(tg$name)
      from <- if (is.na(base$width)) 1L else base$width
      to <- split_trailing_digits(tg$to)$width
      ses$rt_vars <- union(ses$rt_vars, paste0(base$base, seq(from, to)))
    } else {
      ses$rt_vars <- union(ses$rt_vars, tg$name)
    }
  }
  invisible()
}
