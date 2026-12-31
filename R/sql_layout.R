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
# sas_translate() gives the table the planned layout (sql_layout_adapter()), so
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
    m@sortedby <- sb
  }
  list(layout = m, sort_unknown = identical(sb, "unknown"))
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
    sc <- shape$cols[[k]]
    src <- if (!is.null(sc$src_id)) by_id[[sc$src_id]]
    if (!is.null(src)) {
      type <- src$type
      len <- sc$len %||% src$len
    } else {
      if (is.null(sc$type)) {
        return(NULL)
      }
      type <- sc$type
      if (type == "char") {
        # (a length PROC SQL takes from the values, rule "first" or "max")
        if (!identical(sc$len_rule, "fixed")) {
          return(NULL)
        }
        len <- sc$len %||% items[[k]]$length
      } else {
        len <- sc$len %||% 8L
      }
    }
    if (length(len) != 1L || is.na(len)) {
      return(NULL)
    }
    col <- list(
      id = sql_layout_id(ids),
      name = sc$name,
      disp = sc$disp,
      quals = character(),
      type = type,
      len = len
    )
    for (a in c("format", "informat", "label")) {
      if (!is.null(sc[[a]])) col[[a]] <- sc[[a]]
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

# The plan of one SQL statement for the translation metadata: the pure
# value sql_layout_plan() returned by sql_layout_plan_of() and applied by
# the adapter in sql_adapter.R.
sql_layout_plan <- S7::new_class(
  "sql_layout_plan",
  package = "sasonr",
  properties = list(
    kind = S7::class_character,
    table = S7::class_character,
    descriptor = S7::class_any,
    sort_unknown = S7::class_any,
    forget = S7::class_character,
    ordered = S7::class_character,
    last = S7::class_any,
    into = S7::class_any
  ),
  validator = function(self) {
    bad <- function(msg) paste0("Invalid sql_layout_plan: ", msg)
    if (!rlang::is_string(self@kind) || is.na(self@kind) || !nzchar(self@kind)) {
      return(bad("`kind` must be one non-empty string"))
    }
    if (!is.character(self@table) || anyNA(self@table)) {
      return(bad("`table` must be character"))
    }
    if (
      !is.null(self@descriptor) &&
        !descriptor_known(self@descriptor) &&
        !S7::S7_inherits(self@descriptor, sas_layout_undetermined)
    ) {
      return(bad("`descriptor` must be a descriptor, an undetermined layout or NULL"))
    }
    if (
      !is.logical(self@sort_unknown) || length(self@sort_unknown) != 1L || is.na(self@sort_unknown)
    ) {
      return(bad("`sort_unknown` must be one logical"))
    }
    if (!is.character(self@forget) || anyNA(self@forget)) {
      return(bad("`forget` must be character"))
    }
    if (!is.character(self@ordered) || anyNA(self@ordered)) {
      return(bad("`ordered` must be character"))
    }
    if (!all(self@ordered %in% self@table)) {
      return(bad("`ordered` must name tables in `table`"))
    }
    if (!is.null(self@last)) {
      if (
        !is.list(self@last) ||
          !identical(sort(names(self@last)), c("name", "view")) ||
          !rlang::is_string(self@last$name) ||
          !is.logical(self@last$view) ||
          length(self@last$view) != 1L ||
          is.na(self@last$view)
      ) {
        return(bad("`last` must be NULL or list(name, view)"))
      }
      if (!self@last$name %in% self@table) {
        return(bad("`last$name` must be in `table`"))
      }
    }
    if (!is.null(self@into)) {
      if (
        !is.list(self@into) ||
          !identical(sort(names(self@into)), c("rt_prefixes", "rt_vars")) ||
          !is.character(self@into$rt_vars) ||
          !is.character(self@into$rt_prefixes) ||
          anyNA(self@into$rt_vars) ||
          anyNA(self@into$rt_prefixes)
      ) {
        return(bad("`into` must be NULL or list(rt_vars, rt_prefixes)"))
      }
    }
    NULL
  }
)

# The members of a G5-shaped member data frame as a named list of layouts by
# the names the query uses: WORK names lower case, other members
# LIB.MEMBER lower case. A view or a member without a usable descriptor has
# NULL (unknown layout).
sql_layout_members <- function(inputs) {
  if (!is.data.frame(inputs) || !nrow(inputs)) {
    return(list())
  }
  lib <- toupper(inputs$libname)
  mem <- tolower(inputs$memname)
  keys <- ifelse(lib == "WORK", mem, paste0(tolower(inputs$libname), ".", mem))
  out <- vector("list", nrow(inputs))
  names(out) <- keys
  for (i in seq_len(nrow(inputs))) {
    d <- inputs$descriptor[[i]]
    out[i] <- list(if (!is.null(d) && descriptor_known(d)) d else NULL)
  }
  out[!duplicated(keys)]
}

# The known layouts of the member data frame (NULL entries dropped), as
# sql_create_plan() takes them.
# Local member layout inputs for `refs` from the store's metadata and views
# (the layout columns `sql_layout_members()` reads: libname, memname and the
# descriptor, NULL for a view whose layout is not precomputed). Used when the
# adapter did not supply layout inputs in `options$layout_inputs`.
# Pure layout inputs for `refs` from the member descriptor list `meta` and
# view list `views` (the columns `sql_layout_members()` reads: libname,
# memname and descriptor, NULL for a view without precomputed layout). Used
# when the caller did not supply layout inputs.
sql_local_layout_inputs <- function(meta, views, refs) {
  refs <- unique(as.character(refs))
  n <- length(refs)
  libname <- character(n)
  memname <- character(n)
  descs <- vector("list", n)
  keep <- logical(n)
  for (i in seq_len(n)) {
    nm <- refs[i]
    if (!is.null(views[[nm]]) || !is.null(views[[tolower(nm)]])) {
      libname[i] <- "WORK"
      memname[i] <- toupper(nm)
      keep[i] <- TRUE
      next
    }
    md <- meta[[nm]] %||% meta[[tolower(nm)]]
    if (is.null(md) || !descriptor_known(md)) {
      next
    }
    if (grepl(".", nm, fixed = TRUE)) {
      libname[i] <- toupper(sub("[.].*$", "", nm))
      memname[i] <- toupper(sub("^[^.]*[.]", "", nm))
    } else {
      libname[i] <- "WORK"
      memname[i] <- toupper(nm)
    }
    descs[i] <- list(md)
    keep[i] <- TRUE
  }
  tibble::tibble(
    libname = libname[keep],
    memname = memname[keep],
    descriptor = descs[keep]
  )
}

sql_layout_known <- function(inputs) {
  lay <- sql_layout_members(inputs)
  lay[!vapply(lay, is.null, NA)]
}

# The run-time macro variable names a SELECT ... INTO sets (spec 20, D12).
sql_layout_into_targets <- function(into) {
  if (!length(into)) {
    return(NULL)
  }
  vars <- vector("list", length(into))
  pref <- vector("list", length(into))
  for (k in seq_along(into)) {
    tg <- into[[k]]
    if (isTRUE(tg$open)) {
      pref[[k]] <- split_trailing_digits(tg$name)$base
    } else if (!is.null(tg$to)) {
      base <- split_trailing_digits(tg$name)
      from <- if (is.na(base$width)) 1L else base$width
      to <- split_trailing_digits(tg$to)$width
      vars[[k]] <- paste0(base$base, seq(from, to))
    } else {
      vars[[k]] <- tg$name
    }
  }
  list(
    rt_vars = unique(unlist(vars, use.names = FALSE) %||% character()),
    rt_prefixes = unique(unlist(pref, use.names = FALSE) %||% character())
  )
}

# The pure plan of SQL statement `st` over the members `inputs` (the G5
# member data frame). It reads no session; the adapter applies the plan.
sql_layout_plan_of <- function(st, inputs) {
  kind <- st$kind %||% "other"
  known <- sql_layout_known(inputs)
  table <- switch(
    kind,
    drop = as.character(st$tables),
    select = character(),
    reset = character(),
    if (is.null(st$table)) character() else as.character(st$table)
  )
  forget <- switch(
    kind,
    create_table = ,
    create_like = ,
    create_view = ,
    create_cols = ,
    alter = ,
    insert_values = ,
    insert_set = ,
    insert_query = ,
    update = ,
    delete = table,
    drop = table,
    character()
  )
  last <- if (kind %in% c("create_table", "create_like", "create_view", "create_cols")) {
    list(name = st$table, view = identical(kind, "create_view"))
  } else {
    NULL
  }
  descriptor <- NULL
  sort_unknown <- FALSE
  ordered <- character()
  if (identical(kind, "create_table")) {
    if (is.null(st$target) && !is.null(st$query)) {
      p <- sql_create_plan(st$query, known)
      descriptor <- p$layout
      sort_unknown <- isTRUE(p$sort_unknown)
      if (descriptor_known(descriptor)) {
        ordered <- as.character(st$table)
      }
    }
  } else if (identical(kind, "create_like") && !is.null(st$source)) {
    descriptor <- sql_layout_members(inputs)[[tolower(st$source)]]
  }
  into <- if (identical(kind, "select") && !is.null(st$query)) {
    sql_layout_into_targets(st$query$into)
  } else {
    NULL
  }
  sql_layout_plan(
    kind = kind,
    table = table,
    descriptor = descriptor,
    sort_unknown = sort_unknown,
    forget = forget,
    ordered = ordered,
    last = last,
    into = into
  )
}
