# PROC SQL statements and their integration with the engine (WORK, metadata,
# log, listing, macro variables).

# "1 row was" / "2 rows were": the id of the singular or plural message.
sql_rows_id <- function(id, n) paste0("sql.", if (n == 1) "row" else "rows", "_", id)

sql_result_into <- function(eng, name, value) {
  name <- tolower(name)
  if (!mv_valid_name(name)) {
    abort_syntax(
      paste0("Invalid symbolic variable name ", toupper(name)),
      eng$sql_line %||% 1L
    )
  }
  mac_auto_write(list(line = eng$sql_line %||% 1L), name, "INTO")
  eng$into[[name]] <- value
  invisible()
}

sql_result_status <- function(eng, sqlobs, sqlrc = 0) {
  eng$into[["sqlobs"]] <- as.character(sqlobs)
  eng$into[["sqlrc"]] <- as.character(sqlrc)
  eng$counts[[eng$stmt_no]] <- as.numeric(sqlobs)
  invisible()
}

# MONOTONIC() is taken only in these forms, checked before a statement runs:
# a SELECT or CREATE TABLE ... AS SELECT whose query reads one WORK table
# (not a view, without data set options, INOBS=, OUTOBS= or CALCULATED),
# with MONOTONIC() at most once in its SELECT list, as an item of its own (or
# as the argument of MAX() when the query has no WHERE), and at most once in
# its WHERE clause, as the first operand of a top-level AND condition:
# MONOTONIC() <=, >, >= value, MONOTONIC() IN (values) or MONOTONIC()
# BETWEEN value AND value (values: numeric literals).  DISTINCT or GROUP BY
# together with WHERE, and ORDER BY of the
# MONOTONIC() item (by position or name), fail loud, as does any other use
# (DELETE, UPDATE, INSERT, views, CALCULATED, subqueries, set operations,
# joins, HAVING, GROUP BY, ORDER BY, nested expressions).  Further
# conditions are checked while the query runs (sql_select(): remerge, count
# carried over from an earlier query).
sql_mono_gate <- function(eng, st) {
  # (one pass over the leaves first: most statements do not call it)
  if (!any(unlist(st, use.names = FALSE) %in% "monotonic")) {
    return(invisible())
  }
  if (sql_tree_scan(st)$mono == 0L) {
    return(invisible())
  }
  fail <- function(why) {
    abort_unsupported(paste0("PROC SQL MONOTONIC() ", why), st$line)
  }
  q <- st$query
  if (!st$kind %in% c("select", "create_table") || is.null(q) || !identical(q$node, "select")) {
    fail("outside a SELECT or CREATE TABLE ... AS SELECT query")
  }
  f <- q$from
  if (
    length(f) != 1L ||
      !identical(f[[1]]$kind, "table") ||
      !is.null(f[[1]]$libref) ||
      length(f[[1]]$options) > 0L ||
      !is.null(eng$s$views[[f[[1]]$name]])
  ) {
    fail("in a query that does not read one WORK table without data set options")
  }
  if (!is.null(eng$sql_opts$inobs) || !is.null(eng$sql_opts$outobs)) {
    fail("with INOBS= or OUTOBS=")
  }
  if (sql_tree_scan(q)$calc) {
    fail("in a query with CALCULATED")
  }
  is_mono <- function(e) identical(e$node, "call") && identical(e$name, "monotonic")
  # values compared with MONOTONIC(): numeric literals (a node or a list of
  # nodes)
  plain <- function(e) {
    if (!is.null(e$node)) {
      e <- list(e)
    }
    all(vapply(e, function(x) identical(x$node, "num"), logical(1)))
  }
  has_where <- !is.null(q$where)
  n_items <- 0L
  mono_items <- logical(length(q$items))
  for (k in seq_along(q$items)) {
    e <- q$items[[k]]$expr
    m <- if (is.null(e)) 0L else sql_tree_scan(e)$mono
    if (m == 0L) {
      next
    }
    n_items <- n_items + m
    mono_items[k] <- TRUE
    is_max <- identical(e$node, "call") &&
      identical(e$name, "max") &&
      length(e$args) == 1L &&
      is_mono(e$args[[1]])
    if (!is_mono(e) && !(is_max && !has_where)) {
      fail("in a SELECT item other than MONOTONIC() (or MAX(MONOTONIC()) without WHERE)")
    }
  }
  if (n_items > 1L) {
    fail("more than once in the SELECT list")
  }
  n_where <- 0L
  for (cnd in sql_conjuncts(q$where)) {
    m <- sql_tree_scan(cnd)$mono
    if (m == 0L) {
      next
    }
    n_where <- n_where + m
    ok <- m == 1L &&
      switch(
        cnd$node,
        compare = !isTRUE(cnd$colon) &&
          cnd$op %in% c("<=", ">", ">=") &&
          is_mono(cnd$lhs) &&
          plain(cnd$rhs),
        in_list = !isTRUE(cnd$negate) && is_mono(cnd$lhs) && plain(cnd$items),
        between = !isTRUE(cnd$negate) && is_mono(cnd$lhs) && plain(cnd$lo) && plain(cnd$hi),
        FALSE
      )
    if (!ok) {
      fail("in a WHERE condition other than MONOTONIC() <=, >, >=, IN or BETWEEN values")
    }
  }
  if (n_where > 1L) {
    fail("more than once in the WHERE clause")
  }
  if (has_where && (isTRUE(q$distinct) || length(q$group) > 0L)) {
    fail("in a query with WHERE and DISTINCT or GROUP BY")
  }
  others <- c(list(q$having), q$group, lapply(q$order, `[[`, "expr"))
  if (any(vapply(others, function(e) sql_tree_scan(e)$mono > 0L, logical(1)))) {
    fail("in HAVING, GROUP BY or ORDER BY")
  }
  # ORDER BY the MONOTONIC() item, by position or by its name
  aliases <- vapply(q$items[mono_items], function(it) it$alias %||% "", "")
  for (o in q$order) {
    e <- o$expr
    k <- tryCatch(sql_item_position(e, "ORDER BY"), error = function(err) NULL)
    by_pos <- !is.null(k) && k >= 1L && k <= length(mono_items) && mono_items[k]
    by_name <- identical(e$node, "col") && is.null(e$table) && tolower(e$name) %in% tolower(aliases)
    if (by_pos || by_name) {
      fail("as an ORDER BY key")
    }
  }
  invisible()
}

# One pass over an SQL syntax tree (including subqueries): the number of
# MONOTONIC() calls, and whether CALCULATED or a subquery occurs.  An
# explicit stack, preallocated and doubled when full (linear in the size of
# the tree, no recursion).
sql_tree_scan <- function(x) {
  out <- list(mono = 0L, calc = FALSE, subq = FALSE)
  stack <- vector("list", 64L)
  stack[[1L]] <- x
  top <- 1L
  while (top > 0L) {
    e <- stack[[top]]
    stack[top] <- list(NULL)
    top <- top - 1L
    if (!is.list(e)) {
      next
    }
    nd <- e$node
    if (is.character(nd) && length(nd) == 1L) {
      if (nd == "call" && identical(e$name, "monotonic")) {
        out$mono <- out$mono + 1L
      } else if (nd == "calc") {
        out$calc <- TRUE
      } else if (nd %in% c("subq", "exists", "in_subq", "quant")) {
        out$subq <- TRUE
      }
    }
    kids <- Filter(is.list, unclass(e))
    nk <- length(kids)
    if (nk == 0L) {
      next
    }
    if (top + nk > length(stack)) {
      length(stack) <- max(2L * length(stack), top + nk)
    }
    stack[top + seq_len(nk)] <- unname(kids)
    top <- top + nk
  }
  out
}

# Table lookup for SQL execution and DICTIONARY: the WORK members, the
# permanent-library members loaded into WORK under their LIB.MEMBER keys and
# the SQL views, with their descriptors.
# Tables input to PROC SQL execution: an `sas_sql_tables` value (lookup and
# member metadata in typed S7 properties) or a named list of data frames.
#' @noRd
sas_sql_tables <- S7::new_class(
  "sas_sql_tables",
  package = "sasonr",
  properties = list(
    lookup = S7::class_function,
    members = S7::class_data.frame,
    views = S7::class_list,
    meta = S7::class_list,
    work_out = S7::class_environment,
    sashelp = S7::class_list
  ),
  validator = function(self) {
    if (!is.function(self@lookup)) {
      return("lookup must be a function")
    }
    if (!is.data.frame(self@members)) {
      return("members must be a data frame of member metadata")
    }
    if (!is.list(self@views) || !is.list(self@meta) || !is.list(self@sashelp)) {
      return("views, meta and sashelp must be lists")
    }
    if (!is.environment(self@work_out)) {
      return("work_out must be an environment")
    }
    NULL
  }
)

sql_tables_prop <- function(tables, name) {
  if (S7::S7_inherits(tables, sas_sql_tables)) {
    S7::prop(tables, name)
  } else {
    NULL
  }
}

sql_tables_from_store <- function(s, eng = NULL, include_views = TRUE, load = TRUE) {
  data_nms <- sort(ls(s$work, sorted = FALSE), method = "shell")
  view_nms <- if (include_views) names(s$views) else character()
  nms <- unique(c(data_nms, view_nms))
  nms <- nms[order(toupper(nms), method = "radix")]
  n <- length(nms)
  # The descriptors and member metadata of the data members by the identity
  # of their metadata: one statement segment does not rebuild every member,
  # and a member whose metadata was replaced gets a new entry.
  cache <- s$sql$member_meta
  if (is.null(cache)) {
    cache <- new.env(parent = emptyenv())
    s$sql$member_meta <- cache
  }
  unordered_flags <- match(nms, s$unordered, nomatch = 0L) > 0L
  libname <- rep("WORK", n)
  memname <- toupper(nms)
  memtype <- character(n)
  nobs <- numeric(n)
  memlabel <- character(n)
  typemem <- character(n)
  sort_trust <- logical(n)
  sortedby_unknown <- logical(n)
  unordered <- logical(n)
  descs <- vector("list", n)
  metas <- vector("list", n)
  for (i in seq_len(n)) {
    nm <- nms[i]
    if (nm %in% view_nms) {
      if (is.null(eng)) {
        rlang::abort("internal error: a view layout needs the SQL engine.", .internal = TRUE)
      }
      res <- sql_to_duck(eng, s$views[[nm]], NA_integer_)
      tb <- sql_rel_to_table(eng, res, NA_integer_)
      m <- tb$meta
      libname[i] <- "WORK"
      memname[i] <- toupper(nm)
      memtype[i] <- "VIEW"
      nobs[i] <- NA_real_
    } else {
      if (grepl(".", nm, fixed = TRUE)) {
        libname[i] <- toupper(sub("[.].*$", "", nm))
        memname[i] <- toupper(sub("^[^.]*[.]", "", nm))
      } else {
        libname[i] <- "WORK"
        memname[i] <- toupper(nm)
      }
      m <- s$meta[[nm]]
      memtype[i] <- "DATA"
      nobs[i] <- if (load) {
        nrow(get0(nm, envir = s$work, inherits = FALSE))
      } else {
        NA_real_
      }
      addr <- rlang::obj_address(m)
      entry <- get0(nm, envir = cache, inherits = FALSE)
      if (is.null(entry) || !identical(entry$addr, addr)) {
        desc <- sql_dict_descriptor(m, libname[i], memname[i])
        md <- m
        entry <- list(
          addr = addr,
          desc = desc,
          meta = md,
          memlabel = md@memlabel,
          typemem = md@typemem,
          sort_trust = isTRUE(md@sort_validated),
          sortedby_unknown = !isTRUE(md@sort_known)
        )
        assign(nm, entry, envir = cache)
      }
      descs[[i]] <- entry$desc
      metas[[i]] <- entry$meta
      memlabel[i] <- entry$memlabel
      typemem[i] <- entry$typemem
      sort_trust[i] <- entry$sort_trust
      sortedby_unknown[i] <- entry$sortedby_unknown
      unordered[i] <- unordered_flags[i]
      next
    }
    descs[[i]] <- sql_dict_descriptor(m, libname[i], memname[i])
    metas[[i]] <- m
    memlabel[i] <- m@memlabel
    typemem[i] <- m@typemem
  }
  members <- tibble::tibble(
    libname = libname,
    memname = memname,
    memtype = memtype,
    nobs = nobs,
    memlabel = memlabel,
    typemem = typemem,
    sort_trust = sort_trust,
    sortedby_unknown = sortedby_unknown,
    unordered = unordered,
    descriptor = descs,
    meta = metas
  )
  f <- function(name) {
    nm <- tolower(sub("^work[.]", "", name, ignore.case = TRUE))
    v <- s$views[[nm]]
    if (!is.null(v)) {
      if (is.null(eng)) {
        rlang::abort("internal error: a view layout needs the SQL engine.", .internal = TRUE)
      }
      res <- sql_to_duck(eng, v, NA_integer_)
      return(sql_rel_to_table(eng, res, NA_integer_)$data)
    }
    d <- get0(nm, envir = s$work, inherits = FALSE)
    d
  }
  sas_sql_tables(
    lookup = f,
    members = members,
    views = s$views,
    meta = s$meta,
    work_out = s$work_out,
    sashelp = list()
  )
}

# Execute one SQL statement.
engine_sql <- function(eng, st) {
  sql_mono_gate(eng, st)
  eng$tables_lookup <- function() sql_tables_from_store(eng$s, eng = eng)
  switch(
    st$kind,
    select = sql_stmt_select(eng, st),
    create_table = sql_stmt_create(eng, st),
    create_view = {
      eng$s$views[[st$table]] <- st$query
      eng$views[[st$table]] <- st$query
      eng$last <- list(name = st$table, view = TRUE)
      eng$removed <- setdiff(eng$removed, st$table)
      eng$changed[[st$table]] <- NULL
      sql_event_msg(eng, "sql.view_defined", name = toupper(st$table))
    },
    create_like = {
      src <- get0(st$source, envir = eng$s$work, inherits = FALSE)
      if (is.null(src)) {
        abort_runtime(sql_ds_missing_text(st$source), st$line)
      }
      sql_store(
        eng,
        st$table,
        src[0, , drop = FALSE],
        eng$s$meta[[st$source]] %||% sas_descriptor(src)
      )
      sql_event_msg(eng, "sql.table_created", name = toupper(st$table), nrow = 0L, ncol = ncol(src))
    },
    create_cols = sql_stmt_create_cols(eng, st),
    insert_values = ,
    insert_set = ,
    insert_query = sql_stmt_insert(eng, st),
    update = sql_stmt_update(eng, st),
    delete = sql_stmt_delete(eng, st),
    drop = {
      removed_t <- character(length(st$tables))
      for (k in seq_along(st$tables)) {
        t <- st$tables[[k]]
        if (st$what == "view") {
          eng$s$views[[t]] <- NULL
          eng$views[[t]] <- NULL
          removed_t[k] <- t
          sql_event_msg(eng, "sql.view_dropped", name = toupper(t))
          next
        }
        if (!exists(t, envir = eng$s$work, inherits = FALSE)) {
          sql_event_msg(eng, "sql.no_file", name = toupper(t))
          next
        }
        rm(list = t, envir = eng$s$work)
        sql_duck_forget(eng$s, t)
        eng$s$meta[[t]] <- NULL
        eng$changed[[t]] <- NULL
        removed_t[k] <- t
        sql_event_msg(eng, "sql.table_dropped", name = toupper(t))
      }
      eng$removed <- union(eng$removed, removed_t[nzchar(removed_t)])
    },
    alter = sql_stmt_alter(eng, st),
    reset = {
      o <- eng$sql_opts %||% list()
      for (nm in names(st$options)) {
        if (!nm %in% sql_option_names()) {
          next
        }
        pair <- c(
          print = "noprint",
          noprint = "print",
          number = "nonumber",
          nonumber = "number",
          remerge = "noremerge",
          noremerge = "remerge"
        )
        if (nm %in% names(pair)) {
          o[[pair[[nm]]]] <- NULL
        }
        o[[nm]] <- st$options[[nm]]
      }
      eng$sql_opts <- o
    },
    abort_unsupported(paste0("PROC SQL ", toupper(st$kind)), st$line)
  )
  invisible()
}

sql_outobs <- function(eng, res) {
  n <- eng$sql_opts$outobs
  if (!is.null(n) && nrow(res$data) > n) {
    res$data <- vctrs::vec_slice(res$data, seq_len(n))
    sql_event_msg(eng, "sql.outobs", n = as.integer(n))
  }
  res
}

# PROC SQL shapes deferred: they fail loud in every mode (sasonr_unsupported
# with the SAS line, whatever options(sasonr.strict =)) until their SAS rule
# is implemented.  `id` -> what fails loud.
sql_deferred_shapes <- c(
  join_order = "the order of the rows of a join that is not known (an inner or outer join without equality keys, a chain of three tables or more, an equality join outside the forms of the row order rules) without ORDER BY",
  remerge_order = "the order of the rows of a remerged group of three rows or more without ORDER BY",
  monotonic = "MONOTONIC() outside the SELECT list or WHERE clause of a query that reads one WORK table, or in a remerged group of three rows or more"
)

# Fail loud on a deferred shape (sql_deferred_shapes): `what` describes the
# statement's case.
sql_abort_deferred <- function(id, what, line) {
  if (!id %in% names(sql_deferred_shapes)) {
    rlang::abort("internal error: an unknown deferred PROC SQL shape")
  }
  abort_unsupported(paste0(what, " (the row order is not known)"), line)
}

sql_stmt_select <- function(eng, st) {
  q <- st$query
  into <- if (q$node == "select") q$into else NULL
  res <- sql_to_duck(
    eng,
    q,
    st$line,
    check = !isTRUE(eng$sql_opts$noprint) || !is.null(into),
    stmt = "select"
  )
  res <- sql_outobs(eng, res)
  n <- nrow(res$data)
  into <- if (q$node == "select") q$into else NULL
  if (n == 0) {
    sql_event_msg(eng, "sql.no_rows")
  }
  if (!is.null(into)) {
    sql_into(eng, res, into, st$line)
  }
  if (!isTRUE(eng$sql_opts$noprint) && n > 0) {
    env_append(
      eng,
      "ods",
      sql_ods_table(
        res$data,
        sql_result_descriptor(res$cols),
        options = list(
          number = isTRUE(eng$sql_opts$number),
          linesize = eng$s$options$linesize %||% 132L,
          line = st$line
        )
      )
    )
  }
  sql_result_status(eng, n)
}

# Text of a value for INTO: the column format, or BEST8. for numbers.
sql_into_text <- function(v, c) {
  if (c$type == "char") {
    return(if (is.null(c$format)) v else sas_fmt_apply(v, c$format))
  }
  if (is.null(c$format)) sas_fmt_apply(v, 8L) else sas_fmt_apply(v, c$format)
}

sql_into <- function(eng, res, into, line) {
  if (length(into) > length(res$cols)) {
    abort_syntax("The number of INTO host variables is greater than the number of columns.", line)
  }
  n <- nrow(res$data)
  for (k in seq_along(into)) {
    tg <- into[[k]]
    c <- res$cols[[k]]
    vals <- sql_into_text(res$data[[c$id]], c)
    if (!is.null(tg$to) || isTRUE(tg$open)) {
      base <- split_trailing_digits(tg$name)
      from <- if (is.na(base$width)) 1L else base$width
      if (isTRUE(tg$open)) {
        names <- paste0(base$base, seq_len(n) + from - 1L)
      } else {
        to <- split_trailing_digits(tg$to)
        names <- paste0(base$base, seq(from, to$width))
      }
      m <- min(length(names), n)
      for (j in seq_len(m)) {
        v <- vals[j]
        sql_result_into(eng, names[j], if (isTRUE(tg$notrim)) v else trimws(v))
      }
      next
    }
    if (n == 0) {
      next
    }
    if (!is.null(tg$sep)) {
      vv <- if (isTRUE(tg$notrim)) vals else trimws(vals)
      sql_result_into(eng, tg$name, paste(vv, collapse = tg$sep))
      next
    }
    v <- vals[1]
    if (isTRUE(tg$trimmed)) {
      v <- trimws(v)
    }
    sql_result_into(eng, tg$name, v)
  }
}

# Store a relation's rows as a WORK data set.
sql_rel_to_table <- function(eng, res, line, warn_dups = TRUE) {
  tn <- sql_table_names(res$cols)
  for (k in which(!tn$keep)) {
    if (warn_dups) sql_event_msg(eng, "sql.var_exists", name = tn$all[[k]]$disp)
  }
  keep <- tn$keep
  cols <- tn$cols
  names <- tn$names
  trimmed <- if (length(res$trimmed)) res$trimmed[keep]
  # (the columns as a list: `[[<-` on a tibble checks the whole tibble per
  # column)
  d <- unclass(res$data)[vapply(cols, `[[`, "", "id")]
  names(d) <- names
  for (k in seq_along(cols)) {
    # (sqt_fetch() padded them already)
    if (cols[[k]]$type == "char" && !isTRUE(cols[[k]]$padded)) {
      d[[k]] <- sas_as_char(d[[k]], cols[[k]]$len)
    }
  }
  # the values without their trailing blanks the result form of the member
  # takes (work_out_set()): the values fetched, when padding them changed
  # nothing but the blanks (no trailing blank, none longer than the column)
  out <- NULL
  if (length(trimmed)) {
    out <- lapply(seq_along(cols), function(k) {
      s <- trimmed[[k]]
      c <- cols[[k]]
      if (
        is.null(s) ||
          c$type != "char" ||
          isTRUE(c$wide) ||
          length(s) != length(d[[k]]) ||
          any(endsWith(s, " ")) ||
          (length(s) && max(nchar(s, "bytes")) > c$len)
      ) {
        return(NULL)
      }
      s
    })
  }
  list(data = sql_tibble(d, nrow(res$data)), meta = sql_table_meta(cols, names), out = out)
}

# The columns of a table made from the result columns `cols` of a query (the
# layout plan CREATE TABLE shares with its translation, sql_layout.R): an
# unnamed column is named _TEMA001, _TEMA002 ...; of columns of the same name
# the first is kept.  `all` the columns named, `keep` which of them are kept.
sql_table_names <- function(cols) {
  names <- vapply(cols, `[[`, "", "name")
  tema <- 0L
  for (k in seq_along(cols)) {
    if (!nzchar(names[k])) {
      tema <- tema + 1L
      names[k] <- sprintf("_tema%03d", tema)
      cols[[k]]$disp <- toupper(names[k])
    }
  }
  keep <- !duplicated(names)
  list(all = cols, keep = keep, cols = cols[keep], names = names[keep])
}

# The metadata of a table of the columns `cols` named `names`.
sql_table_meta <- function(cols, names) {
  new_descriptor(
    names = names,
    disp = vapply(cols, function(c) c$disp %||% c$name, "", USE.NAMES = FALSE),
    types = vapply(cols, function(c) as.character(c$type), "", USE.NAMES = FALSE),
    lengths = vapply(
      cols,
      function(c) vctrs::vec_cast(sql_col_len(c$len), integer()),
      1L,
      USE.NAMES = FALSE
    ),
    formats = lapply(cols, `[[`, "format"),
    informats = lapply(cols, `[[`, "informat"),
    labels = lapply(cols, `[[`, "label")
  )
}

# `last`: the statement sets _LAST_ (CREATE TABLE, ALTER TABLE; not INSERT,
# UPDATE or DELETE; session_set_last()).
# `sort_trust`: the sort information comes from this ORDER BY; any other
# write of the table (INSERT, UPDATE, DELETE, ALTER) drops that trust
# (sql_order_input_sorted()).
sql_store <- function(eng, name, df, meta, ordered = TRUE, last = TRUE, sort_trust = FALSE) {
  meta@sort_validated <- isTRUE(sort_trust) && !is.null(meta@sortedby)
  # (a plain tibble is stored as it is: tibble::as_tibble() would give it back
  # unchanged, after its checks)
  plain <- identical(class(df), c("tbl_df", "tbl", "data.frame")) &&
    identical(names(attributes(df)), c("row.names", "names", "class")) &&
    identical(.row_names_info(df, 0L), .set_row_names(nrow(df)))
  assign(name, if (plain) df else tibble::as_tibble(df), envir = eng$s$work)
  sql_duck_forget(eng$s, name)
  eng$s$meta[[name]] <- meta
  if (last) {
    eng$last <- list(name = name, view = FALSE)
  }
  eng$changed[[name]] <- list(out = NULL)
  eng$removed <- setdiff(eng$removed, name)
  eng$s$unordered <- if (ordered) {
    setdiff(eng$s$unordered, name)
  } else {
    union(eng$s$unordered, name)
  }
  invisible()
}

# `plan`, `rows`: a statement deferred to the query of its run
# (sql_duck_defer.R): its plan and the rows that query selected.
sql_stmt_create <- function(eng, st) {
  q <- st$query
  # the layout planned without rows (sql_layout.R), checked against the table
  # made
  planned <- sql_create_plan(
    st$query,
    sql_layout_known(
      eng$layout_inputs %||%
        sql_local_layout_inputs(eng$s$meta, eng$s$views, sql_layout_refs(st$query))
    )
  )$layout
  res <- sql_to_duck(eng, q, st$line, stmt = "create")
  remerge <- isTRUE(res$remerge)
  known <- TRUE
  res <- sql_outobs(eng, res)
  tb <- sql_rel_to_table(eng, res, st$line)
  tb$meta@sortedby <- NULL
  sb <- sql_sort_info(eng$s$meta, st$query, vapply(res$cols, `[[`, "", "name"), remerge)
  if (identical(sb, "unknown")) {
    tb$meta@sortedby <- NULL
    tb$meta@sort_known <- FALSE
  } else {
    tb$meta@sortedby <- sb
    tb$meta@sort_known <- TRUE
  }
  descriptor_assert(planned, tb$data, tb$meta, st$table, st$line)
  sql_store(eng, st$table, tb$data, tb$meta, ordered = known, sort_trust = TRUE)
  if (!is.null(tb$out)) {
    eng$changed[[st$table]]$out <- tb$out
  }
  sql_event_msg(
    eng,
    "sql.table_created",
    name = toupper(st$table),
    nrow = nrow(tb$data),
    ncol = ncol(tb$data)
  )
  # a blank line of the echo follows the NOTE of a CREATE TABLE ... AS query
  # (not that of CREATE TABLE with column definitions or LIKE)
  if (isTRUE(eng$notes) && isTRUE(eng$step_notes)) {
    sql_event_add(eng, "echo", "echo", text = "")
  }
  sql_result_status(eng, nrow(tb$data))
}

# The sort information CREATE TABLE records (PROC CONTENTS "Sort
# Information", Validated YES): ORDER BY of result columns (by
# name, alias or position; DESC) records them, an ORDER BY with an expression
# or a column not in the result records none; UNION (without ALL) of one
# column ordered by it adds the sort option NODUPKEY; without ORDER BY,
# GROUP BY of one result column records it (NODUPKEY when the query does not
# remerge; GROUP BY of a column not in the result records none) and SELECT DISTINCT of one column records it with NODUPKEY; a
# query without ORDER BY, GROUP BY or DISTINCT (also a join) records none.
# "unknown": a shape that is not supported (PROC CONTENTS fails loud on it).
# `meta`: the metadata of the tables read (by name; their `sortedby`).
sql_sort_info <- function(meta, q, out, remerge = FALSE) {
  meta_sortedby <- function(nm) {
    m <- meta[[nm]]
    if (is.null(m)) {
      return(NULL)
    }
    if (descriptor_known(m)) m@sortedby else m[["sortedby", exact = TRUE]]
  }
  low <- tolower(out)
  ref_name <- function(e) {
    k <- sql_item_position(e, "ORDER BY")
    if (!is.null(k)) {
      return(if (k >= 1 && k <= length(out)) out[k] else NA_character_)
    }
    if (identical(e$node, "col") && sum(low == tolower(e$name)) == 1L) {
      return(out[low == tolower(e$name)])
    }
    NA_character_
  }
  sb <- function(v, desc = rep(FALSE, length(v)), nodupkey = FALSE) {
    list(vars = v, descending = desc, nodupkey = nodupkey, noduprec = FALSE)
  }
  setop_distinct <- identical(q$node, "setop") && !isTRUE(q$all) && !identical(q$op, "outer union")
  if (length(q$order) > 0) {
    vars <- vapply(q$order, function(o) ref_name(o$expr), "")
    if (anyNA(vars)) {
      return(NULL)
    }
    if (anyDuplicated(tolower(vars))) {
      return("unknown")
    }
    desc <- vapply(q$order, function(o) isTRUE(o$desc), logical(1))
    unique_rows <- setop_distinct || isTRUE(q$distinct) || (length(q$group) > 0 && !remerge)
    if (!unique_rows) {
      return(sb(vars, desc))
    }
    # rows unique by the keys: UNION of one column ordered by it
    if (setop_distinct && length(out) == 1L && length(vars) == 1L) {
      return(sb(vars, desc, nodupkey = TRUE))
    }
    return("unknown")
  }
  if (identical(q$node, "setop")) {
    return(if (setop_distinct) "unknown" else NULL)
  }
  if (length(q$group) > 0) {
    if (length(q$group) != 1L) {
      return("unknown")
    }
    v <- ref_name(q$group[[1]])
    return(if (is.na(v)) NULL else sb(v, nodupkey = !remerge))
  }
  if (isTRUE(q$distinct)) {
    return(if (length(out) == 1L) sb(out, nodupkey = TRUE) else "unknown")
  }
  # a single sorted data set read as it is: not supported
  if (
    length(q$from) == 1L &&
      identical(q$from[[1]]$kind, "table") &&
      !is.null(meta_sortedby(tolower(q$from[[1]]$name)))
  ) {
    return("unknown")
  }
  NULL
}

sql_stmt_create_cols <- function(eng, st) {
  d <- list()
  for (c in st$cols) {
    nm <- c$name
    d[[nm]] <- if (c$type == "char") character() else numeric()
  }
  n <- length(st$cols)
  meta <- new_descriptor(
    names = vapply(st$cols, `[[`, "", "name"),
    disp = vapply(st$cols, `[[`, "", "text"),
    types = vapply(st$cols, `[[`, "", "type"),
    lengths = vapply(st$cols, function(c) vctrs::vec_cast(sql_col_len(c$len), integer()), 1L),
    formats = lapply(st$cols, `[[`, "format"),
    informats = lapply(st$cols, `[[`, "informat"),
    labels = lapply(st$cols, `[[`, "label")
  )
  sql_store(eng, st$table, tibble::as_tibble(d), meta)
  sql_event_msg(
    eng,
    "sql.table_created",
    name = toupper(st$table),
    nrow = 0L,
    ncol = length(st$cols)
  )
  sql_result_status(eng, 0)
}

sql_target <- function(eng, name, line) {
  d <- get0(name, envir = eng$s$work, inherits = FALSE)
  if (is.null(d)) {
    abort_runtime(sql_ds_missing_text(name), line)
  }
  list(data = d, meta = eng$s$meta[[name]] %||% sas_descriptor(d))
}

# Coerce new values to a target column.
sql_coerce_col <- function(v, type, len, name, line) {
  if (type == "char") {
    if (!is.character(v)) {
      abort_syntax(paste0("Value for column ", name, " is not character."), line)
    }
    return(sas_as_char(v, len))
  }
  if (is.character(v)) {
    abort_syntax(paste0("Value for column ", name, " is not numeric."), line)
  }
  as.numeric(v)
}

# The values of one column of INSERT VALUES / SET, one per row, as a vector
# of the column's type. A value of the other type gets the message of
# sql_coerce_col() (INSERT VALUES has already checked every value).
sql_values_col <- function(x, type, name, line) {
  char <- identical(type, "char")
  bad <- vapply(x, is.character, NA) != char
  if (any(bad)) {
    abort_syntax(
      paste0("Value for column ", name, " is not ", if (char) "character" else "numeric", "."),
      line
    )
  }
  vctrs::list_unchop(x, ptype = if (char) character() else double(), name_spec = rlang::zap())
}

# INSERT ... SET with a value whose type is not the column's type.  This
# ERROR starts syntax-check mode at QUIT (sql_timing "run", errors.R).
# The ERROR of value `k` of VALUES clause `ri` whose type is not the column's
# (documented message of PROC SQL).
sql_values_type_msg <- function(k, ri) {
  paste0(
    "Value ",
    k,
    " of VALUES clause ",
    ri,
    " does not match the data type of the corresponding ",
    "column in the object-item list (in the SELECT clause)."
  )
}

# A statement of PROC SQL under NOEXEC: SAS still checks it.  The checks
# sasonr makes: a target table (INSERT, UPDATE, DELETE) or the one table of a
# SELECT that does not exist; under an existing table, a constant of the
# other type in a VALUES clause, or a character constant set into a numeric
# column by UPDATE.  The ERROR as a condition (raised by the caller), or NULL
# when the statement is only "not executed".
sql_noexec_check <- function(eng, st, tables) {
  meta <- sql_tables_prop(tables, "meta") %||% list()
  views <- sql_tables_prop(tables, "views") %||% list()
  exists_tbl <- function(nm) {
    nm %in% names(views) || nm %in% names(meta)
  }
  # (an ERROR found under NOEXEC leaves the way the step ends unchanged:
  # sql_timing "syntax")
  err <- function(msg) {
    e <- tryCatch(abort_runtime(msg, st$line), sasonr_runtime_error = function(e) e)
    e$sql_timing <- "syntax"
    e
  }
  no_file <- function(nm) {
    e <- err(sql_ds_missing_text(nm))
    e$sql_missing <- TRUE
    e
  }
  lit_char <- function(e) {
    if (identical(e$node, "str")) {
      TRUE
    } else if (identical(e$node, "num")) {
      FALSE
    } else {
      NA
    }
  }
  kind <- st$kind %||% ""
  if (kind %in% c("insert_values", "update", "delete")) {
    if (!exists_tbl(st$table)) {
      return(no_file(st$table))
    }
    m <- meta[[st$table]]
    if (is.null(m)) {
      return(NULL)
    }
    is_char <- function(v) {
      identical(descriptor_value(m, "types", v), "char")
    }
    if (kind == "insert_values") {
      cols <- tolower(st$cols %||% m@names)
      for (ri in seq_along(st$rows)) {
        r <- st$rows[[ri]]
        if (length(r) != length(cols)) {
          return(NULL)
        }
        for (k in seq_along(cols)) {
          ch <- lit_char(r[[k]])
          if (!is.na(ch) && cols[k] %in% m@names && ch != is_char(cols[k])) {
            return(err(sql_values_type_msg(k, ri)))
          }
        }
      }
    }
    if (kind == "update") {
      for (s2 in st$sets) {
        nm <- tolower(s2$name)
        if (nm %in% m@names && isTRUE(lit_char(s2$expr)) && !is_char(nm)) {
          return(err(paste0(
            s2$name,
            ", a numeric column, can only be updated with a numeric expression."
          )))
        }
      }
    }
    return(NULL)
  }
  if (kind == "select") {
    q <- st$query
    f <- q$from
    if (
      identical(q$node, "select") &&
        length(f) == 1L &&
        identical(f[[1]]$kind, "table") &&
        is.null(f[[1]]$libref) &&
        !exists_tbl(f[[1]]$name)
    ) {
      return(no_file(f[[1]]$name))
    }
    # one table of WORK: its columns are checked
    if (
      identical(q$node, "select") &&
        length(f) == 1L &&
        identical(f[[1]]$kind, "table") &&
        is.null(f[[1]]$libref)
    ) {
      miss <- sql_noexec_missing_cols(eng, q, tables)
      if (length(miss) == 1L) {
        e <- err(paste0(
          "The following columns were not found in the contributing tables: ",
          miss,
          "."
        ))
        # (the ERROR follows the whole statement)
        e$sql_at_end <- TRUE
        return(e)
      }
      if (length(miss) > 1L) {
        abort_unsupported(
          "the ERROR for several columns not found under NOEXEC (not modelled)",
          st$line
        )
      }
    }
  }
  NULL
}

# The columns (as written) that a SELECT of one WORK table names and the
# table does not have, under NOEXEC; character() when there are none or the
# table's columns are not known (a view, a nested query).
sql_noexec_missing_cols <- function(eng, q, tables) {
  tbl <- q$from[[1]]
  meta <- sql_tables_prop(tables, "meta") %||% list()
  views <- sql_tables_prop(tables, "views") %||% list()
  m <- meta[[tbl$name]]
  if (is.null(m) || tbl$name %in% names(views)) {
    return(character())
  }
  have <- tolower(m@names)
  quals <- tolower(c(tbl$name, tbl$alias))
  aliases <- tolower(unlist(lapply(q$items, `[[`, "alias")))
  out <- character()
  stack <- unname(q[setdiff(names(q), c("from", "node"))])
  while (length(stack)) {
    x <- stack[[length(stack)]]
    stack[[length(stack)]] <- NULL
    if (!is.list(x)) {
      next
    }
    nd <- x$node
    if (isTRUE(nd %in% c("select", "setop", "subq", "exists", "in_subq", "quant"))) {
      return(character())
    }
    if (identical(nd, "col")) {
      if (!is.null(x$table) && !tolower(x$table) %in% quals) {
        return(character())
      }
      if (!x$name %in% have && !(is.null(x$table) && x$name %in% aliases)) {
        out <- c(out, x$text %||% x$name)
      }
      next
    }
    stack <- c(stack, unname(x))
  }
  unique(out)
}

sql_set_type_error <- function(char_value, line) {
  msg <- if (char_value) {
    "a character expression to a numeric value"
  } else {
    "a numeric expression to a character value"
  }
  rlang::abort(
    paste0(
      "Syntax error: It is invalid to assign ",
      msg,
      " using the SET clause. (SAS line ",
      line,
      ")"
    ),
    class = c("sasonr_syntax_error", "sasonr_error"),
    sas_line = line,
    sql_timing = "run"
  )
}

sql_stmt_insert <- function(eng, st) {
  tg <- sql_target(eng, st$table, st$line)
  m <- tg$meta
  vars <- names(tg$data)
  if (st$kind == "insert_query") {
    res <- sql_to_duck(eng, st$query, st$line)
    known <- TRUE
    cols <- st$cols %||% vars
    if (length(res$cols) != length(cols)) {
      abort_syntax(
        "The number of columns in the query does not match the INSERT column list.",
        st$line
      )
    }
    new <- lapply(seq_along(cols), function(k) res$data[[res$cols[[k]]$id]])
    names(new) <- cols
    nrows <- nrow(res$data)
  } else {
    rows <- st$rows
    ctx <- sql_ctx(eng, sql_empty_rel(1L))
    new <- list()
    for (ri in seq_along(rows)) {
      r <- rows[[ri]]
      cols <- if (st$kind == "insert_set") names(r) else (st$cols %||% vars)
      vals <- if (st$kind == "insert_set") unname(r) else r
      if (length(vals) != length(cols)) {
        abort_syntax("VALUES clause has a different number of values than columns.", st$line)
      }
      for (k in seq_along(cols)) {
        v <- sql_eval(vals[[k]], ctx)
        type <- descriptor_value(
          m,
          "types",
          cols[k],
          if (is.character(tg$data[[cols[k]]])) "char" else "num"
        )
        # a value whose type is not the column's type is an ERROR when the
        # statement runs (documented message of PROC SQL)
        if (
          st$kind == "insert_values" &&
            cols[k] %in% vars &&
            is.character(v) != identical(type, "char")
        ) {
          abort_runtime(sql_values_type_msg(k, ri), st$line)
        }
        if (st$kind == "insert_set") {
          # a value of the other type in any SET clause: no row is inserted
          if (cols[k] %in% vars && is.character(v) != identical(type, "char")) {
            sql_set_type_error(is.character(v), st$line)
          }
          if (is.null(new[[cols[k]]])) {
            new[[cols[k]]] <- vector("list", length(rows))
          }
          new[[cols[k]]][ri] <- list(v)
        } else {
          new[[cols[k]]] <- c(new[[cols[k]]], list(v))
        }
      }
    }
    nrows <- length(rows)
    # a column that a SET clause leaves out is missing in that row (blank
    # for a character column)
    if (st$kind == "insert_set") {
      for (nm in intersect(names(new), vars)) {
        char <- identical(
          descriptor_value(
            m,
            "types",
            nm,
            if (is.character(tg$data[[nm]])) "char" else "num"
          ),
          "char"
        )
        omitted <- vapply(new[[nm]], is.null, NA)
        new[[nm]][omitted] <- list(if (char) "" else NA_real_)
      }
    }
  }
  miss <- setdiff(names(new), vars)
  if (length(miss) > 0) {
    abort_syntax(
      paste0(
        "Column ",
        miss[1],
        " could not be found in the table/view identified with the correlation name ",
        toupper(st$table),
        "."
      ),
      st$line
    )
  }
  add <- list()
  for (v in vars) {
    type <- descriptor_value(
      m,
      "types",
      v,
      if (is.character(tg$data[[v]])) "char" else "num"
    )
    len <- descriptor_value(m, "lengths", v, 8L)
    add[[v]] <- if (v %in% names(new)) {
      x <- new[[v]]
      if (is.list(x)) {
        x <- sql_values_col(x, type, v, st$line)
      }
      sql_coerce_col(x, type, len, v, st$line)
    } else if (type == "char") {
      rep(strrep(" ", len), nrows)
    } else {
      rep(NA_real_, nrows)
    }
  }
  d <- dplyr::bind_rows(tg$data, tibble::as_tibble(add, .rows = nrows))
  sql_store(
    eng,
    st$table,
    d,
    m,
    ordered = !st$table %in% eng$s$unordered && (st$kind != "insert_query" || known),
    last = FALSE
  )
  sql_event_msg(eng, sql_rows_id("inserted", nrows), n = nrows, name = toupper(st$table))
  sql_result_status(eng, nrows)
}

sql_stmt_update <- function(eng, st) {
  tg <- sql_target(eng, st$table, st$line)
  d <- tg$data
  for (s in st$sets) {
    if (!s$name %in% names(d)) {
      abort_syntax(
        paste0(
          "Column ",
          s$name,
          " could not be found in the table/view identified with the correlation name ",
          toupper(st$table),
          "."
        ),
        st$line
      )
    }
  }
  r <- sql_to_duck_rows(eng, st$table, st$alias, st$where, lapply(st$sets, `[[`, "expr"), st$line)
  idx <- r$idx
  if (length(idx) > 0) {
    for (k in seq_along(st$sets)) {
      v <- st$sets[[k]]$name
      type <- descriptor_value(
        tg$meta,
        "types",
        v,
        if (is.character(d[[v]])) "char" else "num"
      )
      d[[v]][idx] <- sql_coerce_col(
        r$vals[[k]],
        type,
        descriptor_value(tg$meta, "lengths", v, 8L),
        v,
        st$line
      )
    }
  }
  sql_store(eng, st$table, d, tg$meta, ordered = !st$table %in% eng$s$unordered, last = FALSE)
  sql_event_msg(eng, sql_rows_id("updated", length(idx)), n = length(idx), name = toupper(st$table))
  sql_result_status(eng, length(idx))
}

sql_stmt_delete <- function(eng, st) {
  tg <- sql_target(eng, st$table, st$line)
  idx <- sql_to_duck_rows(eng, st$table, st$alias, st$where, list(), st$line)$idx
  hit <- rep(FALSE, nrow(tg$data))
  hit[idx] <- TRUE
  d <- tg$data[!hit, , drop = FALSE]
  k <- sum(hit)
  sql_store(eng, st$table, d, tg$meta, ordered = !st$table %in% eng$s$unordered, last = FALSE)
  sql_event_msg(eng, sql_rows_id("deleted", k), n = k, name = toupper(st$table))
  sql_result_status(eng, k)
}

sql_stmt_alter <- function(eng, st) {
  tg <- sql_target(eng, st$table, st$line)
  d <- tg$data
  m <- tg$meta
  for (a in st$actions) {
    if (a$op == "add") {
      c <- a$col
      if (c$name %in% names(d)) {
        abort_syntax(
          paste0("Column ", c$name, " already exists in table WORK.", toupper(st$table), "."),
          st$line
        )
      }
      d[[c$name]] <- if (c$type == "char") {
        rep(strrep(" ", c$len), nrow(d))
      } else {
        rep(NA_real_, nrow(d))
      }
      m <- new_descriptor(
        names = c(m@names, c$name),
        disp = c(m@disp, c$text),
        types = c(m@types, c$type),
        lengths = c(m@lengths, sql_col_len(c$len)),
        formats = c(m@formats, list(c$format)),
        informats = c(m@informats, list(c$informat)),
        labels = c(m@labels, list(c$label)),
        memlabel = m@memlabel,
        typemem = m@typemem,
        sortedby = m@sortedby,
        sort_known = m@sort_known,
        sort_validated = m@sort_validated
      )
    } else if (a$op == "drop") {
      if (!a$name %in% names(d)) {
        abort_syntax(
          paste0("Column ", a$name, " could not be found in table WORK.", toupper(st$table), "."),
          st$line
        )
      }
      d[[a$name]] <- NULL
      i <- match(a$name, m@names)
      m <- new_descriptor(
        names = m@names[-i],
        disp = m@disp[-i],
        types = m@types[-i],
        lengths = m@lengths[-i],
        formats = m@formats[-i],
        informats = m@informats[-i],
        labels = m@labels[-i],
        memlabel = m@memlabel,
        typemem = m@typemem,
        sortedby = m@sortedby,
        sort_known = m@sort_known,
        sort_validated = m@sort_validated
      )
    } else {
      c <- a$col
      v <- c$name
      if (!v %in% names(d)) {
        abort_syntax(
          paste0("Column ", v, " could not be found in table WORK.", toupper(st$table), "."),
          st$line
        )
      }
      i <- match(v, m@names)
      if (!is.null(c$type) && c$type != m@types[[i]]) {
        abort_unsupported("changing the type of a column with ALTER TABLE MODIFY", st$line)
      }
      lens <- m@lengths
      if (!is.null(c$len) && identical(m@types[[i]], "char")) {
        d[[v]] <- sas_as_char(d[[v]], c$len)
        lens[i] <- sql_col_len(c$len)
      }
      fmts <- m@formats
      if (!is.null(c$format)) {
        fmts[i] <- list(c$format)
      }
      infs <- m@informats
      if (!is.null(c$informat)) {
        infs[i] <- list(c$informat)
      }
      labs <- m@labels
      if (!is.null(c$label)) {
        labs[i] <- list(c$label)
      }
      m <- new_descriptor(
        names = m@names,
        disp = m@disp,
        types = m@types,
        lengths = lens,
        formats = fmts,
        informats = infs,
        labels = labs,
        memlabel = m@memlabel,
        typemem = m@typemem,
        sortedby = m@sortedby,
        sort_known = m@sort_known,
        sort_validated = m@sort_validated
      )
    }
  }
  sql_store(eng, st$table, d, m, ordered = !st$table %in% eng$s$unordered)
  sql_event_msg(eng, "sql.table_modified", name = toupper(st$table), ncol = ncol(d))
}

# The length of a result column: one integer, set for every column (a missing
# length would drop the column's entry from the metadata).
sql_col_len <- function(x) {
  if (length(x) != 1L) {
    rlang::abort("sql_col_len(): a result column has no single length.", .internal = TRUE)
  }
  vctrs::vec_cast(x, integer())
}
