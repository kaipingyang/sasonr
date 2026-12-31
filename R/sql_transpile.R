# PROC SQL as one transpiler to DuckDB: sql_to_duck() -------------------------
# A parsed PROC SQL query (R/sql_parse.R) is written as one DuckDB query.  The
# relations of the query are SELECT texts (`rel$sql`) whose columns are:
# - `_r`, the order of the rows (a number; the rows of the relation in
#   ascending `_r`, unique within the relation);
# - per column `c` of `rel$cols`: `c$v`, its value (a number, NULL when
#   missing; a character value without trailing blanks) and `c$m`, the rank
#   of a missing number (._ 0, . 1, .A-.Z 2-27; NULL for a number; no rank
#   column when the column has no missing values).
# The SQL names of the columns are unique within the statement (`q<n>`), so a
# correlated subquery names the columns of its enclosing query directly.
# Expressions are written by the expression writer of sql_duck_expr.R; a node
# it does not cover, and any shape below without a SAS rule, fails loud
# (`sasonr_unsupported` with the SAS line) before anything runs.  A row on
# which an expression would write a log message (its `bad` condition) fails
# loud when the statement runs.  The row order follows the rules of the
# PROC SQL plan (joins, sorts with the heapsort order of equal keys,
# sort_heap.R); the query ends with an explicit ORDER BY `_r`.

# The transpiler state of a statement: the SQL name counter, the temporary
# tables, variables and registered frames it made (dropped at its end), the
# checks of `bad` rows.
sqt_state <- function(eng) {
  s <- eng$sqt
  if (is.null(s)) {
    s <- new.env(parent = emptyenv())
    s$n <- 0L
    s$temps <- character()
    s$vars <- character()
    s$regs <- character()
    s$checks <- list()
    s$notes <- list()
    eng$sqt <- s
  }
  s
}

# A new SQL name of the statement; temporary tables and frames
# (`prefix` other than "q") are numbered in the session (a statement may run
# another one inside it: DICTIONARY views).
sqt_nm <- function(eng, prefix = "q") {
  if (prefix != "q") {
    s <- eng$s$sql
    s$sqt_n <- (s$sqt_n %||% 0L) + 1L
    return(paste0(prefix, s$sqt_n))
  }
  s <- sqt_state(eng)
  s$n <- s$n + 1L
  paste0(prefix, s$n)
}

# Drop what the statement left in DuckDB.
sqt_end <- function(eng) {
  s <- eng$sqt
  if (is.null(s)) {
    return(invisible())
  }
  eng$sqt <- NULL
  con <- eng$s$sql$con
  if (is.null(con) || !DBI::dbIsValid(con)) {
    return(invisible())
  }
  for (t in s$temps) {
    try(DBI::dbExecute(con, paste0("DROP TABLE IF EXISTS ", t)), silent = TRUE)
  }
  for (v in s$vars) {
    try(DBI::dbExecute(con, paste0("RESET VARIABLE ", v)), silent = TRUE)
  }
  for (r in s$regs) {
    try(sql_duck_unregister(con, r, eng$s$sql), silent = TRUE)
  }
  invisible()
}

# Run `sql` (no parameters) and return its rows.  DuckDB's errors are SAS
# errors where PROC SQL has one (a scalar subquery of more than one row),
# else the statement fails loud.
sqt_get <- function(eng, sql, line = NULL) {
  con <- sql_duck(eng)
  if (length(eng$s$sql$reg_wait)) {
    sql_duck_reg_wait(eng)
  }
  tryCatch(
    DBI::dbGetQuery(con, sql),
    error = function(e) {
      msg <- conditionMessage(e)
      if (grepl("More than one row returned by a subquery", msg, fixed = TRUE)) {
        abort_runtime("Subquery evaluated to more than one row.", line)
      }
      if (grepl("sasonr_bad", msg, fixed = TRUE)) {
        sqt_abort_bad(line)
      }
      if (inherits(e, "sasonr_error") || inherits(e, "sasonr_unsupported")) {
        stop(e)
      }
      abort_unsupported(
        paste0("a PROC SQL query DuckDB does not run (", sub("\n.*", "", msg), ")"),
        line
      )
    }
  )
}

sqt_exec <- function(eng, sql, line = NULL) {
  con <- sql_duck(eng)
  if (length(eng$s$sql$reg_wait)) {
    sql_duck_reg_wait(eng)
  }
  tryCatch(
    DBI::dbExecute(con, sql),
    error = function(e) {
      msg <- conditionMessage(e)
      if (grepl("More than one row returned by a subquery", msg, fixed = TRUE)) {
        abort_runtime("Subquery evaluated to more than one row.", line)
      }
      if (grepl("sasonr_bad", msg, fixed = TRUE)) {
        sqt_abort_bad(line)
      }
      abort_unsupported(
        paste0("a PROC SQL query DuckDB does not run (", sub("\n.*", "", msg), ")"),
        line
      )
    }
  )
}

sqt_abort_bad <- function(line, msg = NULL) {
  abort_unsupported(
    msg %||%
      "a PROC SQL expression whose value writes a message on a row (a division by zero, an invalid argument, an overflow)",
    line
  )
}

# Materialise relation `rel` as a temporary table (its rows counted): the
# same relation over the table.  `need`: the ids of the columns the query
# reads (sqt_need_ids()); the table holds only those and the row numbers
# (NULL: every column).
sqt_materialise <- function(eng, rel, line = NULL, need = NULL) {
  t <- sqt_nm(eng, "sqt_t")
  src <- rel$sql
  if (!is.null(need)) {
    # (a column left out stays in `cols`, marked `pruned`: the sizes of the
    # join order rules and the binding of names are those of the whole
    # relation; SQL that reads it fails loud)
    for (k in seq_along(rel$cols)) {
      if (!rel$cols[[k]]$id %in% need) {
        rel$cols[[k]]$pruned <- TRUE
      }
    }
    src <- paste0(
      "SELECT ",
      paste(c("_r", sqt_sel(rel$cols)), collapse = ", "),
      " FROM (",
      src,
      ") _n"
    )
  }
  # (DuckDB returns the number of rows CREATE TABLE AS wrote)
  n <- sqt_exec(eng, paste0("CREATE TEMP TABLE ", t, " AS ", src), line)
  s <- sqt_state(eng)
  s$temps <- c(s$temps, t)
  rel$sql <- paste0("SELECT * FROM ", t)
  rel$table <- t
  rel$n <- as.double(n)
  rel
}

# The ids of the columns of its FROM items a query reads: those its SELECT
# items (`*` expanded), WHERE, ON conditions, GROUP BY, HAVING and ORDER BY
# name (`refs`: sql_join_query_refs(); `trees`: the FROM items of
# sqt_from()).  NULL when not known: a subquery may read any column of the
# query (a correlated reference).
sqt_need_ids <- function(refs, trees) {
  if (is.null(refs) || !isTRUE(refs$ok)) {
    return(NULL)
  }
  ids <- new.env(hash = TRUE, parent = emptyenv())
  ok <- TRUE
  visit <- function(e) {
    sql_walk(e, function(x) {
      if (x$node %in% c("subq", "exists", "in_subq", "quant")) {
        ok <<- FALSE
        return(FALSE)
      }
      if (x$node == "col" && !is.null(x$id)) {
        ids[[x$id]] <- TRUE
      }
      TRUE
    })
  }
  on_of <- function(t) {
    if (!is.null(t$join)) {
      visit(t$on)
      on_of(t$lhs)
      on_of(t$rhs)
    }
  }
  for (e in c(refs$exprs, refs$where)) {
    visit(e)
  }
  for (t in trees) {
    on_of(t)
  }
  if (!ok) {
    return(NULL)
  }
  names(ids)
}

# The number of rows of `rel` (a count query when it is not known).
sqt_nrow <- function(eng, rel, line = NULL) {
  if (!is.null(rel$n) && !is.na(rel$n)) {
    return(rel$n)
  }
  as.double(sqt_get(eng, paste0("SELECT count(*) AS n FROM (", rel$sql, ") _c"), line)$n)
}

# Register data frame `df` for the statement; its DuckDB name.
sqt_register <- function(eng, df) {
  nm <- sqt_nm(eng, "sqt_f")
  s <- eng$s$sql
  sql_duck_register(s, sql_duck(eng), nm, df)
  st <- sqt_state(eng)
  st$regs <- c(st$regs, nm)
  nm
}

# Literal text of the constants of a written expression (its parameters $k,
# sql_duck_param()): numbers by their 17 significant digits (read back
# exactly), character values quoted.
sqt_inline <- function(txt, params) {
  if (!length(params) || !any(grepl("$", txt, fixed = TRUE))) {
    return(txt)
  }
  lit <- vapply(
    params,
    function(v) {
      if (is.character(v)) {
        paste0("'", gsub("'", "''", v, fixed = TRUE), "'")
      } else if (identical(v, 0) && 1 / v < 0) {
        # a DOUBLE literal: -0.0 would be a DECIMAL, whose -0 is 0
        "(-0e0)"
      } else {
        sprintf("'%.17g'", v)
      }
    },
    ""
  )
  vapply(
    txt,
    function(t) {
      if (is.na(t) || !grepl("$", t, fixed = TRUE)) {
        return(t)
      }
      m <- gregexpr("\\$[0-9]+", t)
      regmatches(t, m) <- lapply(regmatches(t, m), function(s) lit[as.integer(substring(s, 2L))])
      t
    },
    "",
    USE.NAMES = FALSE
  )
}

# Sources ------------------------------------------------------------------------

# A table of FROM (a WORK member, a SASHELP member, a DICTIONARY table or a
# view) as a relation, with its data set options.
sqt_table <- function(src, eng, line) {
  name <- src$name
  quals <- src$alias %||% src$member %||% name
  line <- src$line %||% line
  dict <- sql_dict_name(src$libref, name)
  df <- NULL
  if (!is.null(dict)) {
    dd <- sql_dict_data(eng$tables_lookup(), dict, line)
    d <- dd$data
    m <- dd$meta
    key <- paste0(".dict.", dict)
    df <- d
  } else if (identical(src$libref, "sashelp")) {
    d <- get0(tolower(name), envir = eng$s$sashelp, inherits = FALSE)
    if (is.null(d)) {
      abort_unsupported(
        paste0(
          "SASHELP.",
          toupper(name),
          " (not in the SASHELP directory: set options(sasonr.sashelp_dir) or SASONR_SASHELP_DIR)"
        ),
        line
      )
    }
    m <- sas_descriptor(d)
    key <- paste0(".sashelp.", name)
    df <- d
  } else {
    v <- eng$s$views[[name]]
    if (!is.null(v)) {
      if (length(src$options)) {
        abort_unsupported("data set options on a PROC SQL view", line)
      }
      rel <- sqt_query(v, eng, NULL)
      rel$cols <- lapply(rel$cols, function(c) {
        c$quals <- quals
        c$tname <- name
        c$gather_src <- NULL
        c
      })
      rel$base <- NULL
      rel$rid <- NULL
      rel$src <- NULL
      rel$view <- TRUE
      return(rel)
    }
    d <- get0(name, envir = eng$s$work, inherits = FALSE)
    if (is.null(d)) {
      # found while the statement is read: no syntax-check mode at QUIT;
      # SQLOBS 0 and SQLRC 8 (engine_step_error())
      sasonr_abort(
        paste0("Runtime error: ", sql_ds_missing_text(name)),
        "sasonr_runtime_error",
        line,
        sql_timing = "syntax",
        sql_missing = TRUE
      )
    }
    m <- eng$s$meta[[name]]
    if (is.null(m)) {
      m <- sas_descriptor(d)
    }
    key <- name
  }
  o <- src$options
  if (!is.null(o$in_var)) {
    abort_unsupported("IN= in PROC SQL", line)
  }
  plan <- ds_in_plan(names(d), o, name, line, sql = TRUE)
  vars <- plan$vars
  out_names <- plan$names
  e <- sql_duck_reg_entry(eng, key, unique(vars), df)
  cols <- vector("list", length(vars))
  sel <- "r0 AS _r"
  for (j in seq_along(vars)) {
    v <- vars[j]
    info <- e$cols[[v]]
    if (!isTRUE(info$ok)) {
      abort_unsupported(
        paste0(
          "PROC SQL reading column ",
          toupper(v),
          " (values DuckDB does not hold as they are: control or non-UTF-8 bytes, subnormal numbers)"
        ),
        line
      )
    }
    nm <- sqt_nm(eng)
    char <- info$kind == "char"
    cols[[j]] <- list(
      id = sql_new_id(eng),
      name = out_names[j],
      disp = if (out_names[j] == v) descriptor_value(m, "disp", v, v) else out_names[j],
      quals = quals,
      tname = src$member %||% name,
      type = if (char) "char" else "num",
      len = descriptor_value(m, "lengths", v, descriptor_default(d[[v]])),
      format = descriptor_value(m, "formats", v),
      informat = descriptor_value(m, "informats", v),
      label = descriptor_value(m, "labels", v),
      src_table = name,
      v = nm,
      m = if (!char && isTRUE(info$mc)) paste0(nm, "m"),
      wide = char && isTRUE(info$wide),
      gather_src = sqt_gather_src(e, info, d[[v]])
    )
    sel <- c(sel, paste0("c", info$j, " AS ", nm))
    if (!is.null(cols[[j]]$m)) {
      sel <- c(sel, paste0("m", info$j, " AS ", nm, "m"))
    }
  }
  rel <- list(
    sql = paste0("SELECT ", paste(sel, collapse = ", "), " FROM ", e$phys),
    cols = cols,
    n = as.double(nrow(d)),
    # (`_r` is the row number of the member: sqt_gather_rid())
    member_rows = TRUE,
    src = list(
      name = name,
      sortedby = m@sortedby,
      sort_trusted = isTRUE(m@sort_validated) && is.null(dict) && length(o) == 0L,
      var_of = stats::setNames(vars, vapply(cols, `[[`, "", "id"))
    )
  )
  if (
    is.null(dict) &&
      (is.null(src$libref) || identical(tolower(src$libref), "work")) &&
      length(o) == 0L
  ) {
    rel$base <- list(
      nobs = nrow(d),
      recl = sum(vapply(cols, function(c) as.integer(c$len), 1L)),
      sorted = !is.null(m@sortedby)
    )
  }
  if (!is.null(o$where)) {
    w <- sql_from_ds_expr(o$where, rel)
    rel <- sqt_filter(eng, rel, w, sqt_scope(rel$cols, NULL), line)
  }
  inobs <- eng$sql_opts$inobs
  if (!is.null(o$firstobs) || !is.null(o$obs) || !is.null(inobs)) {
    from <- o$firstobs %||% 1
    to <- o$obs %||% Inf
    cond <- c(
      if (from > 1) sprintf("_p >= %.0f", from),
      if (is.finite(to)) sprintf("_p <= %.0f", to)
    )
    inner <- paste0("SELECT *, row_number() OVER (ORDER BY _r) AS _p FROM (", rel$sql, ") _s")
    if (length(cond)) {
      inner <- paste0(
        "SELECT *, row_number() OVER (ORDER BY _r) AS _p2 FROM (",
        "SELECT * EXCLUDE (_p) FROM (",
        inner,
        ") _s2 WHERE ",
        paste(cond, collapse = " AND "),
        ") _s3"
      )
      pcol <- "_p2"
    } else {
      pcol <- "_p"
    }
    lim <- if (!is.null(inobs)) sprintf(" WHERE %s <= %.0f", pcol, inobs) else ""
    rel$sql <- paste0(
      "SELECT * EXCLUDE (",
      if (pcol == "_p2") "_p2" else "_p",
      ") FROM (",
      inner,
      ") _s4",
      lim
    )
    rel$n <- NA_real_
  }
  rel
}

# Columns copied unchanged ------------------------------------------------------
# A column that the result of a query copies unchanged from a member held in
# R is not fetched back from DuckDB: the result fetches the row numbers of
# the member (its `r0`) and takes the values from the vectors it registered
# (sqt_fetch()), so they are the values DuckDB would give.  Only for the
# top-level SELECT of a statement that reads one table and does not group
# (each row of the result is one row of the member, sqt_gather_rid()).

# The values of column `x` of registration `e` (`info`: its entry) a result
# may take: `v`, the registered values (character values without trailing
# blanks), `m`, the missing ranks; `x` itself when it is the stored form at
# length `ulen` (every value of that many bytes, printable ASCII, no NA and
# no attributes), so the padded values need no padding again.  NULL for wide
# (UTF-8) character values.
sqt_gather_src <- function(e, info, x) {
  if (!isTRUE(info$ok) || isTRUE(info$wide)) {
    return(NULL)
  }
  j <- info$j
  g <- list(v = e$vecs[[paste0("c", j)]], m = if (isTRUE(info$mc)) e$vecs[[paste0("m", j)]])
  if (
    info$kind == "char" &&
      !is.na(info$uniform_len %||% NA_integer_) &&
      is.null(attributes(x)) &&
      !anyNA(x)
  ) {
    g$x <- x
    g$ulen <- info$uniform_len
  }
  g
}

# The row number of the member in relation `F` of one table (column `rid`
# added), when `F` is the source of the statement's top-level SELECT.
sqt_gather_rid <- function(eng, F) {
  # (option sasonr.sql_gather = FALSE: every column fetched, for tests)
  if (!isTRUE(F$member_rows) || isFALSE(getOption("sasonr.sql_gather"))) {
    return(F)
  }
  rid <- sqt_nm(eng)
  F$sql <- sprintf("SELECT *, _r AS %s FROM (%s) _g", rid, F$sql)
  F$rid <- rid
  F
}

# A FROM item: a table, a query in FROM or a join.
sqt_source <- function(src, eng, outer, line) {
  switch(
    src$kind,
    table = sqt_table(src, eng, line),
    subquery = {
      rel <- sqt_query(src$query, eng, outer)
      quals <- src$alias %||% character()
      rel$cols <- lapply(rel$cols, function(c) {
        c$quals <- quals
        c$inline <- TRUE
        c
      })
      rel$base <- NULL
      rel$src <- NULL
      rel
    },
    abort_unsupported(paste0("a PROC SQL FROM item of kind ", src$kind), line)
  )
}

# Scopes and expressions ------------------------------------------------------------

# A query level for name resolution: its columns, the SELECT items (aliases,
# CALCULATED), whether SELECT aliases name values here (after GROUP BY, in
# HAVING and ORDER BY) and the enclosing level.  `aggs`: the columns of the
# summary functions of a grouped level (by sql_key()).
sqt_scope <- function(cols, outer, items = NULL, allow_alias = FALSE) {
  sc <- new.env(parent = emptyenv())
  sc$cols <- cols
  sc$names <- vapply(cols, function(c) c$name, "")
  sc$by_id <- list2env(
    stats::setNames(rev(cols), vapply(rev(cols), function(c) c$id, "")),
    parent = emptyenv()
  )
  sc$outer <- outer
  sc$items <- items
  sc$allow_alias <- allow_alias
  sc$aggs <- NULL
  sc$used_outer <- FALSE
  sc
}

# An R lowering context over the columns of scope `sc` (no rows): typing and
# the PROC SQL errors of an expression (sql_expr_type()).
sqt_rctx <- function(sc) {
  if (is.null(sc)) {
    return(NULL)
  }
  if (!is.null(sc$rctx)) {
    return(sc$rctx)
  }
  rel <- list(cols = sc$cols, data = tibble::tibble(.rows = 0L))
  ctx <- sql_ctx(NULL, rel, sqt_rctx(sc$outer), items = sc$items, allow_alias = sc$allow_alias)
  if (!is.null(sc$agg_cols)) {
    ctx$aggs <- sc$agg_cols
  }
  sc$rctx <- ctx
  ctx
}

# The type of `e` in scope `sc` (list(type, len)), with the PROC SQL errors of the
# expression; NULL when it has a subquery (typed when it is written).
sqt_type <- function(e, sc) {
  if (is.null(e)) {
    return(NULL)
  }
  if (sql_tree_scan(e)$subq) {
    return(NULL)
  }
  sql_expr_type(e, sqt_rctx(sc))
}

# The column (or SELECT item) a column reference names in scope `sc`:
# list(col) or list(item); an enclosing query's column marks the levels
# between as correlated.
sqt_resolve <- function(e, sc) {
  if (!is.null(e$id)) {
    c <- get0(e$id, envir = sc$by_id, inherits = FALSE)
    if (!is.null(c)) {
      return(list(col = c))
    }
  }
  hit <- sql_col_match(sc$cols, e$name, e$table, sc$names)
  if (length(hit) > 1) {
    abort_syntax(sql_ambiguous_msg(e, hit), e$line)
  }
  miss <- sql_missing_msg(e, hit)
  if (!is.null(miss)) {
    abort_syntax(miss, e$line)
  }
  if (length(hit) == 1) {
    return(list(col = sc$cols[[hit]]))
  }
  if (isTRUE(sc$allow_alias) && is.null(e$table)) {
    it <- Find(function(i) !isTRUE(i$star) && identical(i$alias, e$name), sc$items)
    if (!is.null(it)) {
      return(list(item = it))
    }
  }
  o <- sc$outer
  path <- list(sc)
  while (!is.null(o)) {
    hit <- sql_col_match(o$cols, e$name, e$table, o$names)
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
      for (p in path) {
        p$used_outer <- TRUE
      }
      o$outer_hits <- (o$outer_hits %||% 0L) + 1L
      return(list(col = o$cols[[hit]], outer = TRUE))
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

# The value of column `c` for the expression writer.
sqt_col_val <- function(c) {
  if (identical(c$type, "char")) {
    len <- c$len
    known <- is.numeric(len) && length(len) == 1L && !is.na(len) && !isTRUE(c$wide)
    x <- sql_duck_ref_chr(
      c$v,
      raw = if (known) sprintf("rpad(%s, %d, ' ')", c$v, as.integer(len)),
      pad_len = if (known) as.integer(len),
      has_blank = TRUE,
      wide = isTRUE(c$wide)
    )
    x$len <- len
    return(x)
  }
  sql_duck_ref_num(c$v, c$m)
}

# A writing context for the expressions of scope `sc`.
sqt_cx <- function(eng, sc, line) {
  cx <- new.env(parent = emptyenv())
  cx$sc <- sc
  cx$rcol <- NULL
  cx$rcol_ok <- FALSE
  cx$rcol_list <- list()
  cx$items <- sc$items
  cx$calc <- character()
  cx$params <- list()
  cx$pidx <- new.env(parent = emptyenv())
  cx$proj <- FALSE
  cx$single_table <- FALSE
  cx$yearcutoff <- eng$s$options$yearcutoff %||% 1940L
  cx$dropped <- FALSE
  cx$depth <- 0L
  cx$line <- line
  cx$ref <- function(e) {
    r <- sqt_resolve(e, sc)
    if (!is.null(r$item)) {
      return(sql_duck_x(r$item$expr, cx))
    }
    sqt_col_val(r$col)
  }
  cx$agg_ref <- if (!is.null(sc$aggs)) {
    function(e) {
      c <- sc$aggs[[sql_key(e)]]
      if (is.null(c)) {
        sql_duck_uncov()
      }
      sqt_col_val(c)
    }
  }
  # (a truncated comparison of two columns of different tables is join
  # criteria: the columns count without their trailing blanks)
  cx$trunc_mode <- function(e) {
    col_of <- function(x) {
      if (identical(x$node, "col")) sqt_resolve(x, sc)$col
    }
    lc <- col_of(e$lhs)
    rc <- col_of(e$rhs)
    join <- !is.null(lc) &&
      !is.null(rc) &&
      length(lc$quals) > 0L &&
      length(rc$quals) > 0L &&
      length(intersect(lc$quals, rc$quals)) == 0L
    if (join) "trim" else "pad"
  }
  cx$trunc_blank <- function(x) {
    c <- sqt_resolve(x, sc)$col
    rs <- if (!is.null(c) && is.environment(sc$col_rel)) sc$col_rel[[c$id]]
    if (is.null(rs)) {
      return(FALSE)
    }
    s <- sqt_state(eng)
    s$checks[[length(s$checks) + 1L]] <- list(
      from = rs,
      bad = sprintf("(rtrim(coalesce(%s, ''), ' ') = '')", c$v),
      line = line,
      msg = "a truncated comparison (EQT, GTT ...) in PROC SQL join criteria with a blank value"
    )
    TRUE
  }
  cx$hook <- function(e, cx) sqt_hook(e, cx, eng, sc)
  cx$call_hook <- function(e, cx) sqt_call_hook(e, cx, eng, sc)
  cx
}

# What an expression the writer does not cover is (the fail-loud message).
sqt_what <- function(e) {
  bad <- NULL
  sql_walk(e, function(x) {
    if (is.null(bad) && identical(x$node, "call")) {
      bad <<- paste0(toupper(x$name), "()")
    }
    TRUE
  })
  bad %||% (e$node %||% "expression")
}

# Write expression `e` of scope `sc`: the writer's value (sql_duck_x()),
# its constants written as literals.  `from`: the relation whose rows it is
# evaluated on (its `bad` rows are checked there); NULL inside a subquery,
# where a value with `bad` rows fails loud.
# AND / OR chains of an expression as balanced trees (the writer recurses
# once per level; a chain of n conditions is then log2(n) levels deep).  Both
# operands of AND and OR are always evaluated, so the grouping changes no
# value.
sqt_balance <- function(e) {
  if (!is.list(e) || is.null(e$node) || e$node %in% c("subq", "exists", "in_subq", "quant")) {
    return(e)
  }
  if (identical(e$node, "binary") && e$op %in% c("and", "or")) {
    op <- e$op
    ops <- list()
    x <- e
    while (identical(x$node, "binary") && identical(x$op, op)) {
      ops[[length(ops) + 1L]] <- x$rhs
      x <- x$lhs
    }
    ops[[length(ops) + 1L]] <- x
    ops <- lapply(rev(ops), sqt_balance)
    while (length(ops) > 1L) {
      k <- seq(1L, length(ops) - 1L, by = 2L)
      nxt <- lapply(k, function(i) {
        list(node = "binary", op = op, lhs = ops[[i]], rhs = ops[[i + 1L]], line = e$line)
      })
      if (length(ops) %% 2L == 1L) {
        nxt[[length(nxt) + 1L]] <- ops[[length(ops)]]
      }
      ops <- nxt
    }
    return(ops[[1]])
  }
  for (k in names(e)) {
    if (is.list(e[[k]]) && !k %in% c("query")) {
      e[[k]] <- if (is.null(e[[k]]$node)) lapply(e[[k]], sqt_balance) else sqt_balance(e[[k]])
    }
  }
  e
}

sqt_x <- function(
  eng,
  e,
  sc,
  line,
  from = NULL,
  hoist = FALSE,
  defer = FALSE,
  acc = NULL,
  notes = NULL
) {
  e <- sqt_balance(e)
  cx <- sqt_cx(eng, sc, line)
  # (`notes`: an environment that collects the calls whose missing value
  # writes a NOTE, with the condition of those rows: sqt_note_sites())
  n0 <- if (!is.null(notes)) sqt_note_sites(notes, cx)
  # (not in a correlated subquery: a bound value there may read the
  # enclosing row, and its checks run over the enclosing rows)
  if (hoist && !is.null(from) && !isTRUE(sqt_in_subquery(sc))) {
    cx$hoists <- list()
    cx$hoist <- function(r) sqt_hoist(eng, r, cx)
    # (`acc`: an environment that collects the bound values of several
    # expressions over the same rows, layered once by the caller)
    cx$acc <- acc
  }
  cx$from <- from
  cx$mono_ok <- isTRUE(sc$mono_ok)
  cx$mono_col <- sc$mono_col
  r <- tryCatch(sql_duck_x(e, cx), sql_duck_uncovered = function(c) NULL)
  if (is.null(r)) {
    abort_unsupported(
      paste0("this PROC SQL expression in DuckDB (", sqt_what(e), ")"),
      e$line %||% line
    )
  }
  if (!is.null(notes) && length(notes$sites) > n0) {
    k <- seq.int(n0 + 1L, length(notes$sites))
    notes$sites[k] <- lapply(notes$sites[k], function(x) {
      x$mc <- sqt_inline(x$mc, cx$params)
      x
    })
  }
  sqt_finish_x(eng, r, cx, from, line, defer)
}

# The calls of an expression whose missing value writes "Invalid (or missing)
# arguments to the F function ..." (SUM, MEAN, MIN, MAX of several
# arguments, sql_duck_call()): collected in `notes$sites` once per call, in
# the order they are written.  Returns the number collected so far.
sqt_note_sites <- function(notes, cx) {
  cx$note_site <- function(e, mc) {
    key <- if (!is.null(e$line) && !is.null(e$col)) paste(e$line, e$col)
    # (call sites seen once: a hashed environment, no growing vector)
    if (!is.null(key)) {
      if (is.null(notes$seen)) {
        notes$seen <- new.env(hash = TRUE, parent = emptyenv())
      }
      if (exists(key, envir = notes$seen, inherits = FALSE)) {
        return(invisible())
      }
      assign(key, TRUE, envir = notes$seen)
    }
    env_append(notes, "sites", list(fn = toupper(e$name), mc = mc))
  }
  length(notes$sites)
}

# Is scope `sc` that of a subquery (it has an enclosing query)?
sqt_in_subquery <- function(sc) is.environment(sc) && !is.null(sc$outer)

# Bind a long written value `r` once, as a column of a layer over the rows
# the expression is evaluated on (sqt_layers()): the text of an expression
# stays linear in its size however its parts are repeated by its operators.
sqt_hoist_min <- 300L

sqt_hoist <- function(eng, r, cx) {
  if (!r$t %in% c("num", "chr", "bool")) {
    return(r)
  }
  parts <- r[intersect(names(r), c("v", "mc", "m", "s", "b", "bad", "raw"))]
  if (sum(nchar(unlist(parts), keepNA = FALSE)) < sqt_hoist_min) {
    return(r)
  }
  nm <- sqt_nm(eng, "h")
  defs <- character()
  bad <- NULL
  if (!is.null(r$bad)) {
    defs <- c(defs, sprintf("coalesce(%s, FALSE) AS %sb", r$bad, nm))
    bad <- paste0(nm, "b")
  }
  out <- if (r$t == "num") {
    n <- sqt_num_cols(r)
    defs <- c(defs, paste0(n$v, " AS ", nm))
    if (!is.null(n$m)) {
      defs <- c(defs, paste0(n$m, " AS ", nm, "m"))
    }
    x <- sql_duck_ref_num(nm, if (!is.null(n$m)) paste0(nm, "m"), bd = r$bd)
    x
  } else if (r$t == "chr") {
    defs <- c(defs, paste0(r$s, " AS ", nm))
    if (!is.null(r$raw)) {
      defs <- c(defs, paste0(r$raw, " AS ", nm, "raw"))
    }
    x <- sql_duck_ref_chr(nm, raw = if (!is.null(r$raw)) paste0(nm, "raw"), wide = isTRUE(r$wide))
    x$len <- r$len
    x
  } else {
    defs <- c(defs, paste0(r$b, " AS ", nm))
    list(t = "bool", b = nm, bad = NULL)
  }
  out$bad <- bad
  env_append(cx, "hoists", list(defs = defs, nm = nm))
  out
}

# The relation `from` with the layers of the values a written expression
# bound (sqt_hoist()), its constants as literals.
sqt_layers <- function(from, cx) {
  from$sql <- sqt_layer_sql(from$sql, sqt_inline_hoists(cx))
  cx$hoists <- list()
  from
}

# The bound values of `cx` with their constants written as literals.
sqt_inline_hoists <- function(cx) {
  lapply(cx$hoists, function(h) {
    h$defs <- sqt_inline(h$defs, cx$params)
    h
  })
}

# `sql` with the columns of the bound values `hs` (list(defs, nm), in the
# order they were bound): a value that reads no other bound value is in
# the first layer, any other one layer above the deepest value it reads,
# so the layers are as few as the nesting of the values, not one per value.
sqt_layer_sql <- function(sql, hs) {
  if (!length(hs)) {
    return(sql)
  }
  lev <- new.env(parent = emptyenv())
  level <- integer(length(hs))
  for (k in seq_along(hs)) {
    words <- unique(unlist(regmatches(
      hs[[k]]$defs,
      gregexpr("\\bh[0-9]+", hs[[k]]$defs, perl = TRUE)
    )))
    used <- unlist(mget(words, envir = lev, ifnotfound = list(0L)), use.names = FALSE)
    level[k] <- 1L + max(c(0L, used))
    assign(hs[[k]]$nm, level[k], envir = lev)
  }
  defs <- lapply(hs, `[[`, "defs")
  for (l in seq_len(max(level))) {
    sql <- sprintf(
      "SELECT *, %s FROM (%s) _h",
      paste(unlist(defs[level == l]), collapse = ", "),
      sql
    )
  }
  sql
}

sqt_finish_x <- function(eng, r, cx, from, line, defer = FALSE) {
  if (length(cx$hoists) && !is.null(cx$acc)) {
    # (the caller layers them once, with the values of its other expressions)
    for (h in sqt_inline_hoists(cx)) {
      env_append(cx$acc, "hoists", h)
    }
    cx$hoists <- list()
  } else if (length(cx$hoists)) {
    from <- sqt_layers(from, cx)
    r$from <- from
  }
  for (k in intersect(names(r), c("v", "mc", "m", "s", "b", "bad", "raw"))) {
    if (is.character(r[[k]])) {
      r[[k]] <- sqt_inline(r[[k]], cx$params)
    }
  }
  if (!is.null(r$bad) && !defer) {
    if (is.null(from)) {
      abort_unsupported(
        "a PROC SQL expression that may write a message on a row, in a subquery or a join condition",
        line
      )
    }
    s <- sqt_state(eng)
    s$checks[[length(s$checks) + 1L]] <- list(
      from = sqt_check_from(r$bad, from, cx$sc, line),
      bad = r$bad,
      line = line
    )
    r$bad <- NULL
  }
  r
}

# The rows the check `bad` of an expression runs over: those of `from`;
# in a correlated subquery, when the check reads only columns of the
# enclosing query, the rows of that query (every one of them, a superset of
# the rows the subquery runs for); a check that reads both fails loud.
sqt_check_from <- function(bad, from, sc, line) {
  o <- if (is.environment(sc)) sc$outer
  if (is.null(o)) {
    return(from$sql)
  }
  words <- unique(unlist(regmatches(bad, gregexpr("[A-Za-z_][A-Za-z0-9_]*", bad))))
  col_names <- function(cols) {
    unlist(lapply(cols, function(c) c(c$v, c$m, paste0(c$v, "m"))))
  }
  outer_v <- character()
  lv <- o
  levels <- 0L
  while (!is.null(lv)) {
    hit <- intersect(words, col_names(lv$cols))
    if (length(hit)) {
      levels <- levels + 1L
      outer_v <- c(outer_v, hit)
      top <- lv
    }
    lv <- lv$outer
  }
  if (!length(outer_v)) {
    return(sqt_corr_rows(from$sql, sc, line))
  }
  inner <- intersect(words, col_names(from$cols))
  if (length(inner) || levels > 1L || is.null(top$from_sql)) {
    abort_unsupported(
      "a PROC SQL expression that may write a message on a row, over columns of a subquery and of its enclosing query",
      line
    )
  }
  top$from_sql
}

# The rows a check over relation `sql` of a subquery runs over: `sql`
# itself, or, when `sql` reads columns of enclosing queries (a correlated
# WHERE clause), `sql` for each row of those queries (LATERAL joins from the
# outermost level read): the enclosing columns are visible there.  Those
# enclosing rows are all the rows of their FROM clauses, a superset of the
# rows the subquery runs for.
sqt_corr_rows <- function(sql, sc, line) {
  if (!sqt_in_subquery(sc)) {
    return(sql)
  }
  words <- unique(regmatches(sql, gregexpr("[A-Za-z_][A-Za-z0-9_]*", sql))[[1]])
  col_names <- function(cols) {
    unlist(lapply(cols, function(c) c(c$v, c$m, paste0(c$v, "m"))))
  }
  chain <- list()
  deepest <- 0L
  lv <- sc$outer
  while (!is.null(lv)) {
    chain[[length(chain) + 1L]] <- lv
    if (length(intersect(words, col_names(lv$cols)))) {
      deepest <- length(chain)
    }
    lv <- lv$outer
  }
  if (deepest == 0L) {
    return(sql)
  }
  chain <- chain[seq_len(deepest)]
  if (any(vapply(chain, function(l) is.null(l$from_sql), NA))) {
    abort_unsupported(
      "a PROC SQL expression that may write a message on a row, in a correlated subquery of a grouped or HAVING query",
      line
    )
  }
  froms <- rev(vapply(chain, function(l) l$from_sql, ""))
  parts <- c(
    sprintf("(%s) _o1", froms[1]),
    if (length(froms) > 1L) sprintf("LATERAL (%s) _o%d", froms[-1], seq_along(froms)[-1]),
    sprintf("LATERAL (%s) _oj", sql)
  )
  paste0("SELECT * FROM ", paste(parts, collapse = ", "))
}

# The NOTE sites `sites` of the SELECT list over the rows `from_sql`: each
# writes its NOTE once when the call returns a missing value on one of the
# rows (sqt_run_checks()).  In a subquery, where those rows are not known,
# such a row fails loud.
sqt_add_notes <- function(eng, sites, from_sql, sc, line) {
  if (!length(sites)) {
    return(invisible())
  }
  st <- sqt_state(eng)
  if (sqt_in_subquery(sc)) {
    st$checks[[length(st$checks) + 1L]] <- list(
      from = sqt_corr_rows(from_sql, sc, line),
      bad = paste0("(", paste(vapply(sites, `[[`, "", "mc"), collapse = " OR "), ")"),
      line = line,
      msg = "the NOTE of a SUM, MEAN, MIN or MAX of several missing arguments in a PROC SQL subquery"
    )
    return(invisible())
  }
  for (x in sites) {
    st$notes[[length(st$notes) + 1L]] <- list(from = from_sql, bad = x$mc, fn = x$fn)
  }
  invisible()
}

# Run the checks of `bad` rows of the statement and count the rows of its
# NOTE sites (one query): fail loud when a row has a check, else write the
# NOTE of each site that has a row, in order.
sqt_run_checks <- function(eng, line) {
  s <- sqt_state(eng)
  ch <- s$checks
  nt <- s$notes
  if (!length(ch) && !length(nt)) {
    return(invisible())
  }
  s$checks <- list()
  s$notes <- list()
  # (the checks and NOTE sites of one relation in one scan)
  froms <- vapply(ch, `[[`, "", "from")
  nfroms <- vapply(nt, `[[`, "", "from")
  uf <- unique(c(froms, nfroms))
  parts <- character(length(uf))
  for (k in seq_along(uf)) {
    b <- vapply(ch[froms == uf[k]], function(x) sprintf("coalesce(%s, FALSE)", x$bad), "")
    cols <- if (length(b)) {
      sprintf("coalesce(bool_or(%s), FALSE) AS b%d", paste(b, collapse = " OR "), k)
    }
    for (j in which(nfroms == uf[k])) {
      cols <- c(cols, sprintf("coalesce(bool_or(%s), FALSE) AS n%d", nt[[j]]$bad, j))
    }
    parts[k] <- sprintf(
      "(SELECT %s FROM (%s) _k) _k%d",
      paste(cols, collapse = ", "),
      uf[k],
      k
    )
  }
  res <- sqt_get(eng, paste0("SELECT * FROM ", paste(parts, collapse = ", ")), line)
  hit <- which(vapply(
    seq_along(uf),
    function(k) isTRUE(res[[paste0("b", k)]][1]),
    logical(1)
  ))
  if (length(hit)) {
    k <- which(froms == uf[hit[1]])[1]
    sqt_abort_bad(ch[[k]]$line, ch[[k]]$msg)
  }
  for (j in seq_along(nt)) {
    if (isTRUE(res[[paste0("n", j)]][1])) {
      sql_event_msg(eng, "sql.invalid_missing_args", fn = nt[[j]]$fn)
    }
  }
  invisible()
}

# A number written as two columns: the value (NULL when missing) and the
# rank of a missing value (NULL for a number; none when never missing).
sqt_num_cols <- function(x) {
  x <- sql_duck_num(x)
  if (is.null(x$mc)) {
    return(list(v = sprintf("CAST(%s AS DOUBLE)", x$v), m = NULL))
  }
  list(
    v = sprintf("(CASE WHEN %s THEN NULL ELSE CAST(%s AS DOUBLE) END)", x$mc, x$v),
    m = sprintf("(CASE WHEN %s THEN %s END)", x$mc, x$m)
  )
}

# The key encoding of a value (ORDER BY, GROUP BY, DISTINCT): character
# values by their bytes, numbers by (rank of a missing value, value) with
# missing values first, ._ < . < .A ... < .Z, -0 = 0.
sqt_key_enc <- function(x) {
  if (x$t == "chr") {
    return(x$s)
  }
  n <- sqt_num_cols(x)
  if (is.null(n$m)) {
    return(c("100", sprintf("(%s + 0.0)", n$v)))
  }
  c(sprintf("coalesce(%s, 100)", n$m), sprintf("coalesce(%s + 0.0, 0.0)", n$v))
}

# The key encoding of column `c`.
sqt_col_enc <- function(c) sqt_key_enc(sqt_col_val(c))

# Filter relation `rel` by condition `e` (scope `sc`).
sqt_filter <- function(eng, rel, e, sc, line) {
  sqt_type(e, sc)
  x <- sqt_x(eng, e, sc, line, from = rel, hoist = TRUE)
  if (!is.null(x$from)) {
    rel$sql <- x$from$sql
  }
  b <- sql_duck_bool(x)
  if (is.null(b)) {
    abort_unsupported("a PROC SQL condition of this type", line)
  }
  rel$sql <- paste0("SELECT * FROM (", rel$sql, ") _w WHERE ", b)
  rel$n <- NA_real_
  rel
}

# Subqueries in expressions -------------------------------------------------------

# The nodes the expression writer leaves to the transpiler: subqueries
# (scalar, IN, EXISTS, ANY/ALL).  Their order of rows does not matter.
sqt_hook <- function(e, cx, eng, sc) {
  sub_rel <- function() {
    sq <- e$query
    if (identical(sq$node, "select")) {
      sq$order <- list()
    }
    sqt_query(sq, eng, sc, in_expr = TRUE)
  }
  one_col <- function(rel) {
    if (length(rel$cols) != 1L) {
      abort_syntax("A subquery used as an expression must return a single column.", e$line)
    }
    rel$cols[[1]]
  }
  switch(
    e$node,
    chain = {
      # a < b < c: (a < b) AND (b < c)
      parts <- lapply(seq_along(e$ops), function(i) {
        op <- e$ops[[i]]
        list(
          node = "compare",
          op = sub(":$", "", op),
          colon = endsWith(op, ":"),
          lhs = e$args[[i]],
          rhs = e$args[[i + 1L]],
          line = e$line
        )
      })
      x <- parts[[1]]
      for (p in parts[-1]) {
        x <- list(node = "binary", op = "and", lhs = x, rhs = p, line = e$line)
      }
      sql_duck_x(x, cx)
    },
    subq = {
      hits <- sqt_outer_hits(sc)
      rel <- sub_rel()
      c <- one_col(rel)
      if (sqt_outer_hits(sc) == hits) {
        # (uncorrelated: evaluated once, sqt_subq_once())
        return(sqt_subq_once(eng, rel, c, e$line))
      }
      if (c$type == "char") {
        x <- list(
          t = "chr",
          s = sprintf("coalesce((SELECT %s FROM (%s) _sq), '')", c$v, rel$sql),
          wide = isTRUE(c$wide),
          bad = NULL
        )
        x$len <- c$len
        return(x)
      }
      vq <- sprintf("(SELECT %s FROM (%s) _sq)", c$v, rel$sql)
      mq <- if (!is.null(c$m)) sprintf("(SELECT %s FROM (%s) _sq)", c$m, rel$sql)
      sqt_sub_num(vq, mq)
    },
    exists = {
      rel <- sub_rel()
      b <- sprintf("EXISTS (%s)", rel$sql)
      list(t = "bool", b = if (isTRUE(e$negate)) sprintf("(NOT %s)", b) else b, bad = NULL)
    },
    in_subq = ,
    quant = {
      a <- sql_duck_x(e$lhs, cx)
      rel <- sub_rel()
      c <- one_col(rel)
      if ((a$t == "chr") != (c$type == "char")) {
        abort_syntax("The comparison has components that are of different data types.", e$line)
      }
      v <- sqt_col_val(c)
      if (e$node == "in_subq") {
        b <- sprintf("EXISTS (SELECT 1 FROM (%s) _si WHERE %s)", rel$sql, sql_duck_cmp(a, v, "="))
        neg <- isTRUE(e$negate)
      } else if (a$t == "num" && e$op %in% c("<", "<=", ">", ">=")) {
        # (an order comparison with every value or any value: with the
        # lowest or the highest value of the set in the order of SAS
        # values, missing values lowest; one scan of the set, no join)
        low <- (e$quant == "all") == (e$op %in% c("<", "<="))
        # (constant parts of the key dropped: a number in ORDER BY is a
        # position)
        enc <- sqt_col_enc(c)
        enc <- enc[!grepl("^[0-9]+$", enc)]
        enc <- paste0(enc, if (low) "" else " DESC", collapse = ", ")
        pick <- function(col) {
          sprintf("(SELECT %s FROM (%s) _sx ORDER BY %s LIMIT 1)", col, rel$sql, enc)
        }
        ext <- sqt_sub_num(pick(c$v), if (!is.null(c$m)) pick(c$m))
        cmp <- sprintf("coalesce(%s, FALSE)", sql_duck_cmp(a, ext, e$op))
        empty <- sprintf("(NOT EXISTS (SELECT 1 FROM (%s) _se))", rel$sql)
        b <- if (e$quant == "all") {
          sprintf("(%s OR %s)", empty, cmp)
        } else {
          sprintf("((NOT %s) AND %s)", empty, cmp)
        }
        neg <- FALSE
      } else {
        cmp <- sql_duck_cmp(a, v, e$op)
        if (e$quant == "all") {
          b <- sprintf("EXISTS (SELECT 1 FROM (%s) _si WHERE NOT %s)", rel$sql, cmp)
          neg <- TRUE
        } else {
          b <- sprintf("EXISTS (SELECT 1 FROM (%s) _si WHERE %s)", rel$sql, cmp)
          neg <- FALSE
        }
      }
      list(t = "bool", b = if (neg) sprintf("(NOT %s)", b) else b, bad = a$bad)
    },
    sql_duck_uncov()
  )
}

# How many column references of subqueries resolved to scope `sc` or a scope
# enclosing it: unchanged over the writing of a subquery when the subquery
# is not correlated.
sqt_outer_hits <- function(sc) {
  n <- 0L
  while (is.environment(sc)) {
    n <- n + (sc$outer_hits %||% 0L)
    sc <- sc$outer
  }
  n
}

# An uncorrelated scalar subquery (relation `rel`, column `c`), evaluated
# once before the statement: its row (NULL when it has none) is held in a
# DuckDB variable that the statement reads as a constant.  Written inline, a
# subquery is planned as a join (and repeated in the missing-value test and
# the value): the planner's join ordering grows with the square of their
# number.  A subquery of more than one row fails when the variable is set,
# as it does inline whatever the rows of the enclosing query.
sqt_subq_once <- function(eng, rel, c, line) {
  var <- sqt_nm(eng, "sqt_v")
  fields <- if (c$type == "char") {
    sprintf("'s': %s", c$v)
  } else {
    paste0(sprintf("'v': %s", c$v), if (!is.null(c$m)) sprintf(", 'm': %s", c$m))
  }
  sqt_exec(
    eng,
    sprintf("SET VARIABLE %s = (SELECT {%s} FROM (%s) _sq)", var, fields, rel$sql),
    line
  )
  sql_env_append_vec(sqt_state(eng), "vars", var)
  g <- sprintf("getvariable('%s')", var)
  if (c$type == "char") {
    x <- list(
      t = "chr",
      s = sprintf("coalesce(%s.s, '')", g),
      wide = isTRUE(c$wide),
      bad = NULL
    )
    x$len <- c$len
    return(x)
  }
  sqt_sub_num(sprintf("(%s.v)", g), if (!is.null(c$m)) sprintf("(%s.m)", g))
}

# The number a scalar subquery reads: value `vq` and rank of a missing value
# `mq` (NULL: the column has no special missing values); missing when the
# subquery has no row, or when the rank says so (a special missing value
# may be held as NaN, not NULL).
sqt_sub_num <- function(vq, mq = NULL) {
  list(
    t = "num",
    v = sprintf("coalesce(%s, 0.0)", vq),
    mc = if (is.null(mq)) {
      sprintf("(%s IS NULL)", vq)
    } else {
      sprintf("(%s IS NULL OR %s IS NOT NULL)", vq, mq)
    },
    m = if (is.null(mq)) "1" else sprintf("coalesce(%s, 1)", mq),
    bad = NULL,
    bd = sql_duck_bd_any
  )
}

# Calls the transpiler writes itself: MONOTONIC() in the SELECT list of a
# query of one table (the row number in the order the rows are read), and
# PUT/INPUT, whose formats and informats the function layer applies in R
# (sqt_r_call()).
sqt_call_hook <- function(e, cx, eng, sc) {
  if (identical(e$name, "monotonic")) {
    if (!is.null(cx$mono_col) && !length(e$args)) {
      return(list(
        t = "num",
        v = sprintf("(%s)::DOUBLE", cx$mono_col),
        mc = NULL,
        m = NULL,
        bad = NULL,
        bd = sql_duck_bd_any
      ))
    }
    if (!isTRUE(cx$mono_ok) || length(e$args)) {
      abort_unsupported(
        "MONOTONIC() in PROC SQL outside the SELECT list of a query of one table",
        e$line %||% cx$line
      )
    }
    return(list(
      t = "num",
      v = "(row_number() OVER (ORDER BY _r))::DOUBLE",
      mc = NULL,
      m = NULL,
      bad = NULL,
      bd = sql_duck_bd_any
    ))
  }
  folded <- sqt_fold_call(e, cx, eng)
  if (!is.null(folded)) {
    return(folded)
  }
  if (e$name %in% c("put", "input", "putn", "putc", "inputn", "inputc")) {
    return(sqt_r_call(e, cx, eng, sc))
  }
  # (the CAT functions of numbers: the numbers written as BEST12. by the
  # function layer)
  if (e$name %in% c("cat", "cats", "catt", "catx") && !is.null(cx$from)) {
    num <- vapply(
      e$args,
      function(a) {
        x <- tryCatch(sql_duck_x(a, cx), sql_duck_uncovered = function(c) NULL)
        !is.null(x) && x$t == "num"
      },
      NA
    )
    if (any(num)) {
      return(sqt_r_call(e, cx, eng, sc))
    }
  }
  NULL
}

# A call whose arguments are all constants (not a random-number function):
# evaluated once by the function layer and written as a constant.  NULL
# when the value is not a single value DuckDB holds as it is.
sqt_fold_call <- function(e, cx, eng) {
  if (
    !length(e$args) ||
      grepl("^ran|^rand$|^normal$|^uniform$", e$name) ||
      !all(vapply(e$args, function(a) is.list(a) && isTRUE(a$node %in% c("num", "str")), NA))
  ) {
    return(NULL)
  }
  # (sql_eval() writes the function's data-error NOTE once, as PROC SQL
  # does, or fails loud; a second call with a NOTE in the same expression
  # fails loud as in sql_function_notes())
  ctx <- sql_ctx(eng, sql_empty_rel(1L))
  acc <- new.env(parent = emptyenv())
  acc$notes <- character()
  acc$math <- 0
  dry <- tryCatch(
    sql_eval_lowered(sql_lower(e, ctx), ctx, acc = acc),
    sasonr_unsupported = function(c) NULL,
    warning = function(c) NULL
  )
  if (is.null(dry)) {
    return(NULL)
  }
  if (length(acc$notes) || acc$math > 0) {
    if (isTRUE(cx$fold_noted)) {
      abort_unsupported(
        "two function data-error NOTEs in one PROC SQL expression",
        e$line %||% cx$line
      )
    }
    cx$fold_noted <- TRUE
  }
  v <- tryCatch(
    sql_eval(e, ctx),
    sasonr_unsupported = function(c) NULL,
    warning = function(c) NULL
  )
  if (length(v) != 1L) {
    return(NULL)
  }
  if (is.double(v) && is.na(v)) {
    code <- sas_miss_code(v)
    if (length(code) != 1L || is.na(code)) {
      return(NULL)
    }
    return(list(
      t = "num",
      v = "0.0",
      mc = "TRUE",
      m = as.character(code),
      bad = NULL,
      bd = c(hi = 0, lo = Inf, z = 0)
    ))
  }
  if (is.na(v)) {
    return(NULL)
  }
  if (is.character(v)) {
    if (!sql_duck_chr_ok(v, wide = FALSE)) {
      return(NULL)
    }
    r <- sql_duck_x(list(node = "str", value = v, line = e$line), cx)
    r$len <- max(1L, chr_bytes(v))
    return(r)
  }
  if (!is.double(v) || !is.finite(v) || (v != 0 && abs(v) < .Machine$double.xmin)) {
    return(NULL)
  }
  sql_duck_x(list(node = "num", kind = "num", value = v, line = e$line), cx)
}

# A call evaluated by the function layer in R (PUT, INPUT): the values of
# its arguments over the rows the expression is evaluated on (`cx$from`) are
# read in one query, the call is evaluated once over all of them
# (vectorised), and its values are registered by row and read back by the
# row's `_r`.
sqt_r_call <- function(e, cx, eng, sc) {
  from <- cx$from
  if (is.null(from)) {
    abort_unsupported(
      paste0(toupper(e$name), "() in PROC SQL in a subquery or a join condition"),
      e$line %||% cx$line
    )
  }
  args <- e$args
  sel <- character()
  rcols <- list()
  new_args <- args
  for (k in seq_along(args)) {
    a <- args[[k]]
    if (!is.list(a) || is.null(a$node) || a$node %in% c("num", "str", "missing", "omitted")) {
      next
    }
    x <- tryCatch(sql_duck_x(a, cx), sql_duck_uncovered = function(c) NULL)
    if (is.null(x)) {
      next
    }
    nm <- paste0("a", k)
    if (x$t == "chr") {
      sel <- c(sel, paste0(sqt_inline(x$s, cx$params), " AS ", nm))
      rcols[[nm]] <- list(type = "char")
    } else {
      n <- sqt_num_cols(x)
      sel <- c(sel, paste0(sqt_inline(n$v, cx$params), " AS ", nm))
      if (!is.null(n$m)) {
        sel <- c(sel, paste0(sqt_inline(n$m, cx$params), " AS ", nm, "m"))
      }
      rcols[[nm]] <- list(type = "num", m = !is.null(n$m))
    }
    new_args[[k]] <- list(
      node = "col",
      table = NULL,
      name = nm,
      text = nm,
      line = a$line,
      id = paste0(".sqt_", nm)
    )
  }
  res <- sqt_get(
    eng,
    sprintf(
      "SELECT _r%s FROM (%s) _rc ORDER BY _r",
      if (length(sel)) paste0(", ", paste(sel, collapse = ", ")) else "",
      from$sql
    ),
    cx$line
  )
  n <- nrow(res)
  cols <- list()
  data <- list()
  for (nm in names(rcols)) {
    id <- paste0(".sqt_", nm)
    if (rcols[[nm]]$type == "char") {
      v <- res[[nm]]
      v[is.na(v)] <- ""
      len <- max(1L, chr_bytes_set(v))
      data[[id]] <- sas_as_char(v, len)
      cols[[length(cols) + 1L]] <- list(
        id = id,
        name = nm,
        disp = nm,
        quals = character(),
        type = "char",
        len = len
      )
    } else {
      v <- as.double(res[[nm]])
      if (isTRUE(rcols[[nm]]$m)) {
        m <- res[[paste0(nm, "m")]]
        at <- which(!is.na(m))
        v[at] <- NA_real_
        sp <- at[m[at] != 1L]
        if (length(sp)) {
          v[sp] <- sas_missing_vec(c("_", "", LETTERS)[m[sp] + 1L])
        }
      }
      data[[id]] <- v
      cols[[length(cols) + 1L]] <- list(
        id = id,
        name = nm,
        disp = nm,
        quals = character(),
        type = "num",
        len = 8L
      )
    }
  }
  rel <- list(cols = cols, data = sql_tibble(data, n))
  ctx <- sql_ctx(eng, rel)
  e2 <- e
  e2$args <- new_args
  v <- sql_eval(e2, ctx)
  if (length(v) != n) {
    v <- rep_len(v, n)
  }
  r <- as.double(res[["_r"]])
  if (is.character(v)) {
    v <- chr_rtrim(v)
    if (!all(sql_duck_chr_ok(v, wide = TRUE))) {
      abort_unsupported(
        paste0(toupper(e$name), "() values DuckDB does not hold as they are"),
        cx$line
      )
    }
    f <- sqt_register(eng, data.frame(r = r, v = v))
    x <- list(
      t = "chr",
      s = sprintf("coalesce((SELECT _pf.v FROM %s _pf WHERE _pf.r = _r), '')", f),
      wide = !all(sql_duck_chr_ok(v)),
      bad = NULL
    )
    x$len <- sql_expr_type(e2, ctx)$len
    return(x)
  }
  code <- sas_miss_code(v)
  f <- sqt_register(eng, data.frame(r = r, v = ifelse(is.na(v), 0, v), m = code))
  list(
    t = "num",
    v = sprintf("(SELECT _pf.v FROM %s _pf WHERE _pf.r = _r)", f),
    mc = sprintf("((SELECT _pf.m FROM %s _pf WHERE _pf.r = _r) IS NOT NULL)", f),
    m = sprintf("(SELECT _pf.m FROM %s _pf WHERE _pf.r = _r)", f),
    bad = NULL,
    bd = sql_duck_bd_any
  )
}

# FROM and joins ------------------------------------------------------------------

# The relation of the FROM clause of `q` (its column references bound, the
# PROC SQL ERRORs of the references raised) and the WHERE condition bound.
sqt_from <- function(q, eng, outer, line) {
  from <- q$from
  if (length(from) == 0L) {
    return(list(
      rel = list(sql = "SELECT 1 AS _r", cols = list(), n = 1),
      where = q$where
    ))
  }
  # (the tables of each FROM item, and the ON conditions of its joins)
  leaf <- function(src) {
    if (identical(src$kind, "join")) {
      return(list(join = src, lhs = leaf(src$lhs), rhs = leaf(src$rhs)))
    }
    list(rel = sqt_source(src, eng, outer, line))
  }
  trees <- lapply(from, leaf)
  tcols <- function(t) if (is.null(t$join)) t$rel$cols else c(tcols(t$lhs), tcols(t$rhs))
  errs <- sql_new_errs()
  bind_tree <- function(t) {
    if (is.null(t$join)) {
      return(t)
    }
    t$lhs <- bind_tree(t$lhs)
    t$rhs <- bind_tree(t$rhs)
    t$on <- sql_bind_cols(t$join$on, sql_named_cols(tcols(t)), errs, "on")
    t
  }
  trees <- lapply(trees, bind_tree)
  cols <- sql_named_cols(vctrs::list_unchop(
    lapply(trees, tcols),
    ptype = list(),
    name_spec = rlang::zap()
  ))
  sql_check_refs(q, cols, errs)
  where <- sql_bind_cols(q$where, cols, errs, "where")
  clause <- vapply(errs$msgs, `[[`, "", "clause")
  rank <- match(clause, c("on", "select", "where", "group by", "having", "order by"))
  errs$msgs <- errs$msgs[order(rank, seq_along(clause))]
  sql_raise_errs(errs, q, sqt_rctx(outer))
  refs <- sql_join_query_refs(q, cols, where)
  need <- sqt_need_ids(refs, trees)
  if (length(trees) == 1L && is.null(trees[[1]]$join)) {
    return(list(rel = trees[[1]]$rel, where = where))
  }
  # (the WHERE conjuncts of one table of a join, written over that table
  # alone: sqt_push_conds())
  if (length(trees) <= 2L) {
    trees <- sqt_push_conds(eng, trees, where, outer, line)
  }
  # a JOIN item: its joins in turn (a chain left deep).  `ok`: the rows of
  # this subtree may be filtered by WHERE before the joins above it without
  # changing the order of the rows left (sqt_push_conds())
  tree_rel <- function(t, ok = TRUE) {
    if (is.null(t$join)) {
      return(if (ok) sqt_push_rel(t$rel, t$push) else t$rel)
    }
    type <- t$join$type
    conds <- sql_conjuncts(t$on)
    lleaf <- is.null(t$lhs$join)
    keyed <- type == "left" || (type == "inner" && sqt_has_keys(conds, t$lhs, t$rhs))
    # (a table of an inner join of two tables: filtered by sqt_join(), on
    # the side its order allows)
    l <- tree_rel(t$lhs, ok && keyed && !(type == "inner" && lleaf))
    # (a join that is the operand of the next join is computed once: the
    # next join reads it for its size, its key ranks and its rows)
    if (!lleaf) {
      l <- sqt_materialise(eng, l, line, need)
    }
    r <- tree_rel(t$rhs, FALSE)
    if (!is.null(t$rhs$join)) {
      abort_unsupported("a PROC SQL join whose right operand is a join", line)
    }
    push <- if (ok && keyed && lleaf) {
      if (type == "inner") {
        list(l = t$lhs$push, r = t$rhs$push)
      } else {
        list(lpushed = length(t$lhs$push) > 0L)
      }
    }
    rel <- sqt_join(eng, l, r, type, conds, refs, outer, line, push = push)
    rel$unknown <- rel$unknown %||% l$unknown %||% r$unknown
    rel$is_join <- TRUE
    rel
  }
  if (length(trees) == 1L) {
    return(list(rel = tree_rel(trees[[1]]), where = where, need = need))
  }
  if (length(trees) == 2L && is.null(trees[[1]]$join) && is.null(trees[[2]]$join)) {
    # a comma join: the equality conjuncts of WHERE between the two tables
    # are its keys
    rels <- lapply(trees, `[[`, "rel")
    rel <- sqt_join(
      eng,
      rels[[1]],
      rels[[2]],
      "comma",
      sql_conjuncts(where),
      refs,
      outer,
      line,
      push = list(l = trees[[1]]$push, r = trees[[2]]$push)
    )
    rel$unknown <- rel$unknown %||% rels[[1]]$unknown %||% rels[[2]]$unknown
    return(list(rel = rel, where = where, need = need))
  }
  rels <- lapply(trees, tree_rel, ok = FALSE)
  # three FROM items or more (or a JOIN item beside another): every
  # combination of their rows, WHERE applied later; the order of the rows is
  # not known (ORDER BY must decide it)
  parts <- character()
  sel <- character()
  ord <- character()
  for (k in seq_along(rels)) {
    a <- paste0("_c", k)
    parts <- c(parts, sprintf("(%s) %s", rels[[k]]$sql, a))
    sel <- c(sel, sqt_sel(rels[[k]]$cols, paste0(a, ".")))
    ord <- c(ord, paste0(a, "._r"))
  }
  rel <- list(
    sql = sprintf(
      "SELECT %s, row_number() OVER (ORDER BY %s) AS _r FROM %s",
      paste(if (length(sel)) sel else "1 AS _one", collapse = ", "),
      paste(ord, collapse = ", "),
      paste(parts, collapse = " CROSS JOIN ")
    ),
    cols = cols,
    n = NA_real_,
    unknown = "a PROC SQL join of three tables or more"
  )
  list(rel = rel, where = where)
}

# WHERE below the joins -----------------------------------------------------------
# A WHERE conjunct that reads the columns of one table of a join (no
# subquery, no MONOTONIC(), no message on a row) filters that table before
# the joins when the order of the rows left is the same: the rows keep their
# numbers `_r`, and every join on the way up orders its rows by values of the
# row itself (the table read row by row of a hash join, the left table of a
# LEFT JOIN, a merge join of inputs in key order).  WHERE still runs after
# the joins; the sizes of the join order rules stay those of the whole
# tables.

# `trees` (sqt_from()) with `push` on each table: the SQL conditions of
# `where` that read only its columns.
sqt_push_conds <- function(eng, trees, where, outer, line) {
  conds <- sql_conjuncts(where)
  if (!length(conds)) {
    return(trees)
  }
  leaf_ids <- function(t) {
    if (is.null(t$join)) {
      vapply(t$rel$cols, `[[`, "", "id")
    } else {
      c(leaf_ids(t$lhs), leaf_ids(t$rhs))
    }
  }
  all_ids <- unlist(lapply(trees, leaf_ids))
  conds <- Filter(function(cnd) sql_tree_scan(cnd)$mono == 0L, conds)
  walk <- function(t) {
    if (!is.null(t$join)) {
      t$lhs <- walk(t$lhs)
      t$rhs <- walk(t$rhs)
      return(t)
    }
    ids <- vapply(t$rel$cols, `[[`, "", "id")
    others <- setdiff(all_ids, ids)
    sc <- NULL
    for (cnd in conds) {
      if (!identical(sqt_side(cnd, ids, others), "l")) {
        next
      }
      sc <- sc %||% sqt_scope(t$rel$cols, outer)
      x <- tryCatch(sqt_x(eng, cnd, sc, line, defer = TRUE), error = function(c) NULL)
      b <- if (!is.null(x) && is.null(x$bad) && is.null(x$from)) sql_duck_bool(x)
      if (!is.null(b)) {
        t$push <- c(t$push, b)
      }
    }
    t
  }
  lapply(trees, walk)
}

# `rel` filtered by the SQL conditions `push` (its rows keep their numbers;
# its base table, and so the sizes of the join order rules, stays).
sqt_push_rel <- function(rel, push) {
  if (!length(push)) {
    return(rel)
  }
  rel$sql <- sprintf("SELECT * FROM (%s) _pw WHERE %s", rel$sql, paste(push, collapse = " AND "))
  rel$n <- NA_real_
  rel
}

# Does a join of trees `lt` and `rt` (sqt_from()) have an equality key
# among its ON conjuncts `conds` (sqt_join())?
sqt_has_keys <- function(conds, lt, rt) {
  ids <- function(t) {
    if (is.null(t$join)) vapply(t$rel$cols, `[[`, "", "id") else c(ids(t$lhs), ids(t$rhs))
  }
  lids <- ids(lt)
  rids <- ids(rt)
  for (cnd in conds) {
    if (identical(cnd$node, "compare") && identical(cnd$op, "=") && !isTRUE(cnd$colon)) {
      sides <- c(sqt_side(cnd$lhs, lids, rids), sqt_side(cnd$rhs, lids, rids))
      if (identical(sides, c("l", "r")) || identical(sides, c("r", "l"))) {
        return(TRUE)
      }
    }
  }
  FALSE
}

# Which side's columns an expression reads: "l", "r", "lr", "" (constants),
# or NA (a subquery or an enclosing query's column).
sqt_side <- function(e, lids, rids) {
  s <- character()
  ok <- TRUE
  sql_walk(e, function(x) {
    if (x$node %in% c("subq", "exists", "in_subq", "quant", "calc")) {
      ok <<- FALSE
      return(FALSE)
    }
    if (x$node == "col") {
      if (!is.null(x$id) && x$id %in% lids) {
        s <<- union(s, "l")
      } else if (!is.null(x$id) && x$id %in% rids) {
        s <<- union(s, "r")
      } else {
        ok <<- FALSE
      }
    }
    TRUE
  })
  if (!ok) {
    return(NA_character_)
  }
  paste(sort(s), collapse = "")
}

# A relation-like list for the static join order rules of sql_join_order.R:
# its columns, base table, sort information and number of rows.
sqt_rule_rel <- function(eng, rel, line) {
  n <- if (!is.null(rel$base) && is.null(rel$filtered)) rel$base$nobs else sqt_nrow(eng, rel, line)
  list(
    cols = rel$cols,
    base = rel$base,
    src = rel$src,
    data = tibble::tibble(.rows = as.integer(n))
  )
}

# Join relations `l` and `r` (`type`: inner, left, right, full, cross, or
# "comma": a comma join whose WHERE conjuncts are `conds`).  The rows get the
# order of PROC SQL's plan: a hash join (inner equality join; the larger
# table probes), a merge join (LEFT JOIN, or an inner join of two tables
# sorted by the keys), a nested loop (no equality keys); an order the rules do
# not decide is `unknown` (the statement fails loud unless ORDER BY decides
# every row).
sqt_join <- function(eng, l, r, type, conds, refs, outer, line, push = NULL) {
  lids <- vapply(l$cols, `[[`, "", "id")
  rids <- vapply(r$cols, `[[`, "", "id")
  cols <- c(l$cols, r$cols)
  sc <- sqt_scope(cols, outer)
  lsc <- sqt_scope(l$cols, outer)
  rsc <- sqt_scope(r$cols, outer)
  # (the relation of each column: checks of its values on its own table)
  sc$col_rel <- list2env(
    stats::setNames(
      c(rep(list(l$sql), length(lids)), rep(list(r$sql), length(rids))),
      c(lids, rids)
    ),
    parent = emptyenv()
  )
  for (cnd in conds) {
    if (type != "comma") sqt_type(cnd, sc)
  }
  # equality keys: `a = b`, a of one table, b of the other
  keys <- list()
  rest <- list()
  for (cnd in conds) {
    if (identical(cnd$node, "compare") && identical(cnd$op, "=") && !isTRUE(cnd$colon)) {
      sl <- sqt_side(cnd$lhs, lids, rids)
      sr <- sqt_side(cnd$rhs, lids, rids)
      if (identical(sl, "l") && identical(sr, "r")) {
        keys[[length(keys) + 1L]] <- list(l = cnd$lhs, r = cnd$rhs)
        next
      }
      if (identical(sl, "r") && identical(sr, "l")) {
        keys[[length(keys) + 1L]] <- list(l = cnd$rhs, r = cnd$lhs)
        next
      }
    }
    rest[[length(rest) + 1L]] <- cnd
  }
  jt <- if (type %in% c("comma", "cross")) "inner" else type
  if (type == "cross" && length(conds)) {
    abort_unsupported("a PROC SQL CROSS JOIN with a condition", line)
  }
  # (the columns of the side an outer join may leave without a row: missing
  # values there)
  side_sel <- function(cs, a, nullable) {
    sel <- character()
    for (k in seq_along(cs)) {
      c <- cs[[k]]
      if (isTRUE(c$pruned)) {
        next
      }
      if (!nullable) {
        sel <- c(sel, paste0(a, ".", c$v), if (!is.null(c$m)) paste0(a, ".", c$m))
      } else if (c$type == "char") {
        sel <- c(sel, sprintf("coalesce(%s.%s, '') AS %s", a, c$v, c$v))
      } else {
        m <- paste0(c$v, "m")
        sel <- c(
          sel,
          paste0(a, ".", c$v),
          sprintf(
            "(CASE WHEN %s._r IS NULL THEN 1 ELSE %s END) AS %s",
            a,
            if (is.null(c$m)) "NULL" else paste0(a, ".", c$m),
            m
          )
        )
        cs[[k]]$m <- m
      }
    }
    list(sel = sel, cols = cs)
  }
  ls <- side_sel(l$cols, "_l", jt %in% c("right", "full"))
  rs <- side_sel(r$cols, "_rr", jt %in% c("left", "full"))
  cols <- c(ls$cols, rs$cols)
  sel <- paste(c(ls$sel, rs$sel), collapse = ", ")
  if (!nzchar(sel)) {
    sel <- "1 AS _one"
  }
  key_eq <- character()
  for (i in seq_along(keys)) {
    kl <- sqt_x(eng, keys[[i]]$l, lsc, line, from = l)
    kr <- sqt_x(eng, keys[[i]]$r, rsc, line, from = r)
    if ((kl$t == "chr") != (kr$t == "chr")) {
      abort_syntax(
        "Expression using equals (=) has components that are of different data types.",
        line
      )
    }
    keys[[i]]$xl <- kl
    keys[[i]]$xr <- kr
    key_eq <- c(key_eq, sql_duck_cmp(kl, kr, "="))
  }
  # (the ON conditions that are not keys: part of an outer join's condition;
  # of an inner join, a filter after the join, which keeps its order)
  on_rest <- if (type == "comma") {
    character()
  } else {
    vapply(
      rest,
      function(cnd) {
        x <- sqt_x(eng, cnd, sc, line)
        sql_duck_bool(x) %||% abort_unsupported("a PROC SQL ON condition of this type", line)
      },
      ""
    )
  }
  ltxt <- paste0("(", l$sql, ") _l")
  rtxt <- paste0("(", r$sql, ") _rr")
  lr <- sqt_rule_rel(eng, l, line)
  rr <- sqt_rule_rel(eng, r, line)
  lctx <- sqt_rctx(lsc)
  rctx <- sqt_rctx(rsc)
  key_cols <- vapply(keys, function(k) identical(k$l$node, "col") && identical(k$r$node, "col"), NA)
  unknown <- NULL
  if (length(keys)) {
    if (jt == "inner") {
      sorted_by <- function(rel, rrel, side) {
        if (!all(key_cols) || !sql_join_sorted(rrel)) {
          return(FALSE)
        }
        sb <- rrel$src$sortedby
        if (
          is.null(sb$vars) || length(keys) > length(sb$vars) || any(sb$descending[seq_along(keys)])
        ) {
          return(FALSE)
        }
        nm <- vapply(
          keys,
          function(k) {
            id <- k[[side]]$id %||% ""
            v <- rrel$src$var_of[[id]] %||% NA_character_
            tolower(v)
          },
          ""
        )
        identical(nm, tolower(sb$vars[seq_along(keys)]))
      }
      # (in a chain: the result of a merge join and a table flagged sorted
      # by the key are merged too)
      l_merged <- is.null(lr$base) && isTRUE(l$is_join) && !is.null(l$sorted_ids)
      if ((l_merged || sorted_by(l, lr, "l")) && sorted_by(r, rr, "r")) {
        # (both inputs in key order, equal keys in input order: a filter of
        # either input keeps the order of the rows left)
        return(sqt_merge_join(
          eng,
          sqt_push_rel(l, push$l),
          sqt_push_rel(r, push$r),
          keys,
          on_rest,
          "inner",
          lr,
          rr,
          refs,
          conds,
          lctx,
          rctx,
          sel,
          line,
          jcols = cols
        ))
      }
      st <- sql_eqjoin_inner_static(
        lr,
        rr,
        refs,
        if (type == "comma") list() else conds,
        lctx,
        rctx
      )
      if (!isTRUE(st$known)) {
        unknown <- st$why
        st$probe <- "l"
      }
      p <- if (st$probe == "l") "_l" else "_rr"
      h <- if (st$probe == "l") "_rr" else "_l"
      # (the WHERE conditions of the table read row by row filter it before
      # the join: its rows keep their numbers, the rows left keep their
      # order)
      if (st$probe == "l" && length(push$l)) {
        ltxt <- paste0("(", sqt_push_rel(l, push$l)$sql, ") _l")
      } else if (st$probe == "r" && length(push$r)) {
        rtxt <- paste0("(", sqt_push_rel(r, push$r)$sql, ") _rr")
      }
      # (the hashed table's WHERE conditions filter it too: its first match
      # `_hf` is taken first, over all its rows of the same key value -- the
      # rows a probe row matches are those whose key encodes equal
      # (sqt_key_enc()) -- so the rows left keep their order)
      hpush <- if (st$probe == "l") push$r else push$l
      hf <- sprintf("min(%s._r) OVER (PARTITION BY %s._r)", h, p)
      if (length(hpush)) {
        hrel <- if (st$probe == "l") r else l
        enc <- unlist(lapply(keys, function(k) {
          sqt_key_enc(if (st$probe == "l") k$xr else k$xl)
        }))
        htxt <- sprintf(
          "(SELECT * FROM (SELECT *, min(_r) OVER (PARTITION BY %s) AS _hf0 FROM (%s) _h0) _pw WHERE %s) %s",
          paste(enc, collapse = ", "),
          hrel$sql,
          paste(hpush, collapse = " AND "),
          h
        )
        if (st$probe == "l") {
          rtxt <- htxt
        } else {
          ltxt <- htxt
        }
        hf <- paste0(h, "._hf0")
      }
      inner <- sprintf(
        "SELECT %s, %s._r AS _pr, %s._r AS _hr, %s AS _hf FROM %s JOIN %s ON %s",
        sel,
        p,
        h,
        hf,
        ltxt,
        rtxt,
        paste(key_eq, collapse = " AND ")
      )
      w <- if (length(on_rest)) paste0(" WHERE ", paste(on_rest, collapse = " AND ")) else ""
      sql <- sprintf(
        "SELECT * EXCLUDE (_pr, _hr, _hf), row_number() OVER (ORDER BY _pr, (_hr <> _hf), _hr DESC) AS _r FROM (%s) _j%s",
        inner,
        w
      )
      return(list(sql = sql, cols = cols, n = NA_real_, unknown = unknown))
    }
    if (jt == "left") {
      return(sqt_merge_join(
        eng,
        l,
        r,
        keys,
        on_rest,
        "left",
        lr,
        rr,
        refs,
        conds,
        lctx,
        rctx,
        sel,
        line,
        jcols = cols,
        lpushed = isTRUE(push$lpushed)
      ))
    }
    # RIGHT / FULL: by the key when no two rows of the result have equal
    # keys (sql_eqjoin_outer_order())
    st <- sql_eqjoin_outer_static(lr, rr, key_cols)
    on <- paste(c(key_eq, on_rest), collapse = " AND ")
    jk <- if (jt == "right") "RIGHT JOIN" else "FULL JOIN"
    enc <- unlist(lapply(keys, function(k) {
      el <- sqt_key_enc(k$xl)
      er <- sqt_key_enc(k$xr)
      sprintf("(CASE WHEN _l._r IS NULL THEN %s ELSE %s END)", er, el)
    }))
    inner <- sprintf(
      "SELECT %s, %s FROM %s %s %s ON %s",
      sel,
      paste(sprintf("%s AS _k%d", enc, seq_along(enc)), collapse = ", "),
      ltxt,
      jk,
      rtxt,
      on
    )
    kn <- paste0("_k", seq_along(enc))
    if (!isTRUE(st$known)) {
      unknown <- st$why
    } else {
      dup <- sqt_get(
        eng,
        sprintf(
          "SELECT count(*) AS n, count(DISTINCT (%s)) AS d FROM (%s) _d",
          paste(kn, collapse = ", "),
          inner
        ),
        line
      )
      if (dup$n[1] != dup$d[1]) {
        unknown <- sql_eqjoin_why_equal_keys
      }
    }
    sql <- sprintf(
      "SELECT * EXCLUDE (%s), row_number() OVER (ORDER BY %s) AS _r FROM (%s) _j",
      paste(kn, collapse = ", "),
      paste(kn, collapse = ", "),
      inner
    )
    return(list(sql = sql, cols = cols, n = NA_real_, unknown = unknown))
  }
  # no equality keys: a nested loop
  on <- if (length(on_rest)) paste(on_rest, collapse = " AND ") else "TRUE"
  if (jt == "left") {
    sql <- sprintf(
      "SELECT %s, row_number() OVER (ORDER BY (_rr._r IS NULL), _rr._r, _l._r) AS _r FROM %s LEFT JOIN %s ON %s",
      sel,
      ltxt,
      rtxt,
      on
    )
    return(list(sql = sql, cols = cols, n = NA_real_))
  }
  if (jt == "right") {
    sql <- sprintf(
      "SELECT %s, row_number() OVER (ORDER BY (_l._r IS NULL), _l._r, _rr._r) AS _r FROM %s RIGHT JOIN %s ON %s",
      sel,
      ltxt,
      rtxt,
      on
    )
    return(list(sql = sql, cols = cols, n = NA_real_))
  }
  if (jt == "full") {
    abort_unsupported("a PROC SQL FULL JOIN without equality keys", line)
  }
  nl <- nrow(lr$data)
  nr <- nrow(rr$data)
  outer_l <- TRUE
  if (nl > 1 && nr > 1) {
    # (sql_nested_order() decides by the sizes; two pairs that order
    # differently by each side: o = 1:2 when the left table is the outer loop)
    st <- sql_nested_order(
      lr,
      rr,
      c(1L, 2L),
      c(2L, 1L),
      "inner",
      refs,
      if (type == "comma") list() else conds,
      lctx,
      rctx
    )
    if (!isTRUE(st$known)) {
      unknown <- st$why
    } else {
      outer_l <- identical(as.integer(st$o), c(1L, 2L))
    }
  }
  ord <- if (outer_l) "_l._r, _rr._r" else "_rr._r, _l._r"
  w <- if (length(on_rest)) paste0(" WHERE ", on) else ""
  # (the WHERE conditions on one table filter it before the product: the
  # order of the pairs left is the same; WHERE is applied again after; not
  # when a condition may write a message on a row)
  quiet <- function(cnd) {
    x <- tryCatch(sqt_x(eng, cnd, sc, line, defer = TRUE), error = function(c) NULL)
    !is.null(x) && is.null(x$bad)
  }
  if (type == "comma" && length(rest) && all(vapply(rest, quiet, NA))) {
    ltxt <- sqt_prefilter(eng, l, lsc, rest, lids, rids, "l", "_l", line)
    rtxt <- sqt_prefilter(eng, r, rsc, rest, lids, rids, "r", "_rr", line)
  }
  sql <- sprintf(
    "SELECT %s, row_number() OVER (ORDER BY %s) AS _r FROM %s CROSS JOIN %s%s",
    sel,
    ord,
    ltxt,
    rtxt,
    w
  )
  list(sql = sql, cols = cols, n = NA_real_, unknown = unknown)
}

# The rows of `rel` (side `side` of a comma join) filtered by the
# conditions of `conds` that read only its columns and write no message, as
# a FROM item named `alias`.
sqt_prefilter <- function(eng, rel, sc, conds, lids, rids, side, alias, line) {
  w <- character()
  for (cnd in conds) {
    if (!identical(sqt_side(cnd, lids, rids), side) || sql_tree_scan(cnd)$mono > 0L) {
      next
    }
    x <- tryCatch(sqt_x(eng, cnd, sc, line, defer = TRUE), error = function(c) NULL)
    b <- if (!is.null(x) && is.null(x$bad) && is.null(x$from)) sql_duck_bool(x)
    if (!is.null(b)) {
      w <- c(w, b)
    }
  }
  if (!length(w)) {
    return(paste0("(", rel$sql, ") ", alias))
  }
  sprintf("(SELECT * FROM (%s) _pf WHERE %s) %s", rel$sql, paste(w, collapse = " AND "), alias)
}

# The ranks of the key `enc` (encodings, sqt_key_enc()) of the rows of `rel`
# in their order: data frame (r = `_r`, k = dense rank of the key).
sqt_key_ranks <- function(eng, rel, enc, line, desc = NULL) {
  dir <- if (is.null(desc)) rep("", length(enc)) else ifelse(desc, " DESC", "")
  sql <- sprintf(
    "SELECT _r AS r, dense_rank() OVER (ORDER BY %s) AS k FROM (%s) _s ORDER BY _r",
    paste0(enc, dir, collapse = ", "),
    rel$sql
  )
  res <- sqt_get(eng, sql, line)
  data.frame(r = as.double(res$r), k = as.integer(res$k))
}

# The positions of rows after PROC SQL's sort by ranks `k` (in input order):
# rows of equal keys in heapsort order (sort_heap.R), or in input order when
# `sorted` (the input is flagged sorted by the key); NULL when the heapsort
# order is not known for `bytes` of sorted rows.
sqt_sort_pos <- function(k, sorted, bytes) {
  n <- length(k)
  o <- order(k, method = "radix")
  if (!sorted && n > 1L && anyDuplicated(k)) {
    if (anyNA(bytes) || !all(vapply(bytes, sort_heap_exact, logical(1)))) {
      return(NULL)
    }
    o <- sort_heap_perm_ranks(k)
  }
  pos <- integer(n)
  pos[o] <- seq_len(n)
  pos
}

# A merge join (sql_merge_left_order()): both inputs sorted by the key
# (heapsort ties, none for an input flagged sorted by it), the rows by key,
# within a key the right rows the outer loop, the left rows the inner one;
# unmatched left rows at their key's place.
sqt_merge_join <- function(
  eng,
  l,
  r,
  keys,
  on_rest,
  jt,
  lr,
  rr,
  refs,
  conds,
  lctx,
  rctx,
  sel,
  line,
  jcols = NULL,
  lpushed = FALSE
) {
  why <- NULL
  key_cols <- vapply(keys, function(k) identical(k$l$node, "col") && identical(k$r$node, "col"), NA)
  # (a left operand that is the result of a merge join by the same key, in a
  # chain of joins: its rows are in key order, not sorted again)
  lkey_ids <- vapply(keys, function(k) k$l$id %||% NA_character_, "")
  l_chain <- is.null(lr$base) &&
    !is.null(l$sorted_ids) &&
    !anyNA(lkey_ids) &&
    length(lkey_ids) <= length(l$sorted_ids) &&
    identical(unname(lkey_ids), l$sorted_ids[seq_along(lkey_ids)])
  # (a left operand that is the result of an earlier join of the chain by
  # another key: sorted again, known when its keys are distinct)
  l_resort <- !l_chain && is.null(lr$base) && isTRUE(l$is_join)
  if ((l_chain || l_resort) && !is.null(rr$base)) {
    lr$base <- list(nobs = nrow(lr$data), recl = NA_real_, sorted = l_chain, chain = TRUE)
  }
  if (is.null(lr$base) || is.null(rr$base) || is.null(refs) || !isTRUE(refs$ok)) {
    why <- "a PROC SQL outer join of a table that is not a WORK data set"
  } else if (nrow(rr$data) != rr$base$nobs) {
    why <- "a PROC SQL outer join of a right table that is not read whole"
  } else if (!all(key_cols)) {
    why <- "a PROC SQL outer join on expressions"
  }
  rd <- if (is.null(why)) sql_join_reads(refs$exprs, c(refs$where, conds), lr, rr, lctx, rctx)
  if (is.null(why) && !rd$ok) {
    why <- "a PROC SQL equality join in a query with subqueries"
  }
  side_bytes <- function(rel, side) {
    # (a left table filtered by WHERE before the join: the order of its rows
    # of equal keys is known only without such rows, sqt_sort_pos())
    if (side == "l" && lpushed) {
      return(NA_real_)
    }
    sz <- sql_join_side_size(rel, side, rd)
    if (is.null(sz) || rel$base$nobs == 0) {
      return(NA_real_)
    }
    per_row <- c(sz[["hi"]], if (!rd$filtered[[side]]) sz[["lo"]]) / rel$base$nobs
    nrow(rel$data) * per_row
  }
  sorted_by <- function(rrel, side) {
    if (!all(key_cols) || !sql_join_sorted(rrel)) {
      return(FALSE)
    }
    sb <- rrel$src$sortedby
    if (is.null(sb$vars) || length(keys) > length(sb$vars) || any(sb$descending[seq_along(keys)])) {
      return(FALSE)
    }
    nm <- vapply(
      keys,
      function(k) tolower(rrel$src$var_of[[k[[side]]$id %||% ""]] %||% NA_character_),
      ""
    )
    identical(nm, tolower(sb$vars[seq_along(keys)]))
  }
  pl <- pr <- NULL
  if (is.null(why)) {
    lk <- sqt_key_ranks(eng, l, unlist(lapply(keys, function(k) sqt_key_enc(k$xl))), line)
    rk <- sqt_key_ranks(eng, r, unlist(lapply(keys, function(k) sqt_key_enc(k$xr))), line)
    pl <- if (l_chain) {
      sqt_sort_pos(lk$k, TRUE, NA_real_)
    } else if (l_resort) {
      sqt_sort_pos(lk$k, FALSE, NA_real_)
    } else {
      sqt_sort_pos(lk$k, sorted_by(lr, "l"), side_bytes(lr, "l"))
    }
    pr <- sqt_sort_pos(rk$k, sorted_by(rr, "r"), side_bytes(rr, "r"))
    if (is.null(pl) || is.null(pr)) {
      why <- "a PROC SQL outer join that sorts rows of equal keys whose order is not known for their size"
    }
  }
  key_eq <- vapply(keys, function(k) sql_duck_cmp(k$xl, k$xr, "="), "")
  on <- paste(c(key_eq, if (jt == "left") on_rest), collapse = " AND ")
  jk <- if (jt == "left") "LEFT JOIN" else "JOIN"
  w <- if (jt != "left" && length(on_rest)) {
    paste0(" WHERE ", paste(on_rest, collapse = " AND "))
  } else {
    ""
  }
  if (!is.null(why)) {
    sql <- sprintf(
      "SELECT %s, row_number() OVER (ORDER BY _l._r, _rr._r) AS _r FROM (%s) _l %s (%s) _rr ON %s%s",
      sel,
      l$sql,
      jk,
      r$sql,
      on,
      w
    )
    return(list(sql = sql, cols = jcols %||% c(l$cols, r$cols), n = NA_real_, unknown = why))
  }
  fl <- sqt_register(eng, data.frame(r = lk$r, k = lk$k, p = pl))
  fr <- sqt_register(eng, data.frame(r = rk$r, p = pr))
  sql <- sprintf(
    paste0(
      "SELECT %s, row_number() OVER (ORDER BY _lk.k, coalesce(_rk.p, 2147483647), _lk.p) AS _r ",
      "FROM (%s) _l %s (%s) _rr ON %s JOIN %s _lk ON _l._r = _lk.r LEFT JOIN %s _rk ON _rr._r = _rk.r%s"
    ),
    sel,
    l$sql,
    jk,
    r$sql,
    on,
    fl,
    fr,
    w
  )
  list(
    sql = sql,
    cols = jcols %||% c(l$cols, r$cols),
    n = NA_real_,
    sorted_ids = vapply(keys, function(k) k$l$id, "")
  )
}

# Queries ----------------------------------------------------------------------------

# A query (SELECT or set operation) as a relation.  `outer`: the scope of
# the enclosing query (a subquery); `in_expr`: a subquery in an expression,
# whose row order does not matter.
sqt_query <- function(q, eng, outer = NULL, in_expr = FALSE) {
  if (identical(q$node, "setop")) {
    return(sqt_setop(q, eng, outer, in_expr))
  }
  sqt_select(q, eng, outer, in_expr)
}

# Columns of `rel` as a SELECT list.
sqt_sel <- function(cols, prefix = "") {
  unlist(lapply(cols, function(c) {
    if (!isTRUE(c$pruned)) c(paste0(prefix, c$v), if (!is.null(c$m)) paste0(prefix, c$m))
  }))
}

sqt_select <- function(q, eng, outer, in_expr = FALSE) {
  line <- q$line
  st <- sqt_state(eng)
  top <- isTRUE(st$top)
  st$top <- FALSE
  for (f in q$from) {
    k <- if (identical(f$kind, "table")) sql_dict_name(f$libref, f$name)
    if (!is.null(k)) sql_dict_check(q, k, f$line %||% line)
  }
  fw <- sqt_from(q, eng, outer, line)
  F <- fw$rel
  # (a join that ORDER BY or GROUP BY reads again: computed once, as a
  # temporary table, for the ranks, the checks and the result)
  if (isTRUE(F$is_join) && is.null(outer) && !in_expr && (length(q$order) || length(q$group))) {
    F <- sqt_materialise(eng, F, line, fw$need)
  }
  one_table <- length(q$from) == 1L && identical(q$from[[1]]$kind, "table")
  if (top && one_table && is.null(outer) && !in_expr) {
    F <- sqt_gather_rid(eng, F)
  } else {
    F$rid <- NULL
  }
  items <- sql_expand_items(q$items, list(cols = F$cols))
  sc <- sqt_scope(F$cols, outer, items)
  # (the rows of this level: the checks of an expression of a correlated
  # subquery that reads only this level's columns run over them)
  sc$from_sql <- F$sql
  if (!is.null(q$having) && sql_tree_scan(q$having)$mono > 0L) {
    abort_unsupported("MONOTONIC() in a PROC SQL HAVING clause", line)
  }
  where_conds <- sql_conjuncts(fw$where)
  cond_mono <- vapply(where_conds, function(cnd) sql_tree_scan(cnd)$mono > 0L, NA)
  sel_mono <- any(vapply(items, function(it) sql_tree_scan(it$expr)$mono > 0L, NA))
  if (any(cond_mono)) {
    if (!one_table || length(q$group) || !is.null(outer)) {
      abort_unsupported(
        "MONOTONIC() in the WHERE clause of a PROC SQL query that is not of one table",
        line
      )
    }
    # MONOTONIC() after other WHERE conditions, in a query without MONOTONIC()
    # in its SELECT list, does not start again at 1 in a later such query of
    # the step: not known
    if (!sel_mono && isTRUE(eng$sql_mono_carry)) {
      abort_unsupported(
        "PROC SQL MONOTONIC() in a query after one in the same step that called MONOTONIC() after other WHERE conditions",
        line
      )
    }
  }
  if (sel_mono) {
    eng$sql_mono_carry <- FALSE
  } else if (length(where_conds) > 1L && any(cond_mono[-1L])) {
    eng$sql_mono_carry <- TRUE
  }
  shape <- sql_select_shape(q, F$cols, items = items, correlated = !is.null(outer))
  if (shape$remerge && sql_noremerge(eng)) {
    sql_noremerge_error(eng, q, line)
  }
  W <- F
  if (any(cond_mono)) {
    # the conditions in turn, each over the rows that passed the ones before
    # it: MONOTONIC() numbers those rows
    for (k in seq_along(where_conds)) {
      if (cond_mono[k]) {
        mn <- sqt_nm(eng, "mono")
        W$sql <- sprintf("SELECT *, row_number() OVER (ORDER BY _r) AS %s FROM (%s) _mo", mn, W$sql)
        sc$mono_col <- mn
      }
      W <- sqt_filter(eng, W, where_conds[[k]], sc, line)
      sc$mono_col <- NULL
    }
    W$filtered <- TRUE
  } else if (!is.null(fw$where)) {
    W <- sqt_filter(eng, F, fw$where, sc, line)
    W$filtered <- TRUE
  }
  J <- W
  jsc <- sc
  remerge <- FALSE
  sorted_ids <- W$sorted_ids
  if (shape$grouped) {
    g <- sqt_group(eng, W, shape, sc, q, outer, line)
    J <- g$rel
    jsc <- g$sc
    remerge <- g$remerge
    sorted_ids <- g$sorted_ids
    J$rid <- NULL
  } else if (!is.null(q$having)) {
    jsc <- sqt_scope(W$cols, outer, items, allow_alias = TRUE)
  }
  if (!is.null(q$having)) {
    J <- sqt_filter(eng, J, q$having, jsc, line)
  }
  # (MONOTONIC(): the rows of one table in the order they are read)
  jsc$mono_ok <- !shape$grouped && length(q$from) == 1L && identical(q$from[[1]]$kind, "table")
  P <- sqt_project(eng, J, shape, jsc, q, line)
  P$unknown <- J$unknown
  P$remerge <- remerge
  P$sorted_ids <- if (!is.null(sorted_ids)) sorted_ids
  if (in_expr) {
    if (isTRUE(q$distinct)) {
      P <- sqt_distinct(eng, P, keep_input = TRUE)
    }
    return(P)
  }
  order <- shape$order
  if (isTRUE(q$distinct)) {
    P <- sqt_distinct(eng, P, keep_input = length(order) > 0L)
    P$unknown <- NULL
  }
  if (length(order)) {
    P <- sqt_order(eng, P, order, J, jsc, shape, q, W, line)
  } else if (shape$grouped && !remerge) {
    P$unknown <- NULL
  }
  P$cols <- lapply(P$cols, function(c) {
    c$quals <- character()
    c
  })
  P
}

# Is remerging disallowed?  The REMERGE and NOREMERGE options of PROC SQL
# (or RESET) override the system option SQLREMERGE.
sql_noremerge <- function(eng) {
  o <- eng$sql_opts
  if (isTRUE(o$remerge)) {
    return(FALSE)
  }
  isTRUE(o$noremerge) || isTRUE(eng$s$options$nosqlremerge)
}

# The ERROR of query `q`, which needs remerging when remerging is disallowed.
# How the step ends afterwards depends on the statement: the query of a
# CREATE TABLE statement without GROUP BY and HAVING starts syntax-check mode
# at QUIT (sql_timing "run", errors.R); a SELECT statement without INTO, or
# a CREATE TABLE query with GROUP BY, does not ("syntax"); for other queries
# (subqueries, views, INSERT, INTO) it is not implemented ("other": fails
# loud at QUIT).
sql_noremerge_error <- function(eng, q, line) {
  top <- eng$sql_top
  timing <- "other"
  if (!is.null(top) && identical(q, top$q)) {
    if (identical(top$stmt, "select") && is.null(q$into)) {
      timing <- "syntax"
    } else if (identical(top$stmt, "create")) {
      timing <- if (length(q$group)) {
        "syntax"
      } else if (is.null(q$having)) {
        "run"
      } else {
        "other"
      }
    }
  }
  rlang::abort(
    paste0(
      "Syntax error: The query requires remerging summary statistics back with the original data.  ",
      "This is disallowed due to the NOREMERGE proc option or NOSQLREMERGE system option. (SAS line ",
      line,
      ")"
    ),
    class = c("sasonr_syntax_error", "sasonr_error"),
    sas_line = line,
    sql_timing = timing
  )
}

# The summary functions of a grouped query (shape$aggs) and its groups: the
# relation of the rows after grouping (one per group, or every row when the
# query remerges) with the summary functions as hidden columns.
sqt_group <- function(eng, W, shape, sc, q, outer, line) {
  group <- shape$group
  aggs <- shape$aggs
  # group keys and group ids in key order
  enc <- character()
  for (g in group) {
    sqt_type(g, sc)
    enc <- c(enc, sqt_key_enc(sqt_x(eng, g, sc, line, from = W)))
  }
  wsel <- paste(c("_r", sqt_sel(W$cols)), collapse = ", ")
  gid <- if (length(enc)) {
    sprintf("dense_rank() OVER (ORDER BY %s)", paste(enc, collapse = ", "))
  } else {
    "1"
  }
  Wg <- list(sql = sprintf("SELECT %s, %s AS _g FROM (%s) _w", wsel, gid, W$sql), cols = W$cols)
  # (a correlated subquery reads its enclosing row: its groups are written as
  # SQL only, no step reads them in R)
  correlated <- !is.null(outer) && isTRUE(sc$used_outer)
  if (correlated) {
    if (shape$remerge) {
      abort_unsupported("a correlated PROC SQL subquery that remerges summary statistics", line)
    }
    Wg$table <- paste0("(", Wg$sql, ")")
    n <- NA_real_
  } else {
    Wg <- sqt_materialise(eng, Wg, line)
    n <- Wg$n
  }
  G <- if (correlated) {
    NA_integer_
  } else if (length(enc)) {
    as.integer(sqt_get(eng, paste0("SELECT coalesce(max(_g), 0) AS g FROM ", Wg$table), line)$g)
  } else {
    1L
  }
  order_known <- sqt_group_order_known(W, group, sc)
  duck <- character()
  kern <- list()
  agg_cols <- list()
  for (k in seq_along(aggs)) {
    a <- aggs[[k]]
    fn <- if (a$name == "mean") "avg" else a$name
    star <- identical(a$args[[1]]$node, "star")
    if (star && !fn %in% c("count", "freq", "n")) {
      abort_syntax(paste0("'*' is not valid in ", toupper(a$name), "()"), a$line)
    }
    # (over no rows every statistic is missing or 0: nothing approximate)
    if (!isTRUE(n == 0)) {
      sql_stat_gate(fn, line)
    }
    x <- if (!star) sqt_x(eng, a$args[[1]], sc, line, from = W)
    chr <- !is.null(x) && x$t == "chr"
    if (chr && !fn %in% c("count", "freq", "n", "nmiss", "min", "max")) {
      abort_syntax(
        paste0("The ", toupper(fn), " summary function requires a numeric argument."),
        a$line
      )
    }
    nm <- sqt_nm(eng)
    d <- if (isTRUE(a$distinct)) "DISTINCT " else ""
    xv <- if (!star && !chr) sqt_num_cols(x)$v
    xs <- if (chr) sprintf("(CASE WHEN %s <> '' THEN %s END)", x$s, x$s)
    arg <- xs %||% xv
    type <- if (chr && fn %in% c("min", "max")) "char" else "num"
    col <- list(
      id = sql_new_id(eng, ".a"),
      name = nm,
      disp = nm,
      quals = character(),
      type = type,
      len = if (type == "char") (sql_shape_agg_len(shape, k) %||% x$len %||% NA_integer_) else 8L,
      hidden = TRUE,
      v = nm,
      m = if (type == "num") paste0(nm, "m"),
      wide = chr && isTRUE(x$wide)
    )
    zero_one <- isTRUE(n == 0) && !length(group)
    if (fn %in% c("count", "freq", "n")) {
      duck <- c(
        duck,
        paste0(if (star) "count(*)" else sprintf("count(%s%s)", d, arg), "::DOUBLE AS ", nm)
      )
    } else if (fn == "nmiss" && nzchar(d)) {
      # NMISS(DISTINCT x): the number of distinct missing values (., .A-.Z
      # and ._ each count once; a blank character value counts once)
      mk <- if (chr) {
        sprintf("(CASE WHEN %s IS NULL THEN 1 END)", xs)
      } else {
        sqt_num_cols(x)$m %||% sprintf("(CASE WHEN %s IS NULL THEN 1 END)", xv)
      }
      duck <- c(duck, sprintf("count(DISTINCT %s)::DOUBLE AS %s", mk, nm))
    } else if (fn == "nmiss") {
      duck <- c(duck, sprintf("(count(*) - count(%s))::DOUBLE AS %s", arg, nm))
    } else if (fn %in% c("min", "max")) {
      duck <- c(duck, sprintf("%s(%s) AS %s", fn, arg, nm))
    } else if (fn == "range") {
      duck <- c(duck, sprintf("(max(%s) - min(%s)) AS %s", arg, arg, nm))
    } else if (fn == "sumwgt") {
      duck <- c(
        duck,
        sprintf(
          "(CASE WHEN count(%s%s) = 0 THEN NULL ELSE count(%s%s) END)::DOUBLE AS %s",
          d,
          if (nzchar(d)) paste0("(", arg, " + 0.0)") else arg,
          d,
          if (nzchar(d)) paste0("(", arg, " + 0.0)") else arg,
          nm
        )
      )
    } else if (correlated && fn == "sum" && !nzchar(d)) {
      # (the sum of the values in the order the rows are read)
      duck <- c(duck, sprintf("sum(%s ORDER BY _r) AS %s", arg, nm))
    } else if (correlated) {
      abort_unsupported(paste0("PROC SQL ", toupper(fn), "() in a correlated subquery"), line)
    } else if (fn %in% c(sql_moment_fns, "median")) {
      kern[[length(kern) + 1L]] <- list(
        fn = fn,
        arg = arg,
        nm = nm,
        distinct = isTRUE(a$distinct),
        zero = zero_one && fn == "median" && is.null(outer)
      )
    } else {
      abort_unsupported(paste0("PROC SQL summary function ", toupper(fn), "()"), line)
    }
    agg_cols[[names(aggs)[k]]] <- col
  }
  A <- sprintf(
    "SELECT %s AS _g, count(*) AS _gn%s FROM %s%s",
    if (length(enc)) "_g" else "1",
    if (length(duck)) paste0(", ", paste(duck, collapse = ", ")) else "",
    Wg$table,
    if (length(enc)) " GROUP BY _g" else ""
  )
  kcols <- character()
  if (length(kern)) {
    # the moments and MEDIAN: the exact kernels (stats_exact.R) over the
    # values of each group in the order the rows are read
    vals <- sqt_get(
      eng,
      sprintf(
        "SELECT _g, %s FROM %s ORDER BY _g, _r",
        paste(
          sprintf("(%s)::DOUBLE AS a%d", vapply(kern, `[[`, "", "arg"), seq_along(kern)),
          collapse = ", "
        ),
        Wg$table
      ),
      line
    )
    gidv <- as.integer(vals[["_g"]])
    out <- list(g = seq_len(G))
    for (j in seq_along(kern)) {
      kk <- kern[[j]]
      v <- as.double(vals[[paste0("a", j)]])
      r <- if (kk$fn == "median") {
        if (any(v %in% 0 & 1 / v < 0) && any(v %in% 0 & 1 / v > 0)) {
          abort_unsupported(
            "PROC SQL MEDIAN() of 0 for data that contain both 0 and -0 (sign of the result not determined)",
            line
          )
        }
        if (kk$distinct) {
          # MEDIAN(DISTINCT x): each value once per group
          u <- vctrs::vec_unique_loc(vctrs::new_data_frame(list(g = gidv, v = v)))
          if (isTRUE(kk$zero)) {
            abort_unsupported("PROC SQL MEDIAN(DISTINCT ...) of no rows", line)
          }
          stats_finite_check(sql_r_median(v[u], gidv[u], G), "a PROC SQL summary function result")
        } else {
          stats_finite_check(sql_r_median(v, gidv, G), "a PROC SQL summary function result")
        }
      } else {
        sql_r_moment(kk$fn, v, gidv, G, order_known && !kk$distinct, kk$distinct, line)
      }
      if (isTRUE(kk$zero)) {
        r <- 0
      }
      out[[kk$nm]] <- if (length(r) == G) r else rep(r, G)
    }
    fr <- sqt_register(eng, vctrs::new_data_frame(out, n = G))
    A <- sprintf(
      "SELECT _a.*, %s FROM (%s) _a LEFT JOIN %s _kf ON _a._g = _kf.g",
      paste(paste0("_kf.", vapply(kern, `[[`, "", "nm")), collapse = ", "),
      A,
      fr
    )
  }
  # the summary columns: numbers with the rank of a missing value
  asel <- unlist(lapply(agg_cols, function(c) {
    if (c$type == "char") {
      sprintf("coalesce(_A.%s, '') AS %s", c$v, c$v)
    } else {
      c(sprintf("_A.%s", c$v), sprintf("(CASE WHEN _A.%s IS NULL THEN 1 END) AS %s", c$v, c$m))
    }
  }))
  # the detail columns (missing values where a query of no rows gives its
  # one row)
  dsel <- unlist(lapply(W$cols, function(c) {
    if (isTRUE(c$pruned)) {
      NULL
    } else if (c$type == "char") {
      sprintf("coalesce(_W.%s, '') AS %s", c$v, c$v)
    } else {
      c(
        sprintf("_W.%s", c$v),
        sprintf(
          "(CASE WHEN _W._r IS NULL THEN 1 ELSE %s END) AS %s",
          if (is.null(c$m)) "NULL" else paste0("_W.", c$m),
          paste0(c$v, "m")
        )
      )
    }
  }))
  dcols <- lapply(W$cols, function(c) {
    if (c$type != "char") {
      c$m <- paste0(c$v, "m")
    }
    c
  })
  remerge <- shape$remerge
  sorted_ids <- NULL
  unknown <- W$unknown
  if (!remerge) {
    sql <- sprintf(
      "SELECT %s, _A._g AS _r FROM (%s) _A LEFT JOIN (SELECT * FROM %s QUALIFY row_number() OVER (PARTITION BY _g ORDER BY _r) = 1) _W ON _A._g = _W._g",
      paste(c(dsel, asel), collapse = ", "),
      A,
      Wg$table
    )
    unknown <- NULL
  } else {
    sql_event_msg(eng, "sql.remerge")
    if (!length(enc)) {
      ord <- "_W._r"
    } else {
      sorted_in <- order_known
      if (sorted_in) {
        ord <- "_W._g, _W._r"
      } else {
        # the rows sorted by the group keys: heapsort ties (sort_heap.R)
        ks <- sqt_get(eng, paste0("SELECT _r, _g FROM ", Wg$table, " ORDER BY _r"), line)
        bytes <- n * sql_shape_row_width(shape)
        if (sort_heap_exact(bytes) || !anyDuplicated(ks[["_g"]])) {
          o <- sort_heap_perm_ranks(as.integer(ks[["_g"]]))
          pos <- integer(length(o))
          pos[o] <- seq_along(o)
          fp <- sqt_register(eng, data.frame(r = as.double(ks[["_r"]]), p = pos))
          Wg$sql <- sprintf(
            "SELECT _x.*, _p.p AS _hp FROM %s _x JOIN %s _p ON _x._r = _p.r",
            Wg$table,
            fp
          )
          ord <- "_W._hp"
        } else {
          ord <- "_W._g, _W._r"
          tab <- tabulate(as.integer(ks[["_g"]]))
          if (any(tab >= 3L)) {
            unknown <- "a PROC SQL query that remerges a group of three rows or more"
            # (the rows of such a group may all be equal: sqt_fetch())
            unknown_remerge <- TRUE
          }
        }
      }
      gids <- vapply(group, sqt_col_id, "", sc = sc)
      if (!anyNA(gids)) {
        sorted_ids <- unname(gids)
      }
    }
    wsrc <- if (is.null(Wg$sql) || identical(Wg$sql, paste0("SELECT * FROM ", Wg$table))) {
      Wg$table
    } else {
      paste0("(", Wg$sql, ")")
    }
    sql <- sprintf(
      "SELECT %s, row_number() OVER (ORDER BY %s) AS _r FROM (%s) _A %s %s _W ON %s",
      paste(c(dsel, asel), collapse = ", "),
      if (!length(enc)) "_W._r NULLS FIRST" else ord,
      A,
      if (!length(enc)) "LEFT JOIN" else "JOIN",
      wsrc,
      if (!length(enc)) "TRUE" else "_A._g = _W._g"
    )
  }
  cols <- c(dcols, unname(agg_cols))
  gsc <- sqt_scope(cols, outer, shape$items, allow_alias = TRUE)
  gsc$aggs <- agg_cols
  gsc$agg_cols <- lapply(agg_cols, function(c) list(id = c$id))
  list(
    rel = list(sql = sql, cols = cols, n = NA_real_, unknown = unknown),
    sc = gsc,
    remerge = remerge,
    sorted_ids = sorted_ids
  )
}

# Does PROC SQL read the rows of each group in the order of `W`?  Without
# GROUP BY: one table read in its order; with GROUP BY: the input flagged
# sorted by the group columns (sql_group_order_known()).
sqt_group_order_known <- function(W, group, sc) {
  if (!is.null(W$unknown)) {
    return(FALSE)
  }
  if (length(group) == 0L) {
    return(TRUE)
  }
  sb <- W$src$sortedby
  if (is.null(sb) || length(group) > length(sb$vars) || any(sb$descending[seq_along(group)])) {
    return(FALSE)
  }
  ids <- vapply(group, sqt_col_id, "", sc = sc)
  if (anyNA(ids)) {
    return(FALSE)
  }
  identical(tolower(unname(W$src$var_of[ids])), tolower(sb$vars[seq_along(group)]))
}

# The id of the column a column reference names in scope `sc`, or NA.
sqt_col_id <- function(e, sc) {
  if (!identical(e$node, "col")) {
    return(NA_character_)
  }
  r <- tryCatch(sqt_resolve(e, sc), error = function(err) NULL)
  if (is.null(r$col) || isTRUE(r$outer)) NA_character_ else r$col$id
}

# The SELECT list of a query over relation `J` (scope `jsc`): the output
# columns, and the columns of `J` kept for ORDER BY.
sqt_project <- function(eng, J, shape, jsc, q, line) {
  items <- shape$items
  cols <- vector("list", length(items))
  sel <- character()
  bads <- character()
  acc <- new.env(parent = emptyenv())
  acc$hoists <- list()
  notes <- new.env(parent = emptyenv())
  notes$sites <- list()
  for (k in seq_along(items)) {
    it <- items[[k]]
    s <- shape$cols[[k]]
    nm <- sqt_nm(eng)
    src <- if (!is.null(s$src_id)) get0(s$src_id, envir = jsc$by_id, inherits = FALSE)
    if (!is.null(src)) {
      type <- src$type
      len <- s$len %||% src$len
      sel <- c(sel, paste0(src$v, " AS ", nm))
      g <- if (!is.null(J$rid)) src$gather_src
      m <- if (!is.null(src$m)) paste0(nm, "m")
      if (!is.null(m)) {
        sel <- c(sel, paste0(src$m, " AS ", m))
      }
      wide <- isTRUE(src$wide)
      rule <- if (is.na(len %||% NA)) src$len_rule %||% "inner" else "fixed"
    } else {
      g <- NULL
      if (is.null(s$type)) {
        sqt_type(it$expr, jsc)
      }
      x <- sqt_x(
        eng,
        it$expr,
        jsc,
        line,
        from = J,
        hoist = TRUE,
        defer = TRUE,
        acc = acc,
        notes = notes
      )
      if (!is.null(x$bad)) {
        bads <- c(bads, x$bad)
        x$bad <- NULL
      }
      type <- s$type %||% if (x$t == "chr") "char" else "num"
      if ((type == "char") != (x$t == "chr")) {
        abort_unsupported("a PROC SQL SELECT item whose type differs from its value", line)
      }
      wide <- isTRUE(x$wide)
      m <- NULL
      if (type == "char") {
        sel <- c(sel, paste0(x$s, " AS ", nm))
        len <- s$len %||% it$length %||% x$len %||% NA_integer_
        rule <- if (!is.null(s$type)) {
          s$len_rule
        } else if (!is.null(x$len)) {
          "fixed"
        } else {
          "inner"
        }
        if (identical(rule, "first")) {
          # (a call with constant arguments: the length of its value,
          # trailing blanks included, from the function layer)
          v1 <- sql_eval(it$expr, sql_ctx(eng, sql_empty_rel(1L)))
          len <- max(1L, chr_bytes(v1[1]))
          rule <- "fixed"
        }
      } else {
        n <- sqt_num_cols(x)
        sel <- c(sel, paste0(n$v, " AS ", nm))
        if (!is.null(n$m)) {
          m <- paste0(nm, "m")
          sel <- c(sel, paste0(n$m, " AS ", m))
        }
        len <- s$len %||% 8L
        rule <- "fixed"
      }
    }
    col <- list(
      id = sql_new_id(eng),
      name = s$name,
      disp = s$disp,
      quals = character(),
      type = type,
      len = len,
      len_rule = rule,
      v = nm,
      m = m,
      wide = wide,
      gather_src = g
    )
    for (a in c("format", "informat", "label")) {
      if (!is.null(s[[a]])) col[[a]] <- s[[a]]
    }
    cols[[k]] <- col
  }
  J$sql <- sqt_layer_sql(J$sql, acc$hoists)
  if (length(bads)) {
    # (the checks of every item on the rows of the projection, in one scan)
    st <- sqt_state(eng)
    st$checks[[length(st$checks) + 1L]] <- list(
      from = sqt_corr_rows(J$sql, jsc, line),
      bad = paste0("(", paste(sprintf("coalesce(%s, FALSE)", bads), collapse = " OR "), ")"),
      line = line
    )
  }
  sqt_add_notes(eng, notes$sites, J$sql, jsc, line)
  keep <- c(sqt_sel(J$cols), J$rid)
  list(
    sql = sprintf(
      "SELECT _r%s%s FROM (%s) _p",
      if (length(sel)) paste0(", ", paste(sel, collapse = ", ")) else "",
      if (length(keep)) paste0(", ", paste(keep, collapse = ", ")) else "",
      J$sql
    ),
    cols = cols,
    n = NA_real_,
    jcols = J$cols,
    rid = J$rid
  )
}

# The key encodings of the output columns of `P`.
sqt_out_enc <- function(cols) unlist(lapply(cols, sqt_col_enc))

# DISTINCT: one row of each set of equal rows; `keep_input`: the first of
# them in input order (ORDER BY sorts later), else the rows sorted by all
# their columns.
sqt_distinct <- function(eng, P, keep_input) {
  enc <- sqt_out_enc(P$cols)
  if (!length(enc)) {
    enc <- "1"
  }
  part <- paste(enc, collapse = ", ")
  P$sql <- if (keep_input) {
    sprintf(
      "SELECT * FROM (%s) _d QUALIFY row_number() OVER (PARTITION BY %s ORDER BY _r) = 1",
      P$sql,
      part
    )
  } else {
    sprintf(
      "SELECT * EXCLUDE (_r), row_number() OVER (ORDER BY %s) AS _r FROM (SELECT * FROM (%s) _d0 QUALIFY row_number() OVER (PARTITION BY %s ORDER BY _r) = 1) _d",
      part,
      P$sql,
      part
    )
  }
  P$distinct <- TRUE
  P
}

# ORDER BY: the rows of `P` sorted by the keys; rows of equal keys in the
# order of PROC SQL's sort (heapsort ties, sort_heap.R), kept as they are
# when the input is already sorted by the keys (a table flagged sorted by
# them, a remerge or merge join by them).
sqt_order <- function(eng, P, order, J, jsc, shape, q, W, line, setop = FALSE) {
  osc <- if (!is.null(jsc)) sqt_scope(c(P$cols, jsc$cols), jsc$outer, jsc$items, allow_alias = TRUE)
  if (!is.null(osc)) {
    osc$aggs <- jsc$aggs
    osc$agg_cols <- jsc$agg_cols
    # (the output columns come first, but are not names here)
    osc$cols <- jsc$cols
    osc$names <- vapply(jsc$cols, function(c) c$name, "")
  }
  enc <- character()
  desc <- logical()
  hidden_w <- 0
  key_ids <- character()
  selected <- logical()
  not_sel <- FALSE
  for (o in order) {
    e <- o$expr
    k <- sql_item_position(e, "ORDER BY")
    if (!is.null(k) && (k < 1 || k > length(P$cols))) {
      abort_syntax(paste0("ORDER BY item ", k, " is out of range."), e$line)
    }
    if (is.null(k) && identical(e$node, "col") && is.null(e$table)) {
      hit <- which(vapply(P$cols, function(c) identical(c$name, e$name), logical(1)))
      if (length(hit)) k <- hit[1]
    }
    ke <- if (!is.null(k)) {
      key_ids <- c(
        key_ids,
        if (k <= length(shape$items %||% list()) && identical(shape$items[[k]]$expr$node, "col")) {
          sqt_col_id(shape$items[[k]]$expr, jsc)
        } else {
          NA_character_
        }
      )
      selected <- c(selected, TRUE)
      sqt_col_enc(P$cols[[k]])
    } else {
      if (setop) {
        abort_syntax("ORDER BY items of a set operation must be result columns or positions.", line)
      }
      sqt_type(e, osc)
      key_ids <- c(key_ids, sqt_col_id(e, osc))
      # a qualified column that is also a selected item (ORDER BY a.x with
      # SELECT a.x) counts as selected
      sel_col <- identical(e$node, "col") &&
        !is.null(e$table) &&
        any(vapply(
          shape$items %||% list(),
          function(it) {
            x <- it$expr
            identical(x$node, "col") &&
              identical(tolower(x$name), tolower(e$name)) &&
              identical(tolower(x$table %||% ""), tolower(e$table))
          },
          NA
        ))
      selected <- c(selected, FALSE)
      if (!sel_col) {
        not_sel <- TRUE
      }
      hidden_w <- hidden_w + 8
      sqt_key_enc(sqt_x(eng, e, osc, line, from = P))
    }
    d <- isTRUE(o$desc)
    enc <- c(enc, ke)
    desc <- c(desc, rep(d, length(ke)))
  }
  if (!setop && not_sel) {
    sql_event_msg(eng, "sql.order_not_selected")
  }
  # (a key with a subquery is computed first as a column of its own: DuckDB
  # takes no subquery with a window function in a window definition)
  hoist <- grepl("SELECT", enc, fixed = TRUE)
  excl <- "_r"
  if (any(hoist)) {
    ok_cols <- paste0("_ok", which(hoist))
    P$sql <- sprintf(
      "SELECT *, %s FROM (%s) _okq",
      paste(enc[hoist], "AS", ok_cols, collapse = ", "),
      P$sql
    )
    enc[hoist] <- ok_cols
    excl <- c(excl, ok_cols)
  }
  excl <- paste(excl, collapse = ", ")
  dir <- ifelse(desc, " DESC", "")
  okey <- paste0(enc, dir, collapse = ", ")
  finish <- function(ord_sql, P) {
    P$sql <- sprintf(
      "SELECT * EXCLUDE (%s), row_number() OVER (ORDER BY %s) AS _r FROM (%s) _o",
      excl,
      ord_sql,
      P$sql
    )
    P
  }
  # already in the order of the keys (a remerge or a merge join by them)
  ids <- P$sorted_ids
  if (
    !setop &&
      !is.null(ids) &&
      !any(desc) &&
      length(key_ids) <= length(ids) &&
      !anyNA(key_ids) &&
      identical(unname(key_ids), ids[seq_along(key_ids)])
  ) {
    P$unknown <- NULL
    return(P)
  }
  # one table flagged sorted by the keys: its order
  if (!setop && sqt_input_sorted(W, q, order, desc, key_ids, shape)) {
    P$unknown <- NULL
    return(finish(paste0(okey, ", _r"), P))
  }
  all_enc <- sqt_out_enc(P$cols)
  by_row <- isTRUE(P$distinct) && !any(desc) && all(selected)
  if (by_row) {
    P$unknown <- NULL
    return(finish(paste(c(paste0(enc, dir), all_enc), collapse = ", "), P))
  }
  rk <- sqt_get(
    eng,
    sprintf(
      "SELECT _r, dense_rank() OVER (ORDER BY %s) AS k, dense_rank() OVER (ORDER BY %s) AS k2 FROM (%s) _s ORDER BY _r",
      okey,
      paste(c(paste0(enc, dir), all_enc), collapse = ", "),
      P$sql
    ),
    line
  )
  k <- as.integer(rk$k)
  ties_differ <- anyDuplicated(k) > 0L && max(c(0L, rk$k2)) > max(c(0L, k))
  if (!ties_differ) {
    P$unknown <- NULL
    return(finish(paste0(okey, ", _r"), P))
  }
  if (!is.null(P$unknown)) {
    sql_abort_deferred(
      "join_order",
      paste0("the rows of ", P$unknown, " whose ORDER BY keys leave different rows equal"),
      line
    )
  }
  w <- hidden_w
  for (c in P$cols) {
    w <- w + if (identical(c$type, "char")) as.double(c$len %||% NA) else 8
  }
  if (setop || isTRUE(P$distinct) || !sort_heap_exact(length(k) * w)) {
    strict_gate(
      "the rows of a PROC SQL query whose ORDER BY (or GROUP BY without summary functions) keys leave different rows equal (their order; the row order may differ)",
      line,
      feature = "PROC SQL row order of a join or a remerge"
    )
    return(finish(paste0(okey, ", _r"), P))
  }
  o <- sort_heap_perm_ranks(k)
  pos <- integer(length(o))
  pos[o] <- seq_along(o)
  fp <- sqt_register(eng, data.frame(r = as.double(rk[["_r"]]), p = pos))
  P$sql <- sprintf(
    "SELECT _o.* EXCLUDE (%s), _hp.p AS _r FROM (%s) _o JOIN %s _hp ON _o._r = _hp.r",
    excl,
    P$sql,
    fp
  )
  P
}

# Is the one table of a query read in an order sorted by the ORDER BY keys
# (sql_order_input_sorted())?
sqt_input_sorted <- function(W, q, order, desc, key_ids, shape) {
  sb <- W$src$sortedby
  if (
    shape$grouped ||
      isTRUE(shape$group_order) ||
      length(q$from) != 1L ||
      !identical(q$from[[1]]$kind, "table") ||
      !isTRUE(W$src$sort_trusted) ||
      is.null(sb$vars) ||
      isTRUE(sb$nodupkey) ||
      isTRUE(sb$noduprec)
  ) {
    return(FALSE)
  }
  if (
    length(order) > length(sb$vars) ||
      any(vapply(order, function(o) isTRUE(o$desc), NA) != sb$descending[seq_along(order)])
  ) {
    return(FALSE)
  }
  if (anyNA(key_ids) || length(key_ids) != length(order)) {
    return(FALSE)
  }
  identical(tolower(unname(W$src$var_of[key_ids])), tolower(sb$vars[seq_along(order)]))
}

# Set operations -------------------------------------------------------------------

# A set operation: columns from sql_setop_shape(); UNION ALL and OUTER UNION
# concatenate (left rows, then right rows); UNION, EXCEPT, INTERSECT [ALL]
# compare rows by the SAS equality of every column (the key encoding) and
# give them sorted by all columns.
sqt_setop <- function(q, eng, outer, in_expr = FALSE) {
  line <- q$line
  a <- sqt_query(q$lhs, eng, outer)
  b <- sqt_query(q$rhs, eng, outer)
  shape <- sql_setop_shape(a$cols, b$cols, q)
  if (shape$widened) {
    sql_event_msg(eng, "sql.null_columns", op = toupper(q$op))
  }
  cols <- shape$cols
  out <- vector("list", length(cols))
  for (k in seq_along(cols)) {
    c <- cols[[k]]
    c$id <- sql_new_id(eng)
    c$v <- sqt_nm(eng)
    c$m <- if (c$type != "char") paste0(c$v, "m")
    c$wide <- FALSE
    out[[k]] <- c
  }
  # one branch's columns in the result's names (values, or missing values
  # where the branch has no such column)
  branch <- function(r, map, br) {
    sel <- character()
    for (k in seq_along(out)) {
      c <- out[[k]]
      j <- map[[k]]
      src <- if (!is.na(j)) r$cols[[j]]
      if (isTRUE(src$wide)) {
        out[[k]]$wide <<- TRUE
      }
      if (c$type == "char") {
        sel <- c(sel, paste0(if (is.null(src)) "''" else src$v, " AS ", c$v))
      } else {
        sel <- c(sel, paste0(if (is.null(src)) "CAST(NULL AS DOUBLE)" else src$v, " AS ", c$v))
        sel <- c(
          sel,
          paste0(
            if (is.null(src)) {
              "1"
            } else if (is.null(src$m)) {
              "CAST(NULL AS INTEGER)"
            } else {
              src$m
            },
            " AS ",
            c$m
          )
        )
      }
    }
    sprintf(
      "SELECT %s, %d AS _b, _r AS _br FROM (%s) _s%d",
      paste(sel, collapse = ", "),
      br,
      r$sql,
      br
    )
  }
  sa <- branch(a, shape$amap, 1L)
  sb <- branch(b, shape$bmap, 2L)
  concat <- q$op == "outer union" || (q$op == "union" && isTRUE(q$all))
  if (concat) {
    sql <- sprintf(
      "SELECT * EXCLUDE (_b, _br), row_number() OVER (ORDER BY _b, _br) AS _r FROM (%s UNION ALL %s) _u",
      sa,
      sb
    )
    unknown <- a$unknown %||% b$unknown
  } else {
    # the rows compared by their key encodings (numbers: rank of a missing
    # value, value + 0); each result row is the first of its equal rows
    # (left contributor first), its values kept as they are (-0)
    enc <- sqt_out_enc(out)
    part <- paste(enc, collapse = ", ")
    nums <- Filter(function(c) c$type != "char", out)
    if (isTRUE(q$all) && length(nums) && !in_expr) {
      # (which of 0 and -0 EXCEPT ALL and INTERSECT ALL keep is not known)
      chk <- paste(
        vapply(
          nums,
          function(c) {
            sprintf(
              "(bool_or(%1$s = 0 AND signbit(%1$s)) AND bool_or(%1$s = 0 AND NOT signbit(%1$s)))",
              c$v
            )
          },
          ""
        ),
        collapse = " OR "
      )
      mix <- sqt_get(
        eng,
        sprintf("SELECT coalesce(%s, FALSE) AS b FROM (%s UNION ALL %s) _z", chk, sa, sb),
        line
      )
      if (isTRUE(mix$b[1])) {
        abort_unsupported(
          paste0("PROC SQL ", toupper(q$op), " ALL of rows that are equal but for 0 and -0"),
          line
        )
      }
    }
    keep <- switch(
      paste(q$op, isTRUE(q$all)),
      "union FALSE" = "_rf = 1",
      "except FALSE" = "_b = 1 AND _c2 = 0 AND _rn = 1",
      "except TRUE" = "_b = 1 AND _rn <= _c1 - _c2",
      "intersect FALSE" = "_b = 1 AND _c2 > 0 AND _rn = 1",
      "intersect TRUE" = "_b = 1 AND _rn <= least(_c1, _c2)"
    )
    sql <- sprintf(
      paste0(
        "SELECT * EXCLUDE (_b, _br, _c1, _c2, _rn, _rf), row_number() OVER (ORDER BY %s) AS _r FROM (",
        "SELECT *, count(*) FILTER (WHERE _b = 1) OVER (PARTITION BY %s) AS _c1, ",
        "count(*) FILTER (WHERE _b = 2) OVER (PARTITION BY %s) AS _c2, ",
        "row_number() OVER (PARTITION BY %s, _b ORDER BY _br) AS _rn, ",
        "row_number() OVER (PARTITION BY %s ORDER BY _b, _br) AS _rf ",
        "FROM (%s UNION ALL %s) _u0) _u WHERE %s"
      ),
      part,
      part,
      part,
      part,
      part,
      sa,
      sb,
      keep
    )
    unknown <- NULL
  }
  rel <- list(sql = sql, cols = out, n = NA_real_, unknown = unknown)
  if (length(q$order) && !in_expr) {
    rel <- sqt_order(
      eng,
      rel,
      q$order,
      NULL,
      NULL,
      list(items = list()),
      q,
      NULL,
      line,
      setop = TRUE
    )
  }
  rel
}

# Running a query -------------------------------------------------------------------

# Keep only the output columns of `rel` (and its row order).
sqt_trim <- function(rel) {
  sel <- c(sqt_sel(rel$cols), rel$rid)
  rel$sql <- sprintf(
    "SELECT _r%s FROM (%s) _t",
    if (length(sel)) paste0(", ", paste(sel, collapse = ", ")) else "",
    rel$sql
  )
  rel
}

# The rows of relation `rel` in R (the result of a query: data, columns),
# the checks of `bad` rows run first.  A relation whose row order the rules
# do not decide fails loud when it has rows that differ.
sqt_fetch <- function(eng, rel, line, check = TRUE) {
  sqt_run_checks(eng, line)
  xs <- sql_xing(eng$s)
  # (columns copied unchanged from a member held in R: its row numbers are
  # fetched instead, sqt_gather_src())
  gat <- if (!is.null(rel$rid)) {
    which(vapply(rel$cols, function(c) !is.null(c$gather_src), NA, USE.NAMES = FALSE))
  } else {
    integer()
  }
  sel <- c(sqt_sel(if (length(gat)) rel$cols[-gat] else rel$cols), if (length(gat)) rel$rid)
  t0 <- proc.time()[["elapsed"]]
  res <- sqt_get(
    eng,
    sprintf(
      "SELECT %s FROM (%s) _f ORDER BY _r",
      if (length(sel)) paste(sel, collapse = ", ") else "_r",
      rel$sql
    ),
    line
  )
  n <- nrow(res)
  xs$fetch_s <- xs$fetch_s + proc.time()[["elapsed"]] - t0
  xs$fetch_calls <- xs$fetch_calls + 1
  xs$fetch_cells <- xs$fetch_cells + n * length(sel)
  rid <- if (length(gat)) res[[rel$rid]]
  for (k in gat) {
    g <- rel$cols[[k]]$gather_src
    res[[rel$cols[[k]]$v]] <- g$v[rid]
    if (!is.null(rel$cols[[k]]$m)) {
      res[[rel$cols[[k]]$m]] <- g$m[rid]
    }
  }
  xs$gather_cells <- xs$gather_cells + n * length(gat)
  if (check && !is.null(rel$unknown) && n > 1L) {
    enc <- sqt_out_enc(rel$cols)
    nd <- if (length(enc)) {
      sqt_get(
        eng,
        sprintf(
          "SELECT count(*) AS n FROM (SELECT DISTINCT %s FROM (%s) _u) _d",
          paste(enc, collapse = ", "),
          rel$sql
        ),
        line
      )$n
    } else {
      1
    }
    if (nd > 1) {
      sql_abort_deferred(
        "join_order",
        paste0("the rows of ", rel$unknown, " without ORDER BY"),
        line
      )
    }
  }
  cols <- rel$cols
  data <- vector("list", length(cols))
  trimmed <- vector("list", length(cols))
  t0 <- proc.time()[["elapsed"]]
  for (k in seq_along(cols)) {
    c <- cols[[k]]
    if (c$type == "char") {
      s <- res[[c$v]]
      if (anyNA(s)) {
        s[is.na(s)] <- ""
      }
      len <- c$len
      rule <- c$len_rule %||% "fixed"
      if (identical(rule, "first") && !is.null(c$m) && length(res[[c$m]])) {
        # (the length of the value with its trailing blanks)
        len <- max(1L, as.integer(res[[c$m]][1]))
      } else if (rule %in% c("first", "max")) {
        len <- sql_item_len_from_values(rule, s, len)
      } else if (is.null(len) || is.na(len)) {
        abort_unsupported(
          "the length of a PROC SQL character column taken from the values of a query in FROM or a subquery",
          line
        )
      }
      cols[[k]]$len <- len
      cols[[k]]$padded <- TRUE
      data[[k]] <- if (
        !is.null(c$gather_src$x) && identical(as.integer(len), as.integer(c$gather_src$ulen))
      ) {
        # (the stored values are the padded ones: sqt_gather_src())
        c$gather_src$x[rid]
      } else {
        sas_as_char(s, len)
      }
      trimmed[k] <- list(s)
    } else {
      v <- as.double(res[[c$v]])
      if (!is.null(c$m)) {
        m <- res[[c$m]]
        at <- which(!is.na(m))
        if (length(at)) {
          v[at] <- NA_real_
          sp <- at[m[at] != 1L]
          if (length(sp)) {
            v[sp] <- sas_missing_vec(c("_", "", LETTERS)[m[sp] + 1L])
          }
        }
      }
      data[[k]] <- v
    }
  }
  xs$pad_s <- xs$pad_s + proc.time()[["elapsed"]] - t0
  for (k in seq_along(cols)) {
    cols[[k]]$gather_src <- NULL
  }
  names(data) <- vapply(cols, `[[`, "", "id")
  list(
    data = sql_tibble(data, n),
    trimmed = trimmed,
    cols = cols,
    ordered = TRUE,
    remerge = isTRUE(rel$remerge)
  )
}

# The result of query `q` of a statement (sql_to_duck()).  `stmt`: the kind
# of statement whose query `q` is ("select", "create"; NULL for others).
sql_to_duck <- function(eng, q, line, check = TRUE, stmt = NULL) {
  saved <- eng$sqt
  saved_top <- eng$sql_top
  eng$sqt <- NULL
  eng$sql_top <- list(q = q, stmt = stmt)
  on.exit(
    {
      sqt_end(eng)
      eng$sqt <- saved
      eng$sql_top <- saved_top
    },
    add = TRUE
  )
  # (the top-level SELECT may take columns copied unchanged from R,
  # sqt_gather_rid())
  st <- sqt_state(eng)
  st$top <- !identical(q$node, "setop")
  rel <- sqt_trim(sqt_query(q, eng, NULL))
  sqt_fetch(eng, rel, line, check = check)
}

# The rows of WORK table `table` (UPDATE, DELETE) that condition `where`
# selects (all when NULL), and the values of `exprs` on them:
# list(idx, vals).
sql_to_duck_rows <- function(eng, table, alias, where, exprs, line) {
  saved <- eng$sqt
  eng$sqt <- NULL
  on.exit(
    {
      sqt_end(eng)
      eng$sqt <- saved
    },
    add = TRUE
  )
  src <- list(kind = "table", name = table, alias = alias, options = list(), line = line)
  rel <- sqt_table(src, eng, line)
  sc <- sqt_scope(rel$cols, NULL)
  if (!is.null(where)) {
    errs <- sql_new_errs()
    where <- sql_bind_cols(where, sql_named_cols(rel$cols), errs, "where")
    sql_raise_errs(errs, list(items = list()), NULL)
    rel <- sqt_filter(eng, rel, where, sc, line)
  }
  cols <- list(list(id = ".row", type = "num", v = "_r", m = NULL, len = 8L))
  sel <- character()
  for (k in seq_along(exprs)) {
    sqt_type(exprs[[k]], sc)
    x <- sqt_x(eng, exprs[[k]], sc, line, from = rel)
    nm <- sqt_nm(eng)
    if (x$t == "chr") {
      sel <- c(sel, paste0(x$s, " AS ", nm))
      cols[[k + 1L]] <- list(id = nm, type = "char", v = nm, len = NA_integer_, len_rule = "max")
    } else {
      n <- sqt_num_cols(x)
      sel <- c(sel, paste0(n$v, " AS ", nm), if (!is.null(n$m)) paste0(n$m, " AS ", nm, "m"))
      cols[[k + 1L]] <- list(
        id = nm,
        type = "num",
        v = nm,
        m = if (!is.null(n$m)) paste0(nm, "m"),
        len = 8L
      )
    }
  }
  q <- list(
    sql = sprintf(
      "SELECT _r%s FROM (%s) _u",
      if (length(sel)) paste0(", ", paste(sel, collapse = ", ")) else "",
      rel$sql
    ),
    cols = cols
  )
  res <- sqt_fetch(eng, q, line)
  vals <- lapply(cols[-1L], function(c) {
    v <- res$data[[c$id]]
    if (c$type == "char") chr_rtrim(v) else v
  })
  list(idx = as.integer(res$data[[".row"]]), vals = vals)
}
