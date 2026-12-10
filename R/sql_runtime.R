# PROC SQL run-time helpers: SQL-only expression functions, the DuckDB
# back end (join candidate pairs and grouped aggregation), and the SQL
# report (listing).

# Expression helpers ------------------------------------------------------------

# Exact equality keys of the columns `cols` (a list of vectors of `n` values):
# a data frame with one key column per character column (the values without
# trailing blanks) and two per numeric column, the number (NA when missing; 0
# and -0 are one value) and the missing-value code (-1 when not missing, else
# the rank of sas_miss_code(), so that ., ._ and .A-.Z stay distinct).  Rows
# are equal when all their key columns are equal value for value; compare
# them with vctrs (vec_group_id(), vec_match(), vec_duplicate_id()) or with
# IS NOT DISTINCT FROM in DuckDB, never through text.
sql_key_cols <- function(cols, n = if (length(cols)) length(cols[[1]]) else 0L) {
  out <- vector("list", 2L * length(cols))
  nm <- character(length(out))
  j <- 0L
  for (k in seq_along(cols)) {
    x <- cols[[k]]
    if (is.character(x)) {
      j <- j + 1L
      out[[j]] <- chr_rtrim(x)
      nm[j] <- paste0("k", k)
      next
    }
    x <- as.double(x)
    code <- sas_miss_code(x)
    miss <- !is.na(code)
    code[!miss] <- -1L
    x <- x + 0
    x[miss] <- NA_real_
    out[[j + 1L]] <- x
    out[[j + 2L]] <- code
    nm[j + 1:2] <- paste0("k", k, c("", "m"))
    j <- j + 2L
  }
  out <- stats::setNames(out[seq_len(j)], nm[seq_len(j)])
  vctrs::new_data_frame(out, n = as.integer(n))
}

# Group ids (1, 2, ... in order of first appearance) of the rows of a key
# frame from sql_key_cols(); without key columns all rows are equal.
sql_key_ids <- function(keys) {
  n <- vctrs::vec_size(keys)
  if (!length(keys)) {
    return(rep(1L, n))
  }
  as.vector(vctrs::vec_group_id(keys))
}

# TRUE for each row of a key frame equal to an earlier row.
sql_key_dup <- function(keys) {
  id <- sql_key_ids(keys)
  first <- vctrs::vec_unique_loc(id)
  dup <- rep(TRUE, length(id))
  dup[first] <- FALSE
  dup
}

#' @export
sas_f_sqlcase <- function(...) {
  a <- list(...)
  k <- length(a)
  els <- a[[k]]
  if (any(lengths(a) == 0)) {
    return(els[0])
  }
  n <- max(lengths(a))
  out <- rep_len(els, n)
  done <- rep(FALSE, n)
  for (j in seq(1L, k - 1L, by = 2L)) {
    hit <- rep_len(sas_true(a[[j]]), n) & !done
    if (any(hit)) {
      out[hit] <- rep_len(a[[j + 1L]], n)[hit]
    }
    done <- done | hit
  }
  out
}

#' @export
sas_f_sqlinlist <- function(x, ...) {
  vals <- list(...)
  res <- rep(FALSE, length(x))
  for (v in vals) {
    res <- res | sas_cmp(x, rep_len(v, length(x))) == 0L
  }
  as.numeric(res)
}

# A column operand of a truncated comparison (EQT, GTT ...) in PROC SQL.  In
# join criteria (`mode` "trim") the value counts without its trailing blanks,
# so that the shorter value sets the length of the comparison ('PQR' EQT a $4
# value 'PQ' is true; a blank value is not supported); otherwise ("pad") the
# value counts with the length of the column (a $4 value 'AB' EQT 'ABC' is
# false).
sql_trunc_operand <- function(x, mode, len = NULL, line = NA) {
  if (!is.character(x)) {
    return(x)
  }
  t <- chr_rtrim(x)
  t[is.na(t)] <- ""
  if (identical(mode, "pad")) {
    if (any(chr_wide(t))) {
      abort_unsupported(
        "a truncated comparison (EQT, GTT ...) in PROC SQL of a value with bytes outside ASCII",
        line
      )
    }
    return(paste0(t, strrep(" ", pmax(0L, as.integer(len) - nchar(t)))))
  }
  if (any(!nzchar(t))) {
    abort_unsupported(
      "a truncated comparison (EQT, GTT ...) in PROC SQL join criteria with a blank value",
      line
    )
  }
  t
}

#' @export
sas_f_sqllike <- function(x, pattern, escape = NULL) {
  n <- max(length(x), length(pattern))
  x <- rep_len(chr_rtrim(x), n)
  pattern <- rep_len(chr_rtrim(pattern), n)
  esc <- if (is.null(escape)) "" else chr_rtrim(escape)[1]
  pats <- unique(pattern)
  out <- logical(n)
  for (pt in pats) {
    cps <- strsplit(pt, "")[[1]]
    rx <- character()
    k <- 1L
    while (k <= length(cps)) {
      ch <- cps[k]
      if (nzchar(esc) && ch == esc && k < length(cps)) {
        rx <- c(rx, sql_rx_quote(cps[k + 1L]))
        k <- k + 2L
        next
      }
      rx <- c(
        rx,
        if (ch == "%") {
          ".*"
        } else if (ch == "_") {
          "."
        } else {
          sql_rx_quote(ch)
        }
      )
      k <- k + 1L
    }
    re <- paste0("^", paste(rx, collapse = ""), "$")
    sel <- pattern == pt
    out[sel] <- grepl(re, x[sel], perl = TRUE)
  }
  as.numeric(out)
}

sql_rx_quote <- function(ch) if (grepl("[][{}()*+?.\\\\^$|]", ch)) paste0("\\", ch) else ch

#' @export
sas_f_sqlquant <- function(x, values, op, quant) {
  f <- switch(
    op,
    "=" = sas_eq,
    "^=" = sas_ne,
    "<" = sas_lt,
    "<=" = sas_le,
    ">" = sas_gt,
    ">=" = sas_ge
  )
  n <- length(x)
  if (!length(values)) {
    return(rep(if (quant == "all") 1 else 0, n))
  }
  sql_set_check(x, values)
  # x compared with every value: = and ^= through the set of distinct values,
  # the order comparisons through the smallest or the largest value
  res <- if (op %in% c("=", "^=")) {
    hit <- sql_in_set(x, values)
    one <- sql_n_distinct(values) == 1L
    switch(
      paste(op, quant),
      "= any" = hit,
      "^= all" = !hit,
      "= all" = if (one) hit else rep(FALSE, n),
      "^= any" = if (one) !hit else rep(TRUE, n)
    )
  } else {
    p <- sql_extreme_pos(values)
    ext <- values[if (xor(op %in% c("<", "<="), quant == "all")) p[2] else p[1]]
    sas_true(f(x, ext))
  }
  as.numeric(res)
}

# The ERRORs of comparing `x` with each of `values` (the type of the values,
# subnormal numbers), raised once for the whole set.
sql_set_check <- function(x, values) {
  if (is.character(x) != is.character(values)) {
    abort_unsupported_construct("comparison between character and numeric values")
  }
  if (is.double(values) && (has_subnormal(x) || has_subnormal(values))) {
    abort_subnormal("a comparison")
  }
  invisible()
}

# Comparison keys under SAS equality: characters without trailing blanks
# (a missing character value is a blank); numbers as they are, missing
# values apart (`miss`: their missing-value codes).
sql_eq_keys <- function(v) {
  if (is.character(v)) {
    return(list(val = chr_rtrim(chr_blank_na(v)), miss = NULL))
  }
  v <- as.numeric(v)
  na <- is.na(v)
  list(val = v[!na], miss = sas_miss_code(v[na]), na = na)
}

# Is each `x` equal (as `=` compares) to one of `values`? (logical)
sql_in_set <- function(x, values) {
  n <- length(x)
  if (!length(values)) {
    return(rep(FALSE, n))
  }
  sql_set_check(x, values)
  kx <- sql_eq_keys(x)
  kv <- sql_eq_keys(values)
  if (is.character(x)) {
    return(match(kx$val, kv$val, 0L) > 0L)
  }
  hit <- logical(n)
  # (match() finds 0 for -0, as the comparison does)
  hit[!kx$na] <- match(kx$val, kv$val, 0L) > 0L
  hit[kx$na] <- match(kx$miss, kv$miss, 0L) > 0L
  hit
}

sql_n_distinct <- function(values) {
  k <- sql_eq_keys(values)
  length(unique(k$val)) + length(unique(k$miss))
}

# The positions of the smallest and the largest of `v` (not empty) in the
# order of the comparison operators: missing values lowest, by their
# missing-value codes; characters by byte as if padded with blanks.
sql_extreme_pos <- function(v) {
  if (is.character(v)) {
    o <- order(chr_order_key(chr_blank_na(v)), method = "radix")
    return(c(o[1], o[length(o)]))
  }
  na <- is.na(v)
  if (!any(na)) {
    return(c(which.min(v), which.max(v)))
  }
  code <- rep(NA_integer_, length(v))
  code[na] <- sas_miss_code(v[na])
  lo <- which.min(code)
  hi <- if (all(na)) which.max(code) else which.max(v)
  c(lo, hi)
}

#' @export
sas_f_sqlmonotonic <- function() as.numeric(seq_len(get(".sql_n", envir = parent.frame())))

fn_table <- utils::modifyList(
  fn_table,
  list(
    sqlcase = fn_spec("num", 3, Inf),
    sqlinlist = fn_spec("num", 2, Inf),
    sqllike = fn_spec("num", 2, 3),
    sqlmonotonic = fn_spec("num", 0)
  )
)

# DuckDB back end ---------------------------------------------------------------
# One in-memory DuckDB database per R process, opened on first use and shared
# by the sessions (opening a database takes 130-250 ms, a connection a few ms).
# Each session has its own connection (`SasSession$sql`), opened on first use
# and closed by SasSession$close() (end of a throw-away sas_run() session,
# sas_session_close() or garbage collection): the data frames a session
# registers, its temporary tables and its macros belong to its connection
# alone and go with it.

sql_duck_db <- new.env(parent = emptyenv())

# (a connection of its own keeps the database open: closing the last
# connection of a DuckDB database closes the database)
sql_duck_driver <- function() {
  if (is.null(sql_duck_db$keep) || !DBI::dbIsValid(sql_duck_db$keep)) {
    drv <- suppressMessages(duckdb::duckdb(dbdir = ":memory:"))
    sql_duck_db$keep <- DBI::dbConnect(drv)
    # (one thread: a setting of the database, not of a connection, made once)
    DBI::dbExecute(sql_duck_db$keep, "SET threads = 1")
    sql_duck_db$drv <- drv
  }
  sql_duck_db$drv
}

sql_duck <- function(eng) {
  sql <- eng$session$sql
  if (is.null(sql$con)) {
    # (the connection a closed session left, sql_duck_close(), or a new one)
    drv <- sql_duck_driver()
    con <- sql_duck_db$idle
    sql_duck_db$idle <- NULL
    if (is.null(con) || !identical(sql_duck_db$idle_drv, drv) || !DBI::dbIsValid(con)) {
      con <- DBI::dbConnect(drv)
    }
    sql$con <- con
  }
  sql$con
}

# Unregister every frame session SQL environment `sql` registered on `con`:
# TRUE when none is left.
sql_duck_unregister_all <- function(sql, con) {
  live <- sql$live
  if (is.null(live)) {
    return(TRUE)
  }
  for (nm in ls(live, all.names = TRUE, sorted = FALSE)) {
    ok <- tryCatch(
      {
        sql_duck_unregister(con, nm, sql)
        TRUE
      },
      error = function(e) FALSE
    )
    if (!ok) {
      return(FALSE)
    }
  }
  length(ls(live, all.names = TRUE)) == 0L
}

# The result of query `sql` (with the values `params` of its `?`) as a data
# frame.  The statements of the routed shapes are prepared once per connection
# and text and run again with new values: DBI's dbGetQuery() prepares the
# statement and builds its result objects each time, which is most of the
# cost of a query on a small table.  The calls are DuckDB's own (the R
# package's internal interface, the one its DBI methods call); without them
# (another version of duckdb) the query goes through DBI.  A cached statement
# names the registrations it reads (sasonr_w<n>, never used again for
# another version): sql_duck_forget() releases it with them.
#
# `entry`: the one registration entry `sql` reads (a WHERE over one table).
# Its first query, while it is not registered with DuckDB, reads its frame
# as a relation instead (sql_duck_get_once()); a second query registers it.
sql_duck_get <- function(eng, sql, params = list(), entry = NULL) {
  con <- sql_duck(eng)
  if (!is.null(entry) && !isTRUE(entry$on_duck) && !isTRUE(entry$queried)) {
    res <- sql_duck_get_once(eng, con, entry, sql, params)
    if (!is.null(res)) {
      return(res)
    }
  }
  if (length(eng$session$sql$reg_wait)) {
    sql_duck_reg_wait(eng)
  }
  api <- sql_duck_api()
  if (is.null(api)) {
    return(
      if (length(params)) DBI::dbGetQuery(con, sql, params = params) else DBI::dbGetQuery(con, sql)
    )
  }
  s <- eng$session$sql
  cache <- s$stmts
  if (is.null(cache)) {
    cache <- new.env(parent = emptyenv())
    s$stmts <- cache
    s$stmt_n <- 0L
  }
  st <- cache[[sql]]
  if (is.null(st)) {
    # (bounded: past 256 statements the cache starts again)
    if (s$stmt_n >= 256L) {
      sql_duck_release_stmts(s)
      cache <- s$stmts <- new.env(parent = emptyenv())
    }
    st <- api$prepare(con@conn_ref, enc2utf8(sql), emptyenv())
    assign(sql, st, envir = cache)
    s$stmt_n <- s$stmt_n + 1L
  }
  if (is.null(s$opts)) {
    s$opts <- api$convert(con@convert_opts, arrow = FALSE)
  }
  if (st$n_param == 0L) {
    return(api$execute(st$ref, s$opts))
  }
  params <- lapply(params, function(v) if (is.character(v)) enc2utf8(v) else v)
  out <- api$bind(st$ref, params, s$opts)
  out[[1]]
}

# The first query of registration entry `e` (sql_duck_get()), or NULL when
# it is not made this way.  A table queried once in a session (a statement,
# or one run of statements, sql_duck_scan()) costs one registration, one
# prepared statement and one unregistration; read as a relation it costs a
# relation over its frame and one query, whose constants are written into
# its text as literals (a double by its 17 significant digits, read back
# exactly; character values are printable ASCII, sql_duck_chr_ok()).  The
# temporary view the query leaves names the frame (DuckDB does not keep the
# frame alive): it is dropped at once.
sql_duck_get_once <- function(eng, con, e, sql, params) {
  api <- sql_duck_api()
  if (is.null(api$rel_from_df) || is.null(e$vecs) || is.null(e$phys) || isTRUE(e$dead)) {
    return(NULL)
  }
  # (numbered parameters $1, $2, ... of a computed condition,
  # sql_duck_param(): the text between them and their numbers)
  numbered <- grepl("$", sql, fixed = TRUE)
  if (numbered) {
    m <- gregexpr("\\$[0-9]+", sql)[[1]]
    if (m[1] < 0L) {
      return(NULL)
    }
    idx <- as.integer(substring(sql, m + 1L, m + attr(m, "match.length") - 1L))
    parts <- substring(sql, c(1L, m + attr(m, "match.length")), c(m - 1L, nchar(sql)))
    if (anyNA(idx) || !identical(sort(unique(idx)), seq_along(params))) {
      return(NULL)
    }
  } else {
    parts <- strsplit(paste0(sql, " "), "?", fixed = TRUE)[[1]]
    if (length(parts) != length(params) + 1L) {
      return(NULL)
    }
  }
  lit <- character(length(params))
  for (k in seq_along(params)) {
    v <- params[[k]]
    if (is.character(v) && length(v) == 1L && !is.na(v)) {
      lit[k] <- paste0("'", gsub("'", "''", v, fixed = TRUE), "'")
    } else if (is.double(v) && length(v) == 1L && is.finite(v)) {
      lit[k] <- sprintf("CAST('%.17g' AS DOUBLE)", v)
    } else {
      return(NULL)
    }
  }
  # (the table's name is replaced before the constants go in, so a constant
  # that contains it is left as it is)
  parts <- gsub(paste0("\\b", e$phys, "\\b"), "_", parts, perl = TRUE)
  if (numbered) {
    lit <- lit[idx]
  }
  text <- trimws(paste0(c(rbind(parts, c(lit, ""))), collapse = ""), "right")
  s <- eng$session$sql
  if (is.null(s$rel_opts)) {
    o <- con@convert_opts
    o$experimental <- FALSE
    s$rel_opts <- o
  }
  df <- vctrs::new_data_frame(e$vecs, n = length(e$vecs$r0))
  sql_duck_register_check(df)
  e$queried <- TRUE
  rel <- api$rel_from_df(con@conn_ref, df, s$rel_opts)
  on.exit(api$unregister(con@conn_ref, "_"))
  api$rel_sql(rel, enc2utf8(text))
}

# DuckDB's internal calls (sql_duck_get()), or NULL.
sql_duck_api <- function() {
  api <- sql_duck_db$api
  if (is.null(api)) {
    ns <- asNamespace("duckdb")
    fns <- c(
      prepare = "rapi_prepare",
      bind = "rapi_bind",
      execute = "rapi_execute",
      release = "rapi_release",
      convert = "duckdb_convert_opts_impl"
    )
    api <- new.env(parent = emptyenv())
    api$ok <- all(vapply(fns, exists, logical(1), envir = ns, inherits = FALSE)) &&
      identical(names(formals(ns$rapi_prepare)), c("conn", "query", "env")) &&
      identical(names(formals(ns$rapi_bind)), c("stmt", "params", "convert_opts")) &&
      identical(names(formals(ns$rapi_execute)), c("stmt", "convert_opts"))
    if (api$ok) {
      for (k in names(fns)) {
        api[[k]] <- get(fns[[k]], envir = ns, inherits = FALSE)
      }
      # registration of data frames (sql_duck_register())
      reg <- c(register = "rapi_register_df", unregister = "rapi_unregister_df")
      if (
        all(vapply(reg, exists, logical(1), envir = ns, inherits = FALSE)) &&
          identical(
            names(formals(ns$rapi_register_df)),
            c("conn", "name", "value", "convert_opts", "overwrite")
          ) &&
          identical(names(formals(ns$rapi_unregister_df)), c("conn", "name"))
      ) {
        for (k in names(reg)) {
          api[[k]] <- get(reg[[k]], envir = ns, inherits = FALSE)
        }
        # a relation over a data frame and a query of it
        # (sql_duck_get_once())
        rel <- c(rel_from_df = "rapi_rel_from_df", rel_sql = "rapi_rel_sql")
        if (
          all(vapply(rel, exists, logical(1), envir = ns, inherits = FALSE)) &&
            identical(names(formals(ns$rapi_rel_from_df)), c("con", "df", "convert_opts")) &&
            identical(names(formals(ns$rapi_rel_sql)), c("rel", "sql"))
        ) {
          for (k in names(rel)) {
            api[[k]] <- get(rel[[k]], envir = ns, inherits = FALSE)
          }
        }
      }
    }
    sql_duck_db$api <- api
  }
  if (isTRUE(api$ok)) api
}

# Register data frame `df` as `name` on the session's connection (`s`: its
# SQL environment), and unregister it.  The frames registered here hold only
# integer, double and character columns (ASCII or UTF-8 text, no NA) under
# ASCII names, for which
# duckdb_register()'s conversions (UTF-8 names and strings, factors, POSIXlt)
# change nothing: DuckDB's own call is made directly (its R wrapper costs
# about as much as the registration).  Without that call (another version of
# duckdb): duckdb_register().
sql_duck_register <- function(s, con, name, df) {
  # (the names registered and not unregistered yet: sql_duck_close())
  if (is.null(s$live)) {
    s$live <- new.env(parent = emptyenv())
  }
  api <- sql_duck_api()
  if (is.null(api$register)) {
    duckdb::duckdb_register(con, name, df)
    assign(name, TRUE, envir = s$live)
    return(invisible(TRUE))
  }
  if (is.null(s$reg_opts)) {
    s$reg_opts <- api$convert(con@convert_opts, experimental = FALSE)
  }
  sql_duck_register_check(df)
  api$register(con@conn_ref, enc2utf8(name), df, s$reg_opts, FALSE)
  assign(name, TRUE, envir = s$live)
  invisible(TRUE)
}

# The frames registered directly hold no conversion duckdb_register() would
# make (sql_duck_register()): character columns of ASCII or UTF-8 values
# without NA (sql_duck_col_info() keeps any other column out of a
# registration), integer
# and double columns.  Checked on each registration (once per distinct value
# of a character column); anything else is an internal error, not a frame
# DuckDB reads with other values.
sql_duck_register_check <- function(df) {
  for (x in df) {
    ok <- if (is.character(x)) {
      u <- vctrs::vec_unique(x)
      enc <- Encoding(u)
      !anyNA(u) && all(enc == "unknown" | enc == "UTF-8") && all(validUTF8(u))
    } else {
      is.integer(x) || is.double(x)
    }
    if (!ok || is.object(x)) {
      rlang::abort(
        "internal error: a PROC SQL frame registered with DuckDB has a column it cannot read as it is"
      )
    }
  }
  invisible()
}

sql_duck_unregister <- function(con, name, s = NULL) {
  api <- sql_duck_api()
  if (is.null(api$unregister)) {
    duckdb::duckdb_unregister(con, name)
  } else {
    api$unregister(con@conn_ref, enc2utf8(name))
  }
  if (!is.null(s$live) && exists(name, envir = s$live, inherits = FALSE)) {
    rm(list = name, envir = s$live)
  }
  invisible(TRUE)
}

# Release the cached statements of a session (`s`: its SQL environment);
# with `phys`, only those that read the registration `phys`.
sql_duck_release_stmts <- function(s, phys = NULL) {
  cache <- s$stmts
  api <- sql_duck_api()
  if (is.null(cache) || is.null(api)) {
    return(invisible())
  }
  keys <- ls(cache, all.names = TRUE, sorted = FALSE)
  if (!is.null(phys)) {
    keys <- keys[grepl(paste0("\\b", phys, "\\b"), keys)]
  }
  for (k in keys) {
    try(api$release(cache[[k]]$ref), silent = TRUE)
  }
  rm(list = keys, envir = cache)
  s$stmt_n <- length(cache)
  invisible()
}

# `sql`: the SQL back-end environment of a session.
#
# `reuse`: the connection, once every frame the session registered is
# unregistered, is kept for the next session that opens one (at most one
# kept; opening a connection costs a few ms, as much as the queries of a
# short program).  Not from a finalizer (garbage collection may run inside a
# DuckDB call).
sql_duck_close <- function(sql, reuse = FALSE) {
  sql_duck_release_stmts(sql)
  sql$stmts <- NULL
  sql$opts <- NULL
  sql$reg_opts <- NULL
  if (!is.null(sql$con)) {
    con <- sql$con
    sql$con <- NULL
    # (a connection closed already, by garbage collection: no warning)
    if (DBI::dbIsValid(con)) {
      if (!(reuse && is.null(sql_duck_db$idle) && sql_duck_unregister_all(sql, con))) {
        try(DBI::dbDisconnect(con), silent = TRUE)
      } else {
        sql_duck_db$idle <- con
        sql_duck_db$idle_drv <- sql_duck_db$drv
      }
    }
  }
  sql$live <- NULL
  # (also the entries named but not registered yet: sql_duck_reg_wait())
  sql$reg <- NULL
  sql$reg_wait <- NULL
  invisible()
}

sql_duck_query <- function(eng, frames, sql) {
  con <- sql_duck(eng)
  # (set before the first registration: a registration that fails leaves no
  # frame on the connection, which the next session may take over)
  on.exit(
    for (nm in names(frames)) {
      try(duckdb::duckdb_unregister(con, nm), silent = TRUE)
    }
  )
  for (nm in names(frames)) {
    duckdb::duckdb_register(con, nm, frames[[nm]], overwrite = TRUE)
  }
  DBI::dbGetQuery(con, sql)
}

# Candidate row pairs of an equi-join: missing values match missing values,
# character keys compare without trailing blanks.
sql_duck_pairs <- function(eng, lkeys, rkeys) {
  nl <- if (length(lkeys)) length(lkeys[[1]]) else 0L
  nr <- if (length(rkeys)) length(rkeys[[1]]) else 0L
  if (nl == 0 || nr == 0) {
    return(list(l = integer(), r = integer()))
  }
  # the caller checked that each pair of keys has one type
  L <- sql_key_cols(unname(lkeys), nl)
  R <- sql_key_cols(unname(rkeys), nr)
  kn <- names(L)
  L <- vctrs::vec_cbind(data.frame(rid = seq_len(nl)), L)
  R <- vctrs::vec_cbind(data.frame(rid = seq_len(nr)), R)
  on <- paste(sprintf("l.%s IS NOT DISTINCT FROM r.%s", kn, kn), collapse = " AND ")
  res <- sql_duck_query(
    eng,
    list(sasonr_l = L, sasonr_r = R),
    paste0(
      "SELECT l.rid AS lr, r.rid AS rr FROM sasonr_l l JOIN sasonr_r r ON ",
      on,
      " ORDER BY lr, rr"
    )
  )
  list(l = vctrs::vec_cast(res$lr, integer()), r = vctrs::vec_cast(res$rr, integer()))
}

sql_agg_sql <- function(fn, col, distinct) {
  d <- if (distinct) "DISTINCT " else ""
  switch(
    fn,
    count = ,
    freq = ,
    n = if (is.null(col)) "count(*)" else sprintf("count(%s%s)", d, col),
    sum = sprintf("sum(%s%s)", d, col),
    avg = ,
    mean = sprintf("avg(%s%s)", d, col),
    min = sprintf("min(%s)", col),
    max = sprintf("max(%s)", col),
    nmiss = sprintf("count(*) - count(%s)", col),
    std = sprintf("stddev_samp(%s%s)", d, col),
    var = sprintf("var_samp(%s%s)", d, col),
    range = sprintf("max(%s) - min(%s)", col, col),
    uss = sprintf("sum(%s * %s)", col, col),
    css = sprintf(
      "CASE WHEN count(%s) = 0 THEN NULL WHEN count(%s) = 1 THEN 0 ELSE var_samp(%s) * (count(%s) - 1) END",
      col,
      col,
      col,
      col
    ),
    cv = sprintf("100 * stddev_samp(%s) / avg(%s)", col, col),
    stderr = sprintf("stddev_samp(%s) / sqrt(count(%s))", col, col),
    sumwgt = sprintf("CASE WHEN count(%s) = 0 THEN NULL ELSE count(%s) END", col, col),
    median = sprintf("median(%s)", col),
    abort_unsupported(paste0("summary function ", toupper(fn), "()"))
  )
}

# Grouped aggregation: `gid` group of each row (1..G), `aggs` list of
# list(fn, arg (vector or NULL for *), distinct). Returns a list of vectors of
# length G.  `order_known`: the rows are in the order in which they are read
# (see sql_select()); otherwise order-dependent statistics fail loud unless
# their value does not depend on the order.
sql_duck_aggregate <- function(eng, gid, G, aggs, order_known = TRUE, line = NULL) {
  if (length(aggs) == 0) {
    return(list())
  }
  # DISTINCT is taken by COUNT / N / FREQ and SUM in DuckDB, by the moments
  # in R (sql_r_moment()) and does not change MIN, MAX or RANGE; other
  # summary functions with DISTINCT are not implemented
  for (a in aggs) {
    if (isTRUE(a$distinct) && a$fn %in% c("median", "nmiss", "sumwgt")) {
      abort_unsupported(paste0("PROC SQL ", toupper(a$fn), "(DISTINCT ...)"), line)
    }
  }
  cols <- list(g = vctrs::vec_cast(gid, integer()))
  exprs <- character()
  for (k in seq_along(aggs)) {
    a <- aggs[[k]]
    if (sql_agg_in_r(a) || sql_agg_chr_extreme(a) || sql_agg_median_in_r(a)) {
      next
    }
    cn <- NULL
    if (!is.null(a$arg)) {
      cn <- paste0("a", k)
      v <- a$arg
      if (is.character(v)) {
        v <- chr_rtrim(v)
        v[v == ""] <- NA_character_
        if (!a$fn %in% c("count", "freq", "n", "nmiss", "min", "max")) {
          abort_syntax(paste0(
            "The ",
            toupper(a$fn),
            " summary function requires a numeric argument."
          ))
        }
      } else {
        v[is.na(v)] <- NA_real_
      }
      cols[[cn]] <- v
    }
    exprs <- c(exprs, paste0(sql_agg_sql(a$fn, cn, isTRUE(a$distinct)), " AS v", k))
  }
  # only the statistics that are not computed in R go to DuckDB
  res <- NULL
  if (length(exprs)) {
    frame <- as.data.frame(cols, stringsAsFactors = FALSE)
    res <- sql_duck_query(
      eng,
      list(sasonr_g = frame),
      paste0("SELECT g, ", paste(exprs, collapse = ", "), " FROM sasonr_g GROUP BY g")
    )
  }
  out <- lapply(seq_along(aggs), function(k) {
    a <- aggs[[k]]
    sql_stat_gate(a$fn, line)
    if (sql_agg_in_r(a)) {
      return(sql_r_moment(
        a$fn,
        as.numeric(a$arg),
        gid,
        G,
        order_known && !isTRUE(a$distinct),
        isTRUE(a$distinct),
        line
      ))
    }
    if (sql_agg_chr_extreme(a)) {
      return(sql_r_chr_extreme(a$fn, a$arg, gid, G))
    }
    v <- if (sql_agg_median_in_r(a)) {
      sql_r_median(as.numeric(a$arg), gid, G)
    } else {
      res[[paste0("v", k)]]
    }
    full <- if (is.character(v)) rep(NA_character_, G) else rep(NA_real_, G)
    if (!is.character(v)) {
      # an overflow is not supported in PROC SQL: fail loud, never a silent missing value
      v <- stats_finite_check(as.numeric(v), "a PROC SQL summary function result")
      if (has_subnormal(v)) {
        abort_subnormal(paste0("PROC SQL ", sql_stat_name(a$fn), "()"), line)
      }
    }
    if (sql_agg_median_in_r(a)) {
      full <- v
    } else {
      full[res$g] <- v
    }
    if (aggs[[k]]$fn %in% c("count", "freq", "n", "nmiss")) {
      full[is.na(full)] <- 0
    }
    if (a$fn == "median" && is.numeric(a$arg) && any(full %in% 0)) {
      negz <- tapply(a$arg %in% 0 & 1 / a$arg < 0, factor(gid, levels = seq_len(G)), any)
      if (any(negz & full %in% 0)) {
        abort_unsupported(
          "PROC SQL MEDIAN() of 0 for data that contain both 0 and -0 (sign of the result not determined)",
          line
        )
      }
    }
    full
  })
  out
}

sql_moment_fns <- c("sum", "avg", "mean", "std", "var", "css", "cv", "stderr", "uss")

# Is the summary function `a` computed in R by sql_r_moment()?  The moments of
# numbers are (stats_exact.R; DuckDB accumulates differently).
sql_agg_in_r <- function(a) a$fn %in% sql_moment_fns && is.numeric(a$arg)

# Is `a` MIN() or MAX() of character values?  They are found in R: character
# values compare as if padded with blanks (chr_order_key()).
sql_agg_chr_extreme <- function(a) a$fn %in% c("min", "max") && is.character(a$arg)

# MIN() / MAX() of the character values `v` per group (blank values are
# missing and ignored; a group without a value gets NA).  One radix order.
sql_r_chr_extreme <- function(fn, v, gid, G) {
  out <- rep(NA_character_, G)
  v <- chr_rtrim(v)
  idx <- which(!is.na(v) & nzchar(v))
  if (!length(idx)) {
    return(out)
  }
  o <- idx[order(
    gid[idx],
    chr_order_key(v[idx]),
    decreasing = c(FALSE, fn == "max"),
    method = "radix"
  )]
  first <- o[!duplicated(gid[o])]
  out[gid[first]] <- v[first]
  out
}

# Is `a` MEDIAN() of numbers?  It is found in R (sql_r_median()).
sql_agg_median_in_r <- function(a) a$fn == "median" && is.numeric(a$arg)

# The PROC SQL summary MEDIAN() of the numbers `v` per group (`gid` in 1..G;
# missing values are ignored; a group without a value gets NA).  With an even
# count the two middle values `lo` and `hi` give `lo + (hi - lo) / 2`, which
# differs from `(lo + hi) / 2` (the DATA step MEDIAN() function) in the last
# bit for some values and does not overflow for large ones.  One radix order.
sql_r_median <- function(v, gid, G) {
  out <- rep(NA_real_, G)
  keep <- which(!is.na(v) & !is.na(gid))
  if (!length(keep)) {
    return(out)
  }
  o <- keep[order(gid[keep], v[keep], method = "radix")]
  y <- v[o]
  sz_all <- tabulate(gid[o], nbins = G)
  grp <- which(sz_all > 0L)
  sz <- sz_all[grp]
  st <- cumsum(c(1L, sz))[seq_along(sz)]
  lo <- y[st + (sz - 1L) %/% 2L]
  hi <- y[st + sz %/% 2L]
  out[grp] <- lo + (hi - lo) / 2
  out
}

# PROC statistics registry name of a summary function
sql_stat_name <- function(fn) switch(fn, avg = "MEAN", count = , freq = "N", toupper(fn))

sql_stat_gate <- function(fn, line) proc_stat_check("SQL", sql_stat_name(fn), line)

# The moment statistic `fn` (sql_moment_fns) of the numbers `v` per group
# (`gid` in 1..G; missing values are ignored; a group without a value gets
# NA).  A few groups (at most 64, often long: treatment arms) one at a time
# (sql_r_moment_each()), more groups all at once (sql_r_moment_all()).
sql_r_moment <- function(fn, v, gid, G, order_known = TRUE, distinct = FALSE, line = NULL) {
  out <- if (G <= 64L) {
    sql_r_moment_each(fn, v, gid, G, order_known, distinct, line)
  } else {
    sql_r_moment_all(fn, v, gid, G, order_known, distinct, line)
  }
  # an overflowed SUM of two values is missing (the sum of 1e308 and 1e308);
  # other overflows are not supported and fail loud
  if (fn == "sum" && !distinct) {
    two <- tabulate(gid[!is.na(v)], nbins = G) == 2L
    out[is.infinite(out) & two] <- NA_real_
  }
  # a result below the smallest normal number: not known
  if (has_subnormal(out)) {
    abort_subnormal(paste0("PROC SQL ", sql_stat_name(fn), "()"), line)
  }
  stats_finite_check(out, "a PROC SQL summary function result")
}

# sql_r_moment() group by group: the one-group kernel stats_sql_moment().
sql_r_moment_each <- function(fn, v, gid, G, order_known, distinct, line) {
  out <- rep(NA_real_, G)
  gated <- FALSE
  idx <- split(seq_along(v), factor(gid, levels = seq_len(G)))
  for (g in seq_len(G)) {
    x <- v[idx[[g]]]
    x <- x[!is.na(x)]
    if (distinct) {
      x <- sort(unique(x))
    }
    if (length(x) == 0) {
      next
    }
    if (fn != "sum" && !stats_fma_range_ok(x)) {
      sql_moment_range_fail(fn, line)
    }
    if (!order_known && !gated && !stats_order_free(fn, x)) {
      sql_moment_order_gate(fn, line)
      gated <- TRUE
    }
    out[g] <- stats_sql_moment(fn, x)
  }
  out
}

# sql_r_moment() of all groups at once (stats_sql_moment_grouped()); the
# groups that can fail loud, and the first group whose result depends on an
# unknown order, are taken one at a time in group order, so the errors and
# the strict gate come exactly as from sql_r_moment_each().
sql_r_moment_all <- function(fn, v, gid, G, order_known, distinct, line) {
  out <- rep(NA_real_, G)
  keep <- which(!is.na(v) & !is.na(gid) & gid >= 1 & gid <= G)
  if (distinct) {
    # sort(unique(x)) per group: a stable order keeps the first of equal
    # values (0 and -0 are equal)
    o <- keep[order(gid[keep], v[keep], method = "radix")]
    n <- length(o)
    if (n > 1L) {
      g <- gid[o]
      y <- v[o]
      o <- o[c(TRUE, g[-1L] != g[-n] | y[-1L] != y[-n])]
    }
  } else {
    o <- keep[order(gid[keep], method = "radix")]
  }
  if (length(o)) {
    y <- v[o]
    sz_all <- tabulate(gid[o], nbins = G)
    grp <- which(sz_all > 0L)
    sz <- sz_all[grp]
    st <- cumsum(c(1L, sz))[seq_along(sz)]
    nk <- length(sz)
    # the groups taken one at a time (by position in grp): those the grouped
    # kernel flags
    res <- stats_sql_moment_grouped(fn, y, st, sz)
    out[grp] <- res$value
    one <- rep(FALSE, nk)
    one[res$bad] <- TRUE
    range_bad <- rep(FALSE, nk)
    if (fn != "sum") {
      ax <- abs(y)
      el <- !(ax == 0 | (ax >= 1e-140 & ax <= 1e140))
      range_bad[rep.int(seq_len(nk), sz)[el]] <- TRUE
    }
    gate <- rep(FALSE, nk)
    if (!order_known) {
      g1 <- which(!stats_order_free_grouped(fn, y, st, sz))[1L]
      if (!is.na(g1)) {
        gate[g1] <- TRUE
      }
    }
    for (k in which(one | range_bad | gate)) {
      if (range_bad[k]) {
        sql_moment_range_fail(fn, line)
      }
      if (gate[k]) {
        sql_moment_order_gate(fn, line)
      }
      if (one[k]) {
        out[grp[k]] <- stats_sql_moment(fn, y[st[k] + seq_len(sz[k]) - 1L])
      }
    }
  }
  out
}

sql_moment_range_fail <- function(fn, line) {
  abort_unsupported(
    paste0(
      "PROC SQL ",
      sql_stat_name(fn),
      "() of values beyond 1E140 or below 1E-140 in magnitude"
    ),
    line
  )
}

# PROC SQL's internal sort does not keep the order of equal keys, so the
# order of summation is not known: approximate, through the strict gate;
# without strict mode the values are summed in the order of the rows here
sql_moment_order_gate <- function(fn, line) {
  strict_gate(
    paste0(
      "PROC SQL ",
      sql_stat_name(fn),
      "() of rows without a defined order ",
      "(GROUP BY on a data set not sorted by the group columns, a join, a view or DISTINCT) ",
      "is approximate: the result depends on the summation order, and the rows are summed ",
      "in the order in which sasonr holds them"
    ),
    line,
    feature = paste0("PROC SQL ", sql_stat_name(fn), "() of rows without a defined order"),
    fields = list(
      kind = "order",
      name = sql_stat_name(fn),
      status = "approximate",
      context = "sql"
    )
  )
}

# Listing -------------------------------------------------------------------------

sql_col_width <- function(c) {
  if (!is.null(c$format)) {
    w <- c$format$w
    if (is.na(w)) {
      w <- fmt_width(c$format, c$type == "char")
    }
    if (!is.na(w)) return(vctrs::vec_cast(w, integer()))
  }
  if (c$type == "char") vctrs::vec_cast(c$len, integer()) else 8L
}

# A column header wider than its column is split in two at an underscore
# (kept on the first line) or a blank, choosing the split with the shortest
# longer line (the later one on ties); the column is widened to what remains.
sql_header_lines <- function(h, width) {
  n <- nchar(h)
  if (n <= width) {
    return(list(lines = h, width = width))
  }
  # a label with blanks wraps word by word at the width of the column or of
  # its longest word ("Number of Physical Observations" over 12: three
  # lines)
  if (grepl(" ", h, fixed = TRUE) && !grepl("_", h, fixed = TRUE) && width > 0L) {
    return(sql_word_wrap(h, width))
  }
  ch <- strsplit(h, "")[[1]]
  best <- NULL
  for (i in seq_len(n - 1L)) {
    # a leading underscore is not a split point
    if (i == 1L && ch[i] == "_") {
      next
    }
    if (ch[i] == "_") {
      cand <- c(substr(h, 1L, i), substr(h, i + 1L, n))
    } else if (ch[i] == " ") {
      cand <- c(substr(h, 1L, i - 1L), substr(h, i + 1L, n))
    } else {
      next
    }
    m <- max(nchar(cand))
    if (is.null(best) || m <= best$m) best <- list(m = m, lines = cand)
  }
  if (!is.null(best)) {
    return(list(lines = best$lines, width = max(width, best$m)))
  }
  list(lines = h, width = n)
}


# A label with blanks wrapped word by word (at blanks only) at the width of
# the column or of its longest word, whichever is wider.
sql_word_wrap <- function(h, width) {
  w <- strsplit(h, " ", fixed = TRUE)[[1]]
  if (any(!nzchar(w))) {
    abort_unsupported(paste0("the PROC SQL heading '", h, "' (several blanks in a row)"))
  }
  lim <- max(width, nchar(w))
  lines <- character()
  cur <- ""
  for (x in w) {
    if (!nzchar(cur)) {
      cur <- x
    } else if (nchar(cur) + 1L + nchar(x) <= lim) {
      cur <- paste(cur, x)
    } else {
      lines <- c(lines, cur)
      cur <- x
    }
  }
  list(lines = c(lines, cur), width = lim)
}

# The heading of a column of numbers without a format (width `width`, 8)
# under its name: a name without an underscore, or one of at most 12
# characters, widens the column to its length.  A longer name with
# underscores is written on two lines, split after an underscore (not after
# a one-character first word, nor at the start or the end): with one such
# place there, with none on one line as wide as the name; with several, where
# the split with the shortest longer line and the split with the longest
# first line of at most 12 agree (the second line at most 12).  The column
# is at least 12 wide.  Other names are not supported.
sql_name_lines <- function(h, width) {
  n <- nchar(h)
  if (n <= width) {
    return(list(lines = h, width = width))
  }
  if (!grepl("_", h, fixed = TRUE) || n <= 12L) {
    return(list(lines = h, width = n))
  }
  us <- which(strsplit(h, "")[[1]] == "_")
  us <- us[us > 2L & us < n]
  if (length(us) == 0L) {
    return(list(lines = h, width = n))
  }
  longer <- pmax(us, n - us)
  bal <- max(us[longer == min(longer)])
  fit <- us[us <= 12L]
  i <- if (length(us) == 1L) {
    us
  } else if (length(fit) && max(fit) == bal) {
    bal
  } else {
    NA
  }
  if (is.na(i) || (length(us) > 1L && n - i > 12L)) {
    abort_unsupported(paste0("the PROC SQL heading of the column ", h, " (where it is split)"))
  }
  list(lines = c(substr(h, 1L, i), substr(h, i + 1L, n)), width = max(12L, i, n - i))
}


#' PROC SQL report for a query result (as written to the listing)
#' @keywords internal
sas_sql_listing <- function(rel, titles = character(), number = FALSE) {
  cols <- rel$cols
  d <- rel$data
  hdrs <- vapply(cols, function(c) c$label %||% c$disp %||% "", "")
  widths <- vapply(cols, sql_col_width, 1L)
  is_num <- vapply(cols, function(c) c$type == "num", logical(1))
  # numeric headers are split; character columns are widened to the header,
  # but a label with blanks wraps word by word (one word a line; words that
  # would share a line are not supported); the name of a number without a
  # format has its own rule (sql_name_lines())
  plain <- vapply(cols, function(c) c$type == "num" && is.null(c$format) && is.null(c$label), NA)
  hl <- Map(
    function(h, w, num, pl) {
      if (pl && !grepl(" ", h, fixed = TRUE)) {
        return(sql_name_lines(h, w))
      }
      if (!num && nchar(h) > w && grepl(" ", h, fixed = TRUE)) {
        r <- sql_word_wrap(h, w)
        if (any(grepl(" ", r$lines, fixed = TRUE))) {
          abort_unsupported(paste0(
            "the PROC SQL heading '",
            h,
            "' over a character column ",
            w,
            " wide"
          ))
        }
        return(r)
      }
      if (num) sql_header_lines(h, w) else list(lines = h, width = max(w, nchar(h)))
    },
    hdrs,
    widths,
    is_num,
    plain
  )
  widths <- vapply(hl, `[[`, 1L, "width")
  nlines <- max(c(1L, vapply(hl, function(x) length(x$lines), 1L)))
  hl <- lapply(hl, function(x) c(rep("", nlines - length(x$lines)), x$lines))
  cells <- lapply(seq_along(cols), function(k) {
    c <- cols[[k]]
    v <- d[[c$id]]
    if (c$type == "char") {
      s <- if (is.null(c$format)) v else sas_format(v, c$format)
      return(text_pad_right(chr_rtrim(s), widths[k]))
    }
    s <- if (is.null(c$format)) sas_fmt_best(v, 8L) else sas_format(v, c$format)
    # the listing right-aligns missing values (w.d puts them in the units column)
    s[is.na(v)] <- trimws(s[is.na(v)])
    text_pad_left(s, widths[k])
  })
  head <- lapply(seq_len(nlines), function(j) {
    vapply(
      seq_along(cols),
      function(k) {
        h <- hl[[k]][j]
        if (is_num[k]) text_pad_left(h, widths[k]) else text_pad_right(h, widths[k])
      },
      ""
    )
  })
  if (number) {
    rw <- max(6L, nchar(nrow(d)))
    head <- lapply(seq_len(nlines), function(j) {
      c(formatC(if (j == nlines) "Row" else "", width = rw), head[[j]])
    })
    cells <- c(list(formatC(as.character(seq_len(nrow(d))), width = rw)), cells)
    widths <- c(rw, widths)
  }
  # a report wider than the line: the character columns are narrowed by a
  # rule not supported (fail loud)
  if (sum(widths) + 2L * (length(widths) - 1L) > rt_linesize()) {
    abort_unsupported(
      "a PROC SQL report wider than LINESIZE (the narrowing of its columns is not implemented)"
    )
  }
  # the TITLE lines head the page (lst_paginate()); the table is one centring unit
  top <- if (length(titles) > 0) lst_title_mark(titles) else NULL
  out <- c(
    # a heading line of blanks (columns without labels) stays a line of the
    # page: blanks over the table width
    vapply(
      head,
      function(h) {
        l <- chr_rtrim(paste(h, collapse = "  "))
        if (nzchar(l)) l else paste(h, collapse = "  ")
      },
      ""
    ),
    strrep("-", sum(widths) + 2L * (length(widths) - 1L))
  )
  if (nrow(d) > 0) {
    out <- c(out, chr_rtrim(rlang::exec(paste, !!!unname(cells), sep = "  ")))
  }
  lst_c(top, lst_unit(c(out, "")))
}
