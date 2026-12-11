# PROC SQL set operations and DISTINCT in DuckDB -------------------------------
# UNION, EXCEPT and INTERSECT (with and without ALL) of two query results, and
# DISTINCT of one, decide their rows in DuckDB: one query over the values of
# the rows of both contributors gives the side (0: the first contributor, 1:
# the second) and the row of each output row, in the output order.  R then
# gathers those rows (sql_setop(), sql_select()).  UNION ALL and OUTER UNION
# concatenate their contributors (no rows decided).
#
# The rules (PROC SQL, measured):
# - equality is that of `=`: character values without trailing blanks,
#   -0 equal to 0, each missing value (., ._, .A-.Z) equal only to itself;
# - UNION, EXCEPT, INTERSECT give one row per set of equal rows, sorted by
#   every column (missing values first, ._ < . < .A < ... < .Z; character values
#   in byte order, as if padded with blanks); the row kept is the first of the
#   set in the order of the contributors (the first contributor's for EXCEPT
#   and INTERSECT): 0 or -0, whichever comes first;
# - EXCEPT ALL keeps max(c1 - c2, 0) and INTERSECT ALL min(c1, c2) rows of a
#   set of equal rows that occurs c1 times in the first and c2 times in the
#   second contributor, sorted by every column.  Which rows of a set that
#   mixes 0 and -0 are kept, and in which order, is not known: such a set
#   fails loud.
# A contributor's columns are encoded for DuckDB (sql_duck_setop_enc()): a
# number as its missing-value rank (99 for a number, so that missing values
# come first) and its value with -0 as 0; a character value without trailing
# blanks, as UTF-8 text whose byte order is that of its bytes; values with a
# byte below the blank are padded with blanks to one length, so that their
# order against shorter values is the padded order.

# The columns of DuckDB frame for the values `x` of one output column (all
# rows of both contributors): list(vecs, keys, zero); `keys`: the SQL key
# expressions, `zero`: the name of a column that tells -0 apart from 0 (only
# when both occur), or NULL.
sql_duck_setop_enc <- function(x, k) {
  nm <- paste0("k", k)
  if (is.character(x)) {
    v <- chr_rtrim(chr_blank_na(as.character(x)))
    u <- kit::funique(v)
    enc <- Encoding(u)
    if (any(enc != "unknown" & enc != "UTF-8") || !all(validUTF8(u))) {
      # (the bytes read as Latin-1 written in UTF-8: the byte order of UTF-8
      # text is that of its code points, here the bytes)
      w <- u
      Encoding(w) <- "latin1"
      w <- enc2utf8(w)
      v <- w[match(v, u)]
      u <- w
    }
    key <- nm
    if (length(u) && any(charToRaw(paste(u, collapse = "")) < as.raw(0x20))) {
      len <- max(nchar(u, type = "bytes"))
      key <- sprintf("rpad(%s, %d, ' ')", nm, as.integer(len))
    }
    return(list(vecs = stats::setNames(list(v), nm), keys = key, zero = NULL))
  }
  x <- as.double(x)
  if (has_subnormal(x)) {
    abort_subnormal("a set operation or DISTINCT")
  }
  m <- sas_miss_code(x)
  miss <- !is.na(m)
  m[!miss] <- 99L
  v <- x + 0
  v[miss] <- 0
  vecs <- stats::setNames(list(m, v), paste0(nm, c("m", "v")))
  keys <- paste0(nm, c("m", "v"))
  zero <- NULL
  z <- !miss & x == 0
  if (any(z)) {
    neg <- z & 1 / x < 0
    if (any(neg) && !all(neg[z])) {
      zero <- paste0(nm, "z")
      vecs[[zero]] <- as.integer(neg)
    }
  }
  list(vecs = vecs, keys = keys, zero = zero)
}

# The rows of set operation `op` ("union", "except", "intersect"; `all`) of
# two contributors, or DISTINCT (`op` "distinct", one contributor): `ca`, `cb`
# lists of the value vectors of the output columns (NULL for a column of
# missing values of type `types[k]`), `na`, `nb` their numbers of rows.
# Returns list(side, row): side 1 or 2 and the row in that contributor, in
# the output order (`order` "keys": sorted by every column; "input": the
# order of the contributors, DISTINCT before an ORDER BY).
sql_duck_setop_rows <- function(eng, op, all, ca, cb, na, nb, types, line = NULL, order = "keys") {
  n <- na + nb
  vecs <- list(s = rep(c(0L, 1L), c(na, nb)), r = c(seq_len(na), seq_len(nb)))
  keys <- character()
  zero <- character()
  for (k in seq_along(types)) {
    blank <- function(m) if (types[[k]] == "char") rep("", m) else rep(NA_real_, m)
    x <- c(ca[[k]] %||% blank(na), cb[[k]] %||% blank(nb))
    e <- sql_duck_setop_enc(x, k)
    vecs <- c(vecs, e$vecs)
    keys <- c(keys, e$keys)
    zero <- c(zero, e$zero)
  }
  if (!length(keys)) {
    keys <- "0"
  }
  kl <- paste(keys, collapse = ", ")
  cond <- switch(
    op,
    distinct = ,
    union = if (all) NULL else "_n = 1",
    except = if (all) "s = 0 AND _n <= _c0 - _c1" else "s = 0 AND _c1 = 0 AND _n = 1",
    intersect = if (all) "s = 0 AND _n <= least(_c0, _c1)" else "s = 0 AND _c1 > 0 AND _n = 1"
  )
  if (is.null(cond)) {
    rlang::abort("internal error: UNION ALL has no rows to decide")
  }
  # (the first row of a set: by side, then row)
  n_expr <- if (op %in% c("union", "distinct")) {
    sprintf("row_number() OVER (PARTITION BY %s ORDER BY s, r)", kl)
  } else {
    sprintf("row_number() OVER (PARTITION BY %s, s ORDER BY r)", kl)
  }
  mix <- if (all && length(zero)) {
    paste0(
      ", (",
      paste(
        sprintf(
          "max(%1$s) OVER (PARTITION BY %2$s, s) <> min(%1$s) OVER (PARTITION BY %2$s, s)",
          zero,
          kl
        ),
        collapse = " OR "
      ),
      ") AS _x"
    )
  } else {
    ""
  }
  ord <- if (identical(order, "input")) "s, r" else paste0(kl, ", s, r")
  sql <- paste0(
    "SELECT s, r",
    if (nzchar(mix)) ", _x" else "",
    " FROM (SELECT *, ",
    n_expr,
    " AS _n, sum(1 - s) OVER (PARTITION BY ",
    kl,
    ") AS _c0, sum(s) OVER (PARTITION BY ",
    kl,
    ") AS _c1",
    mix,
    " FROM _) WHERE ",
    cond,
    " ORDER BY ",
    ord
  )
  df <- vctrs::new_data_frame(vecs, n = as.integer(n))
  res <- sql_duck_frame_get(eng, df, sql)
  if (nzchar(mix) && any(res[["_x"]])) {
    abort_unsupported(
      paste0(
        toupper(op),
        " ALL of rows equal but for 0 and -0: which of them it keeps, and in which order, is not known"
      ),
      line
    )
  }
  list(side = res$s + 1L, row = res$r)
}

# The result of query `sql` over data frame `df` (named `_` in the query),
# read as a relation without registering it (sql_duck_get_once()), or
# registered for the query when DuckDB's internal calls are not there.
sql_duck_frame_get <- function(eng, df, sql) {
  con <- sql_duck(eng)
  s <- eng$session$sql
  sql_duck_register_check(df)
  api <- sql_duck_api()
  if (!is.null(api$rel_from_df)) {
    if (is.null(s$rel_opts)) {
      o <- con@convert_opts
      o$experimental <- FALSE
      s$rel_opts <- o
    }
    rel <- api$rel_from_df(con@conn_ref, df, s$rel_opts)
    on.exit(api$unregister(con@conn_ref, "_"))
    return(api$rel_sql(rel, enc2utf8(sql)))
  }
  sql_duck_register(s, con, "sasonr_setop", df)
  on.exit(sql_duck_unregister(con, "sasonr_setop", s))
  DBI::dbGetQuery(con, gsub(" FROM _)", " FROM sasonr_setop)", sql, fixed = TRUE))
}
