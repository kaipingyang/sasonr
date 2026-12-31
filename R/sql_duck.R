# PROC SQL in DuckDB: registration of the members ----------------------------
# The transpiler (sql_transpile.R) reads WORK, SASHELP and DICTIONARY members
# registered with DuckDB.  SAS semantics of the registered columns:
# - numbers: a missing value is NULL, the rank of its missing value (._ < .
#   < .A < ... < .Z, sas_miss_code()) in a companion column (NULL for a
#   number), computed once per column and version of the member;
# - character values without trailing blanks (removed once per column and
#   version), compared byte by byte, which is the order of blank-padded
#   values as long as no byte is below the blank; a column with such a byte,
#   or in another encoding than UTF-8, is not registered (the statement fails
#   loud).  A character NA is the blank value.
#
# WORK data sets are registered once per version of the member
# (sql_duck_reg_entry(); zero copy), and unregistered when the member is
# dropped or replaced.

sql_duck_ops <- c("<" = "<", "<=" = "<=", ">" = ">", ">=" = ">=", "=" = "=", "^=" = "<>")
sql_duck_flip <- c("<" = ">", "<=" = ">=", ">" = "<", ">=" = "<=", "=" = "=", "^=" = "^=")

# Routing ---------------------------------------------------------------------

# At most this many conditions select a table from the table it comes from;
# a table selected with more is the start of a new lineage (its own
# registration), so the query of a statement stays bounded however long the
# chain of statements is (§3: no super-linear work).
sql_duck_lineage_max <- 8L

# SQL generation --------------------------------------------------------------

# Execution -------------------------------------------------------------------

# Registration of WORK data sets ----------------------------------------------

# The class of character values `u` (distinct, without NA) in DuckDB:
# "ascii" (printable ASCII), "utf8" (valid UTF-8 with bytes above 0x7F; the
# session encoding is UTF-8, and character values compare by their bytes,
# which is DuckDB's order) or "" (not covered: a byte below the blank, whose order against
# the blank padding the byte order of values without their trailing blanks
# does not give, or values in another encoding).
sql_duck_chr_class <- function(u) {
  if (!length(u)) {
    return("ascii")
  }
  enc <- Encoding(u)
  if (any(enc != "unknown" & enc != "UTF-8")) {
    return("")
  }
  b <- charToRaw(paste(u, collapse = ""))
  if (any(b < as.raw(0x20))) {
    return("")
  }
  if (!any(b > as.raw(0x7f))) {
    return("ascii")
  }
  if (!all(validUTF8(u)) || any(enc == "unknown" & !isTRUE(l10n_info()$`UTF-8`))) {
    return("")
  }
  "utf8"
}

# Character values DuckDB reads as they are, no NA: printable ASCII, or with
# `wide`, also UTF-8 text (sql_duck_chr_class()); `u`: the distinct values of
# `x`.
sql_duck_chr_ok <- function(x, u = kit::funique(x), wide = FALSE) {
  if (!is.character(x) || is.object(x) || anyNA(u)) {
    return(FALSE)
  }
  cl <- sql_duck_chr_class(u)
  identical(cl, "ascii") || (wide && identical(cl, "utf8"))
}

# A column of a registered version: list(ok, kind, mc, vec, rank); `vec`: the
# values registered (character values without their trailing blanks, once per
# version).  A character NA is the blank value (SAS character values are never
# missing, chr_blank_na()); `wide`: values with bytes above 0x7F.  `trimmed`:
# the values of `x` without their trailing blanks when they are known already
# (a member PROC SQL created, work_out_set()): taken instead of trimming again.
sql_duck_col_info <- function(x, trimmed = NULL) {
  if (is.character(x)) {
    if (is.object(x)) {
      return(list(ok = FALSE))
    }
    if (anyNA(x)) {
      x[is.na(x)] <- ""
    }
    u <- kit::funique(x)
    cl <- sql_duck_chr_class(u)
    if (!nzchar(cl)) {
      return(list(ok = FALSE))
    }
    has_trail <- any(endsWith(u, " "))
    vec <- if (!has_trail) {
      x
    } else if (!is.null(trimmed) && length(trimmed) == length(x)) {
      trimmed
    } else {
      chr_rtrim(x)
    }
    has_blank <- if (has_trail) any(!nzchar(chr_rtrim(u))) else any(!nzchar(u))
    nc <- if (length(u)) nchar(u) else integer()
    min_len <- if (length(nc)) min(nc) else NA_integer_
    uniform_len <- if (length(nc) && min_len == max(nc)) min_len else NA_integer_
    return(list(
      ok = TRUE,
      kind = "char",
      mc = FALSE,
      vec = vec,
      has_trail = has_trail,
      has_blank = has_blank,
      min_len = min_len,
      uniform_len = uniform_len,
      wide = identical(cl, "utf8")
    ))
  }
  if (!is.double(x) || is.object(x) || has_subnormal(x)) {
    return(list(ok = FALSE))
  }
  if (!anyNA(x)) {
    return(list(ok = TRUE, kind = "num", mc = FALSE, vec = x))
  }
  list(ok = TRUE, kind = "num", mc = TRUE, vec = x, rank = sas_miss_code(x))
}

# The crossing counter of the session's PROC SQL (a diagnostic): calls and
# cells fetched from DuckDB, cells taken from the R members instead
# (sqt_fetch()), cells encoded for registration, and the seconds spent in the
# fetch query, in padding and in encoding.
sql_xing <- function(session) {
  sql <- session$sql
  x <- sql$xing
  if (is.null(x)) {
    x <- new.env(parent = emptyenv())
    for (k in c("fetch_calls", "fetch_cells", "gather_cells", "reg_cells")) {
      x[[k]] <- 0
    }
    for (k in c("fetch_s", "pad_s", "encode_s")) {
      x[[k]] <- 0
    }
    sql$xing <- x
  }
  x
}

# The crossing counter as a list (sql_xing()).
sql_crossing_stats <- function(session) {
  as.list(sql_xing(session))[c(
    "fetch_calls",
    "fetch_cells",
    "gather_cells",
    "reg_cells",
    "fetch_s",
    "pad_s",
    "encode_s"
  )]
}

sql_duck_reg <- function(session) {
  sql <- session$sql
  if (is.null(sql$reg)) {
    sql$reg <- new.env(parent = emptyenv())
    sql$reg_n <- 0L
    # the registered members in the order sql_duck_sweep() visits them
    sql$reg_queue <- character()
    sql$reg_pos <- 1L
    sql$reg_live <- 0L
    sql$sweep_checks <- 0L
  }
  sql$reg
}

# Unregister the version of WORK member `name` (dropped or replaced).
sql_duck_forget <- function(session, name) {
  sql <- session$sql
  reg <- sql$reg
  if (is.null(reg) || is.null(e <- reg[[name]])) {
    return(invisible())
  }
  if (isTRUE(e$on_duck) && !is.null(sql$con)) {
    sql_duck_release_stmts(sql, e$phys)
    try(sql_duck_unregister(sql$con, e$phys, sql), silent = TRUE)
  }
  # (the lineages that read it end: sql_duck_lineage(); the tables selected
  # from it let it go, so that its data frame and encoded columns are freed)
  e$dead <- TRUE
  for (dep in e$deps) {
    de <- reg[[dep]]
    if (!is.null(de) && identical(de$src$root, e)) {
      de$src <- NULL
    }
  }
  e$deps <- NULL
  e$df <- NULL
  e$vecs <- NULL
  rm(list = name, envir = reg)
  sql$reg_live <- sql$reg_live - 1L
  invisible()
}

# Forget the registered versions that are no longer the member of WORK (a
# DATA step or another procedure replaced or deleted it), before each step
# (engine_exec_steps()).  Each call looks at `budget` registered members, in
# turn, so the work per step stays constant however many members are
# registered (§3: no super-linear work); a replaced version is released within
# (registered members / budget) steps.  A registration is checked against its
# member anyway when a statement uses it (sql_duck_reg_entry()).
sql_duck_sweep <- function(session, budget = 8L) {
  sql <- session$sql
  reg <- sql$reg
  if (is.null(reg) || !length(sql$reg_queue)) {
    return(invisible())
  }
  # (names of forgotten or registered-again members pile up: compact the
  # queue when it is twice the members registered, amortised O(1) per call)
  if (length(sql$reg_queue) > 2L * max(sql$reg_live, 4L)) {
    sql$reg_queue <- ls(reg, all.names = TRUE, sorted = FALSE)
    sql$reg_pos <- 1L
    if (!length(sql$reg_queue)) {
      return(invisible())
    }
  }
  q <- sql$reg_queue
  n <- length(q)
  pos <- sql$reg_pos
  for (i in seq_len(min(budget, n))) {
    name <- q[[pos]]
    pos <- if (pos >= n) 1L else pos + 1L
    e <- reg[[name]]
    if (is.null(e) || isTRUE(e$external)) {
      next
    }
    sql$sweep_checks <- sql$sweep_checks + 1L
    d <- get0(name, envir = session$work, inherits = FALSE)
    if (is.null(d) || !identical(rlang::obj_address(d), e$addr)) {
      sql_duck_forget(session, name)
    }
  }
  sql$reg_pos <- pos
  invisible()
}

# The registration of the current version of WORK member `name` (or external
# read-only frame `df`, e.g. SASHELP) with (at least) the columns `vars`: an
# environment with `phys` (the DuckDB name) and `cols` (variable -> list(ok,
# kind, mc, j)).  The registered frame holds the member's own vectors (no copy)
# and the row number `r0`; it is registered again (O(1)) only when a column is
# added.
sql_eng_store <- function(eng) {
  s <- eng$s
  if (is.null(s)) {
    rlang::abort(
      "internal error: the SQL execution store is not bound.",
      .internal = TRUE
    )
  }
  s
}

sql_duck_reg_entry <- function(eng, name, vars, df = NULL) {
  session <- sql_eng_store(eng)
  reg <- sql_duck_reg(session)
  d <- if (is.null(df)) get(name, envir = session$work, inherits = FALSE) else df
  e <- reg[[name]]
  # (a version the member no longer is: replaced since it was registered)
  if (!is.null(e) && !identical(e$addr, rlang::obj_address(d))) {
    sql_duck_forget(session, name)
    e <- NULL
  }
  if (is.null(e)) {
    e <- new.env(parent = emptyenv())
    e$addr <- rlang::obj_address(d)
    e$external <- !is.null(df)
    # (keeps the version alive, so that its address names it)
    e$df <- d
    e$cols <- list()
    e$vecs <- list(r0 = seq_len(nrow(d)))
    e$phys <- NULL
    assign(name, e, envir = reg)
    sql <- session$sql
    sql$reg_live <- sql$reg_live + 1L
    sql_env_append_vec(sql, "reg_queue", name)
  }
  new <- setdiff(vars, names(e$cols))
  if (length(new) == 0L && !is.null(e$phys)) {
    return(e)
  }
  # (the values without trailing blanks a member PROC SQL created keeps,
  # work_out_set(): taken when they belong to this version)
  wo <- if (is.null(df)) session$work_out[[name]]
  if (!is.null(wo) && !identical(rlang::obj_address(wo$df), e$addr)) {
    wo <- NULL
  }
  xs <- sql_xing(session)
  t0 <- proc.time()[["elapsed"]]
  for (v in new) {
    j <- if (!is.null(wo)) match(v, names(d))
    tr <- if (!is.null(wo) && j <= length(wo$cols)) wo$cols[[j]]
    info <- sql_duck_col_info(d[[v]], tr)
    xs$reg_cells <- xs$reg_cells + length(d[[v]])
    if (isTRUE(info$ok)) {
      info$j <- length(e$cols) + 1L
      e$vecs[[paste0("c", info$j)]] <- info$vec
      if (info$mc) {
        e$vecs[[paste0("m", info$j)]] <- info$rank
      }
      info$rank <- NULL
      info$vec <- NULL
    }
    e$cols[[v]] <- info
  }
  xs$encode_s <- xs$encode_s + proc.time()[["elapsed"]] - t0
  sql <- session$sql
  if (isTRUE(e$on_duck)) {
    sql_duck_release_stmts(sql, e$phys)
    try(sql_duck_unregister(sql_duck(eng), e$phys, sql), silent = TRUE)
  }
  # (registered with DuckDB by the next query, sql_duck_reg_wait(): the
  # statements of a run that add columns to a table register it once)
  sql$reg_n <- sql$reg_n + 1L
  e$phys <- paste0("sasonr_w", sql$reg_n)
  e$on_duck <- FALSE
  env_append(sql, "reg_wait", e)
  e
}

# A WHERE plan whose own query runs reads the registration its root has now:
# a root registered again since the plan was made (a column added by a later
# statement of its run) has another name (sql_duck_reg_entry()), and the
# query would read a name that is no longer registered.
sql_duck_check_phys <- function(plan) {
  if (!identical(plan$phys, plan$root$phys)) {
    rlang::abort(
      "internal error: a PROC SQL DuckDB plan reads a registration its table no longer has"
    )
  }
  invisible()
}

# Register with DuckDB the registration entries that wait for it (named, not
# registered yet, sql_duck_reg_entry()), before a query reads them; an entry
# released in the meantime is not registered.
sql_duck_reg_wait <- function(eng) {
  sql <- sql_eng_store(eng)$sql
  wait <- sql$reg_wait
  sql$reg_wait <- NULL
  con <- NULL
  for (e in wait) {
    if (isTRUE(e$on_duck) || isTRUE(e$dead) || is.null(e$vecs) || is.null(e$phys)) {
      next
    }
    con <- con %||% sql_duck(eng)
    sql_duck_register(sql, con, e$phys, vctrs::new_data_frame(e$vecs, n = length(e$vecs$r0)))
    e$on_duck <- TRUE
  }
  invisible()
}
