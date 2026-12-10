# Deferred PROC SQL WHERE statements: one DuckDB query per run --------------
# A CREATE TABLE ... AS SELECT <columns> FROM <table> WHERE <conditions>
# statement routed to DuckDB (sql_duck_route_where()) is parsed, bound and
# planned when it is read, as any statement; its query, most of whose cost
# is the fixed cost of a DuckDB call, waits.  The statement is kept in the
# session's run (`session$sql$pend`), its table is pending, and the NOTE it
# writes has its place in the log (an event filled in later).  A later
# statement of the run that reads a pending table plans on that table's
# lineage (the table it is selected from and the conditions that select it,
# sql_duck_lineage()), known exactly from its plan.
#
# The run is flushed (sql_duck_flush()): ONE scan per registered table the
# run reads (sql_duck_scan(): a bit per distinct set of conditions of a
# statement; at most sql_duck_scan_max distinct conditions per scan), then each
# statement runs in its turn as without deferral (sql_stmt_create() with its
# plan and rows): its WORK member, metadata, _LAST_, &SQLOBS and &SQLRC,
# and its NOTE in its place.  Flush points (everything that may read what the
# run writes, or must come after it):
# - any PROC SQL statement that is not deferred (another shape, a join,
#   SELECT, INTO, INSERT, UPDATE, DELETE, ALTER, DROP, CREATE VIEW, DESCRIBE,
#   RESET, a statement that fails), before it is routed;
# - any other step or global statement, QUIT (engine_exec_steps());
# - any macro trigger (& or %: a macro variable reference, macro statement,
#   macro call or macro function) and any access to a symbol table from any
#   route (mac_sql_flush(): mp_trigger(), mv_find(), mv_symput()): a run
#   spans only macro-free text;
# - the end of the program, also after an error (engine_program());
# - sql_duck_defer_max statements in the run (the next one flushes first).
# A statement whose table read was pending and whose lineage turns out to be
# another than the one planned queries DuckDB itself (planned again).
#
# A statement with a computed condition or computed SELECT items
# (sql_duck_expr.R) over a member of WORK waits too when its query decides
# every row and item by itself (sql_duck_defer_proj_ok()): the statements of
# a run that read one table share one query (sql_duck_run_proj()), which
# gives each its rows and item values.  A statement that reads its table
# is a dependency: when that table is still to be made, the run is flushed
# first.

sql_duck_defer_max <- 32L

# Whether statement `st` is deferred (TRUE) or must run now (FALSE, with
# the plan it got as attribute `plan` when it may use it).  Its check
# (sql_duck_defer_check()) may have been made by the step loop already, before
# the loop decided whether the statement runs (engine_exec_steps(): a
# statement that is not deferred first runs those waiting, whose ERROR may
# stop it).
sql_duck_defer <- function(eng, st) {
  pre <- eng$sql_defer_pre
  eng$sql_defer_pre <- NULL
  chk <- if (!is.null(pre) && identical(pre$st, st)) pre$chk else sql_duck_defer_check(eng, st)
  if (!isTRUE(chk$ok)) {
    return(chk$planned %||% FALSE)
  }
  sql_duck_defer_commit(eng, st, chk)
}

# The check of sql_duck_defer(): list(ok = TRUE, plan, pend, d, out) for a
# statement that is deferred, list(ok = FALSE, planned) otherwise.
sql_duck_defer_check <- function(eng, st) {
  s <- eng$session$sql
  q <- st$query
  no <- list(ok = FALSE, planned = FALSE)
  is_select <- identical(st$kind, "select")
  if (
    !st$kind %in% c("create_table", "select") ||
      !is.null(eng$sql_opts$inobs) ||
      !is.null(eng$sql_opts$outobs) ||
      length(q$order) > 0L ||
      isTRUE(q$distinct) ||
      !sql_duck_shape(q) ||
      length(q$from[[1]]$options) > 0L ||
      (!is.null(q$from[[1]]$libref) && !identical(tolower(q$from[[1]]$libref), "work")) ||
      (!is_select && grepl(".", st$table, fixed = TRUE))
  ) {
    return(no)
  }
  if (length(s$pend) >= sql_duck_defer_max) {
    sql_duck_flush(eng)
  }
  src <- q$from[[1]]
  pend <- s$pend_tab[[src$name]]
  plain <- sql_duck_items_plain(q$items)
  if (!is.null(pend)) {
    if (
      !is.null(src$libref) &&
        !identical(tolower(src$libref), "work") ||
        length(src$options) ||
        !is.null(eng$session$views[[src$name]])
    ) {
      return(no)
    }
    if (!is.null(pend$cte)) {
      # (a pending computed table in this run: plan on its CTE columns)
      plan <- sql_duck_route_where(eng, q, pend, defer = TRUE)
      d <- pend$cte$names
    } else {
      # (a table a waiting plain WHERE statement creates is read through its
      # lineage, by a statement that selects its columns)
      if (!plain || is.null(pend$lin)) {
        return(no)
      }
      plan <- sql_duck_route_where(eng, q, pend)
      d <- pend$d
    }
  } else {
    # (the shape and options are checked above: the route of the shape,
    # as sql_duck_route() takes it)
    plan <- sql_duck_route_where(eng, q, defer = TRUE)
    d <- sql_duck_work_src(eng, src)
  }
  # (the plan of a statement made while no statement waits is its plan: no
  # flush comes in between; the caller uses it, sql_stmt_create().  With
  # statements waiting, the flush may replace a table the plan reads: the
  # statement is planned again after it)
  planned <- if (!length(s$pend)) structure(FALSE, plan = list(plan)) else FALSE
  if (!identical(plan$kind, "where") || is.null(d)) {
    return(list(ok = FALSE, planned = planned))
  }
  # (under NONOTES a statement writes no NOTE that could keep its place in
  # the log: it is not deferred)
  if (!(rt_notes_on() && isTRUE(eng$step_notes))) {
    return(list(ok = FALSE, planned = planned))
  }
  # (parts of the condition evaluated in R before its query: it runs alone)
  if (length(plan$rcols)) {
    return(list(ok = FALSE, planned = planned))
  }
  # a computed condition or computed SELECT items (sql_duck_expr.R): its
  # values come from the query of its run
  if (isTRUE(plan$general)) {
    if (!sql_duck_defer_proj_ok(q, plan, d, is_select = is_select)) {
      return(list(ok = FALSE, planned = planned))
    }
    return(list(ok = TRUE, plan = plan, pend = pend, d = d, out = NULL, src = src))
  }
  # (a statement with more conditions than one scan holds runs alone; so
  # does one whose SELECT items are computed in R)
  if (length(plan$conds) > sql_duck_scan_max || (!plain && !is_select)) {
    return(list(ok = FALSE, planned = planned))
  }
  if (is_select) {
    # (SELECT creates no table; allow plain column/alias selections as long as
    # no item is computed in R)
    if (
      any(vapply(
        q$items,
        function(it) !isTRUE(it$star) && !identical(it$expr$node, "col"),
        logical(1)
      ))
    ) {
      return(list(ok = FALSE, planned = planned))
    }
    return(list(ok = TRUE, plan = plan, pend = pend, d = d, out = NULL, src = src))
  }
  # the columns of the new table: names of the table read, no duplicate (a
  # WARNING), all of them its root's values (the lineage of the new table)
  nm <- names(d)
  out <- unlist(lapply(q$items, function(it) if (isTRUE(it$star)) nm else nm[nm == it$expr$name]))
  r <- plan$root
  if (!length(out) || anyDuplicated(tolower(out)) || !all(out %in% names(r$df))) {
    return(list(ok = FALSE, planned = planned))
  }
  list(ok = TRUE, plan = plan, pend = pend, d = d, out = out, src = src)
}

# Whether a statement with a computed condition or computed SELECT items
# (`plan`, of query `q` over table `d`) may wait for the query of its run:
# its run gives its rows and the values of its computed items, and it writes
# nothing but its NOTE.  So: no row on which the R path might write a message,
# fail or give another value (no `bad` condition, no flag column of an
# item, sql_duck_proj_item()), every computed item computed by the query,
# and (for CREATE TABLE) no duplicate column name (a WARNING).
sql_duck_defer_proj_ok <- function(q, plan, d, is_select = FALSE) {
  if (isTRUE(plan$bad) || is.null(plan$root$phys)) {
    return(FALSE)
  }
  nm <- if (is.character(d)) d else names(d)
  out <- character()
  anon <- FALSE
  j <- 0L
  for (it in q$items) {
    if (isTRUE(it$star)) {
      out <- c(out, nm)
      next
    }
    j <- j + 1L
    col <- identical(it$expr$node, "col")
    if (!col) {
      p <- plan$proj[[j]]
      if (is.null(p) || any(startsWith(names(p$sql), "b"))) {
        return(FALSE)
      }
    }
    if (!is.null(it$alias)) {
      out <- c(out, it$alias)
    } else if (col) {
      hit <- nm[nm == it$expr$name]
      if (length(hit) != 1L) {
        return(FALSE)
      }
      out <- c(out, hit)
    } else {
      anon <- TRUE
    }
  }
  if (is_select) {
    return(TRUE)
  }
  low <- tolower(out)
  !anyDuplicated(low) && !(anon && any(startsWith(low, "_tem")))
}

# Build the CTE column map of a deferred computed statement at `step` so later
# statements in the same run reading `st$table` can chain in one CTE query.
sql_duck_cte_cols <- function(q, plan, step, d, src_cols = NULL) {
  nm <- if (is.character(d)) d else names(d)
  src_entry <- function(v) {
    if (!is.null(src_cols)) {
      src_cols[[v]]
    } else {
      list(pass = TRUE, root_var = v)
    }
  }
  cols <- list()
  j <- 0L
  for (it in q$items) {
    if (isTRUE(it$star)) {
      for (v in nm) {
        cols[[v]] <- src_entry(v)
      }
      next
    }
    j <- j + 1L
    col <- identical(it$expr$node, "col")
    if (col) {
      v <- nm[nm == it$expr$name][1L]
      out_nm <- it$alias %||% v
      cols[[out_nm]] <- src_entry(v)
    } else if (!is.null(it$alias)) {
      p <- plan$proj[[j]]
      if (p$t == "chr") {
        cols[[it$alias]] <- list(
          pass = FALSE,
          kind = "char",
          s = paste0("_", step, "_s", j),
          wide = isTRUE(p$wide)
        )
      } else {
        cols[[it$alias]] <- list(
          pass = FALSE,
          kind = "num",
          v = paste0("_", step, "_v", j),
          m = if (isTRUE(p$has_m)) paste0("_", step, "_m", j),
          bd = p$bd %||% sql_duck_bd_any
        )
      }
    } else {
      # anonymous computed item: cannot be referenced by name, stop CTE export
      return(NULL)
    }
  }
  cols
}

# Defer statement `st` (its check `chk`, sql_duck_defer_check()).
sql_duck_defer_commit <- function(eng, st, chk) {
  s <- eng$session$sql
  plan <- chk$plan
  pend <- chk$pend
  out <- chk$out
  src <- chk$src
  r <- plan$root
  # the place of the statement's log messages: an event replaced at the
  # flush by what the statement writes (its NOTE; an ERROR, the NOTE of
  # the NOEXEC option)
  slot <- log_place_reserve(eng, sql_duck_pending_text)
  step <- length(s$pend) + 1L
  is_select <- identical(st$kind, "select")
  cte <- NULL
  if (isTRUE(plan$general)) {
    plan$cte_step <- step
    if (!is_select) {
      cc <- sql_duck_cte_cols(st$query, plan, step, chk$d, plan$cte_src_cols)
      if (!is.null(cc) && !isTRUE(r$dead)) {
        cte <- list(
          step = step,
          root = r,
          root_name = plan$root_name,
          cols = cc,
          names = names(cc)
        )
      }
    }
  }
  # (a computed statement: its table uses CTE chaining instead of plain lineage)
  lin <- if (
    !is_select &&
      !isTRUE(plan$general) &&
      !isTRUE(r$dead) &&
      length(plan$conds) <= sql_duck_lineage_max
  ) {
    list(
      root = r,
      root_name = plan$root_name,
      pos = NULL,
      conds = plan$conds,
      keys = plan$keys,
      vars = out
    )
  }
  if (is.null(s$pend_tab)) {
    s$pend_tab <- new.env(parent = emptyenv())
  }
  rec <- list(
    st = st,
    plan = plan,
    slot = slot,
    src = if (!is.null(pend)) src$name,
    src_lin = pend$lin,
    # (what an ERROR of the statement reads when it is handled at the flush:
    # the chunk and step it was read in, engine_step_error())
    text = eng$chunk_text,
    chunk_end = eng$chunk_end,
    cur_step = eng$cur_step,
    cur_recorded = eng$cur_recorded,
    # (NOEXEC or syntax-check mode when it was read: the statement would not
    # have run; the step loop does not run such statements, so FALSE)
    noexec = isTRUE(eng$sql_noexec) || isTRUE(eng$syntax_check)
  )
  env_append(s, "pend", rec)
  if (!is_select) {
    assign(
      st$table,
      list(
        d = if (!is.null(lin)) vctrs::new_data_frame(unclass(r$df)[out], n = nrow(r$df)),
        lin = lin,
        cte = cte
      ),
      envir = s$pend_tab
    )
  }
  TRUE
}

# The text of the event that keeps the place of a deferred statement's log
# messages until its run is flushed (never in a result: engine_program()).
sql_duck_pending_text <- "NOTE: (PROC SQL statement waiting for its run)"

# Run the statements waiting for the query of their run (see the top).  Each
# statement runs in its turn as it would have run when it was read: an ERROR
# of one is handled as then (engine_step_error(): its ERROR, the NOEXEC
# NOTE, syntax-check mode), and the statements after it are not executed
# (the NOTE of the NOEXEC option).  What each writes takes the place of its
# event; the events from the first of them are rebuilt once.
sql_duck_flush <- function(eng) {
  s <- eng$session$sql
  recs <- s$pend
  if (!length(recs)) {
    return(invisible())
  }
  s$pend <- NULL
  s$pend_tab <- NULL
  rel <- s$pend_release
  s$pend_release <- NULL
  on.exit(
    for (phys in rel) {
      sql_duck_release_stmts(s, phys)
      try(sql_duck_unregister(s$con, phys, s), silent = TRUE)
    },
    add = TRUE
  )
  plans <- lapply(recs, `[[`, "plan")
  # (the statements with a computed condition or computed items: one query
  # per table read, sql_duck_run_proj(); the others: their scans)
  comp <- vapply(plans, function(p) isTRUE(p$general), logical(1))
  rows <- vector("list", length(plans))
  if (any(comp)) {
    rows[comp] <- sql_duck_run_proj(eng, plans[comp])
  }
  if (!all(comp)) {
    rows[!comp] <- sql_duck_run_rows(eng, plans[!comp])
  }
  plans <- NULL
  L <- length(recs)
  out <- vector("list", L)
  err <- NULL
  skipped <- FALSE
  for (i in seq_len(L)) {
    rec <- recs[[i]]
    # (whether the statement runs: as the engine stood when it was read, and
    # an ERROR of a statement of the run before it; never the state the
    # engine reached after it, sql_duck_defer())
    if (!is.null(err) || isTRUE(rec$noexec)) {
      out[[i]] <- log_capture(eng, function() sql_duck_not_executed(eng))$events
      skipped <- TRUE
      next
    }
    plan <- rec$plan
    if (!is.null(rec$src)) {
      if (!is.null(plan$cte_parent)) {
        # parent computed table was just stored by an earlier statement of this
        # run; rows[[i]]$r already holds 1-based positions within it
        d <- get0(rec$src, envir = eng$session$work, inherits = FALSE)
        if (!is.null(d) && nrow(d) > 0L) {
          plan$n <- nrow(d)
          plan$pos <- NULL
        } else {
          plan <- NULL
        }
      } else {
        # the table read is now a member: its lineage as planned
        e <- s$reg[[rec$src]]
        d <- get0(rec$src, envir = eng$session$work, inherits = FALSE)
        ok <- !is.null(e$lin) &&
          !is.null(d) &&
          identical(e$addr, rlang::obj_address(d)) &&
          identical(e$lin$root, rec$src_lin$root) &&
          identical(e$lin$keys, rec$src_lin$keys) &&
          sql_duck_passthrough(e, plan$vars)
        if (ok) {
          plan$pos <- e$lin$pos
          plan$n <- nrow(d)
        } else {
          plan <- NULL
        }
      }
    }
    r <- sql_duck_flush_one(eng, rec, plan, if (!is.null(plan)) rows[[i]])
    out[[i]] <- r$events
    err <- r$error
    skipped <- FALSE
  }
  log_places_fill(
    eng,
    vapply(recs, `[[`, 1L, "slot"),
    out,
    sql_duck_pending_text,
    own_phase = "sql.not_executed"
  )
  # (a last statement that was not executed left the engine where
  # engine_exec_steps() leaves a skipped statement: before compiling)
  # (one whose ERROR was handled: where the statement ran)
  if (skipped) {
    eng$phase <- "compile"
  } else if (!is.null(err)) {
    eng$phase <- "sql"
  }
  invisible()
}

# The statements after an ERROR: as engine_exec_steps() handles them.
sql_duck_not_executed <- function(eng) {
  if (isTRUE(eng$sql_noexec) && isTRUE(eng$session$options$notes)) {
    # (as engine_exec_steps() writes it, before the statement compiles)
    log_emit(eng, id = "sql.not_executed", phase = "compile")
  }
  if (isTRUE(eng$syntax_check)) {
    sql_set_status(eng, 0, 0)
  }
}


# One statement of a run, as sql_stmt_create() runs it when it is read:
# list(events, error), its log messages and the ERROR it raised.
sql_duck_flush_one <- function(eng, rec, plan, rows) {
  rt_reset()
  run <- function() {
    if (is.null(plan)) {
      # (planned again: the statement queries DuckDB itself; a table read
      # that is no longer one DuckDB reads, an empty one, is read by the R
      # path, the plan of no kind)
      plan <- sql_duck_route(eng, rec$st) %||% list(kind = "r")
      rows <- NULL
    }
    if (identical(rec$st$kind, "select")) {
      sql_stmt_select(eng, rec$st, plan = plan, rows = rows)
    } else {
      sql_stmt_create(eng, rec$st, plan = plan, rows = rows)
    }
    NULL
  }
  if (!identical(eng$on_error, "sas")) {
    r <- log_capture(eng, run)
    sql_duck_check_note(r$events, rec$st$kind)
    return(r)
  }
  handle <- function(e) {
    # (the ERROR handled in the step and chunk the statement was read in)
    keep <- list(eng$cur_step, eng$cur_recorded, eng$chunk_end, eng$phase)
    on.exit({
      eng$cur_step <- keep[[1]]
      eng$cur_recorded <- keep[[2]]
      eng$chunk_end <- keep[[3]]
      eng$phase <- keep[[4]]
    })
    eng$cur_step <- rec$cur_step
    eng$cur_recorded <- rec$cur_recorded
    eng$chunk_end <- rec$chunk_end
    eng$phase <- "sql"
    engine_step_error(eng, e, rec$text, sql = TRUE)
    e
  }
  r <- log_capture(eng, function() {
    tryCatch(run(), sasonr_syntax_error = handle, sasonr_runtime_error = handle)
  })
  if (is.null(r$error)) {
    sql_duck_check_note(r$events, rec$st$kind)
  }
  r
}

# A statement that ran writes its NOTE or nothing (NONOTES / SELECT > 0 rows).
sql_duck_check_note <- function(events, kind = "create_table") {
  ok_id <- if (identical(kind, "select")) "sql.no_rows" else "sql.table_created"
  if (length(events) > 1L || (length(events) && !identical(events[[1]]$id, ok_id))) {
    rlang::abort(
      "internal error: a deferred PROC SQL statement wrote other log messages than its NOTE"
    )
  }
  invisible()
}


# The rows (positions in each plan's root, in order) of WHERE plans `plans`:
# one query per root.
sql_duck_run_rows <- function(eng, plans) {
  L <- length(plans)
  # (one plan whose root was registered again after it was made, a column
  # added by a computed statement of the run: the scan, written over the
  # registration its root has now)
  if (L == 1L && identical(plans[[1]]$phys, plans[[1]]$root$phys)) {
    p <- plans[[1]]
    return(list(sql_duck_rows_sorted(sql_duck_get(eng, p$sql, p$params, p$root)$r0)))
  }
  # one scan per registered table read (and at most sql_duck_scan_max
  # distinct conditions): each statement's rows are those where all its
  # conditions hold
  out <- vector("list", L)
  # (by root: its current registration holds every column a statement of
  # the run registered, under the same names, c<j> and m<j>)
  roots <- vapply(plans, function(p) rlang::obj_address(p$root), "")
  for (rt in unique(roots)) {
    idx <- which(roots == rt)
    ph <- plans[[idx[1]]]$root$phys
    if (is.null(ph) || isTRUE(plans[[idx[1]]]$root$dead)) {
      rlang::abort("internal error: a deferred PROC SQL statement reads a released registration")
    }
    # (statements in groups whose distinct conditions fit in one scan)
    grp <- integer(length(idx))
    g <- 1L
    seen <- character()
    for (k in seq_along(idx)) {
      kk <- plans[[idx[k]]]$keys
      if (length(union(seen, kk)) > sql_duck_scan_max && length(seen)) {
        g <- g + 1L
        seen <- character()
      }
      seen <- union(seen, kk)
      grp[k] <- g
    }
    for (gi in unique(grp)) {
      ii <- idx[grp == gi]
      res <- sql_duck_scan(eng, ph, plans[ii])
      out[ii] <- res
    }
  }
  out
}

# The rows and computed item values of plans `plans` with a computed
# condition or computed SELECT items (sql_duck_route_where()): one query per
# registered table read,
#   SELECT * FROM (SELECT r0, (w_1) AS w_1, <items of 1>, (w_2) AS w_2, ...
#     FROM phys) WHERE w_1 OR w_2 ...
# (no WHERE clause when a statement has no condition), the constants of
# each statement numbered after those of the statements before it.  Each
# statement's rows are those where its condition holds (all rows without
# one), in the order of the table; its item values are those at its rows.
# The result: per plan list(proj = TRUE, r, vals) (sql_duck_rows()).
sql_duck_run_proj <- function(eng, plans) {
  L <- length(plans)
  out <- vector("list", L)
  roots <- vapply(plans, function(p) rlang::obj_address(p$root), "")
  for (rt in unique(roots)) {
    idx <- which(roots == rt)
    e <- plans[[idx[1]]]$root
    if (is.null(e$phys) || isTRUE(e$dead)) {
      rlang::abort("internal error: a deferred PROC SQL statement reads a released registration")
    }
    if (any(vapply(plans[idx], function(p) !is.null(p$cte_parent), logical(1)))) {
      out[idx] <- sql_duck_run_proj_cte(eng, e, plans[idx])
      next
    }
    sel <- vector("list", length(idx))
    par <- vector("list", length(idx))
    off <- 0L
    all_rows <- FALSE
    for (k in seq_along(idx)) {
      p <- plans[[idx[k]]]
      txt <- c(p$wsql, p$isql)
      np <- length(p$params)
      if (off > 0L && np) {
        txt <- sql_duck_shift_params(txt, off)
      }
      nm <- c(if (!is.null(p$wsql)) "w", names(p$isql))
      sel[[k]] <- paste0(txt, " AS ", nm, "_", k)
      if (is.null(p$wsql)) {
        all_rows <- TRUE
      }
      par[[k]] <- p$params
      off <- off + np
    }
    inner <- paste0("SELECT r0, ", paste(unlist(sel), collapse = ", "), " FROM ", e$phys)
    wk <- which(vapply(idx, function(i) !is.null(plans[[i]]$wsql), logical(1)))
    sql <- if (all_rows) {
      inner
    } else {
      paste0("SELECT * FROM (", inner, ") WHERE ", paste0("w_", wk, collapse = " OR "))
    }
    res <- sql_duck_get(eng, sql, unlist(par, recursive = FALSE) %||% list(), e)
    r0 <- vctrs::vec_cast(res$r0, integer())
    # (the rows of the result in the order of the table)
    at <- if (is.unsorted(r0)) order(r0, method = "radix") else seq_along(r0)
    for (k in seq_along(idx)) {
      p <- plans[[idx[k]]]
      ii <- at
      if (!is.null(p$wsql)) {
        ii <- ii[res[[paste0("w_", k)]][ii] %in% TRUE]
      }
      cols <- list()
      for (nm in names(p$isql)) {
        cols[[nm]] <- res[[paste0(nm, "_", k)]]
      }
      out[[idx[k]]] <- list(
        proj = TRUE,
        r = r0[ii],
        vals = if (!is.null(p$proj)) sql_duck_proj_vals(p$proj, cols, ii)
      )
    }
  }
  out
}

# One stacked-CTE DuckDB query for a group of deferred computed plans sharing
# root `e` where one or more statements chain onto an earlier pending table
# of the same run (`p$cte_parent`):
#   WITH _c1 AS (SELECT *, <items_1> FROM phys [WHERE w_1]),
#        _c2 AS (SELECT *, <items_2> FROM _c1), ...
#   SELECT r0, <masks and items> FROM _cM [WHERE ...]
sql_duck_run_proj_cte <- function(eng, e, grp) {
  M <- length(grp)
  steps <- vapply(grp, function(p) p$cte_step, 1L)
  p_local <- vapply(
    grp,
    function(p) if (is.null(p$cte_parent)) NA_integer_ else match(p$cte_parent, steps),
    1L
  )
  root_filter <- !is.null(grp[[1]]$wsql) && all(!is.na(p_local[-1]))
  ctes <- character(M)
  mask_col <- rep(NA_character_, M)
  out_items <- character()
  par <- vector("list", M)
  off <- 0L
  for (k in seq_len(M)) {
    p <- grp[[k]]
    st <- steps[k]
    wsql <- p$wsql
    isql <- p$isql
    np <- length(p$params)
    if (off > 0L && np) {
      if (!is.null(wsql)) {
        wsql <- sql_duck_shift_params(wsql, off)
      }
      if (length(isql)) {
        nm_i <- names(isql)
        isql <- sql_duck_shift_params(isql, off)
        names(isql) <- nm_i
      }
    }
    par[[k]] <- p$params
    off <- off + np
    exprs <- character()
    where_k <- ""
    if (k == 1L && root_filter) {
      where_k <- paste0(" WHERE ", wsql)
    } else {
      pm <- if (!is.na(p_local[k])) mask_col[p_local[k]] else NA_character_
      if (!is.na(pm) && !is.null(wsql)) {
        mc <- paste0("_", st, "_w")
        exprs <- c(exprs, sprintf("(%s AND (%s)) AS %s", pm, wsql, mc))
        mask_col[k] <- mc
      } else if (!is.na(pm)) {
        mask_col[k] <- pm
      } else if (!is.null(wsql)) {
        mc <- paste0("_", st, "_w")
        exprs <- c(exprs, sprintf("(%s) AS %s", wsql, mc))
        mask_col[k] <- mc
      }
    }
    if (length(isql)) {
      cn <- paste0("_", st, "_", names(isql))
      exprs <- c(exprs, paste0(isql, " AS ", cn))
      out_items <- c(out_items, cn)
    }
    src_tbl <- if (k == 1L) e$phys else paste0("_c", k - 1L)
    sel_k <- if (length(exprs)) {
      paste0("SELECT *, ", paste(exprs, collapse = ", "), " FROM ", src_tbl, where_k)
    } else {
      paste0("SELECT * FROM ", src_tbl, where_k)
    }
    ctes[k] <- paste0("_c", k, " AS (", sel_k, ")")
  }
  masks <- unique(mask_col[!is.na(mask_col)])
  out_cols <- c("r0", masks, out_items)
  where_tail <- if (!root_filter && !anyNA(mask_col)) {
    paste0(" WHERE ", paste(masks, collapse = " OR "))
  } else {
    ""
  }
  sql <- paste0(
    "WITH ",
    paste(ctes, collapse = ", "),
    " SELECT ",
    paste(out_cols, collapse = ", "),
    " FROM _c",
    M,
    where_tail
  )
  res <- sql_duck_get(eng, sql, unlist(par, recursive = FALSE) %||% list(), e)
  r0 <- vctrs::vec_cast(res$r0, integer())
  at <- if (is.unsorted(r0)) order(r0, method = "radix") else seq_along(r0)
  out <- vector("list", M)
  keep_idx <- vector("list", M)
  for (k in seq_len(M)) {
    p <- grp[[k]]
    st <- steps[k]
    ii <- if (is.na(mask_col[k])) at else at[res[[mask_col[k]]][at] %in% TRUE]
    keep_idx[[k]] <- ii
    r_out <- if (is.na(p_local[k])) r0[ii] else match(ii, keep_idx[[p_local[k]]])
    cols <- list()
    for (nm in names(p$isql)) {
      cols[[nm]] <- res[[paste0("_", st, "_", nm)]]
    }
    out[[k]] <- list(
      proj = TRUE,
      r = r_out,
      pos_root = r0[ii],
      vals = if (!is.null(p$proj)) sql_duck_proj_vals(p$proj, cols, ii)
    )
  }
  out
}

# The parameters $<k> of SQL texts `txt` numbered `off` higher.
sql_duck_shift_params <- function(txt, off) {
  m <- gregexpr("\\$[0-9]+", txt)
  regmatches(txt, m) <- lapply(regmatches(txt, m), function(x) {
    paste0("$", as.integer(substring(x, 2L)) + off)
  })
  txt
}

# At most this many distinct conditions in one scan (the size of a query
# stays proportional to the statements of its run).
sql_duck_scan_max <- 64L

# The rows of WHERE plans `plans`, all reading registration `phys`, in one
# scan.  Each statement's rows are the rows where all its conditions hold:
# its set of conditions.  The scan returns the rows of at least one set,
# with a boolean column per condition a set is tested with (NULL as not
# true, as in the query of one statement):
#   SELECT r0, (c2) AS b2, (c3) AS b3 FROM phys WHERE (c1) OR ...
# and the rows of a set are the rows where its columns are all true, one
# pass per distinct set (over the rows of the set within it, `up`, only its
# other conditions); with one set, the rows returned.  The result: per plan its
# row numbers (in the order of the table; plans with the same set share one
# vector) or, when the table it reads was selected by a set of the scan,
# list(r, keep, pos): also its places among the rows `pos` of that set, the
# bit tested over those rows only (a chain: each set over the rows of the
# set before).
sql_duck_scan <- function(eng, phys, plans) {
  L <- length(plans)
  # the distinct conditions (`keys`) and the distinct sets (`sets`: indices
  # into them, in increasing order), and the set of each plan (`sid`)
  conds <- vector("list", L)
  kk <- vector("list", L)
  for (i in seq_len(L)) {
    conds[[i]] <- plans[[i]]$conds
    kk[[i]] <- plans[[i]]$keys
  }
  keys <- unlist(kk)
  conds <- unlist(conds, recursive = FALSE)
  first <- !duplicated(keys)
  conds <- conds[first]
  keys <- keys[first]
  sets <- lapply(kk, function(k) sort(match(k, keys)))
  skey <- vapply(sets, paste, "", collapse = ",")
  sid <- match(skey, unique(skey))
  # (the set of the table a plan reads, when it comes through its lineage
  # and that set is one of the scan's: NA otherwise)
  psid <- vapply(
    plans,
    function(p) {
      pk <- p$parent_keys
      if (!length(pk) || !all(pk %in% keys)) {
        return(NA_integer_)
      }
      match(paste(sort(match(pk, keys)), collapse = ","), unique(skey))
    },
    1L
  )
  sets <- sets[!duplicated(skey)]
  S <- length(sets)
  csql <- vapply(conds, `[[`, "", "sql")
  cpar <- lapply(conds, function(c) c$params %||% list())
  # (the text and the constants of each set, in the order of the query)
  set_sql <- vapply(sets, function(j) paste0("(", csql[j], ")", collapse = " AND "), "")
  set_par <- lapply(sets, function(j) unlist(cpar[j], recursive = FALSE) %||% list())
  # (the WHERE clause names the sets no other set's conditions are part of:
  # a row where the conditions of a set hold is a row of each set within it)
  # (`within[t, s]`: the conditions of set t are all conditions of set s,
  # from the sets' incidence matrix in one product)
  inc <- matrix(0, S, length(keys))
  inc[cbind(rep(seq_len(S), lengths(sets)), unlist(sets))] <- 1
  within <- tcrossprod(inc, 1 - inc) == 0
  diag(within) <- FALSE
  inner <- colSums(within) == 0
  where <- paste0("(", set_sql[inner], ")", collapse = " OR ")
  # (with one set in the WHERE clause, every row returned is a row of it:
  # that set needs no bit, and with no other set the scan is its query)
  whole <- if (sum(inner) == 1L) which(inner) else 0L
  bs <- setdiff(seq_len(S), whole)
  nb <- length(bs)
  # the set whose rows a set's bit is tested over (`up`: the set of the
  # table read by the first plan with that set, when that set is another of
  # the scan's, strictly within it; NA: all rows returned).  Over the rows
  # of that set its own conditions hold, so the bit is that of the other
  # conditions only (a chain: the new condition of each statement).
  up <- rep(NA_integer_, S)
  for (i in seq_len(L)) {
    s <- sid[i]
    p <- psid[i]
    if (s != whole && is.na(up[s]) && !is.na(p) && p != s) {
      up[s] <- p
    }
  }
  # (a set is tested over the rows of a set made before it: `up` follows
  # the sets within each other, so it has no cycle)
  bit_sets <- vector("list", S)
  bit_sets[bs] <- lapply(bs, function(s) {
    if (is.na(up[s])) sets[[s]] else setdiff(sets[[s]], sets[[up[s]]])
  })
  # (the conditions the tests name, each a boolean column b<j> of the
  # result, NULL as not true)
  used <- sort(unique(unlist(bit_sets)))
  if (!length(used)) {
    res <- NULL
    r0 <- sql_duck_rows_sorted(
      sql_duck_get(
        eng,
        paste0("SELECT r0 FROM ", phys, " WHERE ", where),
        set_par[[1]],
        plans[[1]]$root
      )$r0
    )
  } else {
    sql <- paste0(
      "SELECT r0, ",
      paste0("(", csql[used], ") AS b", used, collapse = ", "),
      " FROM ",
      phys,
      " WHERE ",
      where
    )
    # (the constants in the order of their `?`: the columns, then the WHERE
    # clause)
    res <- sql_duck_get(
      eng,
      sql,
      c(
        unlist(cpar[used], recursive = FALSE),
        unlist(set_par[inner], recursive = FALSE)
      ) %||%
        list(),
      plans[[1]]$root
    )
    r0 <- vctrs::vec_cast(res$r0, integer())
    # (a filter of one table keeps the order of its rows; sorted when not)
    if (is.unsorted(r0)) {
      o <- order(r0, method = "radix")
      r0 <- r0[o]
      res <- vctrs::vec_slice(res, o)
    }
  }
  # the rows of each set: `rows`, their row numbers; `idx`, their places
  # among the rows returned (NULL: all of them), kept while a set still
  # tests its conditions over them (`left`); `keep`, their places among the
  # rows of the set `up` they are tested over
  idx <- vector("list", S)
  rows <- vector("list", S)
  keep <- vector("list", S)
  done <- logical(S)
  left <- tabulate(up[!is.na(up)], S)
  if (whole) {
    rows[[whole]] <- r0
    done[whole] <- TRUE
  }
  set_rows <- function(s) {
    if (done[s]) {
      return(invisible())
    }
    p <- up[s]
    at <- NULL
    if (!is.na(p)) {
      set_rows(p)
      at <- idx[[p]]
    }
    hold <- NULL
    for (j in bit_sets[[s]]) {
      v <- res[[paste0("b", j)]]
      if (!is.null(at)) {
        v <- v[at]
      }
      hold <- if (is.null(hold)) v else hold & v
    }
    k <- which(hold)
    idx[[s]] <<- if (is.null(at)) k else at[k]
    if (is.na(p)) {
      rows[[s]] <<- r0[k]
    } else {
      rows[[s]] <<- rows[[p]][k]
      keep[[s]] <<- k
      left[p] <<- left[p] - 1L
      if (left[p] == 0L) {
        idx[p] <<- list(NULL)
      }
    }
    if (left[s] == 0L) {
      idx[s] <<- list(NULL)
    }
    done[s] <<- TRUE
    invisible()
  }
  # a plan whose table read was selected by a set of the scan: also its
  # places among that table's rows (sql_duck_rows() takes them when that
  # table's rows are those of that set, `pos`); otherwise its row numbers
  out <- vector("list", L)
  for (i in seq_len(L)) {
    s <- sid[i]
    p <- psid[i]
    set_rows(s)
    out[[i]] <- if (!is.na(p) && p == s) {
      # (the set of the table read: every row of it)
      list(r = rows[[s]], keep = seq_along(rows[[s]]), pos = rows[[s]])
    } else if (!is.na(p) && identical(up[s], p)) {
      list(r = rows[[s]], keep = keep[[s]], pos = rows[[p]])
    } else {
      rows[[s]]
    }
  }
  out
}

# Row numbers in the order of the table (a filter keeps it in DuckDB; sorted
# when it did not).
sql_duck_rows_sorted <- function(r) {
  r <- vctrs::vec_cast(r, integer())
  if (is.unsorted(r)) sort(r, method = "radix") else r
}

# The places of the row numbers `r` in the row numbers `pos` (the rows of a
# lineage, sql_duck_rows()), NA where `r` has a number `pos` does not.  With
# `pos` in increasing order: through the place of each row number (an integer
# vector up to the last row number of `pos`, one pass over each) when that
# vector is not much longer than the input; otherwise by binary search.
sql_duck_pos_match <- function(r, pos) {
  if (!length(pos) || is.unsorted(pos, strictly = TRUE)) {
    return(match(r, pos))
  }
  if (anyNA(r)) {
    rlang::abort("internal error: a PROC SQL DuckDB lineage has a missing row number")
  }
  if (pos[1L] < 1L || (length(r) && min(r) < 1L)) {
    rlang::abort("internal error: a PROC SQL DuckDB lineage has a row number below 1")
  }
  last <- pos[length(pos)]
  if (last > sql_duck_place_max * (length(pos) + length(r))) {
    k <- findInterval(r, pos)
    k[k == 0L] <- NA_integer_
    k[pos[k] != r] <- NA_integer_
    return(k)
  }
  at <- sql_duck_place_vec(pos, last)
  k <- at[r]
  if (length(k) != length(r)) {
    rlang::abort("internal error: a PROC SQL DuckDB lineage has a row number below 1")
  }
  at <- NULL
  k[k == 0L] <- NA_integer_
  k
}

# The place vector of sql_duck_pos_match() is at most this many times as
# long as its input.
sql_duck_place_max <- 4L

# The place in `pos` of each row number up to `last` (0: not in `pos`).
sql_duck_place_vec <- function(pos, last) {
  at <- integer(last)
  at[pos] <- seq_along(pos)
  at
}

# After a program that stopped with an error: the statements still waiting
# run (the tables they create are in the session as if they had run when
# they were read); when that fails as well, they are dropped (the session
# holds no waiting statement) and the failure is the error raised.
sql_duck_flush_on_error <- function(eng) {
  s <- eng$session$sql
  if (!length(s$pend)) {
    return(invisible())
  }
  # (when that fails, its ERROR is the one raised: the statements came
  # before the error that stopped the program; the session keeps no waiting
  # statement)
  tryCatch(sql_duck_flush(eng), error = function(e) {
    s$pend <- NULL
    s$pend_tab <- NULL
    s$pend_release <- NULL
    stop(e)
  })
  invisible()
}

# No event of the log keeps the place of a deferred statement (its run was
# flushed and every place filled).
sql_duck_assert_no_pending <- function(eng) {
  if (length(eng$session$sql$pend)) {
    rlang::abort(
      "internal error: PROC SQL statements still wait for their run at the end of the program"
    )
  }
  if (log_place_open(eng, sql_duck_pending_text)) {
    rlang::abort("internal error: the log place of a deferred PROC SQL statement was not filled")
  }
  invisible()
}
