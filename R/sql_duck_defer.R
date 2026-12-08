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
# The run is flushed (sql_duck_flush()): its queries go to DuckDB as ONE
# query (UNION ALL, each tagged with its place in the run), then each
# statement runs in its turn as without deferral (sql_stmt_create() with its
# plan and rows): its WORK member, metadata, _LAST_, &SQLOBS and &SQLRC,
# and its NOTE in its place.  Flush points (everything that may read what the
# run writes, or must come after it):
# - any PROC SQL statement that is not deferred (another shape, a join,
#   SELECT, INTO, INSERT, UPDATE, DELETE, ALTER, DROP, CREATE VIEW, DESCRIBE,
#   RESET, a statement that fails), before it is routed;
# - any other step or global statement, QUIT (engine_exec_steps());
# - a macro reference to &SQLOBS, &SQLRC, &SQLOOPS or &SYSLAST, any %SYSFUNC
#   (it may read WORK; ses$sql_flush: mv_get(), mac_sysfunc());
# - the end of the program, also after an error (engine_program());
# - sql_duck_defer_max statements in the run (the next one flushes first).
# A statement whose table read was pending and whose lineage turns out to be
# another than the one planned queries DuckDB itself (planned again).

sql_duck_defer_max <- 32L

# Whether statement `st` is deferred (TRUE) or must run now.
sql_duck_defer <- function(eng, st) {
  s <- eng$session$sql
  q <- st$query
  if (
    !isTRUE(getOption("sasonr.sql_duck", TRUE)) ||
      !identical(st$kind, "create_table") ||
      !is.null(eng$sql_opts$inobs) ||
      !is.null(eng$sql_opts$outobs) ||
      !sql_duck_shape(q) ||
      grepl(".", st$table, fixed = TRUE)
  ) {
    return(FALSE)
  }
  if (length(s$pend) >= sql_duck_defer_max) {
    sql_duck_flush(eng)
  }
  src <- q$from[[1]]
  pend <- s$pend_tab[[src$name]]
  if (!is.null(pend)) {
    if (
      is.null(pend$lin) ||
        !is.null(src$libref) && !identical(tolower(src$libref), "work") ||
        length(src$options) ||
        !is.null(eng$session$views[[src$name]])
    ) {
      return(FALSE)
    }
    plan <- sql_duck_route_where(eng, q, pend)
    d <- pend$d
  } else {
    plan <- sql_duck_route(eng, st)
    d <- sql_duck_work_src(eng, src)
  }
  if (!identical(plan$kind, "where") || is.null(d)) {
    return(FALSE)
  }
  # the columns of the new table: names of the table read, no duplicate (a
  # WARNING), all of them its root's values (the lineage of the new table)
  nm <- names(d)
  out <- unlist(lapply(q$items, function(it) if (isTRUE(it$star)) nm else nm[nm == it$expr$name]))
  r <- plan$root
  if (!length(out) || anyDuplicated(tolower(out)) || !all(out %in% names(r$df))) {
    return(FALSE)
  }
  notes <- rt_notes_on() && isTRUE(eng$step_notes)
  slot <- NULL
  if (notes) {
    log_emit(eng, kind = "note", text = "NOTE: (PROC SQL table pending)", split = FALSE)
    slot <- length(eng$events)
  }
  lin <- if (!isTRUE(r$dead) && length(plan$conds) <= sql_duck_lineage_max) {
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
    notes = notes,
    src = if (!is.null(pend)) src$name,
    src_lin = pend$lin
  )
  env_append(s, "pend", rec)
  assign(
    st$table,
    list(d = vctrs::new_data_frame(unclass(r$df)[out], n = nrow(r$df)), lin = lin),
    envir = s$pend_tab
  )
  TRUE
}

# Run the statements waiting for the query of their run (see the top).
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
      try(sql_duck_unregister(s$con, phys), silent = TRUE)
    },
    add = TRUE
  )
  rows <- sql_duck_run_rows(eng, lapply(recs, `[[`, "plan"))
  for (i in seq_along(recs)) {
    rec <- recs[[i]]
    plan <- rec$plan
    if (!is.null(rec$src)) {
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
    sql_duck_flush_one(eng, rec, plan, if (!is.null(plan)) rows[[i]])
  }
  invisible()
}

# One statement of a run: as sql_stmt_create() runs it, its NOTE in its place.
sql_duck_flush_one <- function(eng, rec, plan, rows) {
  saved <- eng$events
  eng$events <- list()
  rt_reset()
  ok <- FALSE
  on.exit({
    new <- eng$events
    # (one reference to the events, so that the slot is filled in place: a
    # copy of the log per statement would be work n^2 in its length)
    eng$events <- NULL
    events <- saved
    saved <- NULL
    if (ok) {
      if (
        length(new) != length(rec$slot) ||
          (length(new) && !identical(new[[1]]$id, "sql.table_created"))
      ) {
        eng$events <- events
        rlang::abort(
          "internal error: a deferred PROC SQL statement wrote other log messages than its NOTE"
        )
      }
      if (length(new)) {
        old <- events[[rec$slot]]
        ev <- new[[1]]
        ev[c("seq", "step", "phase", "src")] <- old[c("seq", "step", "phase", "src")]
        events[[rec$slot]] <- ev
      }
    }
    eng$events <- events
  })
  if (is.null(plan)) {
    # (planned again: the statement queries DuckDB itself)
    plan <- sql_duck_route(eng, rec$st)
    rows <- NULL
  }
  if (is.null(plan)) {
    rlang::abort("internal error: a deferred PROC SQL statement has no plan when it runs")
  }
  sql_stmt_create(eng, rec$st, plan = plan, rows = rows)
  ok <- TRUE
  invisible()
}

# The rows (positions in each plan's root, in order) of WHERE plans `plans`:
# one query.
sql_duck_run_rows <- function(eng, plans) {
  L <- length(plans)
  if (L == 1L) {
    p <- plans[[1]]
    return(list(sql_duck_rows_sorted(sql_duck_get(eng, p$sql, p$params)$r0)))
  }
  sqls <- vapply(plans, `[[`, "", "sql")
  body <- paste0(
    "SELECT ",
    seq_len(L) - 1L,
    " AS s,",
    substring(sqls, nchar("SELECT") + 1L),
    collapse = " UNION ALL "
  )
  params <- unlist(lapply(plans, `[[`, "params"), recursive = FALSE) %||% list()
  res <- sql_duck_get(eng, body, params)
  rows <- split(
    vctrs::vec_cast(res$r0, integer()),
    factor(vctrs::vec_cast(res$s, integer()), levels = seq_len(L) - 1L)
  )
  lapply(unname(rows), sql_duck_rows_sorted)
}

# Row numbers in the order of the table (a filter keeps it in DuckDB; sorted
# when it did not).
sql_duck_rows_sorted <- function(r) {
  r <- vctrs::vec_cast(r, integer())
  if (is.unsorted(r)) sort(r, method = "radix") else r
}

# The places of the row numbers `r` in the row numbers `pos`, both in
# increasing order (the rows of a lineage, sql_duck_rows()): one pass over
# both, NA where `r` has a number `pos` does not.
sql_duck_pos_match <- function(r, pos) {
  if (is.unsorted(pos, strictly = TRUE)) {
    return(match(r, pos))
  }
  k <- findInterval(r, pos)
  k[k == 0L] <- NA_integer_
  k[pos[k] != r] <- NA_integer_
  k
}
