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
# run reads (sql_duck_scan(): each distinct condition once, as a boolean
# column; at most sql_duck_scan_max per scan), then each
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
  if (
    !isTRUE(getOption("sasonr.sql_duck", TRUE)) ||
      !identical(st$kind, "create_table") ||
      !is.null(eng$sql_opts$inobs) ||
      !is.null(eng$sql_opts$outobs) ||
      !sql_duck_shape(q) ||
      grepl(".", st$table, fixed = TRUE)
  ) {
    return(no)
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
      return(no)
    }
    plan <- sql_duck_route_where(eng, q, pend)
    d <- pend$d
  } else {
    # (the shape and options are checked above: the route of the shape,
    # as sql_duck_route() takes it)
    plan <- sql_duck_route_where(eng, q)
    d <- sql_duck_work_src(eng, src)
  }
  # (the plan of a statement made while no statement waits is its plan: no
  # flush comes in between; the caller uses it, sql_stmt_create().  With
  # statements waiting, the flush may replace a table the plan reads: the
  # statement is planned again after it)
  planned <- if (!length(s$pend)) structure(FALSE, plan = list(plan)) else FALSE
  # (a statement with more conditions than one scan holds runs alone)
  if (!identical(plan$kind, "where") || is.null(d) || length(plan$conds) > sql_duck_scan_max) {
    return(list(ok = FALSE, planned = planned))
  }
  # the columns of the new table: names of the table read, no duplicate (a
  # WARNING), all of them its root's values (the lineage of the new table)
  nm <- names(d)
  out <- unlist(lapply(q$items, function(it) if (isTRUE(it$star)) nm else nm[nm == it$expr$name]))
  r <- plan$root
  if (!length(out) || anyDuplicated(tolower(out)) || !all(out %in% names(r$df))) {
    return(list(ok = FALSE, planned = planned))
  }
  # (under NONOTES a statement writes no NOTE that could keep its place in
  # the log: it is not deferred)
  if (!(rt_notes_on() && isTRUE(eng$step_notes))) {
    return(list(ok = FALSE, planned = planned))
  }
  list(ok = TRUE, plan = plan, pend = pend, d = d, out = out, src = src)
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
  # (the event as log_emit() records it, without its rendering; made before
  # env_append() takes the events)
  slot <- length(eng$events) + 1L
  env_append(
    eng,
    "events",
    list(
      seq = slot,
      step = eng$step_no %||% 0L,
      phase = log_phase_of(eng),
      kind = "note",
      id = "raw",
      args = list(),
      at = NULL,
      places = NULL,
      text = sql_duck_pending_text,
      src = vctrs::vec_cast(eng$src_line %||% 0L, integer())
    )
  )
  slot <- length(eng$events)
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
  assign(
    st$table,
    list(d = vctrs::new_data_frame(unclass(r$df)[out], n = nrow(r$df)), lin = lin),
    envir = s$pend_tab
  )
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
      try(sql_duck_unregister(s$con, phys), silent = TRUE)
    },
    add = TRUE
  )
  rows <- sql_duck_run_rows(eng, lapply(recs, `[[`, "plan"))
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
      out[[i]] <- sql_duck_capture(eng, function() sql_duck_not_executed(eng))$events
      skipped <- TRUE
      next
    }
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
    r <- sql_duck_flush_one(eng, rec, plan, if (!is.null(plan)) rows[[i]])
    out[[i]] <- r$events
    err <- r$error
    skipped <- FALSE
  }
  sql_duck_fill_slots(eng, vapply(recs, `[[`, 1L, "slot"), out)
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

# The events `f()` writes, kept apart from the log: list(events, error).
sql_duck_capture <- function(eng, f) {
  saved <- eng$events
  eng$events <- list()
  on.exit({
    eng$events <- saved
  })
  err <- f()
  list(events = eng$events, error = err)
}

# One statement of a run, as sql_stmt_create() runs it when it is read:
# list(events, error), its log messages and the ERROR it raised.
sql_duck_flush_one <- function(eng, rec, plan, rows) {
  rt_reset()
  run <- function() {
    if (is.null(plan)) {
      # (planned again: the statement queries DuckDB itself)
      plan <- sql_duck_route(eng, rec$st)
      rows <- NULL
    }
    if (is.null(plan)) {
      rlang::abort("internal error: a deferred PROC SQL statement has no plan when it runs")
    }
    sql_stmt_create(eng, rec$st, plan = plan, rows = rows)
    NULL
  }
  if (!identical(eng$on_error, "sas")) {
    r <- sql_duck_capture(eng, run)
    sql_duck_check_note(r$events)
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
  r <- sql_duck_capture(eng, function() {
    tryCatch(run(), sasonr_syntax_error = handle, sasonr_runtime_error = handle)
  })
  if (is.null(r$error)) {
    sql_duck_check_note(r$events)
  }
  r
}

# A statement that ran writes its NOTE or nothing (NONOTES).
sql_duck_check_note <- function(events) {
  if (length(events) > 1L || (length(events) && !identical(events[[1]]$id, "sql.table_created"))) {
    rlang::abort(
      "internal error: a deferred PROC SQL statement wrote other log messages than its NOTE"
    )
  }
  invisible()
}

# Put the events `out[[i]]` in the place of event `slots[i]` of the log: the
# events from the first slot on are rebuilt once (their numbers, and the
# numbers of the messages for the step as a whole, follow).
sql_duck_fill_slots <- function(eng, slots, out) {
  ev <- eng$events
  # (one reference to the events, so that they are changed in place)
  eng$events <- NULL
  on.exit(eng$events <- ev)
  for (k in seq_along(slots)) {
    if (!identical(ev[[slots[k]]]$text, sql_duck_pending_text)) {
      rlang::abort("internal error: the log place of a deferred PROC SQL statement moved")
    }
  }
  if (all(lengths(out) == 1L)) {
    # one event in each place (the common case): no event moves
    for (k in seq_along(slots)) {
      old <- ev[[slots[k]]]
      e <- out[[k]][[1]]
      keep <- if (identical(e$id, "sql.not_executed")) {
        c("seq", "step", "src")
      } else {
        c("seq", "step", "phase", "src")
      }
      e[keep] <- old[keep]
      ev[[slots[k]]] <- e
    }
    return(invisible())
  }
  # (an ERROR: the events from the first place on are numbered again)
  first <- slots[1]
  n <- length(ev)
  tail <- ev[first:n]
  ev <- ev[seq_len(first - 1L)]
  is_slot <- (first:n) %in% slots
  pieces <- vector("list", length(tail))
  k <- 0L
  for (j in seq_along(tail)) {
    if (is_slot[j]) {
      k <- k + 1L
      old <- tail[[j]]
      if (!identical(old$text, sql_duck_pending_text)) {
        rlang::abort("internal error: the log place of a deferred PROC SQL statement moved")
      }
      pieces[[j]] <- lapply(out[[k]], function(e) {
        # (written where the statement was read)
        keep <- if (identical(e$id, "sql.not_executed")) {
          c("step", "src")
        } else {
          c("step", "phase", "src")
        }
        e[keep] <- old[keep]
        e
      })
    } else {
      pieces[[j]] <- list(tail[[j]])
    }
  }
  len <- lengths(pieces)
  # the new number of each old event from the first slot on
  newpos <- first - 1L + cumsum(len)
  new <- unlist(pieces, recursive = FALSE)
  for (j in seq_along(new)) {
    new[[j]]$seq <- first - 1L + j
  }
  ses <- eng$program$step_end_seq
  if (length(ses)) {
    m <- ses >= first
    if (any(m)) {
      if (any(is_slot[ses[m] - first + 1L])) {
        rlang::abort("internal error: a deferred PROC SQL statement's place is a step message")
      }
      ses[m] <- newpos[ses[m] - first + 1L]
      eng$program$step_end_seq <- ses
    }
  }
  ev <- c(ev, new)
  invisible()
}

# The rows (positions in each plan's root, in order) of WHERE plans `plans`:
# one query per root.
sql_duck_run_rows <- function(eng, plans) {
  L <- length(plans)
  if (L == 1L) {
    p <- plans[[1]]
    return(list(sql_duck_rows_sorted(sql_duck_get(eng, p$sql, p$params)$r0)))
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

# At most this many distinct conditions in one scan (the size of a query
# stays proportional to the statements of its run).
sql_duck_scan_max <- 64L

# The rows of WHERE plans `plans`, all reading registration `phys`, in one
# scan: SELECT r0, <condition 1> AS b1, ... FROM phys WHERE b1 OR ...; each
# condition two-valued (coalesce(..., false): a NULL is not a selected row,
# as in the query of one statement), each statement's rows the rows where
# its conditions are all true.
sql_duck_scan <- function(eng, phys, plans) {
  conds <- list()
  keys <- character()
  for (p in plans) {
    new <- !p$keys %in% keys
    conds <- c(conds, p$conds[new])
    keys <- c(keys, p$keys[new])
  }
  k <- length(conds)
  # the conditions as bits of integer columns, 31 a column (bit i of word w:
  # condition 31 (w - 1) + i): the result holds 4 bytes per 31 conditions
  # and row, not a column per condition
  word <- (seq_len(k) - 1L) %/% 31L + 1L
  bit <- (seq_len(k) - 1L) %% 31L
  W <- max(word)
  csql <- vapply(conds, `[[`, "", "sql")
  wsql <- vapply(
    seq_len(W),
    function(w) {
      i <- which(word == w)
      paste0(
        "(",
        paste0(
          "CASE WHEN coalesce(",
          csql[i],
          ", false) THEN ",
          2^bit[i],
          " ELSE 0 END",
          collapse = " + "
        ),
        ")::INTEGER AS w",
        w
      )
    },
    ""
  )
  sql <- paste0(
    "SELECT * FROM (SELECT r0, ",
    paste(wsql, collapse = ", "),
    " FROM ",
    phys,
    ") WHERE ",
    paste0("w", seq_len(W), " <> 0", collapse = " OR ")
  )
  params <- unlist(lapply(conds, `[[`, "params"), recursive = FALSE) %||% list()
  res <- sql_duck_get(eng, sql, params)
  r0 <- vctrs::vec_cast(res$r0, integer())
  # (a filter of one table keeps the order of its rows; sorted when not)
  if (is.unsorted(r0)) {
    o <- order(r0, method = "radix")
    r0 <- r0[o]
    res <- vctrs::vec_slice(res, o)
  }
  # the rows (of the scan) where all conditions `k` hold
  # (once per set of conditions: a statement's set is the set of the table
  # read by the next statement of a chain; the most recent ones are kept)
  memo <- new.env(parent = emptyenv())
  holds <- function(k) {
    j <- sort(match(k, keys))
    mk <- paste(j, collapse = ",")
    hit <- memo[[mk]]
    if (!is.null(hit)) {
      return(hit)
    }
    sel <- NULL
    for (w in unique(word[j])) {
      mask <- as.integer(sum(2^bit[j[word[j] == w]]))
      s <- bitwAnd(res[[paste0("w", w)]], mask) == mask
      sel <- if (is.null(sel)) s else sel & s
    }
    # (bounded memory: the two sets made last, the oldest goes first)
    if (length(recent) >= 2L) {
      rm(list = recent[1L], envir = memo)
      recent <<- recent[-1L]
    }
    assign(mk, sel, envir = memo)
    recent <<- c(recent, mk)
    sel
  }
  recent <- character()
  lapply(plans, function(p) {
    # a statement selecting from a table of its lineage: the conditions of
    # that table are among its own, so that table's rows are the scan's rows
    # where they hold, and the statement's rows are its positions among them
    # (one pass over the scan; sql_duck_rows() checks them against the
    # table's own positions).  The table read first: in a chain its set of
    # conditions is the one the statement before made (holds()).
    pk <- p$parent_keys
    psel <- if (length(pk)) holds(pk)
    sel <- holds(p$keys)
    r <- r0[sel]
    if (is.null(psel)) {
      return(r)
    }
    list(r = r, keep = cumsum(psel)[sel], np = sum(psel))
  })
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
  for (ev in eng$events) {
    if (identical(ev$text, sql_duck_pending_text)) {
      rlang::abort("internal error: the log place of a deferred PROC SQL statement was not filled")
    }
  }
  invisible()
}
