# Core adapter of one PROC SQL statement segment (spec 29 §5.7.1).  The
# execution part is data-only; this file is the one place that builds its
# tables lookup from the session, applies the result once, and writes the
# log, WORK and open destinations (G6; the adapter stays in the core).

# Snapshot the session state a segment result can change, for rollback.
sql_adapter_undo <- function(eng, res) {
  s <- eng$session
  names_touched <- unique(c(names(res@tables), res@removed, names(res@views)))
  data <- lapply(
    stats::setNames(names_touched, names_touched),
    function(nm) get0(nm, envir = s$work, inherits = FALSE)
  )
  macro_names <- unique(c(tolower(names(res@into)), "syslast", "sysdsn"))
  auto_names <- c("sqlobs", "sqlrc", "syslast", "sysdsn")
  macro <- lapply(
    stats::setNames(macro_names, macro_names),
    function(nm) {
      env <- if (nm %in% auto_names) {
        eng$mses$globals
      } else {
        mv_find(eng$mses, nm) %||% mv_current(eng$mses)
      }
      list(env = env, value = get0(nm, envir = env, inherits = FALSE))
    }
  )
  auto_unknown <- lapply(
    stats::setNames(macro_names, macro_names),
    function(nm) mv_auto_unknown_get(eng$mses, nm)
  )
  work_out <- lapply(
    stats::setNames(names_touched, names_touched),
    function(nm) get0(nm, envir = s$work_out, inherits = FALSE)
  )
  list(
    data = data,
    meta = s$meta,
    unordered = s$unordered,
    views = s$views,
    last = s$last,
    last_view = s$last_view,
    last_ods = s$last_ods,
    macro = macro,
    auto_unknown = auto_unknown,
    approx = s$rt$approx,
    work_out = work_out,
    work_out_queue = s$work_out$.queue,
    work_out_pos = s$work_out$.pos,
    opts = eng$sql_opts,
    mono = eng$sql_mono_carry,
    log_mark = log_mark(eng),
    listing = eng$listing,
    html_n = eng$html_n
  )
}

# The tables lookup of a session segment: the session store bound as the
# execution store for the lookup helper (the helper is also used by the pure
# execution's local store).
sql_session_tables <- function(eng) {
  sql_tables_from_store(eng$session, include_views = FALSE, load = FALSE)
}

# SQLOBS and SQLRC of the session after an ERROR of a program's SQL statement
# (the error handling of the session engine; the execution part records the
# values of a direct result instead).
sql_session_status <- function(eng, sqlobs, sqlrc = 0) {
  s <- eng$session
  mv_global_set(eng$mses, "sqlobs", as.character(sqlobs))
  mv_global_set(eng$mses, "sqlrc", as.character(sqlrc))
  mv_auto_unknown_del(eng$mses, "sqlrc")
  invisible()
}

sql_adapter_restore <- function(eng, undo) {
  s <- eng$session
  for (nm in names(undo$data)) {
    if (is.null(undo$data[[nm]])) {
      if (exists(nm, envir = s$work, inherits = FALSE)) {
        rm(list = nm, envir = s$work)
      }
    } else {
      assign(nm, undo$data[[nm]], envir = s$work)
    }
    sql_duck_forget(s, nm)
  }
  s$meta <- undo$meta
  s$unordered <- undo$unordered
  s$views <- undo$views
  s$last <- undo$last
  s$last_view <- undo$last_view
  s$last_ods <- undo$last_ods
  log_approx_set(s$rt, undo$approx)
  for (nm in names(undo$work_out)) {
    v <- undo$work_out[[nm]]
    if (is.null(v)) {
      if (exists(nm, envir = s$work_out, inherits = FALSE)) {
        rm(list = nm, envir = s$work_out)
      }
    } else {
      assign(nm, v, envir = s$work_out)
    }
  }
  s$work_out$.queue <- undo$work_out_queue
  s$work_out$.pos <- undo$work_out_pos
  for (nm in names(undo$macro)) {
    m <- undo$macro[[nm]]
    v <- m$value
    env <- m$env
    if (is.null(v)) {
      if (exists(nm, envir = env, inherits = FALSE)) {
        rm(list = nm, envir = env)
      }
    } else {
      assign(nm, v, envir = env)
    }
    a <- undo$auto_unknown[[nm]]
    if (is.null(a)) {
      mv_auto_unknown_del(eng$mses, nm)
    } else {
      mac_auto_unknown(eng$mses, nm, a)
    }
  }
  eng$sql_opts <- undo$opts
  eng$sql_mono_carry <- undo$mono
  log_rewind(eng, undo$log_mark)
  eng$listing <- undo$listing
  eng$html_n <- undo$html_n
  invisible()
}

# Apply one segment result to the session, then its events and outputs.
# State is changed before any event/output is written; failure rolls the
# session back to the undo point and drops the queued events.
sql_adapter_apply <- function(eng, res, st) {
  s <- eng$session
  undo <- sql_adapter_undo(eng, res)
  ok <- FALSE
  tryCatch(
    {
      tbl_nms <- names(res@tables)
      tbl_unordered <- vapply(
        tbl_nms,
        function(nm) isTRUE(attr(res@tables[[nm]], "sasonr.unordered", exact = TRUE)),
        NA
      )
      for (nm in names(res@tables)) {
        d <- res@tables[[nm]]
        if (!inherits(d, "tbl_df")) {
          d <- tibble::as_tibble(d)
        }
        m <- res@descriptors[[nm]]
        if (isTRUE(attr(d, "sasonr.sortedby_unknown", exact = TRUE))) {
          m@sort_validated <- FALSE
          m@sortedby <- NULL
          m@sort_known <- FALSE
        }
        if (isTRUE(attr(d, "sasonr.sort_trust", exact = TRUE)) && !is.null(m@sortedby)) {
          m@sort_validated <- TRUE
        }
        old <- s$meta[[nm]]
        if (!is.null(old)) {
          if (nzchar(old@memlabel)) {
            m@memlabel <- old@memlabel
          }
          if (nzchar(old@typemem)) m@typemem <- old@typemem
        }
        lab <- attr(d, "label", exact = TRUE)
        if (!is.null(lab) && is.character(lab) && length(lab) == 1L && nzchar(lab)) {
          m@memlabel <- lab
        }
        tp <- attr(d, "sasonr.typemem", exact = TRUE)
        if (!is.null(tp) && is.character(tp) && length(tp) == 1L && nzchar(tp)) {
          m@typemem <- tp
        }
        s$meta[[nm]] <- m
        out <- res@work_out[[nm]]
        attr(d, "label") <- NULL
        attr(d, "sasonr.typemem") <- NULL
        attr(d, "sasonr.sortedby_unknown") <- NULL
        attr(d, "sasonr.sort_trust") <- NULL
        attr(d, "sasonr.unordered") <- NULL
        assign(nm, d, envir = s$work)
        sql_duck_forget(s, nm)
        work_out_set(s, nm, d, out)
      }
      s$unordered <- union(
        setdiff(s$unordered, tbl_nms[!tbl_unordered]),
        tbl_nms[tbl_unordered]
      )
      for (nm in names(res@views)) {
        s$views[[nm]] <- res@views[[nm]]
      }
      for (nm in res@removed) {
        if (exists(nm, envir = s$work, inherits = FALSE)) {
          rm(list = nm, envir = s$work)
        }
        s$meta[[nm]] <- NULL
        s$views[[nm]] <- NULL
        sql_duck_forget(s, nm)
        work_out_set(s, nm, NULL, list())
        if (
          !is.null(s$sql$member_meta) &&
            exists(nm, envir = s$sql$member_meta, inherits = FALSE)
        ) {
          rm(list = nm, envir = s$sql$member_meta)
        }
      }
      s$unordered <- setdiff(s$unordered, res@removed)
      if (st$kind %in% c("create_table", "create_like", "create_cols")) {
        s$unordered <- setdiff(s$unordered, names(res@tables))
      }
      if (!is.null(res@last)) {
        session_set_last(s, res@last$name, view = isTRUE(res@last$view))
      }
      auto <- intersect(names(res@into), c("sqlobs", "sqlrc"))
      for (nm in setdiff(names(res@into), auto)) {
        mv_let(eng$mses, nm, res@into[[nm]], how = "INTO")
      }
      if (length(auto)) {
        if ("sqlobs" %in% auto) {
          mv_global_set(eng$mses, "sqlobs", res@into[["sqlobs"]])
        }
        if ("sqlrc" %in% auto) {
          mv_global_set(eng$mses, "sqlrc", res@into[["sqlrc"]])
          mv_auto_unknown_del(eng$mses, "sqlrc")
        }
      }
      ev <- res@events
      if (nrow(ev)) {
        for (k in which(ev$id == "sql.approx")) {
          f <- ev$args[[k]]$feature
          if (is.character(f) && length(f) == 1L && nzchar(f)) {
            log_approx_add(s$rt, f)
          }
        }
      }
      # events after the state, still before the step's own close
      if (nrow(ev)) {
        for (k in seq_len(nrow(ev))) {
          level <- ev$level[[k]]
          id <- ev$id[[k]]
          args <- ev$args[[k]]
          text <- ev$text[[k]]
          if (identical(level, "error")) {
            next
          }
          # (the approximate-feature warning is recorded in @events; the
          # session log writes its NOTE once at the end, as before)
          if (identical(id, "sql.approx")) {
            next
          }
          if (identical(level, "echo")) {
            log_emit(eng, "echo", text = "")
          } else if (!is.null(sql_message_table[[id]])) {
            rlang::exec(log_emit, eng, id = id, !!!args)
          } else {
            log_emit(eng, kind = level, text = text)
          }
        }
      }
      # G7 tables: listing and HTML, in statement order
      html_out <- list()
      if (identical(st$kind, "select") && !isTRUE(res@state$options$noprint)) {
        if (length(res@ods)) {
          for (tb in res@ods) {
            engine_add_listing(
              eng,
              sas_sql_listing(
                tb,
                eng$ods_settings@titles,
                options = list(linesize = s$options$linesize %||% 132L)
              ),
              st$line,
              proc = "sql"
            )
          }
          html_out <- sql_html_output(
            eng,
            res@ods,
            st$line,
            options = list(center = html_center(s$options))
          )
        } else if (length(res@counts) && identical(res@counts[[1L]], 0)) {
          html_out <- sql_html_output(
            eng,
            list(),
            st$line,
            options = list(center = html_center(s$options))
          )
        }
      }
      lib_flush(eng)
      sql_html_commit(eng, html_out)
      ok <- TRUE
    },
    error = function(e) {
      sql_adapter_restore(eng, undo)
      stop(e)
    }
  )
  invisible(ok)
}

# Run one parsed SQL statement in the session through the pure execution part.
sql_adapter_step <- function(eng, st, tables = NULL) {
  s <- eng$session
  tm <- eng$timing
  if (identical(st$kind, "create_view") && length(lib_step_refs(st$query))) {
    abort_unsupported("a PROC SQL view of a member of a permanent library", st$line)
  }
  lib_prepare(eng, st)
  if (!is.null(tm)) {
    timing_mark(tm, "read")
  }
  tables <- tables %||% sql_session_tables(eng)
  sh_tables <- sql_sashelp_tables_for(list(st))
  if (!is.null(sh_tables)) {
    tables <- S7::set_props(tables, sashelp = sh_tables)
  }
  opts <- eng$sql_opts %||% list()
  opts$notes <- isTRUE(s$options$notes)
  opts$step_notes <- isTRUE(eng$step_notes)
  opts$linesize <- s$options$linesize %||% 132L
  opts$yearcutoff <- s$options$yearcutoff %||% 1940L
  opts$nosqlremerge <- isTRUE(s$options$nosqlremerge)
  opts$state <- list(mono_carry = isTRUE(eng$sql_mono_carry))
  opts$catch_errors <- identical(eng$on_error, "sas")
  if (identical(st$kind, "create_table")) {
    opts$layout_inputs <- list(sql_session_layout_inputs(eng, sql_layout_refs(st$query)))
  }
  res <- sas_sql_execute(
    list(st),
    tables,
    options = opts,
    settings = sas_settings(linesize = s$options$linesize %||% 132L),
    con = s$sql
  )
  if (!is.null(tm)) {
    timing_mark(tm, "execute")
  }
  err <- attr(res, "sql_error_condition", exact = TRUE)
  sql_adapter_apply(eng, res, st)
  eng$sql_opts <- res@state$options
  eng$sql_mono_carry <- isTRUE(res@state$mono_carry)
  if (!is.null(tm)) {
    timing_mark(tm, "write")
  }
  if (!is.null(err)) {
    engine_step_error(eng, err, "", sql = TRUE)
  } else if (!identical(res@status, "ok")) {
    abort_unsupported(
      paste0("a PROC SQL statement result with status ", res@status),
      st$line
    )
  }
  invisible(res)
}

# G8: the core side of the pure layout planner -------------------------------

# The G5-shaped member metadata of the tables query `q` reads:
# libname, memname, memtype, nobs, memlabel, typemem and descriptor.
# A view is a VIEW row without a descriptor (its layout is unknown and it is
# never run here). `header = TRUE` reads the header of a permanent-library
# member the translation has not written.
sql_session_layout_inputs <- function(eng, refs, header = FALSE) {
  s <- eng$session %||% eng$s
  refs <- unique(as.character(refs))
  n <- length(refs)
  libname <- memname <- memtype <- memlabel <- typemem <- character(n)
  nobs <- rep(NA_real_, n)
  descs <- vector("list", n)
  keep <- logical(n)
  for (i in seq_len(n)) {
    nm <- refs[i]
    if (!is.null(s$views[[nm]])) {
      libname[i] <- "WORK"
      memname[i] <- toupper(nm)
      memtype[i] <- "VIEW"
      keep[i] <- TRUE
      next
    }
    m <- s$meta[[nm]]
    if (
      is.null(m) &&
        header &&
        lib_is_key(nm) &&
        !nm %in% (eng$lib_written %||% character())
    ) {
      m <- lib_header_meta(s, nm)
    }
    if (is.null(m)) {
      next
    }
    lay <- if (descriptor_known(m)) m else NULL
    if (is.null(lay)) {
      next
    }
    if (grepl(".", nm, fixed = TRUE)) {
      libname[i] <- toupper(sub("[.].*$", "", nm))
      memname[i] <- toupper(sub("^[^.]*[.]", "", nm))
    } else {
      libname[i] <- "WORK"
      memname[i] <- toupper(nm)
    }
    memtype[i] <- "DATA"
    memlabel[i] <- m@memlabel
    typemem[i] <- m@typemem
    descs[i] <- list(lay)
    keep[i] <- TRUE
  }
  tibble::tibble(
    libname = libname[keep],
    memname = memname[keep],
    memtype = memtype[keep],
    nobs = nobs[keep],
    memlabel = memlabel[keep],
    typemem = typemem[keep],
    descriptor = descs[keep]
  )
}

# The pure plan of `st` over the session's current member metadata.
sql_session_layout_plan <- function(eng, st, header = FALSE) {
  kind <- st$kind %||% ""
  refs <- if (identical(kind, "create_like")) {
    as.character(st$source)
  } else if (!is.null(st$query)) {
    sql_layout_refs(st$query)
  } else {
    character()
  }
  sql_layout_plan_of(st, sql_session_layout_inputs(eng, refs, header = header))
}

# sas_translate(): apply one statement's plan to the session metadata, the
# unordered flags, _LAST_ and the run-time INTO names. Returns the planned
# metadata by table for the translated step (empty for no planned table).
sql_layout_adapter <- function(
  eng,
  st,
  header = identical(st$kind %||% "", "create_table")
) {
  s <- eng$session %||% eng$s
  # (CREATE TABLE ... AS forgets the target before its inputs are built: the
  # target's old layout is not a layout of the query, and a library target
  # is marked written before a header lookup)
  if (identical(st$kind %||% "", "create_table")) {
    for (x in st$table) {
      s$meta[[x]] <- NULL
    }
    keys <- st$table[vapply(st$table, lib_is_key, NA)]
    eng$lib_written <- union(eng$lib_written %||% character(), keys)
  }
  m_like <- if (identical(st$kind %||% "", "create_like")) s$meta[[st$source]]
  plan <- sql_session_layout_plan(eng, st, header = header)
  for (x in plan@forget) {
    s$meta[[x]] <- NULL
  }
  keys <- plan@forget[vapply(plan@forget, lib_is_key, NA)]
  eng$lib_written <- union(eng$lib_written %||% character(), keys)
  made <- list()
  if (identical(plan@kind, "create_like")) {
    s$meta[[plan@table]] <- m_like
  } else if (length(plan@table) == 1L && descriptor_known(plan@descriptor)) {
    m <- plan@descriptor
    if (!is.null(m@sortedby)) {
      m@sort_validated <- TRUE
    }
    if (isTRUE(plan@sort_unknown)) {
      m@sort_validated <- FALSE
      m@sortedby <- NULL
      m@sort_known <- FALSE
    }
    s$meta[[plan@table]] <- m
    if (identical(plan@kind, "create_table")) {
      made <- stats::setNames(list(m), plan@table)
    }
  }
  if (length(plan@ordered)) {
    s$unordered <- setdiff(s$unordered, plan@ordered)
  }
  if (!is.null(plan@last)) {
    session_set_last(s, plan@last$name, view = isTRUE(plan@last$view))
  }
  if (!is.null(plan@into)) {
    ad <- mac_ctx()
    ad$rt_vars <- union(ad$rt_vars %||% character(), plan@into$rt_vars)
    ad$rt_prefixes <- union(
      ad$rt_prefixes %||% character(),
      plan@into$rt_prefixes
    )
  }
  made
}

# Commit the HTML outputs of one SQL segment after the WORK and metadata
# changes have been flushed (and after lib_flush()): the HTML destination,
# the ODS HTML FILE= page list and the step_finished hooks.

# Commit the HTML outputs of one SQL segment after the WORK and metadata
# changes have been flushed (and after lib_flush()): the HTML destination,
# the ODS HTML FILE= page list and the step_finished hooks.

# Commit the HTML outputs of one SQL segment after the WORK and metadata
# changes have been flushed (and after lib_flush()): the HTML destination,
# the ODS HTML FILE= page list and the step_finished hooks.
sql_html_commit <- function(eng, outs) {
  if (!length(outs)) {
    return(invisible())
  }
  s <- eng$session
  eng_html_append(eng, outs)
  hf <- eng$ods_dest@html_file
  if (!is.null(hf)) {
    out0 <- hf$outputs
    k0 <- length(out0)
    out0[k0 + seq_along(outs)] <- outs
    hf$outputs <- out0
    eng_set_ods_dest(eng, S7::set_props(eng$ods_dest, html_file = hf))
  }
  for (o in outs) {
    session_emit("step_finished", s, list(o))
  }
  invisible()
}

# SASHELP members named in FROM of `stmts`, read through the core SASHELP
# reader and passed to `sas_sql_execute()` on the data-only `sashelp`
# `sashelp` property of the `tables` lookup
# (the `members` metadata of the lookup is
# left untouched). Members absent from the SASHELP directory are omitted so
# the SQL query itself fails loud with the statement line as before.
sql_sashelp_tables_for <- function(stmts) {
  # explicit pre-order stack (children pushed in reverse field order so the
  # first field is visited first); user-sized AST depth never recurses in R
  collect <- function(x, line) {
    out <- vector("list", 16L)
    n_out <- 0L
    stack <- vector("list", 64L)
    stack[[1L]] <- list(x = x, line = line)
    top <- 1L
    while (top > 0L) {
      it <- stack[[top]]
      stack[top] <- list(NULL)
      top <- top - 1L
      el <- it$x
      if (!is.list(el)) {
        next
      }
      if (
        is.character(el$libref) &&
          length(el$libref) == 1L &&
          identical(tolower(el$libref), "sashelp") &&
          is.character(el$name) &&
          length(el$name) == 1L
      ) {
        n_out <- n_out + 1L
        if (n_out > length(out)) {
          length(out) <- 2L * n_out
        }
        out[n_out] <- list(list(name = tolower(el$name), line = el$line %||% it$line))
      }
      n <- length(el)
      if (n > 0L) {
        if (top + n > length(stack)) {
          length(stack) <- max(2L * top, top + n + 16L)
        }
        for (k in seq_len(n)) {
          ch <- el[[n - k + 1L]]
          top <- top + 1L
          stack[top] <- list(list(x = ch, line = it$line))
        }
      }
    }
    length(out) <- n_out
    out
  }
  recs <- unlist(
    lapply(stmts, function(st) collect(st, st$line %||% 1L)),
    recursive = FALSE,
    use.names = FALSE
  )
  if (!length(recs)) {
    return(NULL)
  }
  nms <- vapply(recs, `[[`, character(1), "name")
  recs <- recs[!duplicated(nms)]
  keep <- vapply(recs, function(rec) !is.null(sashelp_files(rec$name)), logical(1))
  recs <- recs[keep]
  if (!length(recs)) {
    return(NULL)
  }
  out <- lapply(recs, function(rec) sashelp_member(rec$name, rec$line))
  stats::setNames(out, vapply(recs, `[[`, character(1), "name"))
}
