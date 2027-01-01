# ODS OUTPUT: ODS tables written as data sets.
#
# `ODS OUTPUT <table>=<data set> ...;` adds requests to the session ODS state
# (`sas_ods_settings` ods_output slot).  The requests apply to the next PROC step: a DATA
# step leaves them pending; PROC PRINT produces no requested table, so it
# writes the WARNING "Output ... was not created" and the requests end; a
# PROC MEANS or PROC TABULATE step writes each requested table to WORK (sas_rt_proc()); any
# other step with requests pending fails loud.  The log writes the data set
# NOTEs, then the WARNING, before the observations read (log_close_order,
# parts "ods" and "ods.warn").  Without PERSIST= the requests end with the
# PROC step.  A MEANS or TABULATE step that writes only ODS OUTPUT data sets makes the
# data set `_LAST_` (with OUT= data sets the last OUT= data set stays
# `_LAST_`).
#
# Supported: the table name `Summary` or the path `Means.Summary` (without
# BY) of PROC MEANS, the table name `Table` or the path
# `Tabulate.Report.Table` of PROC TABULATE (proc_tabulate_output.R), several
# requests in one statement, a one-level or WORK. data set name.
# MATCH_ALL, PERSIST=, quoted labels, `name#n`, data set options, the default
# DATAn name and the actions (CLOSE, CLEAR, SHOW, SELECT, EXCLUDE, ALL, NONE)
# fail loud.

parse_ods_output <- function(p, line) {
  advance(p, 2L)
  # ODS OUTPUT CLOSE: the pending requests are dropped
  if (tk_type(p) == "name" && tolower(tk_val(p)) == "close") {
    advance(p)
    if (tk_type(p) != "semi") {
      abort_unsupported("ODS OUTPUT CLOSE with anything after it", line)
    }
    advance(p)
    return(list(type = "global", kind = "ods_output_close", line = line))
  }
  # one request per '=' before the semicolon; allocate before parsing them
  nreq <- 0L
  for (k in 0L:(p$n - p$pos)) {
    t <- tk_type(p, k)
    if (t == "semi" || t == "eof") {
      break
    }
    if (is_op(p, "=", k)) {
      nreq <- nreq + 1L
    }
  }
  reqs <- vector("list", nreq)
  ir <- 0L
  while (tk_type(p) != "semi") {
    if (at_eof(p)) {
      abort_syntax("missing semicolon after ODS OUTPUT", line)
    }
    if (tk_type(p) != "name") {
      abort_unsupported(
        paste("ODS OUTPUT with", tok_desc(p), "(supported: <table>=<data set>)"),
        line
      )
    }
    parts <- tk_val(p)
    advance(p)
    while (tk_type(p) == "dot" && tk_type(p, 1L) == "name") {
      parts <- c(parts, tk_val(p, 1L))
      advance(p, 2L)
    }
    match_all <- FALSE
    if (tk_type(p) == "lparen") {
      advance(p)
      if (tk_type(p) == "name" && tk_low(p) == "match_all") {
        advance(p)
        match_all <- TRUE
      } else {
        abort_unsupported("ODS OUTPUT options PERSIST= and NOWARN (only MATCH_ALL)", line)
      }
      if (tk_type(p) != "rparen") {
        abort_unsupported("ODS OUTPUT options after MATCH_ALL", line)
      }
      advance(p)
    }
    if (!is_op(p, "=")) {
      abort_unsupported(
        paste0(
          "ODS OUTPUT ",
          toupper(paste(parts, collapse = ".")),
          " (supported: <table>=<data set>; actions and the default data set name are not)"
        ),
        line
      )
    }
    advance(p)
    if (tk_type(p) != "name") {
      abort_unsupported("ODS OUTPUT with a data set name that is not a sasonr name", line)
    }
    ds <- tk_low(p)
    advance(p)
    if (tk_type(p) == "dot" && tk_type(p, 1L) == "name") {
      if (ds != "work") {
        abort_unsupported(
          paste0("ODS OUTPUT data set in library ", toupper(ds), " (supported: WORK)"),
          line
        )
      }
      ds <- tk_low(p, 1L)
      advance(p, 2L)
    }
    if (tk_type(p) == "lparen") {
      abort_unsupported("data set options on an ODS OUTPUT data set", line)
    }
    ir <- ir + 1L
    reqs[[ir]] <- list(object = parts, ds = ds, line = line, match_all = match_all)
  }
  advance(p)
  list(type = "global", kind = "ods_output", requests = reqs, line = line)
}

# The requests that match the table `tb` (name or full path, case-insensitive).
ods_output_match <- function(req, tb) {
  obj <- tolower(req$object)
  if (length(obj) == 1L) {
    return(identical(obj, tolower(ods_table_get(tb, "name"))))
  }
  identical(paste(obj, collapse = "."), tolower(ods_table_get(tb, "path")))
}

# Write the requested tables of a step.  `writer(tables, spec, line)` builds the
# data set (list(data, meta)) of one request from the tables it matches.
# Returns list(data = the data sets (named list for sas_rt_store()), notes = the
# data set NOTEs, missing = the requested tables the step does not produce); the
# session merge queues the NOTEs and the WARNING (proc_merge_diag()).
ods_output_write <- function(tables, spec, reqs, writer, proc) {
  out <- list()
  notes <- list()
  missing <- character()
  for (rq in reqs) {
    if (length(rq$object) > 3L) {
      abort_unsupported(
        paste0(
          "ODS OUTPUT path ",
          paste(rq$object, collapse = "."),
          " (supported: <table> or the full path)"
        ),
        rq$line
      )
    }
    if (length(rq$object) > 1L && !identical(tolower(rq$object[1]), tolower(proc))) {
      abort_unsupported(
        paste0(
          "ODS OUTPUT ",
          paste(rq$object, collapse = "."),
          " in a PROC ",
          toupper(proc),
          " step (a table this step does not produce)"
        ),
        rq$line
      )
    }
    hit <- Filter(function(tb) ods_output_match(rq, tb), tables)
    if (length(hit) == 0L) {
      # a table name the step does not produce: the WARNING after the data set
      # NOTEs (a path, or Summary of a step without printed tables, fails loud)
      if (length(rq$object) > 1L || length(tables) == 0L) {
        abort_unsupported(
          paste0(
            "ODS OUTPUT ",
            paste(rq$object, collapse = "."),
            ": the step does not produce the table"
          ),
          rq$line
        )
      }
      if (length(missing) > 0L) {
        abort_unsupported("two ODS OUTPUT requests for tables the step does not produce", rq$line)
      }
      missing <- c(missing, rq$object)
      next
    }
    if (isTRUE(rq$match_all) && length(hit) > 1L) {
      if (!identical(tolower(ods_table_get(hit[[1]], "name")), "onewayfreqs")) {
        abort_unsupported(
          paste0("ODS OUTPUT ", rq$object[1], "(MATCH_ALL) of ", length(hit), " tables"),
          rq$line
        )
      }
      dsn <- ods_match_all_names(rq$ds, length(hit))
      for (i in seq_along(hit)) {
        if (dsn[i] %in% names(out)) {
          abort_unsupported(
            paste0("two ODS OUTPUT requests for the data set WORK.", toupper(dsn[i])),
            rq$line
          )
        }
        res <- writer(hit[i], spec, rq$line)
        out[[dsn[i]]] <- res
        notes <- c(
          notes,
          list(list(name = toupper(dsn[i]), nobs = nrow(res$data), nvar = ncol(res$data)))
        )
      }
      next
    }
    if (rq$ds %in% names(out)) {
      abort_unsupported(
        paste0("two ODS OUTPUT requests for the data set WORK.", toupper(rq$ds)),
        rq$line
      )
    }
    res <- writer(hit, spec, rq$line)
    out[[rq$ds]] <- res
    notes <- c(
      notes,
      list(list(name = toupper(rq$ds), nobs = nrow(res$data), nvar = ncol(res$data)))
    )
  }
  list(data = out, notes = notes, missing = missing)
}

# MEANS Summary as a data set.  The columns: the BY variables, the CLASS
# variables (with their format and label), NObs (with CLASS), then per
# analysis variable VName_<var> and Label_<var> (more than one variable;
# Label_ only when one of them has a label) and <var>_<Statistic>.  The tables
# of the step (BY groups, TYPES) are concatenated in order; a CLASS variable
# that is not in a table is blank.  N and NObs have the format BEST<w>. (w:
# the digits of the largest count), the other statistics BEST12.  Layouts
# outside this fail loud.
means_ods_stats <- c("n", "mean", "std", "min", "max", "sum", "median", "q1", "q3", "lclm", "uclm")

means_ods_output <- function(tables, sp, line) {
  no <- function(what) {
    abort_unsupported(paste("ODS OUTPUT of the MEANS Summary table with", what), line)
  }
  if (length(sp$ways) > 0L) {
    no("WAYS")
  }
  if (isTRUE(sp$descendtypes) || any(sp$by_desc %||% FALSE)) {
    no("DESCENDING")
  }
  if (isTRUE(sp$nonobs)) {
    no("NONOBS")
  }
  # STACKODSOUTPUT gives the data set another layout (one row per analysis
  # variable); that layout is not built
  if (isTRUE(sp$stackodsoutput)) {
    no("STACKODSOUTPUT")
  }
  if (!is.null(sp$freq) || !is.null(sp$weight) || length(sp$ids) > 0L) {
    no("FREQ, WEIGHT or ID")
  }
  if (!is.null(sp$maxdec) || !identical(as.integer(sp$fw), 12L)) {
    no("MAXDEC= or FW=")
  }
  if (!identical(sp$vardef, "df")) {
    no("VARDEF=")
  }
  bad_stats <- setdiff(sp$stats, means_ods_stats)
  if (length(bad_stats) > 0L) {
    no(paste0("the statistic(s) ", toupper(paste(bad_stats, collapse = ", "))))
  }
  if (
    any(c("lclm", "uclm") %in% sp$stats) && (!isTRUE(sp$two_sided) || !identical(sp$alpha, 0.05))
  ) {
    no("one-sided confidence limits or ALPHA=")
  }
  info <- sp$info
  cn <- vapply(sp$class, `[[`, "", "name")
  for (cl in sp$class) {
    if (cl$missing || cl$descending || !identical(cl$order, "internal")) {
      no("CLASS options MISSING, ORDER= or DESCENDING")
    }
  }
  cols <- list()
  for (v in sp$by) {
    i <- info[[v]]
    if (!i$char || !is.null(i$fmt) || !is.null(i$label)) {
      no("a numeric, formatted or labelled BY variable")
    }
    cols[[length(cols) + 1L]] <- list(name = v, disp = i$disp, char = TRUE, len = i$len, src = "by")
  }
  for (v in cn) {
    i <- info[[v]]
    if (!i$char) {
      no("a numeric CLASS variable")
    }
    cols[[length(cols) + 1L]] <- list(
      name = v,
      disp = i$disp,
      char = TRUE,
      len = i$len,
      fmt = i$fmt,
      label = i$label,
      src = "class"
    )
  }
  # counts: BEST<w>. with w the digits of the largest count of the step
  counts <- unlist(lapply(tables, function(tb) {
    d <- ods_table_data(tb)
    nm <- c(
      if (length(cn) > 0L) "NObs",
      if ("n" %in% sp$stats) paste0(vapply(sp$vars, function(v) info[[v]]$disp, ""), "_N")
    )
    unlist(lapply(nm, function(x) d[[x]]))
  }))
  cw <- if (length(counts) > 0L) max(1L, nchar(sprintf("%.0f", max(counts, 0)))) else 1L
  best_n <- fmt_spec("best", cw)
  best <- fmt_spec("best", 12L)
  if (length(cn) > 0L) {
    cols[[length(cols) + 1L]] <- list(
      name = "nobs",
      disp = "NObs",
      char = FALSE,
      len = 8L,
      fmt = best_n,
      label = "N Obs",
      src = "NObs"
    )
  }
  multi <- length(sp$vars) > 1L
  has_label <- any(vapply(sp$vars, function(v) !is.null(info[[v]]$label), TRUE))
  for (v in sp$vars) {
    ai <- info[[v]]
    if (ai$char) {
      no("a character analysis variable")
    }
    if (multi) {
      cols[[length(cols) + 1L]] <- list(
        name = tolower(paste0("VName_", ai$disp)),
        disp = paste0("VName_", ai$disp),
        char = TRUE,
        len = nchar(ai$disp),
        label = "Variable",
        value = ai$disp
      )
      if (has_label) {
        lab <- ai$label %||% ""
        cols[[length(cols) + 1L]] <- list(
          name = tolower(paste0("Label_", ai$disp)),
          disp = paste0("Label_", ai$disp),
          char = TRUE,
          len = max(1L, nchar(lab)),
          label = "Label",
          value = lab
        )
      }
    }
    for (s in sp$stats) {
      disp <- paste0(ai$disp, "_", means_autoname[[s]])
      cols[[length(cols) + 1L]] <- list(
        name = tolower(disp),
        disp = disp,
        char = FALSE,
        len = 8L,
        fmt = if (s == "n") best_n else best,
        label = paste(means_stat_heading(s, sp$alpha), collapse = " "),
        src = disp
      )
    }
  }
  nms <- vapply(cols, `[[`, "", "name")
  if (anyDuplicated(nms)) {
    no(paste0("two columns named ", toupper(nms[anyDuplicated(nms)])))
  }
  meta <- proc_out_meta(lapply(cols, function(cc) cc[setdiff(names(cc), c("src", "value"))]))
  if (length(sp$by) == 0L && length(sp$types) == 0L && length(tables) != 1L) {
    no("more than one table")
  }
  parts <- lapply(tables, function(tb) {
    by <- ods_table_get(tb, "by")
    d <- ods_table_data(tb)
    n <- nrow(d)
    if (length(cn) > 0L && !any(vapply(cn, function(v) info[[v]]$disp %in% names(d), TRUE))) {
      no("a TYPES request that includes the type ()")
    }
    x <- lapply(cols, function(cc) {
      val <- if (identical(cc$src, "by")) {
        by$values[[cc$name]]
      } else if (identical(cc$src, "class")) {
        if (cc$disp %in% names(d)) d[[cc$disp]] else rep("", n)
      } else if (!is.null(cc$value)) {
        cc$value
      } else {
        d[[cc$src]]
      }
      vctrs::vec_recycle(val, n)
    })
    names(x) <- nms
    tibble::new_tibble(x, nrow = n)
  })
  data <- ods_stack(parts)
  names(data) <- meta@names
  list(data = data, meta = meta)
}

# The WARNING for a requested table the step did not produce, wrapped at
# LINESIZE with continuation lines under the message text.  Only the line
# breaks of the documented form (after "Also," and "verify that") are
# supported.
ods_not_created_lines <- function(name, ls = rt_linesize()) {
  text <- paste0(
    "WARNING: Output '",
    name,
    "' was not created.  Make sure that the output object name, label, or path is ",
    "spelled correctly.  Also, verify that the appropriate procedure options are used to produce the requested ",
    "output object.  For example, verify that the NOPRINT option is not used."
  )
  lines <- log_wrap(text, indent = 9L, ls = ls)
  if (
    length(lines) != 3L ||
      !endsWith(lines[1], "correctly.  Also,") ||
      !endsWith(lines[2], "For example, verify that")
  ) {
    abort_unsupported(
      paste0("the WARNING for the ODS OUTPUT table ", name, " at LINESIZE=", ls),
      NULL
    )
  }
  lines
}


# ODS TRACE ON: the "Output Added" lines of the ODS tables of a PROC step,
# for the tables whose name, label, template and path are known (MEANS
# Summary; PRINT, whose label names its data set and whose template line is
# "Data Name:  ProcPrintTable"); other tables fail loud.
ods_trace_lines <- function(tables, step) {
  out <- character()
  for (tb in tables) {
    proc <- ods_table_get(tb, "proc") %||% ""
    name <- ods_table_get(tb, "name") %||% ""
    if (!is.null(ods_table_get(tb, "by"))) {
      abort_unsupported(paste0("ODS TRACE of BY-group tables of PROC ", toupper(proc)), step$line)
    }
    if (proc == "Means" && name == "Summary") {
      fields <- c(
        paste0("Label:      ", ods_table_get(tb, "label")),
        paste0("Template:   ", ods_table_get(tb, "template"))
      )
    } else if (proc == "Print" && name == "Print") {
      ds <- step$options$data$name
      if (is.null(ds) || grepl(".", ds, fixed = TRUE)) {
        abort_unsupported("ODS TRACE of PROC PRINT without DATA= of a WORK data set", step$line)
      }
      fields <- c(paste0("Label:      Data Set WORK.", toupper(ds)), "Data Name:  ProcPrintTable")
    } else if (
      proc == "Compare" &&
        name %in% c("CompareDatasets", "CompareVariables", "CompareSummary", "CompareDifferences")
    ) {
      fields <- c(paste0("Label:      ", ods_table_get(tb, "label")), "Data Name:  BatchOutput")
    } else {
      abort_unsupported(
        paste0("ODS TRACE of the table ", name, " of PROC ", toupper(proc)),
        step$line
      )
    }
    out <- c(
      out,
      "",
      "Output Added:",
      "-------------",
      paste0("Name:       ", name),
      fields,
      paste0("Path:       ", ods_table_get(tb, "path")),
      "-------------"
    )
  }
  out
}

# The tables of one name stacked into one data set (ODS OUTPUT without
# MATCH_ALL), with one bind of all the parts (data.table::rbindlist(); the
# parts have the same columns, `fill` covers parts without a column).
ods_stack <- function(parts) {
  if (length(parts) == 1L) {
    return(parts[[1L]])
  }
  d <- data.table::rbindlist(parts, use.names = TRUE, fill = TRUE)
  tibble::as_tibble(data.table::setDF(d))
}

# `proc_ods_output_value(tables, w)` computes the ODS OUTPUT data sets of a
# procedure result's `@output` (`res@ods@output`); `w` is the typed
# `sas_proc_ods_writer` value with the writer inputs and result gates.
proc_ods_output_value <- function(tables, w) {
  if (isTRUE(w@untabled)) {
    label <- proc_result_name(list(tables = tables, call = w@call))
    abort_unsupported(paste0(
      "the ODS tables of a PROC ",
      label,
      " result whose output is not an ODS table yet (it is in the listing, `sas_ods_listing()`)"
    ))
  }
  if (isTRUE(w@is_print)) {
    abort_unsupported(
      "the ODS tables of a PROC PRINT result (PROC PRINT has no output tables; the listing is `sas_ods_listing()`, the HTML view `sas_ods_html()`)"
    )
  }
  freq_tables_gate(tables)
  od <- if (nzchar(w@proc)) list(proc = w@proc, spec = w@spec, formats = w@formats) else NULL
  proc_ods_data(list(tables = tables, ods = od, call = w@call))
}

# The ODS OUTPUT data sets of a procedure result (its ODS OUTPUT writer):
# Without MATCH_ALL: one data set per table name, in the order the names
# first occur, each built from all the tables of that name by the writer of
# the procedure (`ods_output` of its registry entry), exactly as `ODS OUTPUT
# <name>=<data set>` builds it in a program: the BY variables in front, the
# objects of the name concatenated.  With MATCH_ALL: one data set per table,
# named by ods_match_all_names(), each with the `path` of its table and the
# values of its BY group (`by`, NULL without BY groups); a name with several
# tables needs the `ods_match_all` check of the procedure.  `first`: only
# the data set(s) of the first table name (as_tibble()).  A procedure
# without a writer, a table name its writer does not build and every layout
# the writer does not support fail loud.  Returns a named list of tibbles.
proc_ods_data <- function(x, match_all = FALSE, first = FALSE) {
  tables <- x$tables
  tnames <- vapply(tables, function(tb) ods_table_get(tb, "name") %||% "", "")
  want <- unique(tnames)
  if (isTRUE(first)) {
    want <- want[1]
  }
  od <- x$ods
  if (is.null(od)) {
    abort_unsupported(
      paste0(
        "the ODS OUTPUT data sets of the PROC ",
        proc_result_name(x),
        if (length(want) && any(nzchar(want))) {
          paste0(" tables ", paste(want, collapse = ", "))
        } else {
          " result"
        },
        " (the listing is `sas_ods_listing()`, the HTML view `sas_ods_html()`)"
      ),
      NULL
    )
  }
  e <- proc_registry_entry(od$proc)
  line <- od$spec$line
  bad <- setdiff(want, names(e$templates))
  if (length(bad)) {
    abort_unsupported(
      paste0("the ODS OUTPUT data set of the PROC ", toupper(od$proc), " table ", bad[1]),
      line
    )
  }
  build <- function(tbs) {
    with_fmt_catalog(od$formats, out_data_tibble(e$ods_output(tbs, od$spec, line)))
  }
  # an unsupported layout: the error says that the printed output is there
  tryCatch(
    proc_ods_data_build(tables, tnames, want, match_all, e, od, line, build),
    sasonr_unsupported = function(cnd) {
      rlang::abort(
        c(
          conditionMessage(cnd),
          i = "The listing (`sas_ods_listing()`) and the HTML view (`sas_ods_html()`) still show the tables."
        ),
        class = setdiff(class(cnd), c("rlang_error", "error", "condition")),
        sas_line = cnd$sas_line
      )
    }
  )
}

proc_ods_data_build <- function(tables, tnames, want, match_all, e, od, line, build) {
  out <- list()
  for (nm in want) {
    hit <- tables[tnames == nm]
    if (!isTRUE(match_all)) {
      out[[nm]] <- build(hit)
      next
    }
    if (length(hit) > 1L) {
      if (is.null(e$ods_match_all)) {
        by <- any(vapply(hit, function(tb) !is.null(ods_table_get(tb, "by")), NA))
        abort_unsupported(
          paste0(
            "ODS OUTPUT ",
            nm,
            "(MATCH_ALL) of PROC ",
            toupper(od$proc),
            if (by) " with BY groups" else paste0(" with ", length(hit), " tables")
          ),
          line
        )
      }
      e$ods_match_all(hit, od$spec, line)
    }
    dsn <- ods_match_all_names(nm, length(hit))
    for (i in seq_along(hit)) {
      d <- build(hit[i])
      attr(d, "path") <- ods_table_get(hit[[i]], "path")
      attr(d, "by") <- ods_table_get(hit[[i]], "by")$values
      out[[dsn[i]]] <- d
    }
  }
  out
}

# The names of the data sets of ODS OUTPUT <name>(MATCH_ALL): the name, then
# the name with 1, 2, ... appended, or, when the name ends in a number, the
# numbers that follow it (May5, May6, May7).
ods_match_all_names <- function(name, n) {
  if (n < 1L) {
    return(character())
  }
  num <- regmatches(name, regexpr("[0-9]+$", name))
  if (length(num)) {
    stem <- substr(name, 1L, nchar(name) - nchar(num))
    return(paste0(stem, as.numeric(num) + seq_len(n) - 1L))
  }
  c(name, if (n > 1L) paste0(name, seq_len(n - 1L)))
}

# MATCH_ALL of the Summary tables of several BY groups: one data set per BY
# group, holding the BY variable and the statistic columns.  Only one BY
# variable, one analysis variable and the statistic MEAN are supported;
# CLASS variables, counts (whose BEST<w>. width comes from the counts of the
# data set), other statistics and several BY or analysis variables fail
# loud.
means_ods_match_all <- function(tables, sp, line) {
  no <- function(what) {
    abort_unsupported(paste("ODS OUTPUT Summary(MATCH_ALL) of PROC MEANS with", what), line)
  }
  if (length(sp$by) != 1L) {
    no(if (length(sp$by)) "more than one BY variable" else "several tables without BY groups")
  }
  if (length(sp$class)) {
    no("CLASS variables")
  }
  if (!identical(sp$stats, "mean")) {
    no("statistics other than MEAN alone")
  }
  if (length(sp$vars) != 1L) {
    no("more than one analysis variable")
  }
  invisible(TRUE)
}
