# The result of one PROC SQL segment (spec 29 §2 and §5.7.1): data only.
#
# `tables` are the tables created or changed by the segment (data frames, named
# by their WORK member names or their LIB.MEMBER key), `descriptors` their
# sas_descriptor values; `ods` the printed query results of G7 in statement
# order; `events` the log messages in order (stmt, line, level, id, args,
# text); `into` the INTO and automatic values; `counts` the rows per
# statement; `status` the kind of ERROR (or "ok"); `removed` the tables and
# views dropped; `views` the final query of each view defined or redefined;
# `last` `_LAST_` after the segment (or NULL); `state` what crosses a cut
# (the PROC SQL options after RESET and the MONOTONIC carry flag).

sas_sql_status <- c("ok", "syntax", "runtime", "missing_table", "unclassified")

sas_sql_event_levels <- c("note", "warning", "error", "echo")

sas_sql_result <- S7::new_class(
  "sas_sql_result",
  package = "sasonr",
  properties = list(
    tables = S7::class_list,
    descriptors = S7::class_list,
    ods = S7::class_list,
    events = S7::class_any,
    into = S7::class_character,
    counts = S7::class_numeric,
    status = S7::class_character,
    removed = S7::class_character,
    views = S7::class_list,
    last = NULL | S7::class_list,
    state = S7::class_list
  ),
  validator = function(self) {
    bad <- function(msg) paste0("Invalid sas_sql_result: ", msg)
    if (
      !is.list(self@tables) ||
        is.data.frame(self@tables) ||
        (length(self@tables) &&
          (is.null(names(self@tables)) ||
            anyNA(names(self@tables)) ||
            any(!nzchar(names(self@tables))) ||
            anyDuplicated(names(self@tables))))
    ) {
      return(bad("`tables` must be a named list of data frames with unique names"))
    }
    if (!all(vapply(self@tables, is.data.frame, logical(1)))) {
      return(bad("every `tables` entry must be a data frame"))
    }
    if (
      !is.list(self@descriptors) ||
        !identical(names(self@descriptors), names(self@tables))
    ) {
      return(bad("`descriptors` must be named like `tables`"))
    }
    if (!all(vapply(self@descriptors, descriptor_known, logical(1)))) {
      return(bad("every descriptor must be a sas_descriptor"))
    }
    if (
      !is.list(self@ods) ||
        is.data.frame(self@ods) ||
        !all(vapply(self@ods, inherits, logical(1), "sasonr_ods_table"))
    ) {
      return(bad("`ods` must be a list of sasonr_ods_table values"))
    }
    ev <- self@events
    ev_cols <- c("stmt", "line", "level", "id", "args", "text")
    if (!is.data.frame(ev) || !all(ev_cols %in% names(ev))) {
      return(bad("`events` must be a data frame with stmt, line, level, id, args and text"))
    }
    if (!all(ev$level %in% sas_sql_event_levels)) {
      return(bad("`events$level` must be note, warning, error or echo"))
    }
    if (!is.list(ev$args)) {
      return(bad("`events$args` must be a list column"))
    }
    if (!is.character(ev$text) || anyNA(ev$text)) {
      return(bad("`events$text` must be character"))
    }
    if (!is.integer(ev$stmt) || !is.integer(ev$line)) {
      return(bad("`events$stmt` and `events$line` must be integer"))
    }
    if (
      !is.character(self@into) ||
        (length(self@into) &&
          (is.null(names(self@into)) ||
            anyNA(names(self@into)) ||
            any(!nzchar(names(self@into))) ||
            anyDuplicated(names(self@into))))
    ) {
      return(bad("`into` must be a named character vector with non-empty unique names"))
    }
    if (!is.numeric(self@counts)) {
      return(bad("`counts` must be numeric"))
    }
    if (!rlang::is_string(self@status) || !self@status %in% sas_sql_status) {
      return(bad("`status` must be ok, syntax, runtime, missing_table or unclassified"))
    }
    if (!is.character(self@removed) || anyNA(self@removed)) {
      return(bad("`removed` must be character"))
    }
    if (
      !is.list(self@views) ||
        is.data.frame(self@views) ||
        (length(self@views) &&
          (is.null(names(self@views)) ||
            anyNA(names(self@views)) ||
            any(!nzchar(names(self@views))) ||
            anyDuplicated(names(self@views))))
    ) {
      return(bad("`views` must be a named list with unique names"))
    }
    if (!is.null(self@last)) {
      if (
        !is.list(self@last) ||
          !identical(sort(names(self@last)), c("name", "view")) ||
          !rlang::is_string(self@last$name) ||
          !is.logical(self@last$view) ||
          length(self@last$view) != 1L ||
          is.na(self@last$view)
      ) {
        return(bad("`last` must be NULL or list(name, view)"))
      }
    }
    st <- self@state
    if (
      !is.list(st) ||
        !all(c("options", "mono_carry") %in% names(st)) ||
        !is.list(st$options) ||
        !is.logical(st$mono_carry) ||
        length(st$mono_carry) != 1L ||
        is.na(st$mono_carry)
    ) {
      return(bad("`state` must be list(options, mono_carry)"))
    }
    NULL
  }
)

# A result object with every field defaulted (the execution part fills them).
new_sas_sql_result <- function(
  tables = list(),
  descriptors = list(),
  ods = list(),
  events = tibble::tibble(
    stmt = integer(),
    line = integer(),
    level = character(),
    id = character(),
    args = list(),
    text = character()
  ),
  into = stats::setNames(character(), character()),
  counts = numeric(),
  status = "ok",
  removed = character(),
  views = list(),
  last = NULL,
  state = list(options = list(), mono_carry = FALSE)
) {
  sas_sql_result(
    tables = tables,
    descriptors = descriptors,
    ods = ods,
    events = events,
    into = into,
    counts = counts,
    status = status,
    removed = removed,
    views = views,
    last = last,
    state = state
  )
}

# The SQL messages: their level and text template.  These entries belong to
# SQL; the execution part renders its events from them without the core log
# catalogue.
sql_message_table <- list(
  sql.noexec = list(
    level = "note",
    template = "NOTE: PROC SQL set option NOEXEC and will continue to check the syntax of statements."
  ),
  sql.not_executed = list(
    level = "note",
    template = "NOTE: Statement not executed due to NOEXEC option."
  ),
  sql.view_defined = list(
    level = "note",
    template = "NOTE: SQL view WORK.<name> has been defined."
  ),
  sql.table_created = list(
    level = "note",
    template = "NOTE: Table WORK.<name> created, with <nrow> rows and <ncol> columns."
  ),
  sql.order_not_selected = list(
    level = "note",
    template = "NOTE: The query as specified involves ordering by an item that doesn't appear in its SELECT clause."
  ),
  sql.view_dropped = list(level = "note", template = "NOTE: View WORK.<name> has been dropped."),
  sql.table_dropped = list(level = "note", template = "NOTE: Table WORK.<name> has been dropped."),
  sql.no_file = list(
    level = "warning",
    template = "WARNING: File WORK.<name>.DATA does not exist."
  ),
  sql.outobs = list(
    level = "warning",
    template = "WARNING: Statement terminated early due to OUTOBS=<n> option."
  ),
  sql.no_rows = list(level = "note", template = "NOTE: No rows were selected."),
  sql.var_exists = list(
    level = "warning",
    template = "WARNING: Variable <name> already exists on file WORK."
  ),
  sql.row_inserted = list(
    level = "note",
    template = "NOTE: <n> row was inserted into WORK.<name>."
  ),
  sql.rows_inserted = list(
    level = "note",
    template = "NOTE: <n> rows were inserted into WORK.<name>."
  ),
  sql.row_updated = list(level = "note", template = "NOTE: <n> row was updated in WORK.<name>."),
  sql.rows_updated = list(level = "note", template = "NOTE: <n> rows were updated in WORK.<name>."),
  sql.row_deleted = list(level = "note", template = "NOTE: <n> row was deleted from WORK.<name>."),
  sql.rows_deleted = list(
    level = "note",
    template = "NOTE: <n> rows were deleted from WORK.<name>."
  ),
  sql.table_modified = list(
    level = "note",
    template = "NOTE: Table WORK.<name> has been modified, with <ncol> columns."
  ),
  sql.remerge = list(
    level = "note",
    template = "NOTE: The query requires remerging summary statistics back with the original data."
  ),
  sql.null_columns = list(
    level = "warning",
    template = "WARNING: A table has been extended with null columns to perform the <op> set operation."
  ),
  sql.invalid_arg = list(
    level = "note",
    template = "NOTE: Invalid argument to function <fn>. Missing values may be generated."
  ),
  sql.invalid_missing_args = list(
    level = "note",
    template = "NOTE: Invalid (or missing) arguments to the <fn> function have caused the function to return a missing value."
  ),
  sql.error = list(
    level = "error",
    template = "<text>"
  ),
  sql.approx = list(
    level = "warning",
    template = "WARNING: <text>"
  )
)

sql_message_text <- function(id, args = list()) {
  m <- sql_message_table[[id]]
  if (is.null(m)) {
    rlang::abort(
      paste0("SQL message `", id, "` is not in the SQL message table."),
      .internal = TRUE
    )
  }
  lines <- m$template
  if (length(args$name) == 1L && grepl(".", args$name, fixed = TRUE)) {
    lines <- gsub("WORK.<name>", "<name>", lines, fixed = TRUE)
  }
  m <- gregexpr("<[a-z_]+>", lines)
  regmatches(lines, m) <- lapply(regmatches(lines, m), function(keys) {
    vapply(
      keys,
      function(k) {
        v <- args[[substr(k, 2L, nchar(k) - 1L)]]
        if (length(v) != 1L) {
          rlang::abort(
            paste0("SQL message `", id, "`: argument ", k, " must be one value."),
            .internal = TRUE
          )
        }
        if (is.numeric(v)) sprintf("%d", as.integer(v)) else as.character(v)
      },
      "",
      USE.NAMES = FALSE
    )
  })
  lines
}

# Record one SQL message as an event in the current segment result.  NOTES
# obey NOTES and the step NOTEs switch; warnings and errors are recorded
# always.  The text comes from the SQL message table.
sql_event_msg <- function(eng, id, ...) {
  m <- sql_message_table[[id]]
  if (is.null(m)) {
    rlang::abort(
      paste0("SQL message `", id, "` is not in the SQL message table."),
      .internal = TRUE
    )
  }
  args <- list(...)
  if (isTRUE(eng$notes) && isTRUE(eng$step_notes) || !identical(m$level, "note")) {
    sql_event_add(
      eng,
      id,
      m$level,
      args,
      text = paste(sql_message_text(id, args), collapse = "\n")
    )
  }
  invisible()
}

sql_event_add <- function(eng, id, level, args = list(), text = NULL, line = NULL, stmt = NULL) {
  if (is.null(text)) {
    text <- if (identical(id, "echo")) "" else paste(sql_message_text(id, args), collapse = "\n")
  }
  ev <- list(
    stmt = as.integer(stmt %||% eng$stmt_no %||% 0L),
    line = as.integer(line %||% eng$sql_line %||% 0L),
    level = level,
    id = id,
    args = args,
    text = text
  )
  env_append(eng, "sql_events", ev)
  invisible()
}

sql_event_data <- function(events) {
  tibble::tibble(
    stmt = vapply(events, function(e) e$stmt, 0L),
    line = vapply(events, function(e) e$line, 0L),
    level = vapply(events, function(e) e$level, ""),
    id = vapply(events, function(e) e$id, ""),
    args = lapply(events, function(e) e$args),
    text = vapply(events, function(e) e$text, "")
  )
}

# The INTO and automatic values collected during one call (an environment
# keyed by variable name; no per-value vector growth).
sql_into_vector <- function(x) {
  if (!length(x)) {
    return(stats::setNames(character(), character()))
  }
  nms <- sort(ls(x, all.names = TRUE), method = "radix")
  stats::setNames(
    vapply(nms, function(nm) as.character(get(nm, envir = x, inherits = FALSE)), ""),
    nms
  )
}

# The descriptor of a query result from its SQL result columns (sql_to_duck()).
sql_result_descriptor <- function(cols) {
  sas_descriptor(
    names = vapply(cols, `[[`, "", "id"),
    disp = vapply(cols, function(c) c$disp %||% c$name %||% c$id %||% "", ""),
    types = vapply(cols, function(c) c$type %||% "num", ""),
    lengths = vapply(cols, function(c) sql_col_len(c$len %||% 8L), 1L),
    formats = lapply(cols, function(c) c$format %||% NULL),
    informats = lapply(cols, function(c) c$informat %||% NULL),
    labels = lapply(cols, function(c) c$label %||% NULL),
    sortedby = NULL
  )
}

# The ERROR line of a SQL statement condition, as the core log renders it.
sql_error_text <- function(e) {
  msg <- conditionMessage(e)
  msg <- sub("^(Syntax error|Runtime error): ", "", msg)
  msg <- sub(" \\(SAS line [0-9]+\\)$", "", msg)
  code <- regmatches(msg, regexpr("\\(ERROR [0-9]+-[0-9]+\\)$", msg))
  if (length(code) == 1L) {
    msg <- trimws(sub("\\(ERROR [0-9]+-[0-9]+\\)$", "", msg))
    return(paste0("ERROR ", gsub("[^0-9-]", "", code), ": ", msg))
  }
  paste0("ERROR: ", msg)
}
