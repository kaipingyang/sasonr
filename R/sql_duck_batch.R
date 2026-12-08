# Runs of PROC SQL WHERE statements in one DuckDB query ------------------------
# A statement routed to DuckDB as a WHERE of one table (sql_duck_route_where())
# costs one DuckDB query, most of it the fixed cost of the call.  When the
# statements that follow it in the program are known before they run (the
# macro processor passes them on as they are: code_sink() sql_ahead), the
# run of those that are WHERE statements too is planned now and their rows
# come back in ONE query (UNION ALL of the statements' queries, each tagged
# with its place in the run).  Each statement still runs in its own turn,
# with its own plan, NOTEs, ERRORs and macro variables: when its plan is the
# one planned for it (the same query text and constants over the same
# registration), it takes the rows of the run; otherwise the rest of the run
# is dropped and it queries DuckDB itself.  So the result is that of one
# query per statement whatever happens between the statements.
#
# A run stops (the cut points) before:
# - a statement that is not CREATE TABLE ... AS SELECT of that shape: SELECT,
#   INTO (not the shape), INSERT, UPDATE, DELETE, ALTER, DROP, CREATE VIEW,
#   RESET, a global statement, a statement whose columns or constants the
#   DuckDB route does not cover (the binder's ERRORs are on the R path);
# - a statement reading a table the run creates whose lineage cannot be
#   predicted (sql_duck_batch_pred());
# - the end of the text the macro processor passes on unchanged: the next
#   `&` or `%` (a statement reading &SQLOBS or a macro variable, a macro
#   call), QUIT or the next step, sql_duck_batch_max statements;
# - OUTOBS= or INOBS= in effect.
# Planning registers the columns all statements of the run read before any
# query, so that their queries name the same registrations.

sql_duck_batch_max <- 32L

# The rows (positions in the plan's root, in order) of WHERE plan `plan`.
sql_duck_batch_rows <- function(eng, plan) {
  s <- eng$session$sql
  b <- s$batch
  if (!is.null(b)) {
    i <- b$i
    if (
      i <= length(b$sql) &&
        identical(b$sql[[i]], plan$sql) &&
        identical(b$params[[i]], plan$params)
    ) {
      b$i <- i + 1L
      if (b$i > length(b$sql)) {
        s$batch <- NULL
      }
      return(b$rows[[i]])
    }
    s$batch <- NULL
  }
  plans <- sql_duck_batch_plan(eng, plan)
  if (length(plans) < 2L) {
    p <- plans[[1]]
    return(sql_duck_rows_sorted(sql_duck_get(eng, p$sql, p$params)$r0))
  }
  L <- length(plans)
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
  rows <- unname(split(
    vctrs::vec_cast(res$r0, integer()),
    factor(vctrs::vec_cast(res$s, integer()), levels = seq_len(L) - 1L)
  ))
  rows <- lapply(rows, sql_duck_rows_sorted)
  b <- new.env(parent = emptyenv())
  b$sql <- sqls[-1L]
  b$params <- lapply(plans[-1L], `[[`, "params")
  b$rows <- rows[-1L]
  b$i <- 1L
  s$batch <- b
  rows[[1L]]
}

# Row numbers in the order of the table (a filter keeps it in DuckDB; sorted
# when it did not).
sql_duck_rows_sorted <- function(r) {
  r <- vctrs::vec_cast(r, integer())
  if (is.unsorted(r)) sort(r, method = "radix") else r
}

# The plans of the run that starts with the statement being executed
# (`plan`, its plan; eng$sql_duck_st, the statement): the first is that
# statement's (made again when planning registered more columns of its
# table).
sql_duck_batch_plan <- function(eng, plan) {
  st <- eng$sql_duck_st
  if (
    is.null(st) ||
      !is.null(eng$sql_opts$outobs) ||
      !is.null(eng$sql_opts$inobs) ||
      !identical(st$kind, "create_table")
  ) {
    return(list(plan))
  }
  steps <- sql_duck_ahead_steps(eng, st)
  if (!length(steps)) {
    return(list(plan))
  }
  sql <- eng$session$sql
  sql_duck_batch_walk(eng, st, plan, steps)
  # (planned again: the registrations stay as the first walk left them)
  cur <- sql_duck_route(eng, st)
  if (!identical(cur$kind, "where")) {
    rlang::abort("internal error: a PROC SQL statement in DuckDB was not planned again")
  }
  n <- sql$reg_n
  plans <- sql_duck_batch_walk(eng, st, cur, steps)
  if (!identical(sql$reg_n, n)) {
    return(list(cur))
  }
  c(list(cur), plans)
}

# The plans of the statements `steps` that follow statement `st` (plan
# `plan`) in its run.
sql_duck_batch_walk <- function(eng, st, plan, steps) {
  made <- st$table
  preds <- list()
  preds[[st$table]] <- sql_duck_batch_pred(
    plan,
    st$query,
    sql_duck_work_src(eng, st$query$from[[1]])
  )
  plans <- vector("list", min(length(steps), sql_duck_batch_max))
  n <- 0L
  for (stp in steps) {
    if (n >= sql_duck_batch_max || !identical(stp$type, "sql")) {
      break
    }
    s <- stp$stmt
    if (!identical(s$kind, "create_table") || !sql_duck_shape(s$query)) {
      break
    }
    src <- s$query$from[[1]]
    if (src$name %in% made) {
      pr <- preds[[src$name]]
      if (
        is.null(pr) ||
          !is.null(src$libref) && !identical(tolower(src$libref), "work") ||
          length(src$options) ||
          !is.null(eng$session$views[[src$name]])
      ) {
        break
      }
      din <- pr$d
      p <- sql_duck_route_where(eng, s$query, pr)
    } else {
      din <- sql_duck_work_src(eng, src)
      p <- sql_duck_route(eng, s)
    }
    if (!identical(p$kind, "where")) {
      break
    }
    n <- n + 1L
    plans[[n]] <- p
    made <- c(made, s$table)
    preds[s$table] <- list(sql_duck_batch_pred(p, s$query, din))
  }
  plans[seq_len(n)]
}

# The predicted lineage of the table WHERE plan `p` of query `q` creates from
# the table `din` (sql_duck_reg_adopt()): list(d, lin), its columns, taken as
# pass-through columns of the plan's root, or NULL.
sql_duck_batch_pred <- function(p, q, din) {
  r <- p$root
  if (is.null(r) || is.null(r$df) || is.null(din) || length(p$conds) > sql_duck_lineage_max) {
    return(NULL)
  }
  nm <- names(din)
  out <- unique(unlist(lapply(q$items, function(it) {
    if (isTRUE(it$star)) nm else nm[nm == it$expr$name]
  })))
  if (!length(out) || !all(out %in% names(r$df))) {
    return(NULL)
  }
  list(
    d = vctrs::new_data_frame(unclass(r$df)[out], n = nrow(r$df)),
    lin = list(root = r, root_name = p$root_name, pos = NULL, conds = p$conds, vars = out)
  )
}

# The statements after `st` in the program text the macro processor passes on
# unchanged (code_sink() sql_ahead), parsed once per piece of text: the
# steps of the last piece after `st` when it is one of them, otherwise the
# next piece.  NULL when there are none or the text does not parse as it is.
sql_duck_ahead_steps <- function(eng, st) {
  a <- eng$sql_ahead_cache
  if (!is.null(a)) {
    for (k in seq.int(a$i, length.out = max(0L, length(a$steps) - a$i + 1L))) {
      if (identical(a$steps[[k]]$stmt, st)) {
        a$i <- k + 1L
        if (k < length(a$steps)) {
          return(a$steps[(k + 1L):length(a$steps)])
        }
        break
      }
    }
  }
  eng$sql_ahead_cache <- NULL
  ahead <- eng$session$macro$sql_ahead
  if (!is.function(ahead) || is.null(txt <- ahead(sql_duck_batch_max))) {
    return(NULL)
  }
  prog <- tryCatch(
    withCallingHandlers(
      parse_program(
        lex_tokens(txt$text, txt$line),
        resolved = TRUE,
        sql_open = TRUE,
        recover = FALSE
      ),
      condition = function(c) stop("not planned")
    ),
    error = function(e) NULL
  )
  steps <- prog$steps
  if (!length(steps)) {
    return(NULL)
  }
  a <- new.env(parent = emptyenv())
  a$steps <- steps
  a$i <- 1L
  eng$sql_ahead_cache <- a
  steps
}
