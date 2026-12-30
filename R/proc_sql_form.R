# The procedure form of PROC SQL (spec 12 sections 2 and 10): the SQL text
# and named data frames in, a result object out, no session.  The statements
# run in a scratch session through the engine of a PROC SQL step in a
# program, so the two forms share one implementation.  The step form
# `sas_proc_step(s, sas_proc_sql(sql, options = ...))` runs the step in a
# session: its WORK, its macro variables and its log (sql_step_submit()).

# The options of the PROC SQL statement that the procedure form takes: the
# options the engine accepts (sql_proc_options, sql_parse.R): those it acts
# on (NOPRINT/PRINT, NUMBER/NONUMBER, OUTOBS=, INOBS=), the defaults of a
# batch step (EXEC, ERRORSTOP, REMERGE, NODOUBLE, NOFLOW, NOFEEDBACK,
# NOSORTMSG, WARNRECURS) and those that leave the output alone (STIMER,
# THREADS).  The engine fails loud on every other option, so a program with
# one has no script (sas_translate() stops with "unsupported").
proc_option_types$sql <- c(
  noprint = "flag",
  print = "flag",
  number = "flag",
  nonumber = "flag",
  outobs = "number",
  inobs = "number",
  exec = "flag",
  errorstop = "flag",
  remerge = "flag",
  nodouble = "flag",
  noflow = "flag",
  nofeedback = "flag",
  nosortmsg = "flag",
  warnrecurs = "flag",
  stimer = "flag",
  nostimer = "flag",
  threads = "flag",
  nothreads = "flag"
)

#' Options of the PROC SQL statement
#'
#' Builds the `options` argument of [sas_proc_sql()]: one argument per option
#' of the PROC SQL statement that sasonr implements, with the default of the
#' statement. An option that is not an argument here is not implemented. A
#' plain list (`options = list(outobs = 10)`) is accepted too and checked by
#' the same rules.
#'
#' | argument | PROC SQL option | effect |
#' |---|---|---|
#' | `noprint`, `print` | NOPRINT, PRINT | no report for SELECT (or the report, the default) |
#' | `number`, `nonumber` | NUMBER, NONUMBER | a ROW column in the report |
#' | `outobs` | OUTOBS= | at most this many rows per result, with a WARNING |
#' | `inobs` | INOBS= | at most this many rows read from each table |
#' | `exec`, `errorstop`, `remerge` | EXEC, ERRORSTOP, REMERGE | the defaults of a batch step |
#' | `nodouble`, `noflow`, `nofeedback`, `nosortmsg`, `warnrecurs` | NODOUBLE, ... | the defaults |
#' | `stimer`, `nostimer`, `threads`, `nothreads` | STIMER, ... | accepted; no change to the output |
#'
#' Not implemented, so they stop with an error (in a SAS program too): NOEXEC,
#' NOERRORSTOP, DOUBLE, FLOW, FEEDBACK, SORTMSG, NOWARNRECURS, LOOPS=,
#' UNDO_POLICY= and the others. NOREMERGE and SORTSEQ=ASCII are taken in a
#' SAS program only.
#'
#' @param noprint,print No report for a SELECT statement, or the report.
#'   Give one of the two.
#' @param number,nonumber A ROW column in the report, or none (the default).
#'   Give one of the two.
#' @param outobs,inobs A whole number of rows (0 or more).
#' @param exec,errorstop,remerge,nodouble,noflow,nofeedback,nosortmsg,warnrecurs
#'   The defaults of the statement; accepted.
#' @param stimer,nostimer,threads,nothreads Accepted; they do not change the
#'   output (STIMER adds timing statistics to the log, which sasonr does not
#'   write for any step).
#' @return A `sasonr_proc_options` object: the options given, in the order
#'   given (switches that are `FALSE` and values that are `NULL` left out).
#' @examples
#' sas_sql_options(outobs = 2, number = TRUE)
#' adsl <- data.frame(usubjid = c("01", "02", "03"), age = c(34, 51, 47))
#' sas_proc_sql(
#'   "select * from adsl order by age;",
#'   tables = list(adsl = adsl),
#'   options = sas_sql_options(outobs = 2)
#' )
#' @export
sas_sql_options <- function(
  noprint = FALSE,
  print = FALSE,
  number = FALSE,
  nonumber = FALSE,
  outobs = NULL,
  inobs = NULL,
  exec = FALSE,
  errorstop = FALSE,
  remerge = FALSE,
  nodouble = FALSE,
  noflow = FALSE,
  nofeedback = FALSE,
  nosortmsg = FALSE,
  warnrecurs = FALSE,
  stimer = FALSE,
  nostimer = FALSE,
  threads = FALSE,
  nothreads = FALSE
) {
  nms <- proc_options_names(sys.call(), names(formals(sys.function())))
  out <- proc_options_new("sql", mget(nms, envir = environment()))
  for (nm in intersect(c("outobs", "inobs"), names(out))) {
    v <- out[[nm]]
    if (!is.finite(v) || v < 0 || v != round(v)) {
      rlang::abort(
        paste0("`", nm, "` must be a whole number of rows (0 or more)."),
        class = "sasonr_error"
      )
    }
  }
  for (pair in list(c("print", "noprint"), c("number", "nonumber"), c("stimer", "nostimer"))) {
    if (all(pair %in% names(out))) {
      rlang::abort(
        paste0("`", pair[1], "` and `", pair[2], "` are opposite options; give one."),
        class = "sasonr_error"
      )
    }
  }
  if (all(c("threads", "nothreads") %in% names(out))) {
    rlang::abort(
      "`threads` and `nothreads` are opposite options; give one.",
      class = "sasonr_error"
    )
  }
  out
}

# The `options` argument of sas_proc_sql() as a plain named list: NULL, an
# object of sas_sql_options(), or a list checked by it.
sql_options_list <- function(options) {
  if (is.null(options)) {
    return(list())
  }
  if (inherits(options, "sasonr_proc_options")) {
    if (!identical(attr(options, "proc", exact = TRUE), "sql")) {
      rlang::abort(
        "`options` of `sas_proc_sql()` must come from `sas_sql_options()`.",
        class = "sasonr_error"
      )
    }
    v <- unclass(options)
    attr(v, "proc") <- NULL
    return(v)
  }
  if (!is.list(options) || is.object(options)) {
    rlang::abort(
      "`options` must come from `sas_sql_options()` or be a named list.",
      class = "sasonr_error"
    )
  }
  if (length(options) && (is.null(names(options)) || any(!nzchar(names(options))))) {
    rlang::abort("`options` must be a named list.", class = "sasonr_error")
  }
  bad <- setdiff(names(options), names(proc_option_types$sql))
  if (length(bad)) {
    rlang::abort(
      c(
        paste0("Unknown or unsupported option of PROC SQL: `", bad[1], "`."),
        i = "The options are the arguments of `sas_sql_options()`."
      ),
      class = "sasonr_error"
    )
  }
  sql_options_list(do.call(sas_sql_options, options))
}

# The options as the text of the PROC SQL statement (`noprint outobs=10`).
sql_options_text <- function(opts) {
  if (!length(opts)) {
    return("")
  }
  parts <- vapply(
    names(opts),
    function(nm) {
      if (identical(proc_option_types$sql[[nm]], "flag")) {
        nm
      } else {
        paste0(nm, "=", formatC(opts[[nm]], format = "f", digits = 0, big.mark = ""))
      }
    },
    ""
  )
  paste(parts, collapse = " ")
}

# The text of a PROC SQL step: the PROC SQL statement, the statements, QUIT.
sql_step_text <- function(sql, opts) {
  ot <- sql_options_text(opts)
  paste0("proc sql", if (nzchar(ot)) " ", ot, ";\n", sql, "\nquit;")
}

# The `sql` argument: one string of SQL statements, without the statements
# that end the step (QUIT, a PROC or DATA statement) and, with `macro`,
# without macro code (the procedure form has no macro processor; the step
# form runs the text as given, a script gives it after the macro processor).
sql_form_check_text <- function(sql, macro = TRUE) {
  if (!rlang::is_string(sql) || is.na(sql)) {
    rlang::abort("`sql` must be one string of SQL statements.", class = "sasonr_error")
  }
  tok <- tryCatch(sas_lex(sql), error = function(e) NULL)
  if (is.null(tok) || !nrow(tok)) {
    return(invisible())
  }
  if (macro && any(tok$type %in% c("str_macro", "macro_var", "macro"))) {
    abort_unsupported("a macro reference (&name, %name) in the SQL text of sas_proc_sql()", 1L)
  }
  first <- c(1L, which(tok$type == "semi") + 1L)
  first <- first[first <= nrow(tok) & tok$type[first] != "semi"]
  word <- tolower(tok$value[first[tok$type[first] == "name"]])
  bad <- intersect(word, c("quit", "proc", "data", "endsas"))
  if (length(bad)) {
    rlang::abort(
      c(
        paste0("`sql` holds a ", toupper(bad[1]), " statement."),
        i = "Give the SQL statements only; `sas_proc_sql()` adds the PROC SQL and QUIT statements."
      ),
      class = "sasonr_error"
    )
  }
  invisible()
}

# The `tables` argument: a named list of data frames; the names are table
# names of the SQL text (a WORK. prefix allowed).  Returns the list named by
# the lower-case member names.
sql_form_tables <- function(tables) {
  if (is.data.frame(tables) || !is.list(tables)) {
    rlang::abort(
      "`tables` must be a named list of data frames (`tables = list(adsl = adsl)`).",
      class = "sasonr_error"
    )
  }
  if (!length(tables)) {
    return(list())
  }
  nms <- names(tables)
  if (is.null(nms) || anyNA(nms) || any(!nzchar(nms))) {
    rlang::abort(
      "Every element of `tables` must be named by its table name.",
      class = "sasonr_error"
    )
  }
  member <- tolower(sub("^work[.]", "", nms, ignore.case = TRUE))
  bad <- !grepl("^[a-z_][a-z0-9_]{0,31}$", member) |
    member %in% c("_null_", "_last_", "_data_", "_all_")
  if (any(bad)) {
    rlang::abort(
      c(
        paste0("`", nms[bad][1], "` is not a table name of the WORK library."),
        i = "Name each table as the SQL text does (`adsl` or `work.adsl`)."
      ),
      class = "sasonr_error"
    )
  }
  if (anyDuplicated(member)) {
    rlang::abort(
      paste0("Table ", toupper(member[duplicated(member)][1]), " is given twice in `tables`."),
      class = "sasonr_error"
    )
  }
  for (k in seq_along(tables)) {
    if (!is.data.frame(tables[[k]])) {
      rlang::abort(paste0("`tables$", nms[k], "` must be a data frame."), class = "sasonr_error")
    }
  }
  stats::setNames(tables, member)
}

#' PROC SQL
#'
#' The procedure form of PROC SQL: SQL statements run on data frames, without
#' a session. The result is a value (a `sasonr_proc_result`, as for the
#' other procedures) that holds the tables the statements created, the
#' reports of the SELECT statements, the macro variables they set and the log
#' messages.
#'
#' `sql` holds the statements of the step, each ending with a semicolon, as
#' between `PROC SQL;` and `QUIT;` in a SAS program. `tables` gives the input
#' tables by name: `tables = list(adsl = adsl)` is the table `adsl` (or
#' `work.adsl`) of the SQL text. The columns take their label, format and
#' length from the column attributes, as for [sas_proc_means()].
#'
#' The options of the PROC SQL statement are one argument, `options`
#' ([sas_sql_options()] or a plain list).
#'
#' An ERROR of a statement stops the call with an R error (class
#' `sasonr_error`), as for the other procedures. The SQL text is not given to
#' the macro processor: a macro reference (`&name`, `%name`) outside
#' single-quoted strings stops with an "unsupported" error.
#'
#' In a session the same call runs as a step inside [sas_proc_step()]: there
#' the statements read and write the WORK library of the session, `INTO :`
#' sets macro variables of the session and the log and the reports go to the
#' session. Inside `sas_proc_step()` the call takes no `tables` and no
#' `.settings`. This is the call [sas_script()] writes for a PROC SQL step.
#'
#' @param sql The SQL statements, one string.
#' @param tables The input tables: a named list of data frames.
#' @param options The options of the PROC SQL statement: [sas_sql_options()],
#'   or a list of them.
#' @param .settings The settings the statements read (LINESIZE, CENTER, the
#'   user formats, the TITLE lines that head the report, ...):
#'   [sas_settings()].
#' @return A `sas_sql_result` S7 object:
#'
#'   | part | content |
#'   |---|---|
#'   | `res@tables` | the tables created or changed (CREATE TABLE, INSERT, UPDATE, ...), as data frames |
#'   | `res@descriptors` | the `sas_descriptor` of each table in `res@tables` |
#'   | `res@ods` | the printed SELECT results as ODS tables (SQL report layout); [sas_ods_listing()] renders them |
#'   | `res@events` | the NOTEs, WARNINGs and ERRORs in order (`stmt`, `line`, `level`, `id`, `args`, `text`) |
#'   | `res@into` | the macro values set (`INTO :`, SQLOBS, SQLRC, ...), a named character vector |
#'   | `res@counts` | the rows of each statement (for SQLOBS) |
#'   | `res@status` | `ok`, `syntax`, `runtime`, `missing_table` or `unclassified` |
#'   | `res@removed` | the tables and views dropped |
#'   | `res@views` | the final query of each view defined or redefined (named list) |
#'   | `res@last` | `_LAST_` after the block (or `NULL`) |
#'   | `res@state` | what crosses a cut: the PROC SQL options and the MONOTONIC carry |
#' @examples
#' adsl <- data.frame(
#'   USUBJID = c("01", "02", "03", "04"),
#'   ARM = c("A", "B", "A", "B"),
#'   AGE = c(34, 51, 47, 29)
#' )
#' res <- sas_proc_sql(
#'   "create table old as select usubjid, age from adsl where age > 40;
#'    select arm, count(*) as n into :arms separated by ' ', :n1 - :n2
#'      from adsl group by arm;",
#'   tables = list(adsl = adsl)
#' )
#' res@tables$old
#' res@into
#' # the report of a SELECT statement
#' res <- sas_proc_sql("select arm, mean(age) as mage from adsl group by arm;", tables = list(adsl = adsl))
#' sas_ods_listing(res)
#' # the step in a session
#' s <- sas_session(work = list(adsl = adsl))
#' s |> sas_proc_step(sas_proc_sql("create table b as select * from adsl where arm = 'B';"))
#' sas_work(s)$b
#' sas_session_close(s)
#' @export
sas_proc_sql <- function(sql, tables = list(), options = NULL, .settings = sas_settings()) {
  if (R6::is.R6(sql) && inherits(sql, "SasSession")) {
    rlang::abort(
      c(
        "`sas_proc_sql()` takes no session.",
        i = "In a session: `sas_proc_step(s, sas_proc_sql(sql))`."
      ),
      class = "sasonr_error"
    )
  }
  call <- match.call()
  sql_form_check_text(sql)
  opts <- sql_options_list(options)
  if (!inherits(.settings, "sasonr_settings")) {
    rlang::abort("`.settings` must come from `sas_settings()`.", class = "sasonr_error")
  }
  inputs <- sql_form_tables(tables)
  tmp <- proc_form_import(inputs)
  on.exit(tmp$close(), add = TRUE)
  eng_tmp <- new.env(parent = emptyenv())
  eng_tmp$s <- tmp
  lookup <- sql_tables_lookup(eng_tmp)
  prog <- parse_program(sql_step_text(sql, opts), resolved = TRUE)
  types <- vapply(prog$steps, `[[`, "", "type")
  if (any(!types %in% c("sql_begin", "sql", "sql_end"))) {
    abort_unsupported(
      "a non-SQL statement in the SQL text of sas_proc_sql()",
      1L
    )
  }
  stmts <- lapply(prog$steps[types == "sql"], `[[`, "stmt")
  exec_opts <- c(
    opts,
    list(
      notes = TRUE,
      step_notes = isTRUE(getOption("sasonr.step_notes", TRUE)),
      linesize = .settings$linesize,
      catch_errors = FALSE
    )
  )
  res <- sas_sql_execute(
    stmts,
    lookup,
    options = exec_opts,
    settings = .settings,
    con = tmp$sql
  )
  tabs <- lapply(seq_along(res@tables), function(i) {
    d <- chr_rtrim_cols(res@tables[[i]])
    disp <- res@descriptors[[i]]@disp
    if (length(disp) == ncol(d)) {
      names(d) <- disp
    }
    d
  })
  names(tabs) <- names(res@tables)
  new_sas_sql_result(
    tables = tabs,
    descriptors = res@descriptors,
    ods = res@ods,
    events = res@events,
    into = res@into,
    counts = res@counts,
    status = res@status,
    removed = res@removed,
    views = res@views,
    last = res@last,
    state = res@state
  )
}

# Run the statements on the data frames `inputs` in a scratch session with
# the settings; the result object of the step.  Any ERROR raises its
# condition (the error handling of a procedure form).
sql_form_run <- function(sql, inputs, opts, settings, call) {
  tmp <- proc_form_import(inputs)
  on.exit(tmp$close(), add = TRUE)
  o <- tmp$options
  o$linesize <- settings$linesize
  o$pagesize <- settings$pagesize
  o$center <- isTRUE(settings$center)
  o$formdlim <- settings$formdlim
  for (nm in names(settings$formats)) {
    assign(nm, settings$formats[[nm]], envir = tmp$formats)
  }
  tmp$titles <- settings$titles
  old_opt <- options(sasonr.on_error = "abort")
  on.exit(options(old_opt), add = TRUE)
  work0 <- mget(ls(tmp$work), envir = tmp$work)
  meta0 <- tmp$meta
  macro0 <- as.list(tmp$macro$globals)
  ot <- sql_options_text(opts)
  # the first line of `sql` is line 1 of the log messages
  text <- paste0("proc sql", if (nzchar(ot)) " ", ot, "; ", sql, "\nquit;")
  script_submit(tmp, text, 1L, sql = TRUE)
  messages <- as.character(sas_log(tmp, echo = FALSE))
  lst <- as.character(tmp$listing)
  macro1 <- as.list(tmp$macro$globals)
  set <- names(macro1)[
    !vapply(
      names(macro1),
      function(nm) identical(macro0[[nm]], macro1[[nm]]),
      NA
    )
  ]
  set <- sort(setdiff(set, macro_auto_vars))
  macros <- vapply(set, function(nm) as.character(macro1[[nm]]), "")
  names(macros) <- set
  # the tables made or changed by the statements
  out <- list()
  for (nm in work_members(tmp)) {
    d <- get(nm, envir = tmp$work)
    m <- tmp$meta[[nm]]
    if (bits_identical(work0[[nm]], d) && identical(meta0[[nm]], m)) {
      next
    }
    out[[nm]] <- list(data = d, meta = m)
  }
  # a view: the table it gives when the statements end
  for (v in names(tmp$views)) {
    k <- 1L
    repeat {
      tn <- paste0("sasonr_view", k)
      if (!exists(tn, envir = tmp$work, inherits = FALSE) && !tn %in% names(tmp$views)) {
        break
      }
      k <- k + 1L
    }
    tryCatch(
      script_submit(
        tmp,
        paste0("proc sql noprint; create table ", tn, " as select * from ", v, "; quit;"),
        1L,
        sql = TRUE
      ),
      sasonr_unsupported = function(e) resignal(e),
      sasonr_error = function(e) {
        abort_unsupported(
          paste0(
            "view WORK.",
            toupper(v),
            " as a table of the result: it cannot be read when the statements end (",
            conditionMessage(e),
            ")"
          ),
          1L
        )
      }
    )
    out[[v]] <- list(data = get(tn, envir = tmp$work), meta = tmp$meta[[tn]])
  }
  validate_sasonr_proc_result(new_sasonr_proc_result(
    out = out,
    listing = lst,
    lst = lst,
    messages = messages,
    call = call,
    macros = macros
  ))
}

# The step of sas_proc_step(s, sas_proc_sql(...)): the statements run in the
# session (its WORK, macro variables, log and listing), as a PROC SQL step of
# a program; each statement runs as soon as it is complete.  `expr` the
# inner call, `env` its environment.
sql_step_submit <- function(session, expr, env, .sas_src) {
  if (!is.null(.sas_src) && !inherits(.sas_src, "sas_src")) {
    rlang::abort("`.sas_src` must come from `sas_src()`.", class = "sasonr_error")
  }
  cl <- tryCatch(
    match.call(sas_proc_sql, expr),
    error = function(e) {
      rlang::abort(
        paste0("The call of `sas_proc_sql()` does not match its arguments: ", conditionMessage(e)),
        class = "sasonr_error"
      )
    }
  )
  args <- as.list(cl)[-1]
  if (!is.null(args$tables)) {
    rlang::abort(
      c(
        "`tables` of `sas_proc_sql()` is not taken inside `sas_proc_step()`.",
        i = "The statements read the WORK library of the session."
      ),
      class = "sasonr_error"
    )
  }
  if (!is.null(args$.settings)) {
    rlang::abort(
      "`.settings` of `sas_proc_sql()` is given by `sas_proc_step()` (the settings of the session).",
      class = "sasonr_error"
    )
  }
  if (is.null(args$sql)) {
    rlang::abort("`sql` of `sas_proc_sql()` is missing.", class = "sasonr_error")
  }
  sql <- rlang::eval_tidy(args$sql, env = env)
  sql_form_check_text(sql, macro = FALSE)
  opts <- sql_options_list(if (!is.null(args$options)) rlang::eval_tidy(args$options, env = env))
  # (the text is written from the statements: program columns that differ
  # from its own are not known there, its NOTE places fail loud)
  text <- sql_step_text(sql, opts)
  # the SQL laid out by sas_script() (sql_layout()): the same tokens as the
  # step's SAS text, which then runs as it is (its log echo and line numbers
  # those of the program)
  if (
    !is.null(.sas_src) &&
      rlang::is_string(.sas_src$text) &&
      sql_layout_same_tokens(text, .sas_src$text)
  ) {
    text <- .sas_src$text
  }
  line <- script_src_line(.sas_src)
  src <- if (!is.null(.sas_src)) {
    moved <- !identical(.sas_src$col %||% 1L, 1L) || length(.sas_src$places)
    script_src_unknown(sas_src(.sas_src$lines, text), moved)
  }
  # a piece of a PROC SQL step that a global statement split in the script:
  # the step goes on over the pieces (the NOTE on its printed pages)
  session$sql_piece <- if (!is.null(.sas_src)) sql_src_piece(.sas_src$text, isTRUE(.sas_src$end))
  on.exit(session$sql_piece <- NULL, add = TRUE)
  script_submit(session, text, line, sql = TRUE, src = src)
}

# The SAS text of a script's PROC SQL piece: list(cont, open), whether it
# does not start with PROC SQL (it continues a step) and does not end with
# QUIT (the step goes on; not when the program ends with it, `end`); NULL
# when the text does not lex.
sql_src_piece <- function(text, end = FALSE) {
  tok <- tryCatch(sas_lex(text), error = function(e) NULL)
  if (is.null(tok) || !nrow(tok)) {
    return(NULL)
  }
  first <- c(1L, which(tok$type == "semi") + 1L)
  first <- first[first <= nrow(tok) & tok$type[first] != "semi"]
  word <- tolower(ifelse(tok$type[first] == "name", tok$value[first], ""))
  list(
    cont = !length(word) || word[1L] != "proc",
    open = !end && (!length(word) || word[length(word)] != "quit")
  )
}

# The `options` argument of the sas_proc_sql() call that sas_script() writes
# for the text of the options of a PROC SQL statement: list(call) (NULL: no
# options), or NULL when the options have no sas_sql_options() call that
# gives the same step (an option it does not take, an ERROR in the
# statement); the step then keeps its SAS text.
script_sql_options_call <- function(opt_text) {
  if (!nzchar(trimws(opt_text))) {
    return(list(call = NULL))
  }
  parsed <- function(text) {
    tryCatch(
      {
        prog <- parse_program(paste0("proc sql ", text, "; quit;"), resolved = TRUE)
        st <- prog$steps[[1]]
        if (!identical(st$type, "sql_begin") || !is.null(st$error)) NULL else st$options
      },
      error = function(e) NULL
    )
  }
  o <- parsed(opt_text)
  if (is.null(o) || !all(names(o) %in% names(proc_option_types$sql))) {
    return(NULL)
  }
  ok <- tryCatch(
    {
      opts <- sql_options_list(do.call(sas_sql_options, o))
      identical(parsed(sql_options_text(opts)), o)
    },
    error = function(e) FALSE
  )
  if (!ok) {
    return(NULL)
  }
  list(call = rlang::call2("sas_sql_options", !!!o))
}
