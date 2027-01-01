# Public API of the session (session.R): sas_session() and its accessors.

#' Create a persistent session
#'
#' A session holds the state kept between submissions: the WORK
#' library and its metadata, macro variables and macro definitions, user
#' formats (PROC FORMAT), system options set with `OPTIONS`, titles,
#' filerefs and `_LAST_`. Pass it to [sas_run()] several times to run a
#' program in several submissions.
#' [sas_run()] without `session` runs in a fresh session that is discarded
#' afterwards.
#'
#' Each submission starts outside syntax-check mode and with its own
#' `$status`, `$errors` and `$log` in the returned result; `SYSERR`/`SYSCC`,
#' like every other macro variable, carry over. The PROC SQL connection is
#' opened on first use and closed by [sas_session_close()] (or when the
#' session is garbage collected).
#'
#' @param work Named list of data frames to load into `WORK`.
#' @param file `NULL` (the default), or the path of the SAS program file the
#'   session runs (kept in the session as `file`; the source echo and the
#'   step attribution of several files are not done yet).
#' @param log `"sas"` (the default): the session writes the log; `"none"`:
#'   its steps write no log NOTEs and the log has no page headers (the script
#'   form `sas_script(x, log = "none")`). The data are the same.
#' @return A `SasSession` object (R6).
#' @examples
#' s <- sas_session()
#' sas_run("data a; x = 1; run; %let n = 3;", session = s)
#' res <- sas_run("data b; set a; y = x * &n; run;", session = s)
#' res$work$b
#' sas_work(s)$a
#' sas_macro_vars(s)$n
#' sas_session_close(s)
#' @seealso [sas_work()], [sas_macro_vars()], [sas_log()]
#' @export
sas_session <- function(work = list(), file = NULL, log = c("sas", "none")) {
  log <- rlang::arg_match(log)
  if (!is.null(file) && (!rlang::is_string(file) || !file.exists(file) || dir.exists(file))) {
    rlang::abort(
      "`file` must be NULL or the path of an existing SAS program file.",
      class = "sasonr_error"
    )
  }
  s <- SasSession$new()
  # a session of the user: it has a results page (sas_results())
  s$user <- TRUE
  # log = "none": no step NOTEs (new_engine()), no page headers (log_page_finish())
  s$log_none <- identical(log, "none")
  if (!is.null(file)) {
    s$file <- normalizePath(file, mustWork = TRUE)
  }
  session_add_work(s, work)
  # the subscribers of the session events (the Connections pane, ide_hooks.R)
  session_emit("session_opened", s)
  s
}

check_session <- function(session) {
  if (!R6::is.R6(session) || !inherits(session, "SasSession")) {
    rlang::abort("`session` must be a session created by `sas_session()`.", class = "sasonr_error")
  }
  session
}

#' Inspect a session
#'
#' Functional accessors of a [sas_session()]: the WORK data sets (trailing
#' blanks of character values removed, as in [sas_run()] results; column names
#' in the case the program or the input data frame wrote them, such as `Age`
#' or `USUBJID`), their
#' metadata and the macro variables ([sas_log()] gives the cumulative log,
#' [sas_ods_listing()] the cumulative listing). `sas_session_close()`
#' closes the PROC SQL connection.
#'
#' Data frames added with `sas_work_add()` (or `sas_session(work = )`)
#' bring their column attributes: a `label`, and a format or informat as
#' haven writes them (`haven::read_sas()` gives both); a column without them
#' gets no label or format, its longest value as character length, and length
#' 8 for numbers. A column whose attributes R copied from another column that
#' is still in the data frame (`mutate(y = x * 2)`) loses them; a column that
#' is the only one carrying the attributes of a column that is gone is taken
#' as a rename (with a message); two or more such columns are an error.
#'
#' @param session A session from [sas_session()].
#' @param trim `TRUE` (trailing blanks of character values removed) or
#'   `FALSE` (the values as stored, padded to the variable length).
#' @param work Named list of data frames to add to (or replace in) `WORK`.
#' @param attrs When a data frame replaces a data set: `"error"` (columns
#'   without attributes fail when the variable of the same name had a format,
#'   informat, label or a length other than the default), `"keep"` (such
#'   columns keep the attributes of the old variable) or `"columns"` (the
#'   columns alone decide). Only variable attributes are kept: the data set
#'   label and the sort information come from the new data frame in every
#'   mode.
#' @param scope `"global"` (user-defined global macro variables) or
#'   `"automatic"` (automatic macro variables such as `SYSCC`).
#' @return `sas_work()`: named list of tibbles. `sas_meta()`: named list of
#'   `sas_descriptor` objects. `sas_macro_vars()`: named list of character values.
#'   `sas_work_add()`, `sas_session_close()`:
#'   the session, invisibly.
#' @examples
#' s <- sas_session()
#' sas_run("%let study = X01; data a; x = 1; put x=; run;", session = s)
#' names(sas_work(s))
#' sas_macro_vars(s)
#' sas_log(s)
#' sas_session_close(s)
#' @name sas_session_accessors
NULL

#' @rdname sas_session_accessors
#' @export
sas_work <- function(session, trim = TRUE) {
  check_session(session)
  out <- mget(work_members(session), envir = session$work)
  if (isTRUE(trim)) {
    out <- lapply(out, chr_rtrim_cols)
  }
  for (nm in names(out)) {
    names(out[[nm]]) <- work_disp_names(names(out[[nm]]), session$meta[[nm]], nm)
  }
  out[sort(names(out) %||% character())]
}

#' @rdname sas_session_accessors
#' @export
sas_work_add <- function(session, work, attrs = c("error", "keep", "columns")) {
  check_session(session)
  attrs <- rlang::arg_match(attrs)
  session_add_work(session, work, attrs)
}

#' @rdname sas_session_accessors
#' @export
sas_meta <- function(session) {
  check_session(session)
  dsn <- work_members(session)
  session$meta[intersect(dsn, names(session$meta))]
}

#' @rdname sas_session_accessors
#' @export
sas_macro_vars <- function(session, scope = c("global", "automatic")) {
  check_session(session)
  scope <- rlang::arg_match(scope)
  ms <- mac_session_live(session)
  mv <- if (is.null(ms)) as.list(session$symtab@globals) else as.list(ms$globals)
  auto <- names(mv) %in% macro_auto_vars
  mv[sort(names(mv)[if (scope == "global") !auto else auto])]
}

# The session method of sasonr.ods::sas_ods_html(): renders the open ODS
# HTML FILE= buffer held in the session's authoritative `ods_dest` value.
#' @export
sas_ods_html.SasSession <- function(x, file = NULL) {
  dest <- x$ods_dest
  if (is.null(dest) || is.null(dest@html_file)) {
    rlang::abort(
      c(
        "The session has no open HTML destination.",
        i = "Open one with `sas_ods_open(s, \"html\", file = )`; a result gives its HTML with `sas_ods_html(res)`."
      ),
      class = "sasonr_error"
    )
  }
  ods_dest_html_string(dest, file = file)
}

#' The output of the LISTING destination
#'
#' On a session, `sas_ods_listing()` gives what the LISTING destination
#' received so far (it is open by default; `sas_ods_close(s, "listing")`
#' closes it). On a result of [sas_run()] or of a procedure
#' ([sas_proc_means()]) it gives the listing of that result.
#'
#' The lines are those the console shows: one blank line between pages, no
#' form feeds or FORMDLIM= lines (`res$listing` holds the lines of the
#' listing file).
#' @param x A session ([sas_session()]), or a result of [sas_run()] or of a
#'   procedure.
#' @param file `NULL`, or a path: the lines are written there.
#' @return The lines as a character vector (invisibly when `file` is given).
#' @examples
#' df <- data.frame(x = c(1, 2, 4))
#' res <- df |> sas_proc_means(var = x)
#' sas_ods_listing(res)
#' @export
sas_ods_listing <- function(x, file = NULL) {
  if (!is.null(file) && !rlang::is_string(file)) {
    rlang::abort("`file` must be `NULL` or one path.", class = "sasonr_error")
  }
  lines <- if (inherits(x, "sasonr_proc_result")) {
    lst_console(proc_result_listing(x)$marked %||% x$listing)
  } else if (S7::S7_inherits(x, sas_sql_result)) {
    pieces <- lapply(x@ods, function(tb) {
      a <- ods_table_get(tb, "sql")
      sas_sql_listing(
        tb,
        titles = character(),
        options = list(linesize = a$linesize %||% 132L)
      )
    })
    marked <- if (length(pieces) == 1L) {
      pieces[[1L]]
    } else if (length(pieces)) {
      rlang::exec(lst_c, !!!pieces)
    } else {
      character()
    }
    lines <- lst_console(marked)
    if (length(lines) && !nzchar(lines[[length(lines)]])) {
      lines <- lines[-length(lines)]
    }
    lines
  } else if (inherits(x, "sasonr_result")) {
    lst_console(attr(x, "listing_pages", exact = TRUE) %||% x$listing)
  } else {
    if (!R6::is.R6(x) || !inherits(x, "SasSession")) {
      rlang::abort(
        "`x` must be a session, or a result of sas_run() or of a procedure.",
        class = "sasonr_error"
      )
    }
    lst_console(x$listing)
  }
  if (is.null(file)) {
    return(lines)
  }
  writeLines(lines, file)
  invisible(lines)
}

#' @rdname sas_session_accessors
#' @export
sas_session_close <- function(session) {
  check_session(session)
  session$close()
}
