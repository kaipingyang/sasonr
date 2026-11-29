# Data-level PROC functions (layer 2): a data frame in, the ODS tables (or the
# output data set) out, without writing a program.  The two paths share the
# core: a program runs sas_rt_proc() -> compute(); these functions call the
# same compute() with a spec from the same builder (no sas_run()).

data_api_names <- function(x, what) {
  if (is.null(x)) return(character())
  if (!is.character(x) || anyNA(x) || !all(grepl("^[A-Za-z_][A-Za-z0-9_]{0,31}$", x))) {
    rlang::abort(paste0("`", what, "` must be variable names."), class = "sasonr_error")
  }
  x
}

data_api_stmt <- function(kw, x) if (length(x)) paste0("  ", kw, " ", paste(x, collapse = " "), ";\n") else ""

# The PROC step text of a data-level call (parsed by the same front end as a
# program, so options and statements mean the same).
data_api_text <- function(proc, options, body, out = NULL) {
  if (!rlang::is_string(options)) rlang::abort("`options` must be one string of PROC statement options.", class = "sasonr_error")
  paste0("proc ", proc, " data=data", if (nzchar(options)) " ", options,
         if (!is.null(out)) paste0(" out=", out), ";\n", body, "run;")
}

# Run the core of a registry procedure on a data frame: the data go through
# the same import as sas_session(work = ), the spec comes from the same
# builder as the translator's (means_step_spec(), tab_step_spec()), and the
# computation is the registry entry's compute() -- the function sas_rt_proc()
# calls in a program.  Returns the result of compute() with `messages` (the
# WARNINGs and NOTEs of the computation).
data_api_core <- function(data, proc, code, builder) {
  if (!is.data.frame(data)) rlang::abort("`data` must be a data frame.", class = "sasonr_error")
  s <- SasSession$new()
  on.exit(s$close(), add = TRUE)
  session_add_work(s, list(data = data))
  old <- sas_rt_active(s)
  on.exit(sas_rt_active(old), add = TRUE)
  step <- sas_parse(code)$steps[[1]]
  b <- builder(step, s$meta, s$last)
  d <- tibble::as_tibble(get("data", envir = s$work))
  if (identical(proc, "transpose")) {
    # PROC TRANSPOSE writes an output data set (sas_rt_store(), as in a program)
    r <- sas_rt_transpose(d, b$spec)
    sas_rt_store(s$work, r$out)
    return(list(out = tibble::as_tibble(get(b$spec$out, envir = s$work)), messages = c(b$warnings, s$rt$proc_notes)))
  }
  res <- proc_registry_entry(proc)$compute(d, b$spec)
  res$messages <- c(b$warnings, res$events)
  res
}

data_api_tables <- function(res) {
  tb <- res$tables
  out <- if (length(tb) == 1L) tb[[1]] else structure(tb, class = "sasonr_ods_list")
  attr(out, "sasonr_log") <- res$messages
  out
}

#' Data-level PROC FREQ
#'
#' Run one procedure on a data frame without writing a SAS program.
#' `sas_freq_df()` returns the ODS
#' table of the step (a `sasonr_ods_table`, a tibble with the SAS table
#' attributes), or a list of them when there are several (one per BY group
#' or table request); `sas_freq_df()` supports one-way (OneWayFreqs) and
#' two-way (CrossTabFreqs) tables without statistics options so far.  The arguments are read by the same parser
#' and specification builder as the PROC step of a program, and the
#' computation is the one [sas_run()] calls for that step, so the values and
#' the column attributes are the same.  `sas_log()` gives the WARNINGs and
#' NOTEs of the computation and `sas_html()` the HTML document of the tables
#' (both are S3 generics with methods for these results).
#'
#' @param data A data frame.
#' @param by BY variable names (a character vector).
#' @param tables The TABLES statement of PROC FREQ, as SAS text (`"grp sex"`,
#'   `"grp / nocum"`).
#' @param weight The WEIGHT variable (one name).
#' @param options Further options of the PROC statement, as SAS text.
#' @return See Description.
#' @examples
#' d <- data.frame(grp = c("a", "a", "b"), x = c(1, 2, 4))


#' as.data.frame(sas_freq_df(d, "grp"))

#' @name sas_data_procs
NULL

#' PROC MEANS and PROC SUMMARY on a data frame
#'
#' Runs one PROC MEANS (or SUMMARY) step on a data frame, without a session
#' or a program. The arguments are those of [sas_proc_means()] (the options
#' of the PROC statement, `stats`, and the statements as arguments named
#' after them); the data frame takes the place of `data`. The step is built
#' and computed as the step of a program, so the values are the same.
#' @param df A data frame.
#' @param ... Options, `stats` and statements, as in [sas_proc_means()].
#' @return The ODS table of the step (a `sasonr_ods_table`), or a list of
#'   them (several tables, BY groups). `sas_log()` gives the WARNINGs and
#'   NOTEs of the computation and `sas_html()` the HTML document.
#' @examples
#' df <- data.frame(grp = c("a", "a", "b"), x = c(1, 2, 4))
#' sas_means_df(df, stats = c(n, mean), class = grp, var = x)
#' sas_summary_df(df, print = TRUE, var = x)
#' @export
sas_means_df <- function(df, ...) {
  data_api_means_like("means", df, rlang::enexprs(...), parent.frame())
}

#' @rdname sas_means_df
#' @export
sas_summary_df <- function(df, ...) {
  data_api_means_like("summary", df, rlang::enexprs(...), parent.frame())
}

#' PROC TABULATE on a data frame
#'
#' Runs one PROC TABULATE step on a data frame, without a session: the
#' arguments are those of [sas_proc_tabulate()], with the data frame in place
#' of `data`. The step is built and computed as the step of a program.
#' @param df A data frame.
#' @param ... Options and statements, as in [sas_proc_tabulate()]; the TABLE
#'   statement through [sas_tabulate_table()].
#' @return The ODS table of the step (a `sasonr_ods_table`), or a list of them;
#'   `sas_log()` and `sas_html()` as for [sas_means_df()].
#' @examples
#' df <- data.frame(grp = c("a", "a", "b"), x = c(1, 2, 4))
#' as.data.frame(sas_tabulate_df(df, class = grp, var = x, table = sas_tabulate_table("grp all, x*(n sum)")))
#' @export
sas_tabulate_df <- function(df, ...) {
  step <- data_api_step("tabulate", df, rlang::enexprs(...), parent.frame())
  data_api_tables(data_api_core_ir(df, "tabulate", step, tab_step_spec))
}

#' PROC FREQ on a data frame
#'
#' The data-level form of PROC FREQ (spec 11): a data frame in, the ODS tables
#' out, with the arguments of [sas_proc_freq()].
#' @param df The input data frame.
#' @param ... The arguments of [sas_proc_freq()] except `data`: `tables`
#'   ([sas_freq_tables()]), `by`, `weight`, `exact` ([sas_freq_exact()]),
#'   `output`, and the switches of the PROC statement.
#' @return The ODS tables of the procedure.
#' @examples
#' d <- data.frame(arm = c("a", "a", "b"), sex = c("f", "m", "f"))
#' as.data.frame(sas_freq_df(d, tables = sas_freq_tables("arm")))
#' @export
sas_freq_df <- function(df, ...) {
  step <- data_api_step("freq", df, rlang::enexprs(...), parent.frame())
  res <- data_api_core_ir(df, "freq", step, freq_step_spec)
  # FREQ output that has no ODS table yet: it would be left out of the result
  lines <- Filter(function(tb) identical(attr(tb, "template", exact = TRUE), "base.freq.lines"), res$tables)
  content <- Filter(function(tb) !isTRUE(attr(tb, "decor", exact = TRUE)), lines)
  if (any(lengths(lapply(content, attr, "lines")) > 0L)) {
    abort_unsupported("sas_freq_df() for PROC FREQ output without an ODS table")
  }
  res$tables <- Filter(function(tb) !identical(attr(tb, "template", exact = TRUE), "base.freq.lines"), res$tables)
  if (!length(res$tables)) abort_unsupported("sas_freq_df() without a printed table (NOPRINT)")
  data_api_tables(res)
}

#' PROC UNIVARIATE at the data level
#'
#' The data-level form of PROC UNIVARIATE (spec 11): a data frame in, the ODS
#' tables out, with the arguments of [sas_proc_univariate()].
#' @param df The input data frame.
#' @param ... The arguments of [sas_proc_univariate()] except `data`.
#' @return The ODS tables of the procedure.
#' @examples
#' sas_univariate_df(data.frame(x = c(1, 2, 3)), var = c(x))
#' @export
sas_univariate_df <- function(df, ...) {
  step <- data_api_step("univariate", df, rlang::enexprs(...), parent.frame())
  data_api_tables(data_api_core_ir(df, "univariate", step, univ_step_spec))
}

#' PROC TRANSPOSE on a data frame
#'
#' Runs one PROC TRANSPOSE step on a data frame, without a session: the
#' arguments are those of [sas_proc_transpose()], with the data frame in place
#' of `data`. The step is built and computed as the step of a program.
#' @param df A data frame.
#' @param ... Options and statements, as in [sas_proc_transpose()] (`out` is
#'   optional here).
#' @return The output data set (character values without trailing blanks, as
#'   [sas_work()] gives them); `sas_log()` gives its NOTEs.
#' @examples
#' df <- data.frame(subj = c("S01", "S01", "S02"), param = c("ALT", "AST", "ALT"), aval = c(25, 22, 31))
#' sas_transpose_df(df, var = aval, by = subj, id = param)
#' @export
sas_transpose_df <- function(df, ...) {
  dots <- rlang::enexprs(...)
  if (!"out" %in% names(dots)) dots <- c(list(out = "transposed"), dots)
  step <- data_api_step("transpose", df, dots, parent.frame())
  res <- data_api_core_ir(df, "transpose", step, transpose_step_spec)
  # character values without their trailing blanks, as sas_work() gives them
  out <- dplyr::mutate(res$out, dplyr::across(dplyr::where(is.character), sas_rt_rtrim))
  attr(out, "sasonr_log") <- res$messages
  out
}

#' @export
as.data.frame.sasonr_ods_table <- function(x, row.names = NULL, optional = FALSE, ...) {
  keep <- setdiff(names(attributes(x)), c("names", "row.names", "class"))
  attributes(x)[keep] <- NULL
  as.data.frame(tibble::as_tibble(unclass(x)), row.names = row.names, optional = optional, ...)
}

#' @export
print.sasonr_ods_list <- function(x, ...) {
  cat("<sasonr_ods_list> ", length(x), " tables\n", sep = "")
  for (tb in x) print(tb)
  invisible(x)
}

# The data-level form of a procedure on the spec 11 converter: the arguments
# as in its verb (`sas_proc_means(s, data = , ...)`), the data frame as
# `data`; the step IR from proc_ir_of_args(), no SAS text.
data_api_means_like <- function(name, df, dots, env) {
  step <- data_api_step(name, df, dots, env)
  data_api_tables(data_api_core_ir(df, name, step, means_step_spec))
}

# The step IR of a data-level call (spec 11 converter).
data_api_step <- function(name, df, dots, env, data_name = "data") {
  if (!is.data.frame(df)) rlang::abort("`df` must be a data frame.", class = "sasonr_error")
  sp <- proc_api_spec[[name]]
  if (length(dots) && (is.null(names(dots)) || any(!nzchar(names(dots))))) {
    rlang::abort(paste0("Every argument of `sas_", name, "_df()` must be named."), class = "sasonr_error")
  }
  if ("data" %in% names(dots)) rlang::abort(paste0("`sas_", name, "_df()` takes its data frame as `df`."), class = "sasonr_error")
  is_stmt <- names(dots) %in% sp$stmts
  ev <- dots[!is_stmt]
  ev[names(ev) != "stats"] <- lapply(ev[names(ev) != "stats"], eval, envir = env)
  proc_ir_of_args(name, c(list(data = data_name), ev), dots[is_stmt])
}

# data_api_core() for a step IR.
data_api_core_ir <- function(df, proc, step, builder) {
  s <- SasSession$new()
  on.exit(s$close(), add = TRUE)
  session_add_work(s, list(data = df))
  old <- sas_rt_active(s)
  on.exit(sas_rt_active(old), add = TRUE)
  b <- builder(step, s$meta, s$last)
  d <- tibble::as_tibble(get("data", envir = s$work))
  if (identical(proc, "transpose")) {
    # PROC TRANSPOSE writes an output data set (sas_rt_store(), as in a program)
    r <- sas_rt_transpose(d, b$spec)
    sas_rt_store(s$work, r$out)
    return(list(out = tibble::as_tibble(get(b$spec$out, envir = s$work)), messages = c(b$warnings, s$rt$proc_notes)))
  }
  res <- proc_registry_entry(proc)$compute(d, b$spec)
  res$messages <- c(b$warnings, res$events)
  res
}

#' PROC CONTENTS on a data frame
#'
#' The variables of a data frame as PROC CONTENTS describes them (the OUT=
#' data set of the step: one row per variable, with type, length, format,
#' label, ...), without a session. The arguments are those of
#' [sas_proc_contents()]; the member name is the name of the data frame in
#' the call (`"DATA"` when it is not a SAS name). A plain data frame has no
#' SAS lengths or formats: they are the defaults sasonr gives it (character
#' length the longest value, numbers 8).
#' @param df A data frame.
#' @param ... Options, as in [sas_proc_contents()] (`out` is optional here).
#' @return The OUT= data set of PROC CONTENTS.
#' @examples
#' adsl <- data.frame(usubjid = c("S01", "S02"), age = c(34, 41))
#' sas_contents_df(adsl)
#' @export
sas_contents_df <- function(df, ...) {
  if (!is.data.frame(df)) rlang::abort("`df` must be a data frame.", class = "sasonr_error")
  nm <- tolower(deparse1(substitute(df)))
  if (!grepl("^[a-z_][a-z0-9_]{0,31}$", nm)) nm <- "data"
  dots <- rlang::enexprs(...)
  if (!"out" %in% names(dots)) dots <- c(list(out = "contents"), dots)
  if (!"noprint" %in% names(dots)) dots <- c(dots, list(noprint = TRUE))
  step <- data_api_step("contents", df, dots, parent.frame(), data_name = nm)
  s <- SasSession$new()
  on.exit(s$close(), add = TRUE)
  session_add_work(s, stats::setNames(list(df), nm))
  old <- sas_rt_active(s)
  on.exit(sas_rt_active(old), add = TRUE)
  sp <- Filter(Negate(is.null), step$options[c("noprint", "varnum", "short", "position", "order", "out")])
  r <- sas_rt_contents(s$work, nm, s$meta[[nm]], sp)
  sas_rt_store(s$work, r$out)
  out <- tibble::as_tibble(get(step$options$out$name, envir = s$work))
  # character values without their trailing blanks, as sas_work() gives them
  dplyr::mutate(out, dplyr::across(dplyr::where(is.character), sas_rt_rtrim))
}
