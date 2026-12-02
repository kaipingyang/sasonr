# Data-level PROC functions (layer 2): a data frame in, the ODS tables (or the
# output data set) out, without writing a program.  The two paths share the
# core: a program runs sas_rt_proc() -> compute(); these functions call the
# same compute() with a spec from the same builder (no sas_run()).

data_api_names <- function(x, what) {
  if (is.null(x)) {
    return(character())
  }
  if (!is.character(x) || anyNA(x) || !all(grepl("^[A-Za-z_][A-Za-z0-9_]{0,31}$", x))) {
    rlang::abort(paste0("`", what, "` must be variable names."), class = "sasonr_error")
  }
  x
}

data_api_stmt <- function(kw, x) {
  if (length(x)) paste0("  ", kw, " ", paste(x, collapse = " "), ";\n") else ""
}

# The PROC step text of a data-level call (parsed by the same front end as a
# program, so options and statements mean the same).
data_api_text <- function(proc, options, body, out = NULL) {
  if (!rlang::is_string(options)) {
    rlang::abort("`options` must be one string of PROC statement options.", class = "sasonr_error")
  }
  paste0(
    "proc ",
    proc,
    " data=data",
    if (nzchar(options)) " ",
    options,
    if (!is.null(out)) paste0(" out=", out),
    ";\n",
    body,
    "run;"
  )
}

# Run the core of a registry procedure on a data frame: the data go through
# the same import as sas_session(work = ), the spec comes from the same
# builder as the translator's (means_step_spec(), tab_step_spec()), and the
# computation is the registry entry's compute() -- the function sas_rt_proc()
# calls in a program.  Returns the result of compute() with `messages` (the
# WARNINGs and NOTEs of the computation).
data_api_core <- function(data, proc, code, builder) {
  if (!is.data.frame(data)) {
    rlang::abort("`data` must be a data frame.", class = "sasonr_error")
  }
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
    return(list(
      out = tibble::as_tibble(get(b$spec$out, envir = s$work)),
      messages = c(b$warnings, s$rt$proc_notes)
    ))
  }
  # the computation takes its settings explicitly: the SAS defaults, no user
  # formats (step 3 of spec 12 replaces the throw-away session as well)
  res <- proc_compute_core(proc, d, b$spec, sas_settings())
  res$messages <- c(b$warnings, res$events)
  res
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
#' df <- data.frame(
#'   subj = c("S01", "S01", "S02"),
#'   param = c("ALT", "AST", "ALT"),
#'   aval = c(25, 22, 31)
#' )
#' sas_transpose_df(df, var = aval, by = subj, id = param)
#' @export
sas_transpose_df <- function(df, ...) {
  dots <- rlang::enexprs(...)
  if (!"out" %in% names(dots)) {
    dots <- c(list(out = "transposed"), dots)
  }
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
  for (tb in x) {
    print(tb)
  }
  invisible(x)
}

# The step IR of a data-level call (spec 11 converter).
data_api_step <- function(name, df, dots, env, data_name = "data") {
  if (!is.data.frame(df)) {
    rlang::abort("`df` must be a data frame.", class = "sasonr_error")
  }
  sp <- proc_api_spec[[name]]
  if (length(dots) && (is.null(names(dots)) || any(!nzchar(names(dots))))) {
    rlang::abort(
      paste0("Every argument of `sas_", name, "_df()` must be named."),
      class = "sasonr_error"
    )
  }
  if ("data" %in% names(dots)) {
    rlang::abort(
      paste0("`sas_", name, "_df()` takes its data frame as `df`."),
      class = "sasonr_error"
    )
  }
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
    return(list(
      out = tibble::as_tibble(get(b$spec$out, envir = s$work)),
      messages = c(b$warnings, s$rt$proc_notes)
    ))
  }
  # the computation takes its settings explicitly: the SAS defaults, no user
  # formats (step 3 of spec 12 replaces the throw-away session as well)
  res <- proc_compute_core(proc, d, b$spec, sas_settings())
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
  if (!is.data.frame(df)) {
    rlang::abort("`df` must be a data frame.", class = "sasonr_error")
  }
  nm <- tolower(deparse1(substitute(df)))
  if (!grepl("^[a-z_][a-z0-9_]{0,31}$", nm)) {
    nm <- "data"
  }
  dots <- rlang::enexprs(...)
  if (!"out" %in% names(dots)) {
    dots <- c(list(out = "contents"), dots)
  }
  if (!"noprint" %in% names(dots)) {
    dots <- c(dots, list(noprint = TRUE))
  }
  step <- data_api_step("contents", df, dots, parent.frame(), data_name = nm)
  s <- SasSession$new()
  on.exit(s$close(), add = TRUE)
  session_add_work(s, stats::setNames(list(df), nm))
  old <- sas_rt_active(s)
  on.exit(sas_rt_active(old), add = TRUE)
  sp <- Filter(
    Negate(is.null),
    step$options[c("noprint", "varnum", "short", "position", "order", "out")]
  )
  r <- sas_rt_contents(s$work, nm, s$meta[[nm]], sp)
  sas_rt_store(s$work, r$out)
  out <- tibble::as_tibble(get(step$options$out$name, envir = s$work))
  # character values without their trailing blanks, as sas_work() gives them
  dplyr::mutate(out, dplyr::across(dplyr::where(is.character), sas_rt_rtrim))
}
