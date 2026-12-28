# Feature registries (inst/registry/functions.csv, formats.csv) and the
# strict-mode check.
#
# The registries are generated files (never edited by hand): one row per
# function, format or informat with its status, the contexts in which a
# function is supported and the argument counts, argument types and default
# widths of the SAS 9.4 inventory.  The analyzer asks feature_check() about
# every function, format and informat it accepts, with the context of the
# call: "data" (DATA step), "where" (WHERE statement or WHERE= option), "sql"
# (PROC SQL), "sysfunc" (%SYSFUNC/%QSYSFUNC); PUTN, PUTC, INPUTN and INPUTC
# check the format named at run time ("runtime").  A feature is gated by the
# option `sasonr.strict` when its status is `approximate` (numeric results may
# differ in the last bits), `unsupported`, any other status than `supported`,
# `partial` and `not_comparable`, or when it is missing from the registry, and
# a function also when the context of the call is not among its `contexts`
# (format results do not depend on the context):
#   TRUE (default)  fail loud: condition `sasonr_strict_error` (a subclass of
#                   `sasonr_unsupported`) naming the feature, its status or
#                   context and the opt-out
#   FALSE           run it: a direct call warns (class `sasonr_strict_warning`,
#                   once per feature), a submission writes one NOTE listing
#                   the approximate features and warns once (strict_gate())
# `supported`, `partial` and `not_comparable` (clock-dependent) features run in
# their contexts.  Arguments outside the domain in which a function's results
# are exact (the "?" rows of its policy, fn_policy.R) go through the same gate
# (kind "domain").
#
# Internal call nodes for language constructs (PROC SQL CASE, IN lists, LIKE,
# MONOTONIC(), type conversions) are not SAS functions: the code that builds
# them marks them as constructs (`construct = TRUE` in the AST node) and the
# analyzer skips the registry for them; a SAS program cannot create one.

# Runtime functions behind language constructs: only the nodes marked
# `construct = TRUE` by the code that builds them may call them.
construct_fns <- c(
  "sqllike",
  "sqlinlist",
  "sqlcase",
  "sqlmonotonic",
  "cvt_n2c",
  "cvt_c2n"
)

registry_cache <- new.env(parent = emptyenv())

#' Feature registry (functions, formats and informats) with the status of each feature
#'
#' @param kind `"functions"` or `"formats"`.
#' @return A data frame, one row per function or per format/informat: the
#'   name, the kind, the status (`supported`, `partial`, `approximate`,
#'   `unsupported`, `not_comparable`; see [sasonr_strict]), for functions the
#'   contexts in which they are supported, and the argument counts, argument
#'   types and default widths of the SAS 9.4 inventory.
#' @keywords internal
sas_feature_registry <- function(kind = c("functions", "formats")) {
  # (asked about every call of every step: no argument matching for the two
  # names)
  if (!(identical(kind, "functions") || identical(kind, "formats"))) {
    kind <- rlang::arg_match(kind)
  }
  if (is.null(registry_cache[[kind]])) {
    f <- system.file("registry", paste0(kind, ".csv"), package = "sasonr")
    registry_cache[[kind]] <- if (nzchar(f)) {
      utils::read.csv(f, stringsAsFactors = FALSE, colClasses = "character")
    } else {
      data.frame(
        name = character(),
        kind = character(),
        status = character(),
        stringsAsFactors = FALSE
      )
    }
  }
  registry_cache[[kind]]
}

# Status of one feature: "supported", "partial", "approximate", "unsupported",
# "not_comparable" or NA (not in the registry).
feature_status <- function(kind, name) {
  file <- if (kind == "function") "functions" else "formats"
  reg <- sas_feature_registry(file)
  i <- registry_row(file, kind, name)
  if (!is.null(i)) {
    return(if (is.na(i)) NA_character_ else reg$status[[i]])
  }
  hit <- reg$status[toupper(reg$name) == toupper(name) & reg$kind == kind]
  if (length(hit)) hit[1] else NA_character_
}

# The first row of registry `file` ("functions", "formats") of a feature: of
# kind `kind` with the name `name` in any case, or (`kind` NULL) with the
# name `toupper(name)` as written.  NA when there is none; NULL when the
# lookup must scan the registry (a missing name or kind in the registry, or
# `name` not one non-empty string).  The analyzer asks about every call of
# every step: one hash lookup instead of a scan of the registry each time.
registry_row <- function(file, kind, name) {
  if (!is.character(name) || length(name) != 1L || is.na(name) || !nzchar(name)) {
    return(NULL)
  }
  id <- paste0(file, if (is.null(kind)) ":name" else ":kind")
  ix <- registry_cache[[id]]
  if (is.null(ix)) {
    reg <- sas_feature_registry(file)
    if (anyNA(reg$name) || (!is.null(kind) && anyNA(reg$kind))) {
      return(NULL)
    }
    key <- if (is.null(kind)) reg$name else paste(reg$kind, toupper(reg$name))
    keep <- !duplicated(key) & nzchar(key)
    ix <- list2env(as.list(stats::setNames(which(keep), key[keep])), parent = emptyenv())
    registry_cache[[id]] <- ix
  }
  key <- if (is.null(kind)) toupper(name) else paste(kind, toupper(name))
  ix[[key]] %||% NA_integer_
}

# Registry name of a format/informat specification: "w.d" (no name, numeric),
# "$" (no name, character), otherwise the upper-case name ("$CHAR", "DATE").
fmt_registry_name <- function(fmt) {
  if (!nzchar(fmt$name)) {
    return(if (fmt$char) "$" else "w.d")
  }
  paste0(if (fmt$char) "$", toupper(fmt$name))
}

# Registry statuses that are gated by `sasonr.strict` (NA: not in the registry).
# `precision`: the feature's numeric precision level in the registry ("E0" to
# "E3"; NA or "" when the registry has none).  An `approximate` feature whose
# level the user accepts (options(sasonr.precision), precision_level()) runs;
# a feature whose level is below the accepted one is gated.  With the default
# level E0 only the status decides.  precision_option() accepts only E0 until
# inexact values are tracked into keys, comparisons, rounding and display
# (the levels E1-E3 must never reach them), so today only the status decides.
feature_gated <- function(status, precision = NA_character_) {
  if (is.na(status) || !status %in% c("supported", "partial", "not_comparable")) {
    return(!(identical(status, "approximate") && precision_accepted(precision)))
  }
  precision_below(precision)
}

# The numeric precision levels, best first (?sasonr_strict).
precision_levels <- c("E0", "E1", "E2", "E3")

# The accepted level: options(sasonr.precision), "E0" by default.  Inside a
# submission the level read when the submission started (precision_option()).
precision_level <- function() {
  s <- fn_cfg()
  if (!is.null(s) && isTRUE(s$busy) && !is.null(s$rt$precision)) {
    return(s$rt$precision)
  }
  precision_option()
}

# options(sasonr.precision), validated: one of "E0", "E1", "E2", "E3".
precision_option <- function() {
  p <- getOption("sasonr.precision", "E0")
  if (!is.character(p) || length(p) != 1L || is.na(p) || !toupper(p) %in% precision_levels) {
    cli::cli_abort(
      c(
        "{.code options(sasonr.precision)} must be {.val E0}.",
        x = "It is {.obj_type_friendly {p}}{if (is.character(p) && length(p) == 1L) paste0(': \"', p, '\"')}."
      ),
      class = "sasonr_error",
      call = NULL
    )
  }
  # E1 to E3 are not available yet: an inexact value could reach a key, a
  # comparison, a rounding or a formatted value, which must stay exact
  if (!identical(toupper(p), "E0")) {
    cli::cli_abort(
      c(
        "{.code options(sasonr.precision = \"{toupper(p)}\")} is not available yet.",
        i = "Only {.val E0} (exact numeric results) is accepted."
      ),
      class = "sasonr_error",
      call = NULL
    )
  }
  "E0"
}

# Does a registered level depend on the accepted one?  FALSE for no level and
# for E0 (callers may remember the decision).
precision_varies <- function(precision) {
  length(precision) == 1L &&
    !is.na(precision) &&
    nzchar(precision) &&
    !identical(precision, "E0")
}

# A registered level (E1 to E3) that the accepted level includes.
precision_accepted <- function(precision) {
  if (!precision_varies(precision)) {
    return(FALSE)
  }
  r <- match(precision, precision_levels)
  !is.na(r) && r <= match(precision_level(), precision_levels)
}

# A registered level below the accepted one (or not a known level).
precision_below <- function(precision) {
  if (!precision_varies(precision)) {
    return(FALSE)
  }
  r <- match(precision, precision_levels)
  is.na(r) || r > match(precision_level(), precision_levels)
}

# The numeric precision level of a function, format or informat in the
# registry: "E0" to "E3", or NA (no level, or no `precision` column).
feature_precision <- function(kind, name) {
  file <- if (kind == "function") "functions" else "formats"
  reg <- sas_feature_registry(file)
  if (is.null(reg$precision)) {
    return(NA_character_)
  }
  i <- registry_row(file, kind, name)
  if (is.null(i)) {
    hit <- reg$precision[toupper(reg$name) == toupper(name) & reg$kind == kind]
    return(if (length(hit)) hit[1] else NA_character_)
  }
  if (is.na(i)) NA_character_ else reg$precision[[i]]
}

# Contexts in which a function is supported ("data", "where", "sql", "sysfunc", "statement").
feature_contexts <- function(name) {
  reg <- sas_feature_registry("functions")
  i <- registry_row("functions", "function", name)
  hit <- if (is.null(i)) {
    reg$contexts[toupper(reg$name) == toupper(name) & reg$kind == "function"]
  } else if (is.na(i)) {
    character()
  } else {
    reg$contexts[[i]]
  }
  if (!length(hit) || is.na(hit[1])) {
    return(character())
  }
  strsplit(hit[1], " ", fixed = TRUE)[[1]]
}

# The registry column `where_forbidden` marks functions for which every active
# WHERE row fails while the same DATA step rows run.  A function merely
# outside its proven WHERE context is gated softly.
feature_where_forbidden <- function(name) {
  reg <- sas_feature_registry("functions")
  if (!"where_forbidden" %in% names(reg)) {
    return(FALSE)
  }
  i <- registry_row("functions", "function", name)
  hit <- if (is.null(i)) {
    reg$where_forbidden[toupper(reg$name) == toupper(name) & reg$kind == "function"]
  } else if (is.na(i)) {
    character()
  } else {
    reg$where_forbidden[[i]]
  }
  if (!length(hit) || is.na(hit[1L])) {
    return(FALSE)
  }
  toupper(hit[1L]) %in% c("TRUE", "T", "1")
}

feature_context_label <- function(context) {
  switch(
    context,
    data = "the DATA step",
    where = "a WHERE expression",
    sql = "PROC SQL",
    sysfunc = "%SYSFUNC",
    runtime = "a format named at run time",
    statement = "the SUBSTR statement (left of =)",
    context
  )
}

feature_status_text <- function(status, precision = NA_character_) {
  if (is.na(status)) {
    return("is not in the feature registry")
  }
  if (!identical(status, "approximate") && precision_below(precision)) {
    return(sprintf(
      "has numeric precision %s, below the accepted level %s (options(sasonr.precision))",
      precision,
      precision_level()
    ))
  }
  switch(
    status,
    approximate = "is approximate",
    unsupported = "is unsupported",
    mismatch = "is unsupported",
    paste("has status", status)
  )
}

#' Strict mode: approximate and unsupported features fail loud
#'
#' Every function, format and informat that sasonr implements has a status
#' in the feature registry, the files `functions.csv` and `formats.csv` in
#' `system.file("registry", package = "sasonr")`. The option
#' `sasonr.strict` decides what happens when a program uses a feature that is
#' not supported:
#'
#' * `TRUE` (the default): the program stops with a condition of class
#'   `sasonr_strict_error` (a subclass of `sasonr_unsupported`) that names the
#'   SAS feature, its status and the SAS line. This applies to `approximate`
#'   features (the last bits of numeric results may not be exact), `unsupported`
#'   ones, features missing from the registry, and functions called in a
#'   context (DATA step, WHERE, PROC SQL, `%SYSFUNC`) in which they are not
#'   supported.
#' * `FALSE`: the program runs with the R implementation's values. In
#'   [sas_run()] the log gets one NOTE at the end of the submission that lists
#'   the approximate features used (event id `sasonr.approximate` in
#'   `$log_events`, also when the submission stops with an error), and each
#'   feature signals one warning of class `sasonr_strict_warning` per
#'   submission. A direct call of a function-layer function (`sas_fn_*()`) warns
#'   with class `sasonr_strict_warning` once per function and R session.
#'
#' `supported` features, `partial` ones and clock-dependent `not_comparable`
#' functions (`TODAY()`, `DATE()`, `TIME()`, `DATETIME()`) run in the contexts
#' in which they are supported. Arguments outside the domain in which a
#' function's results are exact (for example very large arguments of some
#' date functions) are gated in the same way. Features that are not
#' implemented at all fail loud with `sasonr_unsupported` in both modes.
#'
#' The same rules apply to every call of a function of the function layer
#' (`sas_fn_*()`), whoever makes it: R code, a step written by hand for
#' [sas_data_step()], or a translated program. The function is checked as in a
#' DATA step, `sas_fn_put()` and `sas_fn_input()` check their format or informat
#' (given as text such as `"8.2"`), and arguments outside the exact input
#' domain go through the strict gate. Where the DATA step writes a data-error
#' NOTE or sets `_ERROR_` (an invalid argument, invalid data), the call returns
#' the result a DATA step gives. Inside a session's step the NOTE goes to the
#' log of the step; a call from plain R signals a warning of class
#' `sasonr_data_error` that carries the NOTE text.
#'
#' @section Accepted numeric precision:
#' The option `sasonr.precision` sets the accepted numeric precision of
#' results. Only `"E0"` (the default) is accepted: numeric results must be
#' the same double-precision value, and `approximate` features are gated as
#' described above.
#'
#' The registries also list a precision level for each function, format and
#' PROC statistic (column `precision`): `"E0"` for exact results, `"E1"`,
#' `"E2"` or `"E3"` for an `approximate` feature whose relative error stays
#' within 1 unit in the last place (about 2.2e-16), 1e-15 or 1e-13, and an
#' empty value when no level is known. The levels are for information only.
#' Accepting the levels `"E1"` to `"E3"` is not available yet: an inexact
#' value could reach a key, a comparison, a rounding or a formatted value,
#' which must stay exact. Any other value than `"E0"` is an error.
#'
#' The option is read once when [sas_run()] starts.
#'
#' @name sasonr_strict
#' @aliases sasonr.strict sasonr.precision
#' @examples
#' # PROBT() is approximate: the last bits of some results may not be exact
#' try(sas_run("data a; y = probt(1.5, 10); run;"))
#' res <- rlang::with_options(
#'   sasonr.strict = FALSE,
#'   suppressWarnings(sas_run("data a; y = probt(1.5, 10); run;"))
#' )
#' res$work$a$y
#' # the NOTE at the end of the log lists the approximate features
#' tail(res$log, 1)
NULL

# `kind` "domain": a function called with arguments outside the domain in
# which its results are exact (the "?" rows of its policy, fn_policy.R).
feature_check <- function(kind, name, line = NULL, context = "data") {
  if (identical(kind, "domain")) {
    what <- sprintf(
      "function %s with these arguments is approximate (outside its exact argument domain)",
      toupper(name)
    )
    return(strict_gate(
      what,
      line,
      feature = sprintf("function %s (arguments outside its exact domain)", toupper(name)),
      fields = list(
        kind = "domain",
        name = toupper(name),
        status = "approximate",
        context = context
      )
    ))
  }
  st <- feature_status(kind, name)
  prec <- feature_precision(kind, name)
  feature <- paste(kind, toupper(name))
  hard <- FALSE
  if (feature_gated(st, prec)) {
    what <- sprintf("%s %s %s", kind, toupper(name), feature_status_text(st, prec))
  } else if (kind == "function" && !context %in% (ctx <- feature_contexts(name))) {
    what <- sprintf(
      "function %s is unsupported in %s (supported in: %s)",
      toupper(name),
      feature_context_label(context),
      if (length(ctx)) {
        paste(vapply(ctx, feature_context_label, ""), collapse = ", ")
      } else {
        "no context"
      }
    )
    feature <- paste(feature, "in", feature_context_label(context))
    # Only a function marked forbidden in a WHERE expression is refused with
    # sasonr.strict = FALSE.  A function merely without a proven WHERE context
    # stays a strict-mode gate.
    hard <- identical(context, "where") && feature_where_forbidden(name)
  } else {
    return(invisible())
  }
  strict_gate(
    what,
    line,
    feature = feature,
    fields = list(kind = kind, name = toupper(name), status = st, context = context),
    hard = hard
  )
}

# The strict gate (?sasonr_strict).  `what`: the feature and why it is gated;
# `feature`: its short name for the log NOTE; `fields`: condition fields.
# Strict mode fails loud with `sasonr_strict_error`.  Otherwise the feature
# runs: inside sas_run() it warns once per feature and submission and is
# recorded for the one NOTE at the end of the submission (log_approx_close());
# a direct call warns once per feature and R session.
strict_gate <- function(what, line = NULL, feature = what, fields = list(), hard = FALSE) {
  has_line <- !is.null(line) && length(line) == 1 && !is.na(line)
  if (!isFALSE(getOption("sasonr.strict", TRUE))) {
    msg <- paste0(
      what,
      if (!isTRUE(hard)) "; set options(sasonr.strict = FALSE) to use it",
      if (has_line) paste0(" (SAS line ", line, ")")
    )
    rlang::exec(
      signal_error,
      msg,
      class = c("sasonr_strict_error", "sasonr_unsupported", "sasonr_error"),
      sas_line = line,
      !!!fields
    )
  }
  if (isTRUE(hard)) {
    msg <- paste0(what, if (has_line) paste0(" (SAS line ", line, ")"))
    rlang::exec(
      signal_error,
      msg,
      class = c("sasonr_unsupported", "sasonr_error"),
      sas_line = line,
      !!!fields
    )
    return(invisible())
  }
  msg <- paste0("sasonr: ", what, if (has_line) sprintf(" at line %s", line))
  s <- fn_cfg()
  if (!is.null(s) && isTRUE(s$busy)) {
    if (!.fn_sink$approx(s$rt, feature)) {
      return(invisible())
    }
    rlang::exec(rlang::warn, msg, class = "sasonr_strict_warning", feature = feature, !!!fields)
    return(invisible())
  }
  rlang::exec(
    rlang::warn,
    msg,
    class = "sasonr_strict_warning",
    feature = feature,
    !!!fields,
    .frequency = "once",
    .frequency_id = feature
  )
  invisible()
}

# Argument types of a function from the SAS 9.4 inventory kept in the registry
# ("num", "char"; NA for arguments of either type), for `n` arguments; the last
# listed type repeats.  NULL when the function is not in the registry.
registry_arg_types <- function(name, n) {
  ty <- registry_arg_types_raw(name)
  if (is.null(ty)) {
    return(NULL)
  }
  if (n > length(ty)) {
    ty <- c(ty, rep(ty[length(ty)], n - length(ty)))
  }
  out <- ty[seq_len(n)]
  out[!out %in% c("num", "char")] <- NA_character_
  out
}

# The argument types of the registry as listed (one per declared argument),
# NULL when the function is not in the registry or lists none.
registry_arg_types_raw <- function(name) {
  reg <- sas_feature_registry("functions")
  i <- registry_row("functions", NULL, name)
  ty <- if (is.null(i)) {
    reg$sas_arg_types[reg$name == toupper(name)]
  } else if (is.na(i)) {
    character()
  } else {
    reg$sas_arg_types[[i]]
  }
  if (!length(ty) || is.na(ty[1]) || !nzchar(ty[1])) {
    return(NULL)
  }
  strsplit(ty[1], " ", fixed = TRUE)[[1]]
}

# c(minimum, maximum) number of accepted arguments (maximum NA when
# unlimited), or NULL when the function is not in the registry.
registry_arg_counts <- function(name) {
  reg <- sas_feature_registry("functions")
  i <- registry_row("functions", NULL, name)
  if (is.null(i)) {
    i <- which(reg$name == toupper(name))[1]
  }
  if (is.na(i) || is.na(reg$sas_minarg[[i]]) || !nzchar(reg$sas_minarg[[i]])) {
    return(NULL)
  }
  c(as.numeric(reg$sas_minarg[[i]]), suppressWarnings(as.numeric(reg$sas_maxarg[[i]])))
}

# Default width of a format or informat used without a width
# (feature registry, from the SAS inventory); NA when unknown.
registry_defw <- function(kind, fmt) {
  reg <- sas_feature_registry("formats")
  if (!nrow(reg) || is.null(reg$sas_defw)) {
    return(NA_integer_)
  }
  nm <- if (!nzchar(fmt$name)) {
    (if (fmt$char) "$" else "F")
  } else {
    paste0(if (fmt$char) "$", toupper(fmt$name))
  }
  w <- reg$sas_defw[toupper(reg$name) == nm & reg$kind == kind]
  if (!length(w) || is.na(w[1]) || !nzchar(w[1])) NA_integer_ else as.integer(w[1])
}

# Is `name` a function or CALL routine of SAS 9.4 (inst/registry/sas_function_names.txt,
# names from the SAS inventory)?  Unknown names are a compile-time ERROR in SAS.
# Without the inventory nothing can be decided: an error (fail closed).
sas_known_function <- function(name) {
  if (is.null(registry_cache$fn_names)) {
    registry_cache$fn_names <- sas_function_inventory()
  }
  toupper(name) %in% registry_cache$fn_names
}

# Is `fmt` (a format, or an informat with kind = "informat") one of SAS 9.4
# (inst/registry/sas_format_names.txt, "F NAME" / "I NAME" from the SAS
# inventory)?  An unknown name is the compile-time ERROR 48-59.
sas_known_format <- function(fmt, kind = "format") {
  if (is.null(registry_cache$fmt_names)) {
    registry_cache$fmt_names <- sas_function_inventory(system.file(
      "registry",
      "sas_format_names.txt",
      package = "sasonr"
    ))
  }
  nm <- if (nzchar(fmt$name)) {
    paste0(if (fmt$char) "$", toupper(fmt$name))
  } else if (fmt$char) {
    "$"
  } else {
    "F"
  }
  paste(if (kind == "informat") "I" else "F", nm) %in% registry_cache$fmt_names
}

sas_function_inventory <- function(
  f = system.file("registry", "sas_function_names.txt", package = "sasonr")
) {
  nm <- if (nzchar(f) && file.exists(f)) setdiff(readLines(f), "") else character()
  if (!length(nm)) {
    rlang::abort(
      paste0("sasonr: the SAS 9.4 inventory (", basename(f %||% ""), ") is missing"),
      class = "sasonr_error"
    )
  }
  nm
}
