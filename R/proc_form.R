# The procedure form of a PROC (spec 12 sections 2, 4-6): a data frame and
# settings in, a result object (proc_result.R) out, no session.  The step form
# `sas_proc_step(s, sas_proc_<name>(data = "member", ...))` (script.R) runs the
# step in a session: the engine reads the input (data set options, WHERE, the
# read NOTE), hands the WORK data with the session's metadata on its columns
# to the procedure form (proc_form_of_step(), called by sas_rt_proc()), and
# merges the result into the session.  So far PROC MEANS, PROC SUMMARY,
# PROC UNIVARIATE, PROC FREQ, PROC TABULATE, PROC COMPARE, PROC CONTENTS,
# PROC TRANSPOSE, PROC RANK and PROC PRINT (`form` in their PROC registry entry,
# proc_registry.R).

# The options of the PROC statement of each procedure form: the formal
# arguments of its constructor and their kind ("flag": TRUE/FALSE, "number",
# "string").  The option parser of the procedure checks the values.
proc_option_types <- list(
  compare = c(
    noprint = "flag",
    brief = "flag",
    nosummary = "flag",
    listall = "flag",
    maxprint = "number",
    method = "string",
    criterion = "number",
    outnoequal = "flag",
    outbase = "flag",
    outcomp = "flag",
    outdif = "flag",
    outall = "flag",
    outpercent = "flag"
  ),
  means = c(
    noprint = "flag",
    print = "flag",
    nway = "flag",
    missing = "flag",
    descending = "flag",
    order = "string",
    maxdec = "number",
    fw = "number",
    alpha = "number",
    vardef = "string",
    qntldef = "number",
    pctldef = "number",
    qmethod = "string",
    exclnpwgt = "flag",
    nonobs = "flag",
    idmin = "flag",
    threads = "flag",
    nothreads = "flag",
    notrap = "flag",
    stackodsoutput = "flag"
  ),
  freq = c(noprint = "flag", nlevels = "flag", order = "string", page = "flag", compress = "flag"),
  format = c(
    library = "string",
    maxlablen = "number",
    maxselen = "number",
    nofmtlib = "flag",
    fmtlib = "flag"
  ),
  contents = c(
    noprint = "flag",
    varnum = "flag",
    short = "flag",
    position = "flag",
    details = "flag",
    nodetails = "flag",
    nods = "flag",
    order = "string",
    memtype = "string"
  ),
  report = c(
    nowd = "flag",
    headline = "flag",
    headskip = "flag",
    nocenter = "flag",
    center = "flag",
    missing = "flag",
    noheader = "flag",
    spacing = "number",
    colwidth = "number",
    split = "string"
  )
)

#' Options of the PROC MEANS and PROC SUMMARY statement
#'
#' Builds the `options` argument of [sas_proc_means()] and
#' [sas_proc_summary()]: one argument per option of the PROC statement that
#' sasonr implements, with the default of the statement. An option that is
#' not an argument here is not implemented. A plain list
#' (`options = list(nway = TRUE, maxdec = 2)`) is accepted too and checked by
#' the same rules. The input data set (`data`) and the statistic keywords
#' (`stats`) are arguments of the procedure, not options.
#' `sas_summary_options()` is the same function.
#'
#' @param noprint No printed table (PROC MEANS).
#' @param print A printed table (PROC SUMMARY prints nothing without it).
#' @param nway Only the combination of all CLASS variables in the output data
#'   sets.
#' @param missing Missing values of CLASS variables form groups.
#' @param descending The OUTPUT data sets list the types in descending order.
#' @param order The order of the CLASS levels: `"internal"` (the default),
#'   `"formatted"`, `"freq"` or `"data"` (`"unformatted"` is `"internal"`).
#' @param maxdec The number of decimals of the printed statistics (0 to 8).
#' @param fw The field width of the printed statistics (12 by default).
#' @param alpha The confidence level of the confidence limits is
#'   `1 - alpha` (0.05 by default).
#' @param vardef The divisor of the variance: `"df"` (the default), `"n"`,
#'   `"wdf"` or `"weight"` (`"wgt"`).
#' @param qntldef,pctldef The definition of the quantiles (1 to 5; 5 by
#'   default); the two names are the same option.
#' @param qmethod The quantile method: only `"os"`.
#' @param exclnpwgt Observations with a weight that is not positive are left
#'   out.
#' @param nonobs No N Obs column in the printed table.
#' @param idmin The ID values of the minimum instead of the maximum.
#' @param threads,nothreads,notrap Accepted; they do not change the results.
#' @param stackodsoutput The ODS OUTPUT Summary data set with one row per
#'   analysis variable (`stackods = TRUE` is the same option). The listing
#'   and the HTML view do not change; that data set is not supported, so
#'   `res@ods`, `as_tibble()` and an `ODS OUTPUT Summary=` request stop
#'   with an "unsupported" error.
#' @return A `sasonr_proc_options` object: the options given, in the order
#'   given (switches that are `FALSE` and values that are `NULL` left out).
#' @examples
#' sas_means_options(nway = TRUE, maxdec = 2)
#' df <- data.frame(arm = c("A", "A", "B"), aval = c(1, 2, 4))
#' df |>
#'   sas_proc_means(
#'     options = sas_means_options(maxdec = 1),
#'     stats = c(n, mean),
#'     class = arm,
#'     var = aval
#'   )
#' @export
sas_means_options <- function(
  noprint = FALSE,
  print = FALSE,
  nway = FALSE,
  missing = FALSE,
  descending = FALSE,
  order = NULL,
  maxdec = NULL,
  fw = NULL,
  alpha = NULL,
  vardef = NULL,
  qntldef = NULL,
  pctldef = NULL,
  qmethod = NULL,
  exclnpwgt = FALSE,
  nonobs = FALSE,
  idmin = FALSE,
  threads = FALSE,
  nothreads = FALSE,
  notrap = FALSE,
  stackodsoutput = FALSE
) {
  nms <- proc_options_names(sys.call(), names(formals(sys.function())))
  out <- proc_options_new("means", mget(nms, envir = environment()))
  # two names of one option must not disagree (neither silently wins)
  if (
    !is.null(out$qntldef) &&
      !is.null(out$pctldef) &&
      !identical(as.numeric(out$qntldef), as.numeric(out$pctldef))
  ) {
    rlang::abort(
      "`qntldef` and `pctldef` are the same option; give one value.",
      class = "sasonr_error"
    )
  }
  out
}

#' @rdname sas_means_options
#' @export
sas_summary_options <- sas_means_options

#' Options of the PROC FREQ statement
#'
#' Builds the `options` argument of [sas_proc_freq()]: one argument per
#' option of the PROC FREQ statement that sasonr implements, with the default
#' of the statement. An option that is not an argument here is not
#' implemented. A plain list (`options = list(order = "freq")`) is accepted
#' too and checked by the same rules. The input data set (`data`) is an
#' argument of the procedure, not an option.
#'
#' @param noprint No printed output (the OUT= data sets and the data set of
#'   the OUTPUT statement are still written).
#' @param nlevels The table of the number of levels of each variable.
#' @param order The order of the levels: `"internal"` (the default),
#'   `"formatted"`, `"freq"` or `"data"` (`"unformatted"` is `"internal"`).
#' @param page,compress Accepted only with `noprint = TRUE`: the page layout they ask for is not
#'   implemented, so with printed output they fail loud.
#' @return A `sasonr_proc_options` object: the options given, in the order
#'   given (switches that are `FALSE` and values that are `NULL` left out).
#' @examples
#' sas_freq_options(order = "freq", nlevels = TRUE)
#' ae <- data.frame(sev = c("MILD", "SEVERE", "MILD"))
#' ae |> sas_proc_freq(options = sas_freq_options(order = "freq"), tables = sas_freq_tables("sev"))
#' @export
sas_freq_options <- function(
  noprint = FALSE,
  nlevels = FALSE,
  order = NULL,
  page = FALSE,
  compress = FALSE
) {
  nms <- proc_options_names(sys.call(), names(formals(sys.function())))
  proc_options_new("freq", mget(nms, envir = environment()))
}

# The full names of the arguments of a constructor call, in the order given.
proc_options_names <- function(call, formal_names) {
  nms <- names(call)[-1] %||% rep("", length(call) - 1L)
  if (any(!nzchar(nms))) {
    rlang::abort("Give each option by its name (`nway = TRUE`).", class = "sasonr_error")
  }
  formal_names[pmatch(nms, formal_names, duplicates.ok = FALSE)]
}

# The options object of procedure `proc` from the values of its constructor.
proc_options_new <- function(proc, vals) {
  types <- proc_option_types[[proc]]
  out <- list()
  for (nm in names(vals)) {
    v <- vals[[nm]]
    if (is.null(v)) {
      next
    }
    ty <- types[[nm]]
    if (ty == "flag") {
      if (!rlang::is_bool(v)) {
        rlang::abort(paste0("`", nm, "` must be TRUE or FALSE."), class = "sasonr_error")
      }
      if (!v) next
    } else if (ty == "number") {
      if (!is.numeric(v) || length(v) != 1L || is.na(v)) {
        rlang::abort(paste0("`", nm, "` must be one number."), class = "sasonr_error")
      }
    } else if (!rlang::is_string(v)) {
      rlang::abort(paste0("`", nm, "` must be one string."), class = "sasonr_error")
    }
    out[[nm]] <- v
  }
  structure(out, class = c("sasonr_proc_options", "list"), proc = proc)
}

#' @export
print.sasonr_proc_options <- function(x, ...) {
  v <- unclass(x)
  attr(v, "proc") <- NULL
  cat(
    "<sasonr PROC ",
    toupper(attr(x, "proc", exact = TRUE)),
    " options>",
    if (!length(v)) " (the defaults)",
    "\n",
    sep = ""
  )
  for (nm in names(v)) {
    cat(
      "  ",
      nm,
      " = ",
      if (is.character(v[[nm]])) encodeString(v[[nm]], quote = "\"") else format(v[[nm]]),
      "\n",
      sep = ""
    )
  }
  invisible(x)
}

# The `options` argument of a procedure as a plain named list of option
# values: NULL, an object of its constructor, or a list checked by the
# constructor.
proc_options_list <- function(name, options) {
  sp <- proc_api_spec[[name]]
  ctor <- sp$options_fn
  if (is.null(options)) {
    return(list())
  }
  if (inherits(options, "sasonr_proc_options")) {
    if (!identical(attr(options, "proc", exact = TRUE), sp$options_of)) {
      rlang::abort(
        paste0("`options` of `sas_proc_", name, "()` must come from `", ctor, "()`."),
        class = "sasonr_error"
      )
    }
    v <- unclass(options)
    attr(v, "proc") <- NULL
    return(v)
  }
  if (!is.list(options) || is.object(options)) {
    rlang::abort(
      paste0("`options` must come from `", ctor, "()` or be a named list."),
      class = "sasonr_error"
    )
  }
  if (length(options) && (is.null(names(options)) || any(!nzchar(names(options))))) {
    rlang::abort("`options` must be a named list.", class = "sasonr_error")
  }
  bad <- setdiff(names(options), names(proc_option_types[[sp$options_of]]))
  if (length(bad)) {
    rlang::abort(
      c(
        paste0("Unknown option of PROC ", toupper(name), ": `", bad[1], "`."),
        i = paste0("The options are the arguments of `", ctor, "()`.")
      ),
      class = "sasonr_error"
    )
  }
  proc_options_list(name, do.call(ctor, options))
}

# The data set arguments of a procedure form by role (proc_api_spec `ds` and
# `ds_in`): `input` the data sets it reads (the first one is its main input),
# `output` the data sets it writes (WORK member names in both forms).
proc_form_ds <- function(name) {
  sp <- proc_api_spec[[name]]
  ds <- sp$ds %||% character()
  input <- sp$ds_in %||% character()
  if (!length(input) || !all(input %in% ds)) {
    rlang::abort(
      paste0("PROC ", toupper(name), " has no input data set argument"),
      class = "sasonr_internal_error"
    )
  }
  list(input = input, output = setdiff(ds, input))
}

# The arguments of a call of a procedure form, by role: the data set
# arguments (`ds`, named; the first unnamed argument is the main input),
# options, stats, .settings and the statements (in order).  Expressions, not
# evaluated.
proc_form_split <- function(name, args) {
  roles <- proc_form_ds(name)
  main <- roles$input[1]
  nms <- names(args) %||% rep("", length(args))
  pos <- which(!nzchar(nms))
  if (length(pos) > 1L || (length(pos) == 1L && (pos != 1L || main %in% nms))) {
    rlang::abort(
      paste0(
        "Every argument of `sas_proc_",
        name,
        "()` but the first (`",
        main,
        "`) must be named."
      ),
      class = "sasonr_error"
    )
  }
  nms[pos] <- main
  names(args) <- nms
  ds_args <- c(roles$input, roles$output)
  special <- c(ds_args, "options", "stats", ".settings")
  for (nm in special) {
    if (sum(nms == nm) > 1L) {
      rlang::abort(paste0("`", nm, "` is given twice."), class = "sasonr_error")
    }
  }
  ds <- args[intersect(ds_args, nms)]
  list(
    ds = ds[order(match(names(ds), ds_args))],
    options = args[["options", exact = TRUE]],
    stats = args[["stats", exact = TRUE]],
    settings = args[[".settings", exact = TRUE]],
    has_settings = ".settings" %in% nms,
    stmts = args[!nms %in% special]
  )
}

# The step IR of a procedure form: `ds` the data set references by argument
# (a name or a sas_dataset() value; the main input NULL or left out: _LAST_),
# `options` the options argument (evaluated), `stats` the statistics (an
# expression), `stmts` the statement arguments (expressions, in order).
# `check_text`: refuse SAS syntax in a plain string (a call written in R; the
# round trip of a parsed step does not check it, as before).
proc_form_ir <- function(name, ds, options, stats, stmts, line = 1L, check_text = TRUE) {
  sp <- proc_api_spec[[name]]
  fn <- paste0("`sas_proc_", name, "()`")
  if (length(stmts) && (is.null(names(stmts)) || any(!nzchar(names(stmts))))) {
    rlang::abort(
      paste0("Every argument of ", fn, " but `", proc_form_ds(name)$input[1], "` must be named."),
      class = "sasonr_error"
    )
  }
  if (".sas_src" %in% names(stmts)) {
    rlang::abort(
      paste0("`.sas_src` is an argument of `sas_proc_step()`, not of ", fn, "."),
      class = "sasonr_error"
    )
  }
  opt_names <- names(proc_option_types[[sp$options_of]])
  # (an option named like a statement of the procedure is the statement here:
  # TABULATE FORMAT=)
  wrong <- intersect(setdiff(names(stmts), sp$stmts), opt_names)
  if (length(wrong)) {
    rlang::abort(
      c(
        paste0("`", wrong[1], "` is an option of the PROC statement, not an argument of ", fn, "."),
        i = paste0("Give it in `options = ", sp$options_fn, "(", wrong[1], " = ...)`.")
      ),
      class = "sasonr_error"
    )
  }
  bad <- setdiff(names(stmts), sp$stmts)
  if (!is.null(stats) && is.null(sp$stat)) {
    bad <- c("stats", bad)
  }
  if (length(bad)) {
    rlang::abort(paste0("Unknown argument of ", fn, ": `", bad[1], "`."), class = "sasonr_error")
  }
  ds <- Filter(Negate(is.null), ds)
  # SAS syntax in a plain string (a plain string is a name or a value)
  where <- stmts[names(stmts) == "where"]
  plain_opts <- vapply(
    ds,
    function(d) rlang::is_string(d) && !inherits(d, "sas_stmt_text") && grepl("(", d, fixed = TRUE),
    NA
  )
  if (check_text && (any(vapply(where, function(w) is.character(w), NA)) || any(plain_opts))) {
    rlang::abort(
      c(
        "A WHERE condition or data set options in a plain string.",
        i = "Use `sas_expr()` for WHERE and `sas_dataset()` for data set options."
      ),
      class = "sasonr_error"
    )
  }
  opts <- c(ds, proc_options_list(name, options), if (!is.null(stats)) list(stats = stats))
  proc_ir_of_args(name, opts, stmts, line)
}

# The member name of a data frame given to a procedure form: the name of the
# variable it was given as (`adlb |> sas_proc_means()`), else `default`.
proc_form_data_name <- function(e, default = "data") {
  nm <- if (is.symbol(e)) tolower(as.character(e)) else ""
  if (!grepl("^[a-z_][a-z0-9_]{0,31}$", nm) || nm %in% c("_null_", "_last_", "_data_", "_all_")) {
    default
  } else {
    nm
  }
}

# The data frames of a procedure form as the input of one step (spec 12a
# sections 3-5), in a scratch session: the import of sas_work_add() (the
# metadata from the column attributes, defaults where a column carries none;
# the values as WORK stores them).  `inputs`: a named list, member name ->
# data frame.  Attributes stamped for another variable fail loud: a procedure
# form has no earlier metadata that could tell a copy from a rename.
# `trusted`: the data frames are the snapshot of a step, whose sort
# information the session wrote itself (spec 12a section 2.2): kept, not
# refused.
proc_form_import <- function(inputs, trusted = FALSE) {
  for (df in inputs) {
    if (!is.data.frame(df)) {
      rlang::abort("`data` must be a data frame.", class = "sasonr_error")
    }
    nms <- names(df)
    for (j in seq_along(df)) {
      v <- attr(df[[j]], "sasonr.var", exact = TRUE)
      if (!is.null(v) && !identical(tolower(v), tolower(nms[j]))) {
        sasonr_abort(
          paste0(
            "column ",
            nms[j],
            " carries the attributes of variable ",
            toupper(v),
            " (copied by an R operation); remove its attributes first"
          ),
          "sasonr_attr_inherited"
        )
      }
    }
  }
  sorted <- list()
  if (trusted) {
    for (nm in names(inputs)) {
      sorted[nm] <- list(attr(inputs[[nm]], "sasonr.sortedby", exact = TRUE))
      attr(inputs[[nm]], "sasonr.sortedby") <- NULL
    }
  }
  tmp <- SasSession$new()
  session_add_work(tmp, inputs)
  for (nm in names(sorted)) {
    sb <- sorted[[nm]]
    m <- tmp$meta[[tolower(nm)]]
    if (identical(sb, list(unknown = TRUE))) {
      m@sort_validated <- FALSE
      m@sortedby <- NULL
      m@sort_known <- FALSE
    } else if (!is.null(sb)) {
      m@sortedby <- sb
      m@sort_known <- TRUE
      m@sort_validated <- FALSE
    }
    tmp$meta[[tolower(nm)]] <- m
  }
  tmp
}

# Run a procedure form on data frames: `inputs` a named list (member name ->
# data frame; the first one the main input), `step` its IR (its data set
# references name those members), `settings` a sasonr_settings.  The data
# frames are imported into a scratch WORK library, the main input read
# through the reading code of the step (data set options, WHERE), and the
# step computed by the registry entry with the settings: the same builder
# (`form$step_spec`) and computation as a step of a program.  Returns
# list(res, spec, warnings): the result object, the computation spec and the
# WARNINGs of the PROC statement.  `read`: the observations of the input data
# set when the main input was read before (the step of a session), else the
# rows of the main input data frame.  `obs`: the observation numbers of the
# rows the step of a session read (the `.obs` column of its reading).
# `reads`: the further inputs as the
# step of a session read them (`.in`), else NULL: they are read here from
# the data frames (`reads` of `form$step_spec`).  `trusted`: the inputs are
# the snapshot of a step (proc_form_import()).
proc_form_run <- function(
  name,
  inputs,
  step,
  settings,
  call = NULL,
  read = NULL,
  reads = NULL,
  trusted = FALSE,
  obs = NULL
) {
  if (!S7::S7_inherits(settings, sas_settings)) {
    rlang::abort("`.settings` must come from `sas_settings()`.", class = "sasonr_error")
  }
  form <- proc_form_entry(name)
  tmp <- proc_form_import(inputs, trusted)
  # the line size the checks of the step read (rt_linesize(): TABULATE's
  # WARNINGs) is that of the settings
  tmp$options$linesize <- settings@linesize
  on.exit(tmp$close(), add = TRUE)
  old <- sas_rt_active(tmp)
  on.exit(sas_rt_active(old), add = TRUE)
  b <- with_fmt_catalog(settings@formats, form$step_spec(step, tmp$meta, NULL))
  env <- new.env(parent = asNamespace("sasonr"))
  env$work <- tmp$work
  d <- eval(parse(text = proc_source_code(b$inp), keep.source = FALSE), envir = env)
  # the observation numbers of the step's own reading (`obs`: before its WHERE
  # and data set options, PROC PRINT's Obs column)
  if (!is.null(obs) && ".obs" %in% names(d)) {
    d$.obs <- obs
  }
  # the further inputs of the step (`reads`: COMPARE COMPARE=, TABULATE
  # CLASSDATA=), read on their own (no WHERE, no data set options of the
  # main input)
  inputs_read <- if (!is.null(reads)) {
    reads[names(b$reads)]
  } else {
    lapply(b$reads, function(r) {
      eval(parse(text = proc_source_code(r), keep.source = FALSE), envir = env)
    })
  }
  sas_rt_active(old)
  read <- read %||% nrow(get(names(inputs)[1], envir = tmp$work))
  # the observations of the input data set size PROC PRINT's Obs column
  if (".obs" %in% names(d) && is.null(attr(d$.obs, "nobs"))) {
    attr(d$.obs, "nobs") <- read
  }
  res <- proc_compute(name, d, b$spec, settings, inputs_read)
  res$call <- call
  res$obs <- list(read = read, used = nrow(d), excluded = read - nrow(d))
  list(res = validate_sasonr_proc_result(res), spec = b$spec, warnings = b$warnings)
}

# A procedure form called from R: `ds` the values of its data set arguments
# (inputs: data frames; outputs: names), `ds_exprs` their expressions (the
# member names of the inputs).  The IR from its arguments, run on the data
# frames; the WARNINGs of the PROC statement come first in the messages.
proc_form_call <- function(name, ds, ds_exprs, stmts, options, stats, settings, call) {
  roles <- proc_form_ds(name)
  inputs <- list()
  refs <- list()
  for (arg in roles$input) {
    v <- ds[[arg]]
    if (is.null(v) && !identical(arg, roles$input[1])) {
      next
    }
    if (!is.data.frame(v)) {
      rlang::abort(
        c(
          paste0("`", arg, "` of `sas_proc_", name, "()` must be a data frame."),
          i = "Inside `sas_proc_step()` it names a data set of the session instead."
        ),
        class = "sasonr_error"
      )
    }
    # one member per data frame, named after its variable (unique)
    member <- proc_form_data_name(ds_exprs[[arg]], arg)
    if (member %in% names(inputs)) {
      member <- if (arg %in% names(inputs)) paste0(arg, length(inputs) + 1L) else arg
    }
    inputs[[member]] <- v
    refs[[arg]] <- member
  }
  for (arg in roles$output) {
    v <- ds[[arg]]
    if (is.null(v)) {
      next
    }
    if (is.data.frame(v)) {
      rlang::abort(
        paste0("`", arg, "` of `sas_proc_", name, "()` names an output data set (a string)."),
        class = "sasonr_error"
      )
    }
    refs[[arg]] <- v
  }
  step <- proc_form_ir(name, refs, options, stats, stmts)
  out <- proc_form_run(name, inputs, step, settings, call)
  res <- out$res
  res$messages <- c(out$warnings %||% character(), res$messages)
  res
}

# The translation of a step of a procedure with its procedure form (the
# registry entry's `form`, proc_registry.R): the code reads the main input
# (the snapshot: data set options, WHERE, the read NOTE) and runs the
# procedure; the step layer merges the result `.r` into the session
# (step_finish(), proc_step_merge(); `merge = TRUE`).  `form$step_spec`
# builds the computation, `form$outputs` gives the output data sets the
# translation knows (their names, metadata and compile-time WARNINGs).
translate_proc_form <- function(step, meta, last) {
  form <- proc_form_entry(step$name)
  b <- form$step_spec(step, meta, last)
  spec <- b$spec
  pname <- step$name
  # the further inputs (`reads`: COMPARE COMPARE=, TABULATE CLASSDATA=): read
  # after the main input, each with its read NOTE, and given to the procedure
  # as `.in`
  reads <- b$reads %||% list()
  # WARNINGs of the PROC statement written when the step runs, before its
  # NOTEs (registry `form$run_warnings`: TABULATE), else at compile time
  run_warn <- isTRUE(form$run_warnings) && length(b$warnings)
  header <- c(
    sprintf("# ---- PROC %s (SAS line %d)", toupper(pname), as.integer(step$line)),
    "# the engine merges the result .r into the session (proc_merge_session())"
  )
  disp <- c(
    if (run_warn) {
      w <- stats::setNames(b$warnings, rep("msg", length(b$warnings)))
      list(rlang::call2("<-", quote(.log), rlang::call2("c", quote(.log), w)))
    },
    # (a step that reads no observations, `read = FALSE`: PROC PRINT with
    # no variables to print)
    list(if (isFALSE(b[["read"]])) quote(.df <- NULL) else proc_source_assign(b$inp)),
    if (length(reads)) {
      src <- lapply(reads, function(r) cg_lang(cgi_disp(proc_source_item(r))))
      list(rlang::call2("<-", quote(.in), rlang::call2("list", !!!src)))
    },
    list(rlang::call2(
      "<-",
      quote(.r),
      rlang::call2(
        "sas_rt_proc",
        pname,
        quote(.df),
        spec,
        quote(.settings),
        !!!if (length(reads)) list(quote(.in))
      )
    ))
  )
  o <- form$outputs(spec)
  list(
    exprs = lapply(disp, cg_lang),
    disp = disp,
    header = header,
    level = "PROC",
    reasons = paste("PROC", toupper(pname)),
    line = step$line,
    outputs = o$names,
    meta = o$meta,
    compile_notes = c(if (!run_warn) b$warnings, o$warnings),
    merge = TRUE
  )
}

# The input data sets of a step of sas_proc_step(), resolved when the engine
# translates the step (run.R): the translation then replaces the session's
# metadata with that of the OUTPUT data sets and sets _LAST_ to the last one,
# so the input cannot be resolved again when the step runs (`out = "a"` on
# `data = "a"`, or no `data` and an OUTPUT data set).  `name` the main input
# member, `meta` its metadata after its data set options, `members` the
# metadata of the members named by the other input data set arguments.
# Without compile-time messages: the engine writes them when it translates
# the step.
proc_form_input <- function(step, meta, last) {
  old <- sas_rt_active(NULL)
  on.exit(sas_rt_active(old), add = TRUE)
  inp <- proc_input(step, meta, last)
  members <- list()
  for (arg in proc_form_ds(step$name)$input[-1]) {
    ref <- step$options[[arg]]
    if (!is.null(ref) && !grepl(".", ref$name, fixed = TRUE)) {
      members[ref$name] <- list(meta[[ref$name]])
    }
  }
  # a procedure that describes the member itself (registry `form$member`:
  # CONTENTS) gets the member's own metadata (its data set label, type and
  # sort information too)
  m <- if (isTRUE(proc_form_entry(step$name)$member)) {
    meta[[inp$ds$name]]
  } else {
    proc_meta(inp$st, inp$ds$out_names)
  }
  list(name = inp$ds$name, meta = m, members = members)
}

# The step of sas_proc_step() (sas_rt_proc() of the translated code, with the
# step in `pf` and its inputs as translated in `pf$input`, proc_form_input()):
# the snapshot of the session for the procedure form.  The engine has read
# the main input (`df`, after its data set options and WHERE, writing its
# NOTE); it goes to the procedure with its metadata on its columns.  Every
# other input data set argument of the step (proc_api_spec `ds_in`: TABULATE
# CLASSDATA=, COMPARE COMPARE=) names a member of the session: the member
# with its metadata (for the computation spec); the engine has read it too
# (`inputs`, `.in` of the translated code: its own read, without the WHERE
# and data set options of the main input, with its read NOTE), and the
# procedure gets that reading.  Output data set arguments stay names.  The
# procedure must build the computation the translation built (`spec`), else
# it fails loud.
proc_form_of_step <- function(pf, name, df, spec, settings, inputs_read = NULL) {
  s <- sas_rt_active()
  step <- pf$step
  roles <- proc_form_ds(name)
  inp <- pf$input
  if (is.null(inp)) {
    rlang::abort(
      "The step of a procedure form has no translated input",
      class = "sasonr_internal_error"
    )
  }
  main <- inp$name
  # a step that reads no observations (translate_proc_form()): the member
  if (is.null(df)) {
    df <- get0(main, envir = s$work, inherits = FALSE) %||% tibble::tibble()
  }
  # the observation numbers of the engine's reading (PROC PRINT's Obs column)
  obs <- df[[".obs"]]
  df[[".obs"]] <- NULL
  inputs <- stats::setNames(
    list(meta_to_columns(tibble::as_tibble(df), inp$meta)),
    main
  )
  twice <- FALSE
  for (arg in roles$input[-1]) {
    ref <- step$options[[arg]]
    if (is.null(ref)) {
      next
    }
    if (ref$name %in% names(inputs)) {
      # the main input as a further input (COMPARE= the BASE= data set,
      # CLASSDATA= the DATA= data set): its rows are the engine's own read
      # (`inputs_read`, without the WHERE and the data set options of the
      # main input), its metadata that of the snapshot: the member's, unless
      # the data set options of the main input change it
      twice <- twice ||
        (identical(ref$name, main) && length(step$options[[roles$input[1]]]$options) > 0L)
      next
    }
    inputs[[ref$name]] <- proc_form_member(s, ref$name, inp$members[[ref$name]], step$line)
  }
  step$stmts <- Filter(function(x) !identical(x$stmt, "where"), step$stmts)
  step$options[[roles$input[1]]] <- list(name = main, options = list(), line = step$line)
  # the observations read: those of the input data set, before its data set
  # options and WHERE (the engine read `df` after them)
  read <- nrow(get0(main, envir = s$work, inherits = FALSE) %||% df)
  out <- proc_form_run(
    name,
    inputs,
    step,
    settings,
    pf$call,
    read = read,
    reads = inputs_read,
    trusted = TRUE,
    obs = obs
  )
  if (!identical(out$spec, spec)) {
    # the computation reads the metadata of the further input, which the
    # data set options of the main input changed in the snapshot
    if (twice) {
      abort_unsupported(
        paste0(
          "PROC ",
          toupper(name),
          " reading data set WORK.",
          toupper(main),
          " twice, once with data set options that change its variables"
        ),
        step$line
      )
    }
    rlang::abort(
      paste0(
        "The procedure form of PROC ",
        toupper(name),
        " built another computation than the step"
      ),
      class = "sasonr_internal_error"
    )
  }
  out$res
}

# A member of the session's WORK library with its metadata `meta` (as the
# translation saw it) on its columns: the snapshot of a data set argument; a
# library member fails loud.  The sort information of the member stays in
# the session, as for the main input (proc_form_input() gives its variables'
# metadata only): the import of a procedure form refuses a data frame that
# carries sort information (session_add_work()), which it cannot check.
proc_form_member <- function(s, member, meta, line) {
  if (grepl(".", member, fixed = TRUE)) {
    abort_unsupported(
      paste0("the library member ", toupper(member), " as a data set argument of a procedure"),
      line
    )
  }
  d <- get0(member, envir = s$work, inherits = FALSE)
  if (is.null(d) || is.null(meta)) {
    abort_unsupported(paste0("data set WORK.", toupper(member), " does not exist"), line)
  }
  m <- meta
  m@sort_validated <- FALSE
  m@sortedby <- NULL
  m@sort_known <- TRUE
  meta_to_columns(tibble::as_tibble(d), m)
}

#' PROC MEANS and PROC SUMMARY
#'
#' The procedure form of PROC MEANS and PROC SUMMARY: one step on a data
#' frame, without a session. The result is a value (a `sasonr_proc_result`)
#' that holds the ODS tables, the OUTPUT data sets, the listing and the
#' messages of the step; nothing is printed until the result is printed.
#'
#' In a session the same call runs as a step inside [sas_proc_step()]: there
#' `data` names a data set of the session (`data = "adlb"`, or with data set
#' options `data = sas_dataset("adlb", where = sas_expr("aval > 0"))`), and
#' the step writes the log, the listing and the OUTPUT data sets of the
#' session. Inside `sas_proc_step()` the call is not run as written: the step
#' gives it the data set of the session and the settings of the session.
#'
#' The options of the PROC statement are one argument, `options`
#' ([sas_means_options()] or a plain list). `data` and `stats` (the
#' statistic keywords) are arguments of their own. Each statement is an
#' argument named after it, in the order of the step (a statement given twice
#' is two arguments): variable names (`class = c(arm, week)`, `var = aval`,
#' `by = c(arm, desc(week))`), the statement's SAS text as strings
#' (`var = "x1-x5"`), a WHERE condition built by [sas_expr()], FORMAT as a
#' named vector (`format = c(aval = "8.2")`), LABEL as a named vector, and the
#' OUTPUT statement built by [sas_means_output()]. Statements: `var`,
#' `class`, `by`, `id`, `where`, `freq`, `weight`, `types`, `ways`, `output`,
#' `format`, `label`, `attrib`. A value held in a variable is injected with
#' `!!`.
#'
#' The variables of the data frame take their label, format, informat and
#' length from the column attributes (`label`, the format attribute of haven,
#' `sasonr.length`); a column without them gets the defaults (character
#' length the longest value in bytes, numbers 8, no format). Character,
#' double and integer columns are accepted, and Date, POSIXct (UTC) and hms
#' columns are converted. A data frame that carries sort information (the
#' `sasonr.sortedby` attribute, which the metadata of a sorted data set puts
#' on it) fails loud, as in [sas_work_add()]: the sort information of a
#' data frame is not checked yet.
#'
#' @param data A data frame (the input data set).
#' @param ... The statements, as arguments named after them.
#' @param options The options of the PROC statement: [sas_means_options()],
#'   or a list of them.
#' @param stats The statistic keywords as names or strings
#'   (`stats = c(n, mean, std)`); without them N, MEAN, STD, MIN and MAX.
#' @param .settings The settings the procedure reads (LINESIZE, the user
#'   formats, the TITLE lines that head the listing, ...): [sas_settings()].
#' @return A `sasonr_proc_result`. Printing it shows the log, the listing and
#'   the OUTPUT data sets, and the HTML document in the viewer when R runs
#'   interactively with one; a knitr document shows the HTML document.
#'   `options(sasonr.print = )` chooses the parts ([sasonr_print]). The parts:
#'   `as_tibble()` and `tidy()` the Summary table as its ODS OUTPUT data set
#'   (the BY variables in front), `glance()` one row of facts about the step,
#'   `res@ods` the ODS OUTPUT data sets of the tables, `res$tables` the
#'   tables as the listing shows them,
#'   `res@out` an OUTPUT data set, [sas_ods_listing()], [sas_log()] (the
#'   WARNINGs and NOTEs of the computation), [sas_ods_html()]; `res$call` the call.
#' @examples
#' adlb <- data.frame(arm = c("A", "A", "B", "B"), aval = c(10.2, 11.8, 10.9, 10.4))
#' res <- adlb |> sas_proc_means(stats = c(n, mean), class = arm, var = aval)
#' res
#' tibble::as_tibble(res)
#' # an OUTPUT data set, with PROC SUMMARY (no printed table)
#' res <- adlb |>
#'   sas_proc_summary(
#'     options = sas_means_options(nway = TRUE),
#'     class = arm,
#'     var = aval,
#'     output = sas_means_output(out = "stats", mean = m_aval)
#'   )
#' res@out$stats
#' @export
sas_proc_means <- function(data, ..., options = NULL, stats = NULL, .settings = sas_settings()) {
  proc_form_call(
    "means",
    list(data = data),
    list(data = substitute(data)),
    rlang::enexprs(...),
    options,
    rlang::enexpr(stats),
    .settings,
    match.call()
  )
}

#' @rdname sas_proc_means
#' @export
sas_proc_summary <- function(data, ..., options = NULL, stats = NULL, .settings = sas_settings()) {
  proc_form_call(
    "summary",
    list(data = data),
    list(data = substitute(data)),
    rlang::enexprs(...),
    options,
    rlang::enexpr(stats),
    .settings,
    match.call()
  )
}

#' PROC FREQ
#'
#' The procedure form of PROC FREQ: one step on a data frame, without a
#' session. The result is a value (a `sasonr_proc_result`) that holds the ODS
#' tables, the OUT= data sets, the listing and the messages of the step;
#' nothing is printed until the result is printed.
#'
#' In a session the same call runs as a step inside [sas_proc_step()]: there
#' `data` names a data set of the session (`data = "ae"`, or with data set
#' options `data = sas_dataset("ae", where = sas_expr("aeser = 'Y'"))`), and
#' the step writes the log, the listing and the output data sets of the
#' session. Inside `sas_proc_step()` the call is not run as written: the step
#' gives it the data set of the session and the settings of the session.
#'
#' The options of the PROC statement are one argument, `options`
#' ([sas_freq_options()] or a plain list); `data` is an argument of its own.
#' Each statement is an argument named after it, in the order of the step (a
#' statement given twice is two arguments): `tables` built by
#' [sas_freq_tables()] (`tables = sas_freq_tables("arm*sev / chisq")`), `by`
#' as variable names (`by = c(arm, desc(week))`), `where` built by
#' [sas_expr()], `weight` as a variable name or the statement's text
#' (`weight = "count / zeros"`), `exact` built by [sas_freq_exact()],
#' `output` as the statement's text (`output = "out=stats chisq"`), FORMAT and
#' LABEL as named vectors (`format = c(sev = "$sevf.")`), and `attrib`. A
#' value held in a variable is injected with `!!`.
#'
#' The variables of the data frame take their label, format, informat and
#' length from the column attributes, as for [sas_proc_means()].
#'
#' @param data A data frame (the input data set).
#' @param ... The statements, as arguments named after them.
#' @param options The options of the PROC statement: [sas_freq_options()],
#'   or a list of them.
#' @param .settings The settings the procedure reads (LINESIZE, CENTER, the
#'   user formats, the TITLE lines that head the listing, ...):
#'   [sas_settings()].
#' @return A `sasonr_proc_result`, with the parts and the printing of the
#'   result of [sas_proc_means()]: `res@out` gives an OUT= data set or the
#'   data set of the OUTPUT statement, [sas_ods_listing()] the listing and
#'   [sas_ods_html()] the HTML view. The ODS OUTPUT data sets of the PROC FREQ
#'   tables are not available yet: `res@ods`, `as_tibble()` and `tidy()`
#'   stop with an "unsupported" error; `res$tables` holds the tables as the
#'   listing shows them. Some PROC FREQ output is in the
#'   listing but not yet an ODS table; for such a result `sas_ods_html()` fails
#'   rather than leave it out, and printing shows the listing.
#' @examples
#' ae <- data.frame(
#'   arm = c("A", "A", "B", "B", "B"),
#'   sev = c("MILD", "SEVERE", "MILD", "MILD", "SEVERE")
#' )
#' res <- ae |> sas_proc_freq(tables = sas_freq_tables("sev"))
#' res
#' # the counts of a two-way table as an OUT= data set, without printed output
#' res <- ae |>
#'   sas_proc_freq(
#'     options = sas_freq_options(noprint = TRUE),
#'     tables = sas_freq_tables("arm*sev / out=counts")
#'   )
#' res@out$counts
#' @export
sas_proc_freq <- function(data, ..., options = NULL, .settings = sas_settings()) {
  proc_form_call(
    "freq",
    list(data = data),
    list(data = substitute(data)),
    rlang::enexprs(...),
    options,
    NULL,
    .settings,
    match.call()
  )
}

# Accessors ---------------------------------------------------------------------

check_proc_result <- function(x) {
  if (!inherits(x, "sasonr_proc_result")) {
    rlang::abort(
      "`x` must be the result of a procedure (`sas_proc_means()`).",
      class = "sasonr_error"
    )
  }
  x
}

# Whether the printed output of a result has a part that is not an ODS table
# yet (PROC FREQ, `diag$freq_lines`: listing lines without an ODS table).
# Its tables would leave that part out, so the table accessors fail loud;
# the listing has it.
# A result whose printed output is not (yet) ODS tables: PROC FREQ parts in
# listing lines, and PROC CONTENTS (its Attributes, EngineHost, Variables and
# Sortedby tables are not built; the listing is).
proc_result_untabled <- function(x) {
  isTRUE(x$diag$freq_lines) ||
    (identical(proc_result_name(x), "CONTENTS") && length(x$listing) > 0)
}

check_proc_result_tables <- function(x) {
  check_proc_result(x)
  if (proc_result_untabled(x)) {
    abort_unsupported(paste0(
      "the ODS tables of a PROC ",
      proc_result_name(x),
      " result whose output is not an ODS table yet (it is in the listing, `sas_ods_listing()`)"
    ))
  }
  # PROC PRINT does not support the ODS OUTPUT statement: its printed table
  # is not a data set, so it has no table form; the listing and the HTML view
  # show it
  if (identical(proc_result_name(x), "PRINT")) {
    abort_unsupported(paste0(
      "the ODS tables of a PROC PRINT result (PROC PRINT has no output tables; ",
      "the listing is `sas_ods_listing()`, the HTML view `sas_ods_html()`)"
    ))
  }
  x
}

#' The output data sets and ODS tables of a procedure result
#'
#' A procedure function such as [sas_proc_means()] returns a result object
#' (an S7 object of class `sasonr_proc_result`). It is a self-contained
#' value: it keeps working after the session that ran the step is gone. Two
#' properties give its data:
#'
#' * `res@out` gives the OUTPUT data sets (the data sets of OUT= and of the
#'   OUTPUT statement) as a named list of tibbles, one per data set, named by
#'   the data set in lower case (`res@out$stats`).
#' * `res@ods` gives a `sas_ods` value of `sasonr.ods`: its `@tables` property
#'   is the list of ODS tables (`sas_ods_table`) of the result, and its computed
#'   `@output` property gives the data sets that the ODS OUTPUT statement
#'   writes as a named list of tibbles named by the ODS table names as SAS
#'   spells them (`res@ods@output$Summary`). `res@ods@names` and `res@ods@paths`
#'   give the table names and paths.
#'
#' Each tibble has the variable names as the step wrote them, character
#' values without their trailing blanks, and the label, format, informat and
#' length of each variable as column attributes.
#'
#' `res@ods@output` has one tibble per table name, the data set of
#' `ODS OUTPUT <name>=<data set>`. The tables of one name (one per BY group,
#' for example) are stacked into one data set, with the BY variables in
#' front.
#'
#' The data sets are available for the PROC MEANS `Summary` table and the
#' PROC TABULATE `Table` table. Other tables, and layouts of these tables
#' that ODS OUTPUT does not support in sasonr, stop with an "unsupported"
#' error. The listing ([sas_ods_listing()]) and the HTML view
#' ([sas_ods_html()]) still show them, and `x$tables` holds them as the
#' listing shows them: a list with one ODS table per output object, a tibble
#' whose `name`, `path` and `by` attributes give its table name, ODS path and
#' BY group.
#'
#' In a session, the ODS OUTPUT statement ([sas_ods_output()]) writes the
#' tables to WORK data sets ([sas_work()]).
#' @return `res@out` is a named list of tibbles; `res@ods` is a `sas_ods` object.
#' @examples
#' df <- data.frame(arm = c("A", "A", "B"), aval = c(1, 2, 4))
#' res <- df |> sas_proc_means(class = arm, var = aval, output = sas_means_output(out = "m", mean = m))
#' res@out$m
#' # the OUT= data set: one row per class level and the overall row
#' names(res@ods@output)
#' # "Summary"
#'
#' # the Summary tables of the BY groups, stacked
#' by_arm <- df |> sas_proc_means(by = arm, var = aval, stats = c(mean))
#' by_arm@ods@output$Summary
#' # one row per BY group
#' @name sasonr_proc_result
NULL

# A data set (list(data, meta)) as a tibble: character values without their
# trailing blanks, the metadata as column attributes (`res@out`, `res@ods`).
out_data_tibble <- function(o) {
  d <- tibble::as_tibble(o$data)
  m <- o$meta
  for (v in names(d)) {
    if (is.character(d[[v]])) {
      d[[v]] <- chr_rtrim(sas_as_char(d[[v]], m@lengths[[match(v, m@names)]]))
    }
  }
  meta_to_columns(d, m)
}

# `res@ods`: the `sas_ods` container of the ODS tables; its computed `@output`
# gives the ODS OUTPUT data sets (proc_ods_data(), tables of one name stacked),
# computed on each read from `@tables` and the writer's pure inputs.
proc_result_ods <- function(x) {
  od <- x$ods
  sas_proc_ods(
    tables = x$tables,
    writer = sas_proc_ods_writer(
      proc = if (is.null(od)) "" else od$proc,
      spec = if (is.null(od)) list() else od$spec,
      formats = if (is.null(od) || is.null(od$formats)) list() else od$formats,
      call = x$call,
      untabled = proc_result_untabled(x),
      is_print = identical(proc_result_name(x), "PRINT")
    )
  )
}

# The main ODS table of a result as one tibble: the first data set of
# `res@ods` (the tables named as the first one, the BY variables in front).
proc_result_tibble <- function(x) {
  check_proc_result_tables(x)
  tabs <- x$tables
  if (!length(tabs)) {
    rlang::abort(
      c(
        "The result has no ODS table (no printed output).",
        i = "`res@out` gives its output data sets."
      ),
      class = "sasonr_error"
    )
  }
  first <- ods_table_get(tabs[[1]], "name")
  freq_tables_gate(Filter(function(tb) identical(ods_table_get(tb, "name"), first), tabs))
  proc_ods_data(x, first = TRUE)[[1]]
}

#' @exportS3Method tibble::as_tibble
as_tibble.sasonr_proc_result <- function(x, ...) proc_result_tibble(x)

# broom-style methods (generics in Suggests: registered when generics is loaded)
#' @exportS3Method generics::tidy
tidy.sasonr_proc_result <- function(x, ...) proc_result_tibble(x)

#' @exportS3Method generics::glance
glance.sasonr_proc_result <- function(x, ...) {
  fn <- if (is.call(x$call)) as.character(x$call[[1]]) else ""
  fn <- fn[length(fn)]
  groups <- unique(unlist(lapply(x$tables, function(tb) ods_table_get(tb, "by")$group)))
  syserr <- x$macro$syserr$value
  tibble::tibble(
    procedure = if (startsWith(fn, "sas_proc_")) {
      toupper(sub("^sas_proc_", "", fn))
    } else {
      NA_character_
    },
    obs_read = if (is.null(x$obs)) NA_integer_ else as.integer(x$obs$read),
    obs_used = if (is.null(x$obs)) NA_integer_ else as.integer(x$obs$used),
    obs_excluded = if (is.null(x$obs)) NA_integer_ else as.integer(x$obs$excluded),
    by_groups = if (length(groups)) length(groups) else NA_integer_,
    status = x$status,
    syserr = if (is.null(syserr)) NA_character_ else syserr,
    tables = length(x$tables),
    output_data_sets = length(x$out),
    messages = length(x$messages)
  )
}

#' @export
sas_log_view.sasonr_proc_result <- function(x, format, echo, compact) {
  log_view_lines(structure(list(), sasonr_log = x$messages), format)
}

#' @export
sas_ods_html.sasonr_proc_result <- function(x, file = NULL) {
  # parts printed only as listing lines have no ODS table: fail loud
  if (proc_result_untabled(x)) {
    check_proc_result_tables(x)
  }
  if (!length(x$tables)) {
    rlang::abort(
      "The result has no ODS table (no printed output), so no HTML document.",
      class = "sasonr_error"
    )
  }
  # display only (the values at the precision of the table templates): not
  # gated as `res@ods` is
  sas_ods_html(structure(x$tables, class = "sasonr_ods_list", sasonr_log = x$messages), file)
}

# Printing ------------------------------------------------------------------------

# The one line of a result without printed output.
proc_result_line <- function(x) {
  n_out <- length(x$out)
  paste0(
    "<sasonr procedure result: ",
    length(x$tables),
    " ODS table",
    if (length(x$tables) != 1L) "s",
    ", ",
    n_out,
    " output data set",
    if (n_out != 1L) "s",
    if (n_out) paste0(" (", paste(toupper(names(x$out)), collapse = ", "), ")"),
    ", ",
    length(x$messages),
    " message",
    if (length(x$messages) != 1L) "s",
    ", no listing>"
  )
}

# The line about observations the data set options and WHERE left out (none
# when they left none out).
proc_result_obs_line <- function(x) {
  ob <- x$obs
  if (is.null(ob) || ob$excluded <= 0L) {
    return(character())
  }
  paste0("# ", ob$excluded, " of ", ob$read, " observations left out by WHERE or data set options")
}

#' @export
format.sasonr_proc_result <- function(x, ...) {
  # the pages of the listing separated by a blank line
  lst <- lst_console(proc_result_listing(x)$marked %||% x$listing)
  if (!length(lst)) {
    return(proc_result_line(x))
  }
  c(lst, proc_result_obs_line(x))
}

# Whether the printed output of a result has an HTML view: every part is an
# ODS table (proc_result_untabled()) whose template is drawn (html_undrawn).
proc_result_html_ok <- function(x) {
  tpl <- vapply(x$tables, function(tb) ods_table_get(tb, "template") %||% "", "")
  !proc_result_untabled(x) && !any(tpl %in% html_undrawn)
}

# An HTML document in an isolated frame (its style sheet does not mix with the
# page).  When the frame has loaded, and whenever the document changes size (a
# log step opened or closed, a narrower window), the frame takes the height of
# the document plus a horizontal scroll bar, if any: the whole document shows,
# without an inner scroll bar or an empty band below it.  `height` is the height
# before that (or when scripts are off).  The vignettes use it too.
html_frame <- function(doc, height = 300L) {
  esc <- gsub("\"", "&quot;", gsub("&", "&amp;", doc, fixed = TRUE), fixed = TRUE)
  # the height is read in a frame of no height (the scroll height of the
  # document is then its own height) without scroll bars (which would narrow
  # the document)
  fit <- paste0(
    "var f = this, w = f.contentWindow, e = f.contentDocument.documentElement; ",
    "var fit = function() { ",
    "e.style.overflow = 'hidden'; f.style.height = '0px'; ",
    "var h = e.scrollHeight; ",
    "e.style.overflow = ''; f.style.height = h + 'px'; ",
    "f.style.height = (h + w.innerHeight - e.clientHeight) + 'px'; }; ",
    "fit(); ",
    "if (w.ResizeObserver) new w.ResizeObserver(fit).observe(f.contentDocument.body);"
  )
  sprintf(
    paste0(
      "<iframe srcdoc=\"%s\" onload=\"%s\" ",
      "style=\"box-sizing: content-box; width: calc(100%% - 2px); height: %dpx; border: 1px solid #c1c1c1;\"></iframe>"
    ),
    esc,
    fit,
    as.integer(height)
  )
}

# knitr: the HTML document in an isolated frame (its style sheet does not mix
# with the page) for "all" (the default) and "html", the listing above it for
# "both"; the listing alone for "listing", for output without an HTML view and
# for a result without printed output (its one line). A document shows the
# log with sas_log() where it wants it.
#' @exportS3Method knitr::knit_print
knit_print.sasonr_proc_result <- function(x, ...) {
  mode <- print_mode()
  if (!length(x$tables) || identical(mode, "listing") || !proc_result_html_ok(x)) {
    cat(format(x), sep = "\n")
    return(invisible(x))
  }
  frame <- html_frame(sas_ods_html(x), height = min(900L, 80L + 22L * length(x$listing)))
  if (identical(mode, "both")) {
    frame <- c(paste0("<pre>", html_escape(paste(format(x), collapse = "\n")), "</pre>"), frame)
  }
  knitr::asis_output(paste(frame, collapse = "\n"))
}


# The settings value object is an S7 class in sasonr.functions (spec 29 A7);
# core re-exports its constructor and reads the default helpers through
# `@import sasonr.functions`.

#' Settings of a procedure
#'
#' `sas_settings()` builds the settings value object (an S7 class of
#' `sasonr.functions`) that a procedure form reads through its `.settings`
#' argument: LINESIZE, PAGESIZE, CENTER, the user format catalog, the pending
#' ODS OUTPUT requests, ODS TRACE and the TITLE lines. Read its fields with
#' `@` (`s@linesize`). A settings value never changes once made: the format
#' catalog it holds is a copy. To take the settings snapshot of a session, use
#' `session_settings(s)`.
#'
#' @param linesize LINESIZE: one whole number from 64 to 256 (default 132).
#' @param pagesize PAGESIZE: `Inf` (default) or one whole number of at least 15.
#' @param center CENTER (`TRUE`) or NOCENTER (`FALSE`).
#' @param formdlim FORMDLIM: `""` (default) or one character.
#' @param formats The user format catalog: a catalog from [sas_proc_format()]
#'   or a named list of format definitions keyed `"value:name"`,
#'   `"value:$name"` or `"invalue:name"`.
#' @param ods_output The pending ODS OUTPUT requests (a list).
#' @param ods_trace ODS TRACE ON (`TRUE`) or OFF (`FALSE`, the default).
#' @param titles The TITLE lines (a character vector).
#' @param footnotes The FOOTNOTE lines (a character vector).
#' @return A `sas_settings` S7 value of `sasonr.functions`.
#' @examples
#' s <- sas_settings(linesize = 100)
#' s@linesize
#' @name sas_settings
#' @importFrom sasonr.functions sas_settings
#' @export sas_settings
NULL
