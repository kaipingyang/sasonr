# The R interface of PROC steps (spec 11: one path).  A PROC step is an IR
# (the list the parser produces).  The verb converts its R arguments into that
# IR and the engine runs it.  `sas_run()` builds the call of a parsed step from
# its IR and converts the call's arguments back (proc_ir_via_call()), so the
# printed call is what runs; it fails loud when the round trip does not give
# the same IR.  PROC SORT and PROC PRINT so far.

#' The SAS source of a step
#'
#' Provenance of a step verb in a script: the program lines it came from and
#' its text, written as the source echo of the log. A verb called without it
#' runs the same computation; the log then echoes a SAS form of the call.
#' @param lines Integer program line numbers of the step.
#' @param text The SAS text of the step (after macro resolution).
#' @param col The column of the first character of `text` in its program
#'   line (a step that starts after other text on that line): the columns of
#'   the NOTE places on that line count from there.
#' @param places The program columns of the text on lines with macro
#'   references, for the NOTE places there: groups of four whole numbers
#'   (line, first and last column in `text`, the number added to give the
#'   program column); `(line, 0, 0, n)` says that the line and the `n`
#'   lines after it have no column that is program text. A NOTE place on such a line outside these runs stops
#'   with an "unsupported" error.
#' @param end `TRUE` when the program ends with this text: a PROC SQL step
#'   without QUIT ends here (its NOTE on the pages it printed).
#' @param macro `TRUE` when `text` is the program text with macro code that
#'   the macro processor resolves when the step runs: references to macro
#'   variables whose values are known only then (set by `SELECT ... INTO :`
#'   in an earlier step), or calls of macros the program defines. The step's
#'   attributes and log come from the resolved text.
#' @return A `sas_src` object.
#' @examples
#' sas_src(8:10, "proc sort data=adsl out=bysubj;\n  by descending age;\nrun;")
#' sas_src(4L, "data a; a = .; x = 1 + a; run;", col = 21L)
#' @export
sas_src <- function(lines, text, col = 1L, places = NULL, end = FALSE, macro = FALSE) {
  lines <- vctrs::vec_cast(lines, integer())
  if (!length(lines) || anyNA(lines)) {
    rlang::abort("`lines` must be line numbers.", class = "sasonr_error")
  }
  if (!rlang::is_string(text)) {
    rlang::abort("`text` must be a single string.", class = "sasonr_error")
  }
  col <- vctrs::vec_cast(col, integer())
  if (length(col) != 1L || is.na(col) || col < 1L) {
    rlang::abort("`col` must be one column number.", class = "sasonr_error")
  }
  if (!is.null(places)) {
    places <- vctrs::vec_cast(places, integer())
    if (!length(places) || length(places) %% 4L != 0L || anyNA(places)) {
      rlang::abort("`places` must be groups of four whole numbers.", class = "sasonr_error")
    }
  }
  if (!rlang::is_bool(end)) {
    rlang::abort("`end` must be TRUE or FALSE.", class = "sasonr_error")
  }
  if (!rlang::is_bool(macro)) {
    rlang::abort("`macro` must be TRUE or FALSE.", class = "sasonr_error")
  }
  x <- list(lines = lines, text = text, col = col, places = places, end = end)
  if (macro) {
    x$macro <- TRUE
  }
  structure(x, class = "sas_src")
}

# The call that builds sas_src object `x` (the scripts): `col` and `places`
# only when they say something.
sas_src_lang <- function(x) {
  extra <- list()
  if (!identical(x$col %||% 1L, 1L)) {
    extra$col <- x$col
  }
  if (length(x$places)) {
    extra$places <- x$places
  }
  if (isTRUE(x$end)) {
    extra$end <- TRUE
  }
  if (isTRUE(x$macro)) {
    extra$macro <- TRUE
  }
  rlang::call2("sas_src", x$lines, !!!extra, x$text)
}

#' @export
print.sas_src <- function(x, ...) {
  cat("<sas_src> lines ", min(x$lines), "-", max(x$lines), "\n", x$text, "\n", sep = "")
  invisible(x)
}

# A data set reference given as a string ("adsl", "lib.adsl",
# "adsl(keep=a b where=(x > 1))"), parsed as the PROC statement parses DATA=
# and OUT= (`context`: "input" or "output").
proc_ds_arg <- function(x, context, arg) {
  if (is.null(x)) {
    return(NULL)
  }
  if (!rlang::is_string(x) || !nzchar(trimws(x))) {
    rlang::abort(paste0("`", arg, "` must be a data set name (a string)."), class = "sasonr_error")
  }
  p <- new_parser(sas_lex(x))
  ref <- parse_ds_ref(p, context)
  if (!at_eof(p)) {
    abort_syntax(paste0("unexpected ", tok_desc(p), " after the data set name in `", arg, "`"))
  }
  if (length(ref$options)) {
    ref$text <- tok_render(p, 1L, p$n)
  }
  ref
}

# The string of a data set reference (proc_ds_arg() reads it back).
proc_ds_text <- function(ref) {
  if (!is.null(ref[["text"]])) {
    return(ref[["text"]])
  }
  # options whose text was not kept: no string (the step keeps its SAS text)
  if (length(ref$options)) {
    return(NULL)
  }
  ref$name
}


# The procedures whose steps run as their R call, with the switches of the
# PROC statement (TRUE in the IR), its valued options (strings in the IR) and
# the statements the call takes as arguments (parse_proc_stmt()).  The
# parser accepts more options than these (SORTSIZE=), but keeps nothing of
# them.
proc_api_spec <- list(
  sort = list(
    flags = c(
      "nodupkey",
      "noduprecs",
      "equals",
      "noequals",
      "force",
      "tagsort",
      "threads",
      "nothreads",
      "overwrite"
    ),
    values = character(),
    stmts = c("by", "where")
  )
)
# Procedures whose PROC statement has its own option parser (spec 11 4b): the
# options of a call are written back as the option list and read by it.
# `stat`: the option words that are statistic keywords (one `stats` argument).
# `ds`: the data set arguments; `ds_in` those the procedure reads (the first
# one is its main input, the first unnamed argument of its procedure form),
# the others name the data sets it writes (WORK members in both forms).
# A procedure with its procedure form (spec 12: `sas_proc_<name>()` on a data
# frame, `sas_proc_step()` in a session; `form` in its PROC registry entry,
# proc_registry.R) takes its PROC statement options as one `options` argument
# built by `options_fn` (the option table `proc_option_types[[options_of]]`,
# proc_form.R).
proc_means_api <- list(
  kind = "options",
  ds = "data",
  ds_in = "data",
  options = "parse_means_options",
  stmt = "parse_means_stmt",
  stat = function(x) !is.na(means_canon_stat(x)),
  options_fn = "sas_means_options",
  options_of = "means",
  stmts = c(
    "var",
    "id",
    "class",
    "by",
    "where",
    "freq",
    "weight",
    "types",
    "ways",
    "output",
    "format",
    "label",
    "attrib"
  )
)
proc_api_spec$means <- proc_means_api
proc_api_spec$summary <- utils::modifyList(proc_means_api, list(options_fn = "sas_summary_options"))
proc_api_spec$tabulate <- list(
  kind = "options",
  ds = c("data", "out", "classdata"),
  ds_in = c("data", "classdata"),
  options = "parse_tabulate_options",
  stmt = "parse_tabulate_stmt",
  stat = NULL,
  state = "tab_uns",
  state_field = "unsupported",
  options_fn = "sas_tabulate_options",
  options_of = "tabulate",
  stmts = c("class", "var", "table", "tables", "keylabel", "where", "by", "format", "label")
)
proc_api_spec$freq <- list(
  kind = "options",
  ds = "data",
  ds_in = "data",
  options = "parse_freq_options",
  stmt = "parse_freq_stmt",
  stat = NULL,
  options_fn = "sas_freq_options",
  options_of = "freq",
  stmts = c("tables", "by", "where", "weight", "exact", "output", "format", "label", "attrib")
)
proc_api_spec$univariate <- list(
  kind = "options",
  ds = "data",
  ds_in = "data",
  options = "parse_univariate_options",
  stmt = "parse_univariate_stmt",
  stat = NULL,
  stmts = c("var", "output", "where", "format", "label", "attrib", "by", "class", "weight"),
  options_fn = "sas_univariate_options",
  options_of = "univariate"
)
# PROC APPEND and PROC DELETE parse into a PROC DATASETS step (`origin`
# names them); `build` makes that step from their options.  `ds_list`: an
# option that takes several data sets (`data = c("a", "b")`).
proc_api_spec$append <- list(
  kind = "options",
  ds = c("base", "data", "out", "new"),
  options = "parse_append_options",
  build = "append_ir",
  stat = NULL,
  stmts = character()
)
proc_api_spec$delete <- list(
  kind = "options",
  ds = character(),
  ds_list = "data",
  options = "parse_delete_options",
  build = "delete_ir",
  stat = NULL,
  stmts = character()
)
# PROC DATASETS: statements in the order of the step (`run` ends MODIFY).  A
# RUN group of a program is one call: sas_run() runs each group when its RUN
# is read (code_sink()); a later group's source has no PROC statement and
# runs with the options of the call (proc_verb_run()).
proc_api_spec$datasets <- list(
  kind = "options",
  ds = character(),
  options = "parse_datasets_options",
  stmt = "parse_datasets_stmt",
  stat = NULL,
  stmts = c(
    "run",
    "delete",
    "change",
    "modify",
    "format",
    "informat",
    "label",
    "rename",
    "attrib",
    "contents",
    "append"
  )
)
# PROC FORMAT: its VALUE, INVALUE and PICTURE statements are the `defs` of
# the step (`nodes`), given as their text.
proc_api_spec$format <- list(
  kind = "options",
  ds = character(),
  options = "parse_format_options",
  options_fn = "sas_format_options",
  options_of = "format",
  stmt = "parse_proc_format_stmt",
  build = "format_ir",
  nodes = "defs",
  stat = NULL,
  stmts = c("value", "invalue", "picture")
)
proc_api_spec$contents <- list(
  kind = "options",
  ds = c("data", "out"),
  ds_in = "data",
  options = "parse_contents_options",
  stmt = "parse_contents_stmt",
  stat = NULL,
  options_fn = "sas_contents_options",
  options_of = "contents",
  stmts = character()
)
proc_api_spec$print <- list(
  kind = "options",
  ds = "data",
  ds_in = "data",
  options = "parse_print_options",
  stmt = "parse_print_stmt",
  stat = NULL,
  options_fn = "sas_print_options",
  options_of = "print",
  stmts = c("var", "id", "by", "sum", "sumby", "where", "format")
)
proc_api_spec$transpose <- list(
  kind = "options",
  ds = c("data", "out"),
  ds_in = "data",
  options = "parse_transpose_options",
  stmt = "parse_transpose_stmt",
  stat = NULL,
  options_fn = "sas_transpose_options",
  options_of = "transpose",
  stmts = c("var", "id", "idlabel", "copy", "by", "where", "format", "label", "attrib")
)
proc_api_spec$rank <- list(
  kind = "options",
  ds = c("data", "out"),
  ds_in = "data",
  options = "parse_rank_options",
  stmt = "parse_rank_stmt",
  stat = NULL,
  options_fn = "sas_rank_options",
  options_of = "rank",
  stmts = c("var", "ranks", "by", "where", "label")
)

# PROC COMPARE: BASE= and COMPARE= are the two data set references; OUT= and
# OUTSTATS= name output data sets.  OUTNOEQUAL, OUTBASE, OUTCOMP,
# OUTDIF, OUTALL and OUTPERCENT are switches.
proc_api_spec$compare <- list(
  kind = "options",
  ds = c("base", "compare", "out", "outstats"),
  ds_in = c("base", "compare"),
  options = "parse_compare_options",
  stmt = "parse_compare_stmt",
  options_fn = "sas_compare_options",
  options_of = "compare",
  stmts = c("var", "with", "id", "by")
)
proc_api_spec$report <- list(
  kind = "options",
  ds = "data",
  ds_in = "data",
  options = "parse_report_options",
  stmt = "parse_report_stmt",
  options_fn = "sas_report_options",
  options_of = "report",
  stmts = c("column", "define", "breaks", "rbreaks", "compute", "where", "format", "label")
)

# The SAS text of a statement argument: names (`c(a, desc(b))`, `a`), or
# strings with the statement's SAS text (`c("a", "descending b")`,
# `"x > 1"`).  NULL when the expression is neither.
proc_stmt_arg_text <- function(e, kw = NULL) {
  one <- function(x) {
    if (is.symbol(x)) {
      return(as.character(x))
    }
    if (is.call(x) && identical(x[[1]], as.name("desc")) && length(x) == 2L && is.symbol(x[[2]])) {
      return(paste("descending", as.character(x[[2]])))
    }
    if (is.character(x) && length(x)) {
      return(paste(x, collapse = " "))
    }
    NULL
  }
  # a statement built by a constructor (sas_means_output()): its text
  if (proc_helper_call(e)) {
    e <- eval(e, asNamespace("sasonr"))
  }
  if (inherits(e, "sas_stmt_text")) {
    return(unclass(e))
  }
  # a named vector of strings (FORMAT: `c(x = "8.2")`): `name value` pairs
  if (
    is.call(e) && identical(e[[1]], as.name("c")) && !is.null(names(e)) && all(nzchar(names(e)[-1]))
  ) {
    vals <- as.list(e)[-1]
    if (!all(vapply(vals, rlang::is_string, NA))) {
      return(NULL)
    }
    if (identical(kw, "label")) {
      return(paste0(
        names(vals),
        "='",
        gsub("'", "''", unlist(vals), fixed = TRUE),
        "'",
        collapse = " "
      ))
    }
    return(paste(names(vals), unlist(vals), collapse = " "))
  }
  parts <- if (is.call(e) && identical(e[[1]], as.name("c"))) {
    lapply(as.list(e)[-1], one)
  } else {
    list(one(e))
  }
  if (!length(parts) || any(vapply(parts, is.null, NA))) {
    return(NULL)
  }
  paste(unlist(parts), collapse = " ")
}

# A statement node from a statement argument (`kw` its keyword), parsed by
# the statement parser of procedure `name`.
proc_stmt_of_arg <- function(name, kw, e, state = NULL) {
  if (identical(kw, "run")) {
    if (!isTRUE(e)) {
      rlang::abort("`run` takes TRUE (the end of a RUN group).", class = "sasonr_error")
    }
    return(list(stmt = "run", line = 1L))
  }
  if (identical(name, "report") && identical(kw, "breaks")) {
    kw <- "break"
  }
  if (identical(name, "report") && identical(kw, "rbreaks")) {
    kw <- "rbreak"
  }
  text <- proc_stmt_arg_text(e, kw)
  if (is.null(text) || !nzchar(trimws(text))) {
    rlang::abort(
      paste0(
        "`",
        kw,
        "` takes variable names, desc(name) or the statement as text (strings), not `",
        rlang::expr_deparse(e),
        "`."
      ),
      class = "sasonr_error"
    )
  }
  p <- new_parser(sas_lex(paste0(kw, " ", text, ";")))
  sp <- proc_api_spec[[name]]
  # parser state shared by the parts of one step (PROC TABULATE notes)
  if (!is.null(state)) {
    p[[sp$state]] <- state
  }
  s <- if (identical(sp$kind, "options")) {
    match.fun(sp$stmt)(p, kw, 1L)
  } else {
    parse_proc_stmt(p, name)
  }
  if (!at_eof(p)) {
    abort_syntax(paste0("unexpected ", tok_desc(p), " after the `", kw, "` statement"))
  }
  s
}

# The argument of a statement node: names when the statement is plain
# variable names (BY with desc()), else its SAS text; NULL when the text was
# not kept (a token form tok_render() does not write).
proc_stmt_value <- function(s, proc = NULL) {
  # a RUN that ends a RUN group (PROC DATASETS)
  if (identical(s$stmt, "run")) {
    return(TRUE)
  }
  if (identical(s$stmt, "output")) {
    return(proc_output_call(s, proc) %||% s[["text"]])
  }
  if (identical(s$stmt, "format")) {
    return(proc_format_value(s) %||% s[["text"]])
  }
  if (identical(proc, "report")) {
    v <- proc_report_stmt_value(s)
    if (!is.null(v)) {
      return(v)
    }
  }
  if (identical(s$stmt, "by")) {
    items <- Map(
      function(v, d) if (d) rlang::call2("desc", rlang::sym(v)) else rlang::sym(v),
      s$vars,
      s$descending
    )
    return(if (length(items) == 1L) items[[1]] else rlang::call2("c", !!!unname(items)))
  }
  plain <- (s$stmt %in%
    c("var", "id", "sum", "sumby", "copy", "idlabel", "delete", "ranks") ||
    (identical(s$stmt, "class") && !length(s$opts))) &&
    length(s$items) &&
    all(vapply(s$items, function(it) identical(it$kind, "name") && is.null(it$to), NA))
  if (plain) {
    items <- lapply(s$items, function(it) rlang::sym(it$text %||% it$name))
    return(if (length(items) == 1L) items[[1]] else rlang::call2("c", !!!unname(items)))
  }
  text <- s[["text"]]
  if (is.null(text)) {
    return(NULL)
  }
  # SAS syntax without an R form, marked: an expression, a variable list
  if (identical(s$stmt, "where")) {
    return(rlang::call2("sas_expr", text))
  }
  # TABLES and TABLE: FREQ has sas_freq_tables(), TABULATE sas_tabulate_table()
  if (s$stmt %in% c("table", "tables")) {
    if (identical(proc, "freq")) {
      return(rlang::call2("sas_freq_tables", text))
    }
    if (!identical(s$stmt, "table")) {
      return(text)
    }
    return(rlang::call2("sas_tabulate_table", text))
  }
  # FREQ EXACT: the tests as names, which sas_freq_exact() reads
  if (identical(s$stmt, "exact") && identical(proc, "freq") && length(s$kws)) {
    return(rlang::call2("sas_freq_exact", !!!lapply(s$kws, rlang::sym)))
  }
  if (
    s$stmt %in%
      c("var", "id", "sum", "sumby", "copy", "idlabel", "delete", "ranks") ||
      (identical(s$stmt, "class") && !length(s$opts))
  ) {
    return(rlang::call2("sas_vars", text))
  }
  if (identical(s$stmt, "label") && length(s$labels) && !is.null(s$texts)) {
    return(rlang::call2("c", !!!stats::setNames(as.list(unname(s$labels)), unname(s$texts))))
  }
  text
}

# A structured R call for the PROC REPORT statements that have builders; NULL
# keeps the statement as its SAS text.
proc_report_stmt_value <- function(s) {
  switch(
    s$stmt,
    column = {
      if (!identical(s$alias, s$vars)) {
        return(NULL)
      }
      rlang::call2("sas_report_column", !!!lapply(s$vars, rlang::sym))
    },
    define = {
      if (!is.null(s$format)) {
        return(NULL)
      }
      args <- list(rlang::sym(s$item))
      if (!is.null(s$usage)) {
        args$usage <- s$usage
      }
      if (!is.null(s$stat)) {
        args$stat <- s$stat
      }
      if (!is.null(s$heading)) {
        args$heading <- s$heading
      }
      if (!is.null(s$width)) {
        args$width <- s$width
      }
      if (!is.null(s$spacing)) {
        args$spacing <- s$spacing
      }
      if (!is.null(s$order)) {
        args$order <- s$order
      }
      if (isTRUE(s$noprint)) {
        args$noprint <- TRUE
      }
      if (isTRUE(s$flow)) {
        args$flow <- TRUE
      }
      if (identical(s$just, "c")) {
        args$center <- TRUE
      }
      if (identical(s$just, "l")) {
        args$left <- TRUE
      }
      if (identical(s$just, "r")) {
        args$right <- TRUE
      }
      if (isTRUE(s$descending)) {
        args$descending <- TRUE
      }
      if (isTRUE(s$missing)) {
        args$missing <- TRUE
      }
      rlang::call2("sas_report_define", !!!args)
    },
    `break` = {
      args <- list(s$where, rlang::sym(s$var))
      for (o in s$opts) {
        args[[o]] <- TRUE
      }
      rlang::call2("sas_report_break", !!!args)
    },
    rbreak = {
      args <- list(s$where)
      for (o in s$opts) {
        args[[o]] <- TRUE
      }
      rlang::call2("sas_report_rbreak", !!!args)
    },
    compute = {
      line_calls <- vector("list", length(s$lines))
      simple <- logical(length(s$lines))
      for (i in seq_along(s$lines)) {
        at <- NULL
        text <- NULL
        ok <- TRUE
        for (p in s$lines[[i]]$parts) {
          if (identical(p$kind, "at")) {
            at <- p$col
          } else if (identical(p$kind, "text") && is.null(text)) {
            text <- p$text
          } else {
            ok <- FALSE
            break
          }
        }
        if (ok && !is.null(text)) {
          args <- list(text = text)
          if (!is.null(at)) {
            args$at <- as.integer(at)
          }
          line_calls[[i]] <- rlang::call2("sas_report_line", !!!args)
          simple[[i]] <- TRUE
        }
      }
      lines <- if (all(simple)) {
        rlang::call2("list", !!!line_calls)
      } else {
        vapply(
          s$lines,
          function(ln) {
            parts <- vapply(
              ln$parts,
              function(p) {
                switch(
                  p$kind,
                  at = paste0("@", p$col),
                  text = paste0("'", gsub("'", "''", p$text, fixed = TRUE), "'"),
                  item = paste0(
                    p$item,
                    if (!is.null(p$stat)) paste0(".", p$stat) else "",
                    if (!is.null(p$fmt)) paste0(" ", p$fmt$text) else ""
                  ),
                  ""
                )
              },
              ""
            )
            paste0("line ", paste(parts, collapse = " "), ";")
          },
          ""
        )
      }
      rlang::call2(
        "sas_report_compute",
        s$where,
        target = if (!is.null(s$target)) rlang::sym(s$target) else NULL,
        lines = lines
      )
    },
    NULL
  )
}

# The IR of a step from the arguments of its verb: `opts` the PROC statement
# options (data, out, switches, valued options), `stmts` the statement
# arguments as expressions, in order (a statement given twice is two
# arguments).
proc_ir_of_args <- function(name, opts, stmts, line = 1L) {
  sp <- proc_api_spec[[name]]
  bad <- setdiff(names(stmts), sp$stmts)
  if (length(bad) || (length(stmts) && is.null(names(stmts)))) {
    rlang::abort(
      paste0("Unknown statement of `sas_proc_", name, "()`: ", paste(bad, collapse = ", "), "."),
      class = "sasonr_error"
    )
  }
  state <- if (!is.null(sp$state)) {
    st <- new.env(parent = emptyenv())
    st$list <- list()
    st
  }
  if (identical(name, "report") && length(stmts)) {
    # `define = list(sas_report_define(...), ...)` is several DEFINE statements
    stmts <- unlist(
      recursive = FALSE,
      lapply(seq_along(stmts), function(i) {
        kw <- names(stmts)[i]
        e <- stmts[[i]]
        if (identical(kw, "define") && is.call(e) && identical(e[[1]], as.name("list"))) {
          stats::setNames(as.list(e)[-1L], rep("define", length(e) - 1L))
        } else {
          stats::setNames(list(e), kw)
        }
      })
    )
  }
  nodes <- Map(function(kw, e) proc_stmt_of_arg(name, kw, e, state), names(stmts), stmts)
  # a statement the parser skips (PROC TABULATE: noted, failed loud later)
  nodes <- Filter(Negate(is.null), nodes)
  if (identical(sp$kind, "options")) {
    text <- proc_opts_text(name, opts)
    p <- new_parser(sas_lex(paste0(text, ";")))
    if (!is.null(state)) {
      p[[sp$state]] <- state
    }
    o <- match.fun(sp$options)(p, 1L, name)
    # (an option parser stops at the semicolon, or reads it too)
    if (!(at_eof(p) || (identical(tk_type(p), "semi") && p$pos == p$n))) {
      abort_syntax(paste0("unexpected ", tok_desc(p), " in the options of `sas_proc_", name, "()`"))
    }
    ir <- if (!is.null(sp$nodes)) {
      match.fun(sp$build)(o, vctrs::vec_cast(line, integer()), unname(nodes))
    } else if (!is.null(sp$build)) {
      match.fun(sp$build)(o, vctrs::vec_cast(line, integer()))
    } else {
      list(
        type = "proc",
        name = name,
        line = vctrs::vec_cast(line, integer()),
        options = o,
        stmts = unname(nodes),
        titles = list()
      )
    }
    ir$opt_text <- if (nzchar(text)) text
    if (!is.null(state)) {
      ir[[sp$state_field]] <- state$list
    }
    return(ir)
  }
  o <- list()
  if (!is.null(opts$data)) {
    o$data <- proc_ds_arg(opts$data, "input", "data")
  }
  if (!is.null(opts$out)) {
    o$out <- proc_ds_arg(opts$out, "output", "out")
  }
  for (nm in setdiff(names(opts), c("data", "out"))) {
    v <- opts[[nm]]
    if (nm %in% sp$flags) {
      if (!rlang::is_bool(v)) {
        rlang::abort(paste0("`", nm, "` must be TRUE or FALSE."), class = "sasonr_error")
      }
      if (v) o[[nm]] <- TRUE
    } else if (nm %in% sp$values) {
      if (!rlang::is_string(v)) {
        rlang::abort(paste0("`", nm, "` must be a string."), class = "sasonr_error")
      }
      o[[nm]] <- v
    } else {
      rlang::abort(
        paste0("Unknown argument of `sas_proc_", name, "()`: ", nm, "."),
        class = "sasonr_error"
      )
    }
  }
  bad <- setdiff(names(stmts), sp$stmts)
  if (length(bad) || (length(stmts) && is.null(names(stmts)))) {
    rlang::abort(
      paste0("Unknown statement of `sas_proc_", name, "()`: ", paste(bad, collapse = ", "), "."),
      class = "sasonr_error"
    )
  }
  nodes <- Map(function(kw, e) proc_stmt_of_arg(name, kw, e), names(stmts), stmts)
  list(
    type = "proc",
    name = name,
    options = o,
    stmts = unname(nodes),
    titles = list(),
    line = vctrs::vec_cast(line, integer())
  )
}

# The name of the verb of a step: PROC APPEND and PROC DELETE steps are PROC
# DATASETS steps with an `origin`.
proc_api_name <- function(step) if (!is.null(step[["origin"]])) step[["origin"]] else step$name

# The R call of a step (IR -> call); NULL when the step has a part the call
# cannot hold (a statement whose text was not kept).  `src` a sas_src or NULL.
proc_call_of_ir <- function(step, src = NULL) {
  name <- proc_api_name(step)
  sp <- proc_api_spec[[name]]
  o <- step$options
  args <- list(quote(s))
  if (identical(sp$kind, "options")) {
    oa <- proc_opts_args(name, step[["opt_text"]])
    if (is.null(oa)) {
      return(NULL)
    }
    # a procedure with its procedure form: `sas_proc_step(s, sas_proc_<name>(data
    # = , <other data sets>, options = <constructor>(...), stats = , <statements>))`;
    # PROC FORMAT (no data set, a format catalog) too
    form <- proc_has_form(name) || identical(name, "format")
    if (form) {
      ds <- sp$ds %||% character()
      opt <- oa[setdiff(names(oa), c(ds, "stats"))]
      if (!all(names(opt) %in% names(proc_option_types[[sp$options_of]]))) {
        return(NULL)
      }
      args <- c(
        oa[intersect(ds, names(oa))],
        if (length(opt)) list(options = rlang::call2(sp$options_fn, !!!opt)),
        oa[intersect("stats", names(oa))]
      )
    } else {
      args <- c(args, oa)
    }
    # (a built step has no statements of its own, or keeps them in `nodes`)
    nodes <- if (!is.null(sp$nodes)) {
      step[[sp$nodes]]
    } else if (is.null(sp$build)) {
      step$stmts
    }
    report_defines <- if (identical(name, "report")) {
      lapply(Filter(function(s) identical(s$stmt, "define"), nodes), function(s) {
        proc_stmt_value(s, step$name)
      })
    } else {
      list()
    }
    head_args <- args
    extra <- vector("list", length(nodes))
    n_extra <- 0L
    define_added <- FALSE
    for (s in nodes) {
      nm <- s$stmt
      if (identical(name, "report") && identical(nm, "break")) {
        nm <- "breaks"
      }
      if (identical(name, "report") && identical(nm, "rbreak")) {
        nm <- "rbreaks"
      }
      # a statement the call has no argument for: the step keeps its SAS text
      if (!isTRUE(nm %in% sp$stmts)) {
        return(NULL)
      }
      v <- proc_stmt_value(s, step$name)
      if (is.null(v)) {
        return(NULL)
      }
      # PROC FORMAT text with a macro reference left in it (an unresolved
      # one): the procedure form refuses it, so the step keeps its SAS form
      if (identical(name, "format") && is.character(v) && format_text_has_macro(v)) {
        return(NULL)
      }
      if (identical(name, "report") && identical(nm, "define")) {
        if (!define_added) {
          if (any(vapply(report_defines, is.null, TRUE))) {
            return(NULL)
          }
          n_extra <- n_extra + 1L
          extra[[n_extra]] <- list(define = rlang::call2("list", !!!report_defines))
          define_added <- TRUE
        }
      } else {
        n_extra <- n_extra + 1L
        extra[[n_extra]] <- stats::setNames(list(v), nm)
      }
    }
    args <- c(head_args, unlist(extra[seq_len(n_extra)], recursive = FALSE))
    if (form) {
      inner <- rlang::call2(paste0("sas_proc_", name), !!!args)
      return(
        if (is.null(src)) {
          rlang::call2("sas_proc_step", quote(s), inner)
        } else {
          rlang::call2(
            "sas_proc_step",
            quote(s),
            inner,
            .sas_src = sas_src_lang(src)
          )
        }
      )
    }
    if (!is.null(src)) {
      args$.sas_src <- sas_src_lang(src)
    }
    return(rlang::call2(paste0("sas_proc_", name), !!!args))
  }
  for (nm in c("data", "out")) {
    if (is.null(o[[nm]])) {
      next
    }
    args[[nm]] <- proc_ds_value(o[[nm]])
    if (is.null(args[[nm]])) return(NULL)
  }
  for (nm in sp$flags) {
    if (isTRUE(o[[nm]])) args[[nm]] <- TRUE
  }
  for (nm in sp$values) {
    if (!is.null(o[[nm]])) args[[nm]] <- o[[nm]]
  }
  for (s in step$stmts) {
    v <- proc_stmt_value(s, step$name)
    if (is.null(v)) {
      return(NULL)
    }
    args <- c(args, stats::setNames(list(v), s$stmt))
  }
  # PROC SORT: `sas_proc_step(s, sas_proc_sort(data = , out = , ...))`
  if (identical(name, "sort")) {
    inner <- rlang::call2("sas_proc_sort", !!!args[-1])
    if (is.null(src)) {
      return(rlang::call2("sas_proc_step", quote(s), inner))
    }
    return(rlang::call2("sas_proc_step", quote(s), inner, .sas_src = sas_src_lang(src)))
  }
  if (!is.null(src)) {
    args$.sas_src <- sas_src_lang(src)
  }
  rlang::call2(paste0("sas_proc_", step$name), !!!args)
}

# The IR of a call of a PROC verb, as the verb builds it; for a procedure
# with a procedure form, of the call of sas_proc_step() (its inner call).
proc_ir_of_call <- function(call, line) {
  if (identical(call[[1]], as.name("sas_proc_step"))) {
    inner <- rlang::call_args(call)[[2]]
    name <- sub("^sas_proc_", "", as.character(inner[[1]]))
    if (identical(name, "format")) {
      return(format_form_ir_of_call(inner, line))
    }
    if (identical(name, "sort")) {
      return(proc_ir_of_verb_args("sort", sort_form_args(inner), line))
    }
    a <- proc_form_split(name, rlang::call_args(inner))
    ev <- function(e) if (proc_helper_call(e)) eval(e, asNamespace("sasonr")) else e
    return(proc_form_ir(
      name,
      lapply(a$ds, ev),
      ev(a$options),
      a$stats,
      a$stmts,
      line,
      check_text = FALSE
    ))
  }
  name <- sub("^sas_proc_", "", as.character(call[[1]]))
  args <- rlang::call_args(call)[-1]
  args$.sas_src <- NULL
  proc_ir_of_verb_args(name, args, line)
}

# sas_proc_step(s, sas_proc_sort(...)): the arguments of the inner call, the
# first unnamed one `data`.
sort_form_args <- function(expr) {
  args <- rlang::call_args(expr)
  nms <- names(args) %||% rep("", length(args))
  pos <- which(!nzchar(nms))
  if (length(pos) > 1L || (length(pos) == 1L && (pos != 1L || "data" %in% nms))) {
    rlang::abort(
      "Every argument of `sas_proc_sort()` but the first (`data`) must be named.",
      class = "sasonr_error"
    )
  }
  nms[pos] <- "data"
  for (nm in c("data", "out")) {
    if (sum(nms == nm) > 1L) {
      rlang::abort(paste0("`", nm, "` is given twice."), class = "sasonr_error")
    }
  }
  names(args) <- nms
  args
}

# The IR of the arguments of a PROC verb (or of sas_proc_sort() in
# sas_proc_step()): options and data sets, then the statements.
proc_ir_of_verb_args <- function(name, args, line) {
  sp <- proc_api_spec[[name]]
  is_stmt <- names(args) %in% sp$stmts
  # sas_dataset() and the other helpers build values
  args[!is_stmt] <- lapply(args[!is_stmt], function(a) {
    if (proc_helper_call(a)) eval(a, asNamespace("sasonr")) else a
  })
  proc_ir_of_args(name, args[!is_stmt], args[is_stmt], line)
}
# An IR without what a round trip does not keep (source positions, spans, the
# source text of a data set reference).
proc_ir_core <- function(x) {
  if (!is.list(x)) {
    return(x)
  }
  x$line <- NULL
  x$end_line <- NULL
  x$col <- NULL
  x$span <- NULL
  x$text <- NULL
  x$opt_text <- NULL
  if (identical(x$name, "report") && is.list(x$stmts)) {
    x$stmts <- lapply(x$stmts, function(s) {
      if (!is.null(s$opts)) {
        s$opts <- sort(s$opts)
      }
      s
    })
  }
  x[] <- lapply(x, proc_ir_core)
  # the order of named elements (options) carries no meaning
  if (!is.null(names(x)) && all(nzchar(names(x)))) {
    x <- x[order(names(x))]
  }
  x
}

# A parsed step as it runs (spec 11): the IR of its R call (the call
# sas_script() prints) must be the step; a call whose IR differs from it
# fails loud.  The step then runs with the line numbers of the program (the
# call has the line of the PROC statement only).  TITLE statements inside the
# step are not part of the call; a step with one, or with a statement whose
# text was not kept, runs as parsed (and sas_script() keeps its SAS text).
proc_ir_via_call <- function(step) {
  # a step with features outside the implemented scope fails loud at translation
  if (length(step[["unsupported"]])) {
    return(step)
  }
  if (length(step$titles)) {
    return(step)
  }
  if (identical(proc_api_name(step), "copy")) {
    call <- copy_call_of_ir(step)
    if (is.null(call)) {
      return(step)
    }
    inner <- call[[3L]]
    plan <- rlang::eval_tidy(inner, env = asNamespace("sasonr"))
    same <- identical(plan$inlib, step$inlib) &&
      identical(plan$outlib, step$outlib) &&
      identical(plan$select, step$select) &&
      identical(plan$exclude, step$exclude) &&
      identical(
        isTRUE(identical(plan$options$memtype, "data")),
        isTRUE(step$memtype_data)
      )
    if (!same) {
      abort_unsupported(
        "a PROC COPY step whose R call gives a different step",
        step$line
      )
    }
    return(step)
  }
  call <- proc_call_of_ir(step)
  if (is.null(call)) {
    return(step)
  }
  ir <- proc_ir_of_call(call, step$line)
  if (!identical(proc_ir_core(ir), proc_ir_core(step))) {
    abort_unsupported(
      paste0("a PROC ", toupper(proc_api_name(step)), " step whose R call gives a different step"),
      step$line
    )
  }
  step
}

# The SAS text of a step IR (the source echo of a verb called without
# `.sas_src`).
proc_step_text <- function(step) {
  name <- proc_api_name(step)
  sp <- proc_api_spec[[name]]
  o <- step$options
  if (!is.null(sp$build)) {
    body <- vapply(
      if (!is.null(sp$nodes)) step[[sp$nodes]] else list(),
      function(s) paste0("  ", s$stmt, " ", s[["text"]], ";"),
      ""
    )
    return(paste(
      c(
        paste0(paste(c(paste("proc", name), step[["opt_text"]]), collapse = " "), ";"),
        body,
        "run;"
      ),
      collapse = "\n"
    ))
  }
  head <- if (identical(sp$kind, "options")) {
    paste(c(paste("proc", step$name), step[["opt_text"]]), collapse = " ")
  } else {
    paste(
      c(
        paste("proc", step$name),
        if (!is.null(o$data)) paste0("data=", proc_ds_text(o$data)),
        if (!is.null(o$out)) paste0("out=", proc_ds_text(o$out)),
        intersect(sp$flags, names(o)),
        vapply(
          intersect(sp$values, names(o)),
          function(nm) paste0(nm, "='", gsub("'", "''", o[[nm]]), "'"),
          ""
        )
      ),
      collapse = " "
    )
  }
  body <- vapply(
    step$stmts,
    function(s) {
      v <- proc_stmt_value(s, step$name)
      paste0("  ", s$stmt, " ", if (is.character(v)) v else proc_stmt_arg_text(v, s$stmt), ";")
    },
    ""
  )
  paste(
    c(paste0(head, ";"), body, if (identical(name, "datasets")) "run;\nquit;" else "run;"),
    collapse = "\n"
  )
}


# The span of the only step of a text from program line `line` (step_span():
# the step runs to the end of the text).
proc_text_span <- function(line) {
  c(line = as.integer(line), col = 1L, end_line = NA_integer_, end_col = NA_integer_)
}

# The arguments of an option list (`opt_text`, the parser's text of the
# options of the PROC statement; spec 11 4b): `word` -> `word = TRUE`,
# `word=value` -> `word = value` (a number, or a string), a data set option ->
# its reference as a string, statistic keywords -> one `stats` argument of
# names in their order.  NULL when an item has another form.
proc_opts_args <- function(name, opt_text) {
  if (is.null(opt_text)) {
    return(list())
  }
  sp <- proc_api_spec[[name]]
  p <- new_parser(sas_lex(opt_text))
  args <- list()
  stats <- character()
  while (!at_eof(p)) {
    if (tk_type(p) != "name") {
      return(NULL)
    }
    w <- tk_low(p)
    if (!is_op(p, "=", 1L)) {
      if (!is.null(sp$stat) && sp$stat(w)) {
        stats <- c(stats, w)
      } else if (!is.null(args[[w]])) {
        return(NULL)
      } else {
        args[[w]] <- TRUE
      }
      advance(p)
      next
    }
    if (!is.null(args[[w]])) {
      return(NULL)
    }
    advance(p, 2L)
    # a format (TABULATE FORMAT=): its text, a string
    if (w %in% proc_format_opts(sp)) {
      if (!is_format_ahead(p)) {
        return(NULL)
      }
      start <- p$pos
      parse_format(p)
      t <- tok_render(p, start, p$pos - 1L)
      if (is.null(t)) {
        return(NULL)
      }
      args[[w]] <- t
      next
    }
    if (w %in% sp$ds_list) {
      v <- character()
      while (tk_type(p) == "name" && !is_op(p, "=", 1L)) {
        start <- p$pos
        parse_ds_ref(p, "input")
        t <- tok_render(p, start, p$pos - 1L)
        if (is.null(t) || grepl("(", t, fixed = TRUE)) {
          return(NULL)
        }
        v <- c(v, t)
      }
      if (!length(v)) {
        return(NULL)
      }
      args[[w]] <- v
      next
    }
    if (w %in% sp$ds) {
      start <- p$pos
      parse_ds_ref(p, "input")
      t <- tok_render(p, start, p$pos - 1L)
      if (is.null(t)) {
        return(NULL)
      }
      args[[w]] <- proc_ds_call(t) %||% t
      next
    }
    t <- tk_type(p)
    if (t == "num") {
      args[[w]] <- as.numeric(tk_val(p))
      if (is.na(args[[w]]) || !identical(proc_num_text(args[[w]]), tk_val(p))) return(NULL)
    } else if (t %in% c("name", "str")) {
      args[[w]] <- tk_val(p)
    } else {
      return(NULL)
    }
    advance(p)
  }
  if (length(stats)) {
    syms <- lapply(stats, rlang::sym)
    args <- c(
      args[intersect(names(args), sp$ds)],
      list(stats = if (length(syms) == 1L) syms[[1]] else rlang::call2("c", !!!syms)),
      args[setdiff(names(args), sp$ds)]
    )
  }
  args
}

# The options of a procedure form whose value is a format (`"format"` in
# proc_option_types: TABULATE FORMAT=), written as the format's text.
proc_format_opts <- function(sp) {
  types <- if (!is.null(sp$options_of)) proc_option_types[[sp$options_of]]
  names(types)[types == "format"]
}

# The options of a procedure form whose value is a quoted string (`"text"`
# in proc_option_types: PROC PRINT OBS=, SPLIT=).
proc_text_opts <- function(sp) {
  types <- if (!is.null(sp$options_of)) proc_option_types[[sp$options_of]]
  names(types)[types == "text"]
}

# A number as the option list writes it back (the text it was read from).
proc_num_text <- function(x) format(x, digits = 15L, scientific = FALSE, trim = TRUE)

# The option list of a call (`opts`: evaluated arguments; `stats` an
# expression of names or strings).
proc_opts_text <- function(name, opts) {
  sp <- proc_api_spec[[name]]
  out <- character()
  for (nm in names(opts)) {
    v <- opts[[nm]]
    if (nm %in% sp$ds_list && is.character(v) && length(v) && !anyNA(v)) {
      out <- c(out, paste0(nm, "=", paste(v, collapse = " ")))
    } else if (identical(nm, "stats")) {
      t <- proc_stmt_arg_text(v)
      if (is.null(t)) {
        rlang::abort(
          "`stats` takes statistic names (`c(n, mean)`) or strings.",
          class = "sasonr_error"
        )
      }
      out <- c(out, t)
    } else if (isTRUE(v)) {
      out <- c(out, nm)
    } else if (isFALSE(v) || is.null(v)) {
      next
    } else if (is.numeric(v) && length(v) == 1L && !is.na(v)) {
      out <- c(out, paste0(nm, "=", proc_num_text(v)))
    } else if (rlang::is_string(v) && nm %in% proc_format_opts(sp)) {
      out <- c(out, paste0(nm, "=", v))
    } else if (rlang::is_string(v) && nm %in% proc_text_opts(sp)) {
      # a quoted string (PROC PRINT OBS=, SPLIT=)
      out <- c(out, paste0(nm, "='", gsub("'", "''", v, fixed = TRUE), "'"))
    } else if (rlang::is_string(v)) {
      # a name as it is, any other text quoted
      q <- if (nm %in% sp$ds || grepl("^[A-Za-z_][A-Za-z0-9_]*$", v)) {
        v
      } else {
        paste0("'", gsub("'", "''", v, fixed = TRUE), "'")
      }
      out <- c(out, paste0(nm, "=", q))
    } else {
      rlang::abort(paste0("`", nm, "` must be TRUE, a number or a string."), class = "sasonr_error")
    }
  }
  paste(out, collapse = " ")
}

#' The OUTPUT statement of PROC MEANS and SUMMARY as an R argument
#'
#' Builds the `output` argument of [sas_proc_means()] and
#' [sas_proc_summary()]: the output data set and, for each statistic, the
#' names of its variables. `sas_summary_output()` is the same function.
#' @param out The output data set (a name, with data set options in SAS form
#'   if any, as `data` of the verbs).
#' @param ... One argument per statistic, named by its keyword: names for
#'   the analysis variables in the order of VAR (`mean = c(m1, m2)`), names
#'   given to chosen variables (`std = c(sd_x = x)`, new name = variable), or
#'   `TRUE` for the default names (`n = TRUE`).
#' @param autoname,autolabel,noinherit,inherit,keeplen,levels,ways Options
#'   of the OUTPUT statement.
#' @return The OUTPUT statement as text (class `sas_stmt_text`), which the
#'   verbs read.
#' @examples
#' sas_means_output(out = "stats", mean = c(m_x, m_y), std = c(sd_x = x), n = TRUE, autoname = TRUE)
#' @export
sas_means_output <- function(
  out = NULL,
  ...,
  autoname = FALSE,
  autolabel = FALSE,
  noinherit = FALSE,
  inherit = FALSE,
  keeplen = FALSE,
  levels = FALSE,
  ways = FALSE
) {
  flags <- c(
    autoname = autoname,
    autolabel = autolabel,
    noinherit = noinherit,
    inherit = inherit,
    keeplen = keeplen,
    levels = levels,
    ways = ways
  )
  proc_output_text(out, rlang::enexprs(...), flags, "sas_means_output")
}

#' @rdname sas_means_output
#' @export
sas_summary_output <- sas_means_output

#' The OUTPUT statement of PROC UNIVARIATE as an R argument
#'
#' Builds the `output` argument of [sas_proc_univariate()]: the output data
#' set and, for each statistic, the names of its variables. PCTLPTS= and
#' PCTLPRE= are given as the statement's SAS text (a string).
#' @inheritParams sas_means_output
#' @return The OUTPUT statement as text (class `sas_stmt_text`), which the
#'   verb reads.
#' @examples
#' sas_univariate_output(out = "q", median = md, q3 = up)
#' @export
sas_univariate_output <- function(out = NULL, ...) {
  proc_output_text(out, rlang::enexprs(...), logical(), "sas_univariate_output")
}

# The text of an OUTPUT statement built by a constructor (`fn`).
proc_output_text <- function(out, specs, flags, fn) {
  if (length(specs) && (is.null(names(specs)) || any(!nzchar(names(specs))))) {
    rlang::abort(
      paste0(
        "Every statistic of `",
        fn,
        "()` must be named by its keyword (`mean = c(m1, m2)`)."
      ),
      class = "sasonr_error"
    )
  }
  parts <- if (!is.null(out)) paste0("out=", out) else character()
  # by position: a keyword may come twice (PROBT and its alias PRT)
  for (i in seq_along(specs)) {
    parts <- c(parts, proc_output_spec_text(names(specs)[i], specs[[i]], fn))
  }
  if (any(flags)) {
    parts <- c(parts, "/", names(flags)[flags])
  }
  structure(paste(parts, collapse = " "), class = "sas_stmt_text")
}

#' @export
print.sas_stmt_text <- function(x, ...) {
  cat("<sas_stmt_text> ", unclass(x), "\n", sep = "")
  invisible(x)
}

# `stat=names`, `stat(vars)=names` or `stat=` of one argument of an OUTPUT
# statement constructor (`fn`).
proc_output_spec_text <- function(k, e, fn) {
  if (isTRUE(e)) {
    return(paste0(k, "="))
  }
  if (is.character(e)) {
    return(paste0(k, "=", paste(e, collapse = " ")))
  }
  items <- if (is.call(e) && identical(e[[1]], as.name("c"))) as.list(e)[-1] else list(e)
  nm <- names(items) %||% rep("", length(items))
  ok <- vapply(items, is.symbol, NA)
  if (!all(ok)) {
    rlang::abort(
      paste0(
        "`",
        k,
        "` of `",
        fn,
        "()` takes names (`c(m1, m2)`, `c(new = var)`) or TRUE."
      ),
      class = "sasonr_error"
    )
  }
  new <- vapply(
    seq_along(items),
    function(i) if (nzchar(nm[i])) nm[i] else as.character(items[[i]]),
    ""
  )
  if (all(nzchar(nm))) {
    return(paste0(
      k,
      "(",
      paste(vapply(items, as.character, ""), collapse = " "),
      ")=",
      paste(new, collapse = " ")
    ))
  }
  if (any(nzchar(nm))) {
    rlang::abort(
      paste0(
        "`",
        k,
        "` of `",
        fn,
        "()`: all names given to variables (`c(new = var)`) or none."
      ),
      class = "sasonr_error"
    )
  }
  paste0(k, "=", paste(new, collapse = " "))
}

# The constructor call of an OUTPUT statement node (sas_means_output(),
# sas_summary_output(), sas_univariate_output()), or NULL (a form it does not
# write: variable ranges, a reference whose text was not kept).
proc_output_call <- function(s, proc = NULL) {
  fn <- proc_output_fns[[proc %||% "means"]]
  if (is.null(fn)) {
    return(NULL)
  }
  # parts of the statement the constructor does not write: the statement
  # runs as its SAS text instead (NULL), never as a call that loses them
  known <- c("out", "specs", "opts", "stmt", "line", "text")
  if (length(setdiff(names(s), known))) {
    return(NULL)
  }
  args <- list()
  if (!is.null(s$out)) {
    t <- proc_ds_value(s$out)
    if (is.null(t)) {
      return(NULL)
    }
    args$out <- t
  }
  for (sp in s$specs) {
    disp <- sp$disp
    if (is.null(sp$vars)) {
      v <- if (!length(disp)) {
        TRUE
      } else if (length(disp) == 1L) {
        rlang::sym(disp)
      } else {
        rlang::call2("c", !!!lapply(disp, rlang::sym))
      }
    } else {
      plain <- all(vapply(sp$vars, function(it) identical(it$kind, "name"), NA)) &&
        length(sp$vars) == length(disp)
      if (!plain) {
        return(NULL)
      }
      items <- stats::setNames(lapply(sp$vars, function(it) rlang::sym(it$text %||% it$name)), disp)
      v <- rlang::call2("c", !!!items)
    }
    args <- c(args, stats::setNames(list(v), sp$stat))
  }
  for (k in names(s$opts)) {
    if (!isTRUE(s$opts[[k]])) {
      next
    }
    if (!k %in% names(formals(fn))) {
      return(NULL)
    }
    args[[k]] <- TRUE
  }
  rlang::call2(fn, !!!args)
}

# The OUTPUT statement constructor of each procedure.
proc_output_fns <- list(
  means = "sas_means_output",
  summary = "sas_summary_output",
  univariate = "sas_univariate_output"
)

# The named vector of a FORMAT statement node (`c(x = "8.2")`), or NULL when a
# format names several variables or a variable list.
proc_format_value <- function(s) {
  ok <- all(vapply(
    s$specs,
    function(sp) {
      length(sp$vars) == 1L && identical(sp$vars[[1]]$kind, "name") && !is.null(sp$fmt$text)
    },
    NA
  ))
  if (!ok || !length(s$specs)) {
    return(NULL)
  }
  vals <- vapply(s$specs, function(sp) sp$fmt$text, "")
  names(vals) <- vapply(s$specs, function(sp) sp$vars[[1]]$text %||% sp$vars[[1]]$name, "")
  rlang::call2("c", !!!as.list(vals))
}

#' SAS syntax inside the R arguments of the step verbs
#'
#' Marks a string as SAS syntax, where the verbs and [sas_dataset()] have no R
#' form for it yet; plain strings are names or values only. `sas_expr()` is
#' a SAS expression (a WHERE condition), `sas_vars()` a SAS variable list
#' (`x1-x5`, `a--c`, `pre:`). The text is checked when the helper is called.
#'
#' Inside a dplyr verb, `sas_expr()` evaluates the expression on the current
#' data, with the WHERE rules of SAS:
#'
#' * in `dplyr::filter()` it gives the SAS truth (a missing value compares
#'   below every number, trailing blanks of character values do not count),
#'   so `filter(df, sas_expr("x < 1"))` keeps the rows where `x` is missing;
#' * in `dplyr::mutate()` and the other verbs it gives the SAS value (1 or 0
#'   for a comparison);
#' * in a grouped data frame it sees the rows of the group, in a branch of
#'   [sas_if_else()] or [sas_select()] the rows of the branch.
#'
#' Variable names are matched without regard to case. The text is parsed
#' once and kept; a variable that is not a column is an error. Printing a
#' `sas_expr` object shows the text and, where the expression has a plain R
#' form that gives the same result, that R form.
#' @param text The SAS syntax, a single string (or a `sas_expr` object).
#' @return Outside a dplyr verb, the text with class `sas_expr` or
#'   `sas_vars` (and `sas_stmt_text`). Inside one, `sas_expr()` returns
#'   the value of the expression.
#' @examples
#' a <- data.frame(x = c(1, NA, 3), y = c("a", "b", "a"))
#' a |> sas_proc_print(where = sas_expr("x > 1 and y = 'a'"))
#' # rows where x < 2 (a missing x is less than 2)
#' a |> dplyr::filter(sas_expr("x < 2"))
#' # 1 where y = 'a', else 0
#' a |> dplyr::mutate(is_a = sas_expr("y = 'a'"))
#' sas_expr("x < 2 and x ne 0.5")
#' sas_vars("x1-x3 y")
#' @name sas_syntax
NULL

#' @rdname sas_syntax
#' @export
sas_vars <- function(text) {
  if (!rlang::is_string(text) || !nzchar(trimws(text))) {
    rlang::abort("`text` must be a variable list (a string).", class = "sasonr_error")
  }
  p <- new_parser(sas_lex(text))
  while (tk_type(p) == "name") {
    parse_varlist_item(p)
  }
  if (!at_eof(p)) {
    abort_syntax(paste0("unexpected ", tok_desc(p), " in the variable list of `sas_vars()`"))
  }
  structure(text, class = c("sas_vars", "sas_stmt_text"))
}

#' A data set with data set options
#'
#' The `data` and `out` arguments of the step verbs (and `out` of
#' [sas_means_output()]) take a data set name, or `sas_dataset()` for a data set with
#' data set options.
#' @param name The data set name (`"adsl"`, `"lib.adsl"`).
#' @param keep,drop Variables: names (`c(a, b)`), strings, or [sas_vars()].
#' @param rename New names for variables: `c(new = old)`, as
#'   `dplyr::rename()`.
#' @param where The condition: [sas_expr()].
#' @param firstobs,obs Observation numbers.
#' @param in_var The IN= variable (input data sets).
#' @param label The data set label (output data sets of a DATA step).
#' @return The reference as text with class `sas_dataset`.
#' @examples
#' sas_dataset("trial", where = sas_expr("week > 0"), keep = c(arm, aval))
#' sas_dataset("m", drop = `_type_`, rename = c(mean_aval = aval))
#' @export
sas_dataset <- function(
  name,
  keep = NULL,
  drop = NULL,
  rename = NULL,
  where = NULL,
  firstobs = NULL,
  obs = NULL,
  in_var = NULL,
  label = NULL
) {
  if (!rlang::is_string(name) || !nzchar(trimws(name))) {
    rlang::abort("`name` must be a data set name (a string).", class = "sasonr_error")
  }
  opts <- character()
  vars <- function(e, arg) {
    if (is.null(e)) {
      return(NULL)
    }
    t <- proc_stmt_arg_text(e)
    if (is.null(t)) {
      rlang::abort(
        paste0("`", arg, "` of `sas_dataset()` takes variable names, strings or sas_vars()."),
        class = "sasonr_error"
      )
    }
    t
  }
  k <- vars(rlang::enexpr(keep), "keep")
  d <- vars(rlang::enexpr(drop), "drop")
  if (!is.null(k)) {
    opts <- c(opts, paste0("keep=", k))
  }
  if (!is.null(d)) {
    opts <- c(opts, paste0("drop=", d))
  }
  r <- rlang::enexpr(rename)
  if (!is.null(r)) {
    items <- if (is.call(r) && identical(r[[1]], as.name("c"))) as.list(r)[-1] else list(r)
    nm <- names(items) %||% rep("", length(items))
    old <- vapply(
      items,
      function(x) {
        if (is.symbol(x)) {
          as.character(x)
        } else if (rlang::is_string(x)) {
          x
        } else {
          NA_character_
        }
      },
      ""
    )
    if (anyNA(old) || any(!nzchar(nm))) {
      rlang::abort("`rename` of `sas_dataset()` takes `c(new = old)`.", class = "sasonr_error")
    }
    opts <- c(opts, paste0("rename=(", paste0(old, "=", nm, collapse = " "), ")"))
  }
  if (!is.null(where)) {
    if (!inherits(where, "sas_expr")) {
      rlang::abort("`where` of `sas_dataset()` takes sas_expr().", class = "sasonr_error")
    }
    opts <- c(opts, paste0("where=(", unclass(where), ")"))
  }
  for (nm in c("firstobs", "obs")) {
    v <- get(nm)
    if (is.null(v)) {
      next
    }
    if (!is.numeric(v) || length(v) != 1L || is.na(v)) {
      rlang::abort(paste0("`", nm, "` must be a number."), class = "sasonr_error")
    }
    opts <- c(opts, paste0(nm, "=", proc_num_text(v)))
  }
  iv <- rlang::enexpr(in_var)
  if (!is.null(iv)) {
    opts <- c(opts, paste0("in=", if (is.symbol(iv)) as.character(iv) else iv))
  }
  if (!is.null(label)) {
    opts <- c(opts, paste0("label='", gsub("'", "''", label, fixed = TRUE), "'"))
  }
  text <- if (length(opts)) paste0(name, "(", paste(opts, collapse = " "), ")") else name
  structure(text, class = c("sas_dataset", "sas_stmt_text"))
}

# The R form of a data set reference text ("a", "lib.a", "a(keep=x y
# where=(x > 1))"): the name, or a sas_dataset() call; NULL when an option has a
# form sas_dataset() does not write (the text is then the fallback).
proc_ds_call <- function(text) {
  p <- new_parser(sas_lex(text))
  if (tk_type(p) != "name") {
    return(NULL)
  }
  start <- p$pos
  advance(p)
  if (tk_type(p) == "dot") {
    advance(p, 2L)
  }
  name <- tok_render(p, start, p$pos - 1L)
  if (at_eof(p)) {
    return(name)
  }
  if (tk_type(p) != "lparen") {
    return(NULL)
  }
  advance(p)
  args <- list(name)
  plain_vars <- function(from, to) {
    k <- seq.int(from, length.out = max(0L, to - from + 1L))
    if (!length(k)) {
      return(NULL)
    }
    if (all(p$type[k] == "name")) {
      syms <- lapply(p$value[k], rlang::sym)
      return(if (length(syms) == 1L) syms[[1]] else rlang::call2("c", !!!syms))
    }
    t <- tok_render(p, from, to)
    if (is.null(t)) NULL else rlang::call2("sas_vars", t)
  }
  while (tk_type(p) == "name" && is_op(p, "=", 1L)) {
    o <- tk_low(p)
    advance(p, 2L)
    if (o %in% c("keep", "drop")) {
      from <- p$pos
      while (!at_eof(p) && tk_type(p) != "rparen" && !(tk_type(p) == "name" && is_op(p, "=", 1L))) {
        advance(p)
      }
      v <- plain_vars(from, p$pos - 1L)
      if (is.null(v)) {
        return(NULL)
      }
      args[[o]] <- v
    } else if (o == "rename") {
      if (tk_type(p) != "lparen") {
        return(NULL)
      }
      advance(p)
      pairs <- list()
      while (tk_type(p) == "name" && is_op(p, "=", 1L) && tk_type(p, 2L) == "name") {
        pairs[[p$value[p$pos + 2L]]] <- rlang::sym(p$value[p$pos])
        advance(p, 3L)
      }
      if (tk_type(p) != "rparen" || !length(pairs)) {
        return(NULL)
      }
      advance(p)
      args$rename <- rlang::call2("c", !!!pairs)
    } else if (o == "where") {
      if (tk_type(p) != "lparen") {
        return(NULL)
      }
      depth <- 0L
      from <- p$pos + 1L
      repeat {
        if (at_eof(p)) {
          return(NULL)
        }
        if (tk_type(p) == "lparen") {
          depth <- depth + 1L
        }
        if (tk_type(p) == "rparen") {
          depth <- depth - 1L
        }
        advance(p)
        if (depth == 0L) break
      }
      t <- tok_render(p, from, p$pos - 2L)
      if (is.null(t)) {
        return(NULL)
      }
      args$where <- rlang::call2("sas_expr", t)
    } else if (
      o %in%
        c("firstobs", "obs") &&
        tk_type(p) == "num" &&
        !(tk_type(p, 1L) == "name" && tk_adjacent(p, 0L, 1L))
    ) {
      args[[o]] <- as.numeric(tk_val(p))
      advance(p)
    } else if (o == "in" && tk_type(p) == "name") {
      args$in_var <- rlang::sym(tk_val(p))
      advance(p)
    } else if (o == "label" && tk_type(p) == "str") {
      args$label <- tk_val(p)
      advance(p)
    } else {
      return(NULL)
    }
  }
  if (tk_type(p) != "rparen") {
    return(NULL)
  }
  advance(p)
  if (!at_eof(p)) {
    return(NULL)
  }
  rlang::call2("sas_dataset", !!!args)
}

# Is `e` a call of one of the helpers that build the arguments of the verbs
# (they are evaluated where the verb reads its arguments)?
proc_helper_call <- function(e) {
  is.call(e) &&
    is.symbol(e[[1]]) &&
    as.character(e[[1]]) %in%
      c(
        unlist(proc_output_fns),
        "sas_expr",
        "sas_vars",
        "sas_dataset",
        "sas_tabulate_table",
        "sas_freq_tables",
        "sas_freq_exact",
        "sas_report_column",
        "sas_report_define",
        "sas_report_break",
        "sas_report_rbreak",
        "sas_report_compute",
        proc_options_fns()
      )
}

# The options constructors of the procedure forms (`options_fn`, sas_means_options() ...).
proc_options_fns <- function() unique(unlist(lapply(proc_api_spec, `[[`, "options_fn")))

# The argument of a data set reference: its name, or a sas_dataset() call, or its
# text when an option has a form sas_dataset() does not write; NULL when the text
# was not kept.
proc_ds_value <- function(ref) {
  t <- proc_ds_text(ref)
  if (is.null(t) || !length(ref$options)) {
    return(t)
  }
  proc_ds_call(t) %||% t
}

#' The TABLE statement of PROC TABULATE
#'
#' Marks the dimensions of a TABLE statement (page, row and column, crossed
#' with `*`, concatenated with blanks, `ALL` for totals) as SAS syntax for the
#' `table` argument of [sas_proc_tabulate()]; the text is checked when the
#' helper is called.
#' @param text The TABLE statement without the keyword (`"grp all, x*(n mean)"`).
#' @return The text with class `sas_tabulate_table` (and `sas_stmt_text`).
#' @examples
#' sas_tabulate_table("sex all, arm*n")
#' @export
sas_tabulate_table <- function(text) {
  if (!rlang::is_string(text) || !nzchar(trimws(text))) {
    rlang::abort("`text` must be the dimensions of a TABLE statement.", class = "sasonr_error")
  }
  p <- new_parser(sas_lex(paste0("table ", text, ";")))
  uns <- tab_uns_of(p)
  parse_tabulate_table(p, uns)
  # what the TABLE parser notes for later (a table that does not parse, a
  # feature outside the scope) is reported at once
  if (length(uns$list)) {
    abort_unsupported(paste0(uns$list[[1]]$msg, " (in `sas_tabulate_table()`)"))
  }
  if (!at_eof(p)) {
    abort_syntax(paste0(
      "unexpected ",
      tok_desc(p),
      " after the TABLE statement in `sas_tabulate_table()`"
    ))
  }
  structure(text, class = c("sas_tabulate_table", "sas_stmt_text"))
}
