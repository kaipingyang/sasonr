# PROC REPORT, stage R1 (spec 14): the listing of a report built from
# COLUMN, DEFINE, BREAK and RBREAK.  Parser and step specification here; the
# computation in proc_report_compute.R, the render model and the listing in
# proc_report_layout.R.
#
# Accepted (the rest fails loud with the SAS line):
#   PROC REPORT  DATA= NOWD|NOWINDOWS HEADLINE HEADSKIP SPACING= COLWIDTH=
#                SPLIT= NOCENTER MISSING NOHEADER
#   COLUMN       report items, each a variable or `variable=alias`
#   DEFINE       DISPLAY ORDER GROUP ANALYSIS, a statistic (N NMISS SUM MEAN
#                MIN MAX STD VAR), 'heading', FORMAT= WIDTH= SPACING= LEFT
#                RIGHT CENTER FLOW ORDER= DESCENDING MISSING NOPRINT
#   BREAK        BEFORE|AFTER variable / SUMMARIZE OL UL DOL DUL SKIP SUPPRESS
#   RBREAK       BEFORE|AFTER / SUMMARIZE
#   BREAK        ... / PAGE (AFTER only)
#   COMPUTE      BEFORE|AFTER [ORDER/GROUP item | _PAGE_]; LINE ...; ENDCOMP;
#                (LINE statements only: @n, 'text', n*'text', item format.,
#                item.statistic format.)
#   WHERE FORMAT LABEL TITLE FOOTNOTE

report_stats <- c("n", "nmiss", "sum", "mean", "min", "max", "std", "var")
report_usages <- c("display", "order", "group", "analysis")
# The statistic keywords PROC REPORT accepts as COLUMN items.  A COLUMN item
# with such a name is the statistic, not a data set variable of that name,
# unless a DEFINE gives the item a usage; DISPLAY and ANALYSIS are covered.
# fmt: skip
report_stat_keywords <- c(
  "n", "nmiss", "mean", "std", "stddev", "min", "max", "range", "sum", "uss",
  "css", "stderr", "cv", "t", "prt", "probt", "var", "sumwgt", "pctn", "pctsum",
  "median", "mode", "p1", "p5", "p10", "p20", "p25", "p30", "p40", "p50", "p60",
  "p70", "p75", "p80", "p90", "p95", "p99", "q1", "q3", "qrange", "lclm",
  "uclm", "clm", "kurtosis", "kurt", "skewness", "skew"
)
report_break_opts <- c("summarize", "ol", "ul", "dol", "dul", "skip", "suppress", "page")

# Parser ------------------------------------------------------------------------

parse_proc_report <- function(p, line) {
  advance(p)
  start <- p$pos
  opts <- parse_report_options(p, line)
  opt_text <- if (p$pos > start) tok_render(p, start, p$pos - 1L)
  advance(p)
  body <- proc_parse_body(p, "report", parse_report_stmt)
  list(
    type = "proc",
    name = "report",
    line = line,
    options = opts,
    opt_text = opt_text,
    stmts = body$stmts,
    titles = body$titles
  )
}

parse_report_int <- function(p, opt, line) {
  if (!tk_int(p)) {
    abort_unsupported(paste0("PROC REPORT ", toupper(opt), "= other than an integer"), line)
  }
  v <- as.integer(tk_val(p))
  advance(p)
  v
}

parse_report_options <- function(p, line, pname = "report") {
  opts <- list()
  while (tk_type(p) != "semi") {
    if (at_eof(p)) {
      abort_syntax("missing semicolon after PROC statement", line)
    }
    if (tk_type(p) != "name") {
      abort_syntax(paste("unexpected", tok_desc(p), "in PROC REPORT"), line)
    }
    opt <- tk_low(p)
    oline <- tk_line(p)
    if (is_op(p, "=", 1L)) {
      advance(p, 2L)
      if (opt == "data") {
        opts$data <- parse_ds_ref(p, "input")
      } else if (opt %in% c("spacing", "colwidth")) {
        opts[[opt]] <- parse_report_int(p, opt, oline)
      } else if (opt == "split") {
        if (!tk_type(p) %in% c("str", "str_macro") || nchar(tk_val(p)) != 1L) {
          abort_unsupported("PROC REPORT SPLIT= other than one quoted character", oline)
        }
        opts$split <- tk_val(p)
        advance(p)
      } else {
        abort_unsupported(paste0("PROC REPORT option ", toupper(opt), "="), oline)
      }
      next
    }
    opt <- switch(opt, nowindows = "nowd", opt)
    if (!opt %in% c("nowd", "headline", "headskip", "nocenter", "center", "missing", "noheader")) {
      proc_option_error("report", p)
      abort_unsupported(paste0("PROC REPORT option ", toupper(opt)), oline)
    }
    opts[[opt]] <- TRUE
    advance(p)
  }
  opts
}

# One statement of a PROC REPORT step (proc_parse_body()).
parse_report_stmt <- function(p, kw, sline) {
  switch(
    kw,
    column = ,
    columns = parse_report_column(p, sline),
    define = parse_report_define(p, sline),
    `break` = ,
    rbreak = parse_report_break(p, kw, sline),
    compute = parse_report_compute(p, sline),
    where = parse_where(p),
    format = parse_format_stmt(p),
    label = parse_label(p),
    abort_unsupported(paste0("PROC REPORT statement ", toupper(tk_val(p))), sline)
  )
}

parse_report_column <- function(p, sline) {
  advance(p)
  n <- 0L
  vars <- character()
  alias <- character()
  while (tk_type(p) == "name") {
    v <- tk_low(p)
    advance(p)
    a <- v
    if (is_op(p, "=")) {
      advance(p)
      if (tk_type(p) != "name") {
        abort_syntax("expected an alias after = in the COLUMN statement", sline)
      }
      a <- tk_low(p)
      advance(p)
    }
    if (tk_type(p) == "dot") {
      abort_unsupported("a COLUMN item variable.statistic in PROC REPORT", sline)
    }
    vars <- c(vars, v)
    alias <- c(alias, a)
  }
  if (tk_type(p) != "semi") {
    abort_unsupported(
      paste0("PROC REPORT COLUMN statement with ", tok_desc(p), " (stacking, spanning headings)"),
      sline
    )
  }
  advance(p)
  if (length(vars) == 0L) {
    abort_syntax("COLUMN statement without report items", sline)
  }
  list(stmt = "column", vars = vars, alias = alias, line = sline)
}

parse_report_define <- function(p, sline) {
  advance(p)
  if (tk_type(p) != "name") {
    abort_syntax("expected a report item in the DEFINE statement", sline)
  }
  d <- list(stmt = "define", item = tk_low(p), line = sline)
  advance(p)
  if (is_op(p, "/")) {
    advance(p)
  }
  while (tk_type(p) != "semi") {
    if (at_eof(p)) {
      abort_syntax("missing semicolon after DEFINE", sline)
    }
    if (tk_type(p) %in% c("str", "str_macro")) {
      if (!is.null(d$heading)) {
        abort_unsupported("a DEFINE heading of several strings in PROC REPORT", sline)
      }
      d$heading <- tk_val(p)
      advance(p)
      next
    }
    if (tk_type(p) != "name") {
      abort_unsupported(paste0("PROC REPORT DEFINE option ", tok_desc(p)), sline)
    }
    o <- tk_low(p)
    if (is_op(p, "=", 1L)) {
      advance(p, 2L)
      if (o %in% c("format", "f")) {
        if (!is_format_ahead(p)) {
          abort_syntax("expected a format after FORMAT=", sline)
        }
        d$format <- parse_format(p)
      } else if (o %in% c("width", "spacing")) {
        d[[o]] <- parse_report_int(p, o, sline)
      } else if (o == "order") {
        v <- tolower(parse_opt_value(p, o, sline))
        v <- switch(v, unformatted = "internal", v)
        if (!v %in% c("formatted", "internal", "data", "freq")) {
          abort_syntax(paste0("ORDER=", toupper(v), " is not valid"), sline)
        }
        d$order <- v
      } else {
        abort_unsupported(paste0("PROC REPORT DEFINE option ", toupper(o), "="), sline)
      }
      next
    }
    if (o %in% report_usages) {
      d$usage <- o
    } else if (o %in% report_stats) {
      d$stat <- o
    } else if (o %in% c("left", "right", "center")) {
      d$just <- substr(o, 1L, 1L)
    } else if (o %in% c("descending", "missing", "noprint", "flow")) {
      d[[o]] <- TRUE
    } else {
      abort_unsupported(paste0("PROC REPORT DEFINE option ", toupper(o)), sline)
    }
    advance(p)
  }
  advance(p)
  d
}

parse_report_break <- function(p, kw, sline) {
  advance(p)
  if (!is_kw(p, c("before", "after"))) {
    abort_syntax(paste(toupper(kw), "requires BEFORE or AFTER"), sline)
  }
  b <- list(stmt = kw, where = tk_low(p), line = sline, opts = character())
  advance(p)
  if (kw == "break") {
    if (tk_type(p) != "name") {
      abort_syntax("BREAK requires a break variable", sline)
    }
    b$var <- tk_low(p)
    advance(p)
  }
  if (is_op(p, "/")) {
    advance(p)
  }
  while (tk_type(p) != "semi") {
    if (at_eof(p)) {
      abort_syntax(paste("missing semicolon after", toupper(kw)), sline)
    }
    o <- if (tk_type(p) == "name") tk_low(p) else tk_val(p)
    if (!o %in% report_break_opts) {
      abort_unsupported(paste0("PROC REPORT ", toupper(kw), " option ", toupper(o)), sline)
    }
    b$opts <- c(b$opts, o)
    advance(p)
  }
  advance(p)
  b
}

# COMPUTE BEFORE|AFTER [target]; LINE ...; ... ENDCOMP;  `target`: NULL (the
# report), "_page_" or a report item.  Only LINE statements are accepted in
# the block; each LINE is a list of parts: list(kind = "at", col),
# list(kind = "text", text), list(kind = "item", item, stat, fmt).
parse_report_compute <- function(p, sline) {
  advance(p)
  if (!is_kw(p, c("before", "after"))) {
    abort_unsupported("a COMPUTE block for a report item (computed values)", sline)
  }
  cb <- list(stmt = "compute", where = tk_low(p), target = NULL, lines = list(), line = sline)
  advance(p)
  if (tk_type(p) == "name") {
    cb$target <- tk_low(p)
    advance(p)
  }
  if (tk_type(p) != "semi") {
    abort_unsupported(paste0("PROC REPORT COMPUTE ", tok_desc(p)), sline)
  }
  advance(p)
  repeat {
    if (at_eof(p) || proc_end_reached(p)) {
      abort_syntax("COMPUTE block without ENDCOMP", sline)
    }
    if (tk_type(p) == "semi") {
      advance(p)
      next
    }
    if (is_kw(p, "endcomp")) {
      advance(p)
      if (tk_type(p) == "semi") {
        advance(p)
      }
      break
    }
    if (!is_kw(p, "line")) {
      abort_unsupported(
        paste0("the statement ", toupper(tk_val(p)), " in a PROC REPORT COMPUTE block"),
        tk_line(p)
      )
    }
    cb$lines <- c(cb$lines, list(parse_report_line(p, tk_line(p))))
  }
  cb
}

parse_report_line <- function(p, lline) {
  advance(p)
  parts <- list()
  while (tk_type(p) != "semi") {
    if (at_eof(p)) {
      abort_syntax("missing semicolon after LINE", lline)
    }
    if (is_op(p, "@")) {
      advance(p)
      if (!tk_int(p)) {
        abort_unsupported("a LINE pointer other than @ and a number", lline)
      }
      parts <- c(parts, list(list(kind = "at", col = as.integer(tk_val(p)))))
      advance(p)
    } else if (tk_type(p) %in% c("str", "str_macro")) {
      parts <- c(parts, list(list(kind = "text", text = tk_val(p))))
      advance(p)
    } else if (tk_int(p) && is_op(p, "*", 1L) && tk_type(p, 2L) %in% c("str", "str_macro")) {
      parts <- c(
        parts,
        list(list(kind = "text", text = strrep(tk_val(p, 2L), as.integer(tk_val(p)))))
      )
      advance(p, 3L)
    } else if (tk_type(p) == "name") {
      it <- list(kind = "item", item = tk_low(p), stat = NULL, fmt = NULL)
      advance(p)
      if (tk_type(p) == "dot" && tk_adjacent(p, -1L, 0L) && tk_type(p, 1L) == "name") {
        it$stat <- tk_low(p, 1L)
        advance(p, 2L)
      }
      if (!is_format_ahead(p)) {
        abort_unsupported("a LINE item without a format", lline)
      }
      it$fmt <- parse_format(p)
      parts <- c(parts, list(it))
    } else {
      abort_unsupported(paste0("a LINE statement with ", tok_desc(p)), lline)
    }
  }
  advance(p)
  list(parts = parts, line = lline)
}

# Step specification --------------------------------------------------------------

sas_report_stmt <- function(text) {
  structure(text, class = c("sas_report_stmt", "sas_stmt_text"))
}

#' Structured PROC REPORT statements
#'
#' Builders for the statements passed to [sas_proc_report()]: COLUMN, DEFINE,
#' BREAK, RBREAK and COMPUTE.
#'
#' @param ... Report item names (COLUMN), or the parts of a COMPUTE block.
#' @param item The report item of a DEFINE.
#' @param usage `"display"`, `"order"`, `"group"` or `"analysis"`.
#' @param stat An analysis statistic (e.g. `"sum"`).
#' @param heading The column heading.
#' @param format,width,order,spacing Format, width and order options.
#' @param noprint,flow,center,left,right,descending,missing,summarize,ol,ul,dol,dul,skip,suppress,page
#'   Statement flags.
#' @param where `"before"` or `"after"`.
#' @param var The BREAK variable.
#' @param target The COMPUTE target (`NULL`, `"_page_"` or a report item).
#' @param lines The LINE statements of a COMPUTE block.
#' @return A `sas_report_stmt` (also a `sas_stmt_text`).
#' @rdname sas_report_stmt
#' @export
sas_report_column <- function(...) {
  ex <- rlang::enexprs(...)
  v <- vapply(
    ex,
    function(x) {
      if (is.symbol(x)) {
        return(as.character(x))
      }
      if (rlang::is_string(x)) {
        return(x)
      }
      rlang::abort("`sas_report_column()` takes report item names.", class = "sasonr_error")
    },
    ""
  )
  sas_report_stmt(paste(v, collapse = " "))
}

#' @rdname sas_report_stmt
#' @export
sas_report_define <- function(
  item,
  usage = NULL,
  stat = NULL,
  heading = NULL,
  format = NULL,
  width = NULL,
  order = NULL,
  spacing = NULL,
  noprint = FALSE,
  flow = FALSE,
  center = FALSE,
  left = FALSE,
  right = FALSE,
  descending = FALSE,
  missing = FALSE
) {
  item <- rlang::enexpr(item)
  item <- if (is.symbol(item)) {
    as.character(item)
  } else if (rlang::is_string(item)) {
    item
  } else {
    rlang::abort("`item` of `sas_report_define()` must be a report item.", class = "sasonr_error")
  }
  flags <- c(
    if (isTRUE(noprint)) "noprint",
    if (isTRUE(flow)) "flow",
    if (isTRUE(center)) "center",
    if (isTRUE(left)) "left",
    if (isTRUE(right)) "right",
    if (isTRUE(descending)) "descending",
    if (isTRUE(missing)) "missing"
  )
  parts <- c(
    if (!is.null(usage)) usage,
    if (!is.null(stat)) stat,
    if (!is.null(heading)) paste0("\"", gsub("\"", "\"\"", heading, fixed = TRUE), "\""),
    if (!is.null(width)) paste0("width=", as.integer(width)),
    if (!is.null(spacing)) paste0("spacing=", as.integer(spacing)),
    if (!is.null(format)) paste0("format=", format),
    if (!is.null(order)) paste0("order=", order),
    flags
  )
  sas_report_stmt(paste0(item, " / ", paste(parts, collapse = " ")))
}

#' @rdname sas_report_stmt
#' @export
sas_report_break <- function(
  where,
  var,
  summarize = FALSE,
  ol = FALSE,
  ul = FALSE,
  dol = FALSE,
  dul = FALSE,
  skip = FALSE,
  suppress = FALSE,
  page = FALSE
) {
  var <- rlang::enexpr(var)
  var <- if (is.symbol(var)) {
    as.character(var)
  } else if (rlang::is_string(var)) {
    var
  } else {
    rlang::abort("`var` of `sas_report_break()` must be a report item.", class = "sasonr_error")
  }
  flags <- c(
    if (isTRUE(summarize)) "summarize",
    if (isTRUE(ol)) "ol",
    if (isTRUE(ul)) "ul",
    if (isTRUE(dol)) "dol",
    if (isTRUE(dul)) "dul",
    if (isTRUE(skip)) "skip",
    if (isTRUE(suppress)) "suppress",
    if (isTRUE(page)) "page"
  )
  sas_report_stmt(paste0(
    where,
    " ",
    var,
    if (length(flags)) paste0(" / ", paste(flags, collapse = " ")) else ""
  ))
}

#' @rdname sas_report_stmt
#' @export
sas_report_rbreak <- function(
  where,
  summarize = FALSE,
  ol = FALSE,
  ul = FALSE,
  dol = FALSE,
  dul = FALSE,
  skip = FALSE,
  suppress = FALSE
) {
  flags <- c(
    if (isTRUE(summarize)) "summarize",
    if (isTRUE(ol)) "ol",
    if (isTRUE(ul)) "ul",
    if (isTRUE(dol)) "dol",
    if (isTRUE(dul)) "dul",
    if (isTRUE(skip)) "skip",
    if (isTRUE(suppress)) "suppress"
  )
  sas_report_stmt(paste0(
    where,
    if (length(flags)) paste0(" / ", paste(flags, collapse = " ")) else ""
  ))
}

#' @rdname sas_report_stmt
#' @export
#' @param text The line text.
#' @param at Optional line position.
sas_report_line <- function(text, at = NULL) {
  if (!rlang::is_string(text)) {
    rlang::abort("`text` of `sas_report_line()` must be one string.", class = "sasonr_error")
  }
  if (!is.null(at) && (!is.numeric(at) || length(at) != 1L || is.na(at))) {
    rlang::abort("`at` of `sas_report_line()` must be one integer or NULL.", class = "sasonr_error")
  }
  parts <- c(
    if (!is.null(at)) paste0("@", as.integer(at)),
    paste0("'", gsub("'", "''", text, fixed = TRUE), "'")
  )
  structure(
    paste0("line ", paste(parts, collapse = " "), ";"),
    class = c("sas_report_line", "sas_report_stmt", "sas_stmt_text")
  )
}

#' @rdname sas_report_stmt
#' @export
sas_report_compute <- function(where, target = NULL, lines) {
  target <- rlang::enexpr(target)
  target <- if (is.null(target) || identical(target, quote(NULL))) {
    NULL
  } else if (is.symbol(target)) {
    as.character(target)
  } else if (rlang::is_string(target)) {
    target
  } else {
    rlang::abort(
      "`target` of `sas_report_compute()` must be a report item or NULL.",
      class = "sasonr_error"
    )
  }
  if (!is.list(lines)) {
    lines <- as.list(lines)
  }
  lines <- vapply(
    lines,
    function(x) {
      if (inherits(x, "sas_report_line")) {
        return(as.character(x))
      }
      if (inherits(x, "sas_report_stmt")) {
        rlang::abort(
          "`lines` of `sas_report_compute()` must be sas_report_line objects, not another report statement.",
          class = "sasonr_error"
        )
      }
      if (!rlang::is_string(x)) {
        rlang::abort(
          "`lines` of `sas_report_compute()` must be LINE statements.",
          class = "sasonr_error"
        )
      }
      x
    },
    ""
  )
  if (!length(lines) || anyNA(lines)) {
    rlang::abort(
      "`lines` of `sas_report_compute()` must be LINE statements.",
      class = "sasonr_error"
    )
  }
  sas_report_stmt(paste0(
    where,
    if (!is.null(target)) paste0(" ", target) else "",
    "; ",
    paste(lines, collapse = " "),
    " endcomp"
  ))
}

#' Options of the PROC REPORT statement
#'
#' Builds the `options` argument of [sas_proc_report()].
#'
#' @param nowd,headline,headskip,nocenter,center,missing,noheader PROC REPORT
#'   statement flags.
#' @param spacing,colwidth Integer spacing or column width.
#' @param split The one-character split character.
#' @return A `sasonr_proc_options` object.
#' @rdname sas_proc_report
#' @export
sas_report_options <- function(
  nowd = FALSE,
  headline = FALSE,
  headskip = FALSE,
  nocenter = FALSE,
  center = FALSE,
  missing = FALSE,
  noheader = FALSE,
  spacing = NULL,
  colwidth = NULL,
  split = NULL
) {
  nms <- proc_options_names(sys.call(), names(formals(sys.function())))
  proc_options_new("report", mget(nms, envir = environment()))
}

#' PROC REPORT
#'
#' The procedure form of PROC REPORT: one report step on a data frame.
#'
#' @param data A data frame.
#' @param ... PROC REPORT statements (COLUMN, DEFINE, BREAK, RBREAK, COMPUTE,
#'   WHERE, FORMAT, LABEL).
#' @param options A list from [sas_report_options()], or `NULL`.
#' @param .settings The settings of the step.
#' @return A `sasonr_proc_result`.
#' @rdname sas_proc_report
#' @export
sas_proc_report <- function(
  data,
  ...,
  options = NULL,
  .settings = sas_settings()
) {
  proc_form_call(
    "report",
    list(data = data),
    list(data = substitute(data)),
    rlang::enexprs(...),
    options,
    NULL,
    .settings,
    match.call()
  )
}

report_form_outputs <- function(spec) {
  list(names = character(), meta = list(), warnings = character())
}

# The specification of a PROC REPORT step (registry `form$step_spec`): one
# entry per report item with its resolved usage, statistic, format, width,
# heading and justification.
report_step_spec <- function(step, meta, last) {
  inp <- proc_input(step, meta, last)
  vars <- inp$ds$out_names
  o <- step$options
  line <- step$line
  for (fs in Filter(function(s) identical(s$stmt, "format"), step$stmts)) {
    for (sp in fs$specs) {
      check_format(sp$fmt, fs$line)
    }
  }
  proc_apply_attr_stmts(step$stmts, inp$st)
  cols <- Filter(function(s) identical(s$stmt, "column"), step$stmts)
  if (length(cols) != 1L) {
    abort_unsupported("PROC REPORT without exactly one COLUMN statement", line)
  }
  cols <- cols[[1L]]
  miss <- setdiff(cols$vars, vars)
  if (length(miss)) {
    abort_unsupported(
      paste0("PROC REPORT report item ", toupper(miss[1]), " that is not a data set variable"),
      cols$line
    )
  }
  if (anyDuplicated(cols$alias)) {
    abort_unsupported("a report item that appears twice in the COLUMN statement", cols$line)
  }
  defs <- Filter(function(s) identical(s$stmt, "define"), step$stmts)
  dnames <- vapply(defs, `[[`, "", "item")
  if (anyDuplicated(dnames)) {
    abort_unsupported("two DEFINE statements for one report item", line)
  }
  bad <- setdiff(dnames, cols$alias)
  if (length(bad)) {
    abort_unsupported(
      paste0("a DEFINE for ", toupper(bad[1]), ", which is not in the COLUMN statement"),
      line
    )
  }
  for (k in which(cols$vars %in% report_stat_keywords)) {
    d <- defs[match(cols$alias[k], dnames)][[1L]] %||% list()
    if (!isTRUE(d$usage %in% c("display", "analysis"))) {
      abort_unsupported(
        paste0(
          "a PROC REPORT COLUMN item ",
          toupper(cols$vars[k]),
          " that is both a statistic keyword and a data set variable, without DEFINE DISPLAY or ANALYSIS"
        ),
        cols$line
      )
    }
  }
  colwidth <- o$colwidth %||% 9L
  items <- lapply(seq_along(cols$vars), function(k) {
    v <- cols$vars[k]
    d <- defs[match(cols$alias[k], dnames)][[1L]] %||% list()
    char <- identical(inp$st$info[[v]]$type, "char")
    usage <- d$usage
    if (!is.null(d$stat) && is.null(usage)) {
      usage <- "analysis"
    }
    if (!is.null(d$stat) && !identical(usage, "analysis")) {
      abort_unsupported("a statistic on a report item that is not ANALYSIS", d$line)
    }
    if (identical(usage, "analysis") && char) {
      abort_unsupported("a character ANALYSIS item in PROC REPORT", d$line)
    }
    fmt <- d$format %||% inp$st$formats[[v]]
    if (!is.null(fmt)) {
      check_format(fmt, d$line %||% line)
      if (!is.null(user_fmt(fmt$name, char))) {
        abort_unsupported("a user-defined format on a PROC REPORT item", d$line %||% line)
      }
      if (!char && isTRUE(fmt$char) || char && !isTRUE(fmt$char)) {
        abort_unsupported("a format of the other type on a PROC REPORT item", d$line %||% line)
      }
    }
    fw <- if (!is.null(fmt)) fmt_width(fmt, char) else NA_integer_
    clen <- if (char) inp$st$info[[v]]$len %||% NA_integer_ else NA_integer_
    width <- d$width %||%
      if (!is.na(fw)) {
        fw
      } else if (char) {
        clen
      } else {
        colwidth
      }
    if (is.na(width)) {
      abort_unsupported("the width of a PROC REPORT column", d$line %||% line)
    }
    if (isTRUE(d$flow) && (!char || identical(d$just, "r"))) {
      abort_unsupported("FLOW on a numeric or RIGHT PROC REPORT item", d$line %||% line)
    }
    label <- if (v %in% names(inp$st$labels)) inp$st$labels[[v]]
    list(
      var = v,
      alias = cols$alias[k],
      char = char,
      usage = usage,
      stat = d$stat,
      fmt = fmt,
      width = as.integer(width),
      heading = d$heading %||% label %||% (inp$st$info[[v]]$disp %||% v),
      just = d$just %||% if (char) "l" else "r",
      just_set = !is.null(d$just),
      spacing = d$spacing %||% o$spacing %||% 2L,
      order = d$order %||% "formatted",
      descending = isTRUE(d$descending),
      missing = isTRUE(d$missing) || isTRUE(o$missing),
      noprint = isTRUE(d$noprint),
      flow = isTRUE(d$flow),
      line = d$line %||% line
    )
  })
  # usage without DEFINE: character DISPLAY, numeric ANALYSIS SUM (in a
  # detail report an analysis item shows the value of each observation)
  for (k in seq_along(items)) {
    if (is.null(items[[k]]$usage)) {
      items[[k]]$usage <- if (items[[k]]$char) "display" else "analysis"
    }
    if (identical(items[[k]]$usage, "analysis") && is.null(items[[k]]$stat)) {
      items[[k]]$stat <- "sum"
    }
  }
  usage <- vapply(items, `[[`, "", "usage")
  # a detail report: a DISPLAY or ORDER item stops the consolidation
  detail <- any(usage %in% c("display", "order"))
  notes <- character()
  if (detail && any(usage == "group")) {
    blk <- which(usage == "display")
    if (length(blk)) {
      notes <- paste0(
        "NOTE: Groups are not created because the usage of ",
        items[[blk[1]]]$alias,
        " is DISPLAY. To avoid this note, change all GROUP variables to ORDER variables."
      )
    }
  }
  for (it in items) {
    if (it$usage == "analysis") {
      proc_stat_check("MEANS", it$stat, it$line)
    }
  }
  breaks <- Filter(function(s) s$stmt %in% c("break", "rbreak"), step$stmts)
  aliases <- vapply(items, `[[`, "", "alias")
  for (b in breaks) {
    if (b$stmt == "break") {
      k <- match(b$var, aliases)
      if (is.na(k) || !usage[k] %in% c("order", "group")) {
        abort_unsupported("BREAK on an item that is not an ORDER or GROUP item", b$line)
      }
    }
  }
  for (b in breaks) {
    if ("page" %in% b$opts && b$where != "after") {
      abort_unsupported(paste0(toupper(b$stmt), " BEFORE with PAGE"), b$line)
    }
    if ("page" %in% b$opts && b$stmt == "rbreak") {
      abort_unsupported("RBREAK with PAGE", b$line)
    }
  }
  computes <- Filter(function(s) identical(s$stmt, "compute"), step$stmts)
  where_key <- character()
  for (k in seq_along(computes)) {
    cb <- computes[[k]]
    tg <- cb$target
    if (!is.null(tg) && tg != "_page_") {
      j <- match(tg, aliases)
      if (is.na(j) || !usage[j] %in% c("order", "group")) {
        abort_unsupported("a COMPUTE block for an item that is not an ORDER or GROUP item", cb$line)
      }
    }
    key <- paste(cb$where, tg %||% "")
    if (key %in% where_key) {
      abort_unsupported("two COMPUTE blocks at one location", cb$line)
    }
    where_key <- c(where_key, key)
    computes[[k]]$pos <- if (is.null(tg)) {
      0L
    } else if (tg == "_page_") {
      NA_integer_
    } else {
      match(tg, aliases)
    }
    for (ln in cb$lines) {
      pts <- vapply(ln$parts, `[[`, "", "kind")
      if (any(pts == "at") && pts[1L] != "at") {
        abort_unsupported("a LINE statement with a pointer after text", ln$line)
      }
      for (pt in ln$parts[pts == "item"]) {
        j <- match(pt$item, aliases)
        if (is.na(j)) {
          abort_unsupported(
            paste0("the LINE item ", toupper(pt$item), " (not a report item)"),
            ln$line
          )
        }
        it <- items[[j]]
        check_format(pt$fmt, ln$line)
        if (!is.null(user_fmt(pt$fmt$name, it$char))) {
          abort_unsupported("a user-defined format in a LINE statement", ln$line)
        }
        if (!it$char && isTRUE(pt$fmt$char) || it$char && !isTRUE(pt$fmt$char)) {
          abort_unsupported("a format of the other type in a LINE statement", ln$line)
        }
        ok <- if (it$usage == "analysis") {
          identical(pt$stat, it$stat)
        } else {
          is.null(pt$stat) &&
            usage[j] %in% c("order", "group") &&
            !is.null(tg) &&
            tg != "_page_" &&
            match(j, which(usage %in% c("order", "group"))) <=
              match(match(tg, aliases), which(usage %in% c("order", "group")))
        }
        if (!isTRUE(ok)) {
          abort_unsupported(
            paste0(
              "the LINE item ",
              toupper(pt$item),
              if (!is.null(pt$stat)) paste0(".", toupper(pt$stat)),
              " at this COMPUTE location"
            ),
            ln$line
          )
        }
        if (identical(tg, "_page_")) {
          abort_unsupported("a report item in a LINE of COMPUTE _PAGE_", ln$line)
        }
      }
    }
  }
  if (length(Filter(function(s) identical(s$stmt, "by"), step$stmts))) {
    abort_unsupported("BY in PROC REPORT", line)
  }
  list(
    spec = list(
      line = line,
      data = inp$ds$name,
      items = items,
      detail = detail,
      breaks = lapply(breaks, function(b) {
        b$pos <- if (b$stmt == "break") match(b$var, aliases) else 0L
        b
      }),
      computes = computes,
      headline = isTRUE(o$headline),
      headskip = isTRUE(o$headskip),
      noheader = isTRUE(o$noheader),
      split = o$split %||% "/",
      # CENTER / NOCENTER on the PROC statement, NA: the system option
      center = if (isTRUE(o$nocenter)) {
        FALSE
      } else if (isTRUE(o$center)) {
        TRUE
      } else {
        NA
      },
      notes = notes
    ),
    inp = inp,
    # the NOTE is written when the step runs, before the read NOTE (registry
    # `form$run_warnings`), wrapped at the line size with its continuation
    # lines at column 1
    warnings = unlist(lapply(notes, log_wrap, indent = 0L), use.names = FALSE) %||% character()
  )
}
