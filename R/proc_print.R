# PROC PRINT on the PROC registry (proc_registry.R).
#
# print_compute() returns one `sasonr_ods_table` per page (a BY group, or the
# whole listing without BY) with the printed columns as raw values; the
# listing template base.print lays them out.  Layout rule, per page and per
# column:
#   fw  widest entry of the column on the page (values, subtotal, grand total
#       on the last page, the BY label of a subtotal in the first column);
#   W   max(fw, widest heading line); columns are 4 blanks apart;
#   a formatted number's field is at least the format width, a formatted
#   character column's field too; a number under a user-defined format is
#   laid out as text: its texts keep their leading blanks (less those all
#   values share) and lose the trailing ones, and the field is as wide as
#   the widest text (and at least the width given in the FORMAT statement,
#   over which a narrower heading starts in the first position); the Obs field is at least as wide as the
#   number of observations of the input data set;
#   the field starts at floor((W - fw) / 2) for a character column and a
#   formatted number, ceiling(...) for an unformatted number (and Obs) and
#   when the heading has more than one line; numbers are right-aligned in the
#   field, character values left-aligned; a one-line heading starts at
#   floor((W - width) / 2) over a character column, ceiling(...) over an
#   unformatted number, W - width (right-aligned) over a formatted number;
#   heading lines of several lines are centred with ceiling(...) and stacked
#   at the bottom.

# Parser ------------------------------------------------------------------------

parse_proc_print <- function(p, line) {
  advance(p)
  start <- p$pos
  opts <- parse_print_options(p, line, "print")
  # the text of the options (the R call of the step, proc_api.R)
  opt_text <- if (p$pos > start) tok_render(p, start, p$pos - 1L)
  advance(p)
  body <- proc_parse_body(p, "print", parse_print_stmt)
  list(
    type = "proc",
    name = "print",
    line = line,
    options = opts,
    stmts = body$stmts,
    titles = body$titles,
    opt_text = opt_text
  )
}

# The options of the PROC PRINT statement, up to its semicolon.  OBS=,
# SPLIT= and CONTENTS= take a quoted string; WIDTH= (the column widths) is
# not implemented.
parse_print_options <- function(p, line, pname) {
  opts <- list()
  while (tk_type(p) != "semi") {
    if (at_eof(p)) {
      abort_syntax("missing semicolon after PROC statement", line)
    }
    if (tk_type(p) != "name") {
      abort_syntax(paste("unexpected", tok_desc(p), "in PROC PRINT"), line)
    }
    opt <- tk_low(p)
    oline <- tk_line(p)
    if (is_op(p, "=", 1L)) {
      advance(p, 2L)
      if (opt == "data") {
        opts$data <- parse_ds_ref(p, "input")
        next
      }
      if (!opt %in% c("obs", "split", "contents")) {
        abort_unsupported(paste0("PROC PRINT option ", toupper(opt), "="), oline)
      }
      if (!tk_type(p) %in% c("str", "str_macro")) {
        abort_unsupported(
          paste0("PROC PRINT option ", toupper(opt), "= without a quoted string"),
          oline
        )
      }
      opts[[opt]] <- tk_val(p)
      advance(p)
      next
    }
    if (!opt %in% c("noobs", "uniform", "n", "label")) {
      proc_option_error("print", p)
      abort_unsupported(paste0("PROC PRINT option ", toupper(opt)), oline)
    }
    opts[[opt]] <- TRUE
    advance(p)
  }
  opts
}

# One statement of a PROC PRINT step (proc_parse_body()).
parse_print_stmt <- function(p, kw, sline) {
  items_stmt <- function(kw) {
    advance(p)
    items <- list()
    while (tk_type(p) == "name") {
      items <- c(items, list(parse_varlist_item(p)))
    }
    if (kw == "var" && is_op(p, "/")) {
      abort_unsupported("VAR statement options in PROC PRINT", sline)
    }
    expect_semi(p, toupper(kw))
    if (kw != "var" && length(items) == 0) {
      abort_syntax(paste(toupper(kw), "statement without variables"), sline)
    }
    list(stmt = kw, items = items, line = sline)
  }
  switch(
    kw,
    by = {
      b <- parse_by(p)
      if (any(b$descending)) {
        abort_unsupported("BY DESCENDING in PROC PRINT", sline)
      }
      b
    },
    id = ,
    sum = ,
    sumby = ,
    var = items_stmt(kw),
    where = parse_where(p),
    format = parse_format_stmt(p),
    abort_unsupported(paste0("PROC PRINT statement ", toupper(tk_val(p))), sline)
  )
}

# The data set of a PROC PRINT step as the summary of its HTML table names it
# ("Data Set WORK.HAVE").
print_data_label <- function(name) {
  name <- toupper(name)
  paste0("Data Set ", if (grepl(".", name, fixed = TRUE)) name else paste0("WORK.", name))
}

# The output data sets of a PROC PRINT step (registry `form$outputs`): none.
print_form_outputs <- function(spec) {
  list(names = character(), meta = list(), warnings = character())
}


# The specification of a PROC PRINT step (registry `form$step_spec`, shared
# by the translator and the procedure form sas_proc_print()): list(spec, inp,
# warnings).  The reading of the input keeps the observation numbers (`.obs`,
# the Obs column).
print_step_spec <- function(step, meta, last) {
  inp <- proc_input(step, meta, last)
  inp$obs_col <- TRUE
  vars <- inp$ds$out_names
  # FORMAT statements attach formats for this step only
  for (fs in Filter(function(s) identical(s$stmt, "format"), step$stmts)) {
    for (sp in fs$specs) {
      check_format(sp$fmt, fs$line)
    }
  }
  proc_apply_attr_stmts(step$stmts, inp$st)
  for (v in names(inp$st$formats)) {
    f <- inp$st$formats[[v]]
    t <- inp$st$info[[v]]$type
    if (is.null(f) || is.null(t)) {
      next
    }
    if (t == "num" && isTRUE(f$char)) {
      abort_syntax(
        paste0(
          "The character format ",
          f$text,
          " cannot be used with numeric variable ",
          toupper(v)
        ),
        step$line
      )
    }
    if (t == "char" && !isTRUE(f$char)) {
      abort_syntax(
        paste0("The format $", toupper(f$name), " was not found or could not be loaded"),
        step$line
      )
    }
  }
  resolve_stmts <- function(kw) {
    ss <- Filter(function(s) s$stmt == kw, step$stmts)
    if (length(ss) == 0) {
      return(NULL)
    }
    out <- vctrs::list_unchop(
      lapply(ss, function(s) {
        tmp <- new_state(list())
        tmp$order <- vars
        tmp$info <- inp$st$info[vars]
        resolve_items(s$items, tmp, s$line, register = FALSE)
      }),
      ptype = character(),
      name_spec = rlang::zap()
    )
    miss <- setdiff(out, vars)
    if (length(miss) > 0) {
      abort_runtime(paste0("Variable ", toupper(miss[1]), " not found."), ss[[1]]$line)
    }
    unique(out)
  }
  by_stmts <- Filter(function(s) s$stmt == "by", step$stmts)
  if (length(by_stmts) > 1) {
    abort_unsupported("more than one BY statement in PROC PRINT", by_stmts[[2]]$line)
  }
  by <- if (length(by_stmts) == 1) by_stmts[[1]]$vars else character()
  miss <- setdiff(by, vars)
  if (length(miss) > 0) {
    abort_runtime(paste0("Variable ", toupper(miss[1]), " not found."), by_stmts[[1]]$line)
  }
  ids <- resolve_stmts("id") %||% character()
  sums <- resolve_stmts("sum") %||% character()
  sumby <- resolve_stmts("sumby") %||% character()
  pvars <- resolve_stmts("var")
  has_var <- !is.null(pvars)
  if (!has_var) {
    pvars <- setdiff(vars, c(by, ids))
  }
  # a VAR statement that resolves to no variables: nothing to print, and the
  # step reads no observations (`read = FALSE`, translate_proc_form())
  if (has_var && length(pvars) == 0) {
    return(list(
      spec = list(line = step$line, data = inp$ds$name, skip = TRUE, none = TRUE),
      inp = inp,
      warnings = character(),
      read = FALSE
    ))
  }
  o <- step$options
  # outside the supported rules: fail loud
  if (length(intersect(ids, pvars)) > 0) {
    abort_unsupported("a PROC PRINT ID variable that is also in the VAR list", step$line)
  }
  if (length(ids) > 1) {
    abort_unsupported("more than one PROC PRINT ID variable", step$line)
  }
  if (length(intersect(ids, by)) > 0) {
    abort_unsupported("a PROC PRINT ID variable that is also a BY variable", step$line)
  }
  if (length(sums) > 0) {
    bad <- setdiff(sums, pvars)
    if (length(bad) > 0) {
      abort_unsupported(
        paste0("a PROC PRINT SUM variable that is not printed (", toupper(bad[1]), ")"),
        step$line
      )
    }
    if (any(vapply(sums, function(v) identical(inp$st$info[[v]]$type, "char"), TRUE))) {
      abort_unsupported("SUM of a character variable in PROC PRINT", step$line)
    }
    if (length(by) > 1) {
      abort_unsupported("PROC PRINT SUM with more than one BY variable", step$line)
    }
    if (isTRUE(o[["n"]])) abort_unsupported("PROC PRINT option N together with SUM", step$line)
  }
  if (length(sumby) > 0 && !(length(by) == 1 && identical(sumby, by) && length(sums) > 0)) {
    abort_unsupported("PROC PRINT SUMBY other than the BY variable with SUM", step$line)
  }
  if (isTRUE(o[["uniform"]]) && length(by) > 0) {
    abort_unsupported("PROC PRINT option UNIFORM with BY", step$line)
  }
  use_label <- isTRUE(o[["label"]]) || !is.null(o[["split"]])
  col_spec <- function(v) {
    inf <- inp$st$info[[v]]
    lab <- if (use_label && v %in% names(inp$st$labels)) inp$st$labels[[v]] else NULL
    list(
      name = v,
      disp = inf$disp %||% v,
      label = lab,
      char = identical(inf$type, "char"),
      fmt = if (is.null(inp$st$formats[[v]])) {
        NULL
      } else {
        inp$st$formats[[v]][c("name", "w", "d", "char", "text")]
      }
    )
  }
  info <- lapply(by, function(v) {
    list(disp = inp$st$info[[v]]$disp %||% v, fmt = inp$st$formats[[v]])
  })
  names(info) <- by
  spec <- list(
    line = step$line,
    data = inp$ds$name,
    cols = lapply(pvars, col_spec),
    id = if (length(ids)) col_spec(ids) else NULL,
    id_n = length(ids),
    noobs = isTRUE(o[["noobs"]]),
    obs_label = o[["obs"]] %||% "Obs",
    n = isTRUE(o[["n"]]),
    split = o[["split"]],
    by = by,
    by_info = info,
    sums = sums,
    data_label = print_data_label(inp$ds$name)
  )
  # a data set without variables: "No variables in data set"
  # (log_emit_reads()), no listing
  spec$skip <- length(vars) == 0
  list(spec = spec, inp = inp, warnings = character())
}

# Computation ----------------------------------------------------------------

print_compute <- function(df, spec) {
  # an empty data set prints nothing, nor does a step without variables to print
  if (isTRUE(spec$skip) || nrow(df) == 0) {
    return(list(
      tables = list(),
      data = list(),
      events = if (isTRUE(spec$none)) "NOTE: No variables to print." else character()
    ))
  }
  cols <- c(if (!is.null(spec$id)) list(spec$id), spec$cols)
  obs <- is.null(spec$id) && !isTRUE(spec$noobs)
  # the log after the not-sorted ERROR (observations read) is not supported
  groups <- tryCatch(
    proc_by_groups(df, spec$by, rep(FALSE, length(spec$by)), spec$data, spec$by_info),
    sasonr_runtime_error = function(e) {
      abort_unsupported(
        paste0("PROC PRINT BY on data that are not sorted (", conditionMessage(e), ")"),
        spec$line
      )
    }
  )
  sums <- spec$sums %||% character()
  # the text of each column per BY group (each group is a table of its own):
  # the values of the group with, for a SUM variable, the subtotal of the
  # group when it is printed and, in the last group, the grand total
  sum_of <- function(x) {
    v <- x[is.na(sas_miss_code(x))]
    if (length(v) == 0) NA_real_ else Reduce(`+`, v)
  }
  grand <- lapply(sums, function(v) sum_of(df[[v]]))
  names(grand) <- sums
  ng <- length(groups)
  sub_rows <- length(sums) > 0 && length(spec$by) > 0
  # a BY group of one observation has no subtotal line
  has_sub <- function(k) sub_rows && length(groups[[k]]) > 1L
  # col_text(s, rows, sub, grand): the text of column s for the rows of one
  # group, its subtotal (NULL when not printed) and the grand total (NULL
  # when not printed)
  col_text <- function(s, rows, sub = NULL, grand = NULL) {
    extra <- c(sub, grand)
    x <- df[[s$name]][rows]
    all <- if (s$char) {
      # character values lose the leading blanks they all share (blank
      # values aside)
      print_strip_common_lead(
        if (is.null(s$fmt)) chr_rtrim(x) else chr_rtrim(sas_fmt_apply(x, s$fmt))
      )
    } else {
      y <- c(x, extra)
      # a formatted number keeps the blanks its format writes after the value;
      # under a user-defined format the text keeps its leading blanks and
      # loses the trailing ones (the field is as wide as the widest text)
      if (is.null(s$fmt)) {
        print_num_column(y)
      } else if (print_label_fmt(s)) {
        print_strip_common_lead(chr_rtrim(sas_fmt_apply(y, s$fmt)))
      } else {
        sub("^ +", "", sas_fmt_apply(y, s$fmt))
      }
    }
    m <- length(rows)
    list(
      values = all[seq_len(m)],
      sub = if (!is.null(sub)) all[m + 1L],
      grand = if (!is.null(grand)) all[m + length(sub) + 1L],
      rounded = attr(all, "rounded", exact = TRUE),
      dec = attr(all, "dec", exact = TRUE),
      sfw = attr(all, "sfw", exact = TRUE),
      hdec = attr(all, "hdec", exact = TRUE)
    )
  }
  # text_of(k): the text of each column in BY group k (values of the group)
  text_of <- function(k) {
    g <- groups[[k]]
    lapply(cols, function(s) {
      if (!s$name %in% sums) {
        return(col_text(s, g))
      }
      col_text(
        s,
        g,
        sub = if (has_sub(k)) sum_of(df[[s$name]][g]),
        grand = if (k == ng) grand[[s$name]]
      )
    })
  }
  col_names <- vapply(cols, `[[`, "", "name")
  # the Obs field is as wide as the number of observations of the input data
  # set (not only those printed); with SUM and BY the BY label of the
  # subtotals widens it on every page
  nobs <- attr(df$.obs, "nobs", exact = TRUE)
  if (obs && !is.null(nobs) && is.na(nobs)) {
    # the width of the Obs column of a view is not implemented
    abort_unsupported(
      "the PROC PRINT Obs column of a data set whose number of observations is not known (a view)",
      spec$line
    )
  }
  obs_w <- max(
    if (!is.null(nobs)) nchar(sprintf("%.0f", nobs)) else 0L,
    if (sub_rows && obs) nchar(spec$by_info[[spec$by]]$disp) else 0L
  )
  # the BY label of a subtotal widens the first column; for a group of one
  # observation (no subtotal line) the width of a first column other than
  # Obs is not covered
  if (sub_rows && !obs) {
    lab <- spec$by_info[[spec$by]]$disp
    c1 <- cols[[1]]
    for (k in seq_along(groups)) {
      if (has_sub(k)) {
        next
      }
      w1 <- max(
        nchar(text_of(k)[[1]]$values),
        if (is.null(c1$label)) nchar(c1$disp) else 0L
      )
      if (nchar(lab) > w1) {
        abort_unsupported(
          "PROC PRINT SUM with BY: a BY group of one observation where the BY label is wider than the first column",
          spec$line
        )
      }
    }
  }
  tables <- lapply(seq_along(groups), function(k) {
    g <- groups[[k]]
    text <- stats::setNames(text_of(k), col_names)
    x <- tibble::as_tibble(stats::setNames(lapply(cols, function(s) df[[s$name]][g]), col_names))
    if (obs) {
      x <- tibble::add_column(x, Obs = as.integer(df$.obs[g]), .before = 1L)
    }
    by <- if (length(spec$by) > 0) {
      sas_ods_by(
        values = lapply(stats::setNames(spec$by, spec$by), function(v) df[[v]][g[1]]),
        text = proc_by_line(df, g[1], spec$by, spec$by_info),
        group = k
      )
    } else {
      NULL
    }
    print_bag <- list(
      cols = c(
        if (obs) {
          list(list(name = "Obs", head = spec$obs_label, char = FALSE, obs = TRUE, minw = obs_w))
        },
        lapply(cols, function(s) {
          list(
            name = s$name,
            head = s$label %||% s$disp,
            label = !is.null(s$label),
            char = s$char,
            fw = if (!s$char && !is.null(s$fmt) && !print_label_fmt(s)) fmt_width(s$fmt, FALSE),
            # a number under a user-defined format is laid out as text
            label_fmt = print_label_fmt(s),
            # ... with a width given in the FORMAT statement (yn5.)
            label_fmt_w = print_label_fmt(s) && !is.na(s$fmt$w),
            # a formatted character column is as wide as its format, and so
            # is a number under a user-defined format with a width given
            minw = if (s$char && !is.null(s$fmt)) {
              w <- fmt_width(s$fmt, TRUE)
              if (!is.na(w)) w
            } else if (print_label_fmt(s) && !is.na(s$fmt$w)) {
              s$fmt$w
            }
          )
        })
      ),
      text = c(
        if (obs) list(list(values = as.character(df$.obs[g]))),
        lapply(names(text), function(nm) {
          list(
            values = text[[nm]]$values,
            sub = text[[nm]]$sub,
            grand = text[[nm]]$grand,
            rounded = text[[nm]]$rounded,
            dec = text[[nm]]$dec,
            sfw = text[[nm]]$sfw,
            hdec = text[[nm]]$hdec
          )
        })
      ),
      sums = sums,
      data_label = spec$data_label,
      sub_label = if (has_sub(k)) spec$by_info[[spec$by]]$disp else NULL,
      last = k == ng,
      n = if (isTRUE(spec$n)) length(g) else NULL,
      split = spec$split,
      first = k == 1L,
      row_header = obs || !is.null(spec$id),
      id_n = spec$id_n %||% 0L
    )
    tb <- sas_ods_table(
      x,
      name = "Print",
      label = "Data Set",
      path = "Print.Print",
      by = by,
      context = sas_ods_context(proc = "Print"),
      options = list(print = print_bag)
    )
    tb
  })
  list(tables = tables, data = list(), events = character())
}

# The values of a character column without the leading blanks that all its
# non-blank values share.
print_strip_common_lead <- function(x) {
  lead <- nchar(x) - nchar(sub("^ +", "", x))
  nb <- !is.na(x) & nzchar(sub("^ +", "", x))
  k <- if (any(nb)) min(lead[nb]) else 0L
  if (k > 0L) substring(x, k + 1L) else x
}

# Whether the printed column `s` is a number under a user-defined format.
print_label_fmt <- function(s) {
  !s$char && !is.null(s$fmt) && !is.null(user_fmt(s$fmt$name, FALSE))
}
