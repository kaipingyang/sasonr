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
      abort_runtime(paste0("Variable ", toupper(miss[1]), " not found"), ss[[1]]$line)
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
    abort_runtime(paste0("Variable ", toupper(miss[1]), " not found"), by_stmts[[1]]$line)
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
        if (is.null(s$fmt)) chr_rtrim(x) else chr_rtrim(sas_format(x, s$fmt))
      )
    } else {
      y <- c(x, extra)
      # a formatted number keeps the blanks its format writes after the value;
      # under a user-defined format the text keeps its leading blanks and
      # loses the trailing ones (the field is as wide as the widest text)
      if (is.null(s$fmt)) {
        print_num_column(y)
      } else if (print_label_fmt(s)) {
        print_strip_common_lead(chr_rtrim(sas_format(y, s$fmt)))
      } else {
        sub("^ +", "", sas_format(y, s$fmt))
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
      list(
        values = lapply(stats::setNames(spec$by, spec$by), function(v) df[[v]][g[1]]),
        text = proc_by_line(df, g[1], spec$by, spec$by_info),
        group = k
      )
    } else {
      NULL
    }
    tb <- new_sasonr_ods_table(
      x,
      name = "Print",
      label = "Data Set",
      path = "Print.Print",
      proc = "Print",
      template = "base.print",
      by = by,
      cols = ods_cols(names(x), role = "var")
    )
    attr(tb, "print") <- list(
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

# The heading lines of one column: a label split at the SPLIT= character, a
# label split at blanks when it is wider than the field,
# a variable name split by print_header_lines().
print_heading <- function(c, fw, split) {
  h <- c$head
  if (isTRUE(c$label) && !is.null(split)) {
    return(strsplit(h, split, fixed = TRUE)[[1]])
  }
  if (isTRUE(c$label)) {
    if (nchar(h) <= fw) {
      return(h)
    }
    w <- strsplit(trimws(h), " +")[[1]]
    if (length(w) <= 2L) {
      return(w)
    }
    # (up to 5 words) the narrowest width at which the words, put on
    # lines greedily, take at most three lines
    if (length(w) > 5L) {
      abort_unsupported("a PROC PRINT label of more than five words without SPLIT=")
    }
    for (wd in seq.int(max(nchar(w)), nchar(h))) {
      lines <- character()
      cur <- ""
      for (x in w) {
        if (!nzchar(cur)) {
          cur <- x
        } else if (nchar(cur) + 1L + nchar(x) <= wd) {
          cur <- paste(cur, x)
        } else {
          lines <- c(lines, cur)
          cur <- x
        }
      }
      lines <- c(lines, cur)
      if (length(lines) <= 3L) return(lines)
    }
    return(h)
  }
  if (c$name == "Obs" && is.null(c$label)) {
    return(h)
  }
  print_header_lines(h, fw)$lines
}

# The field width of each column of a PROC PRINT table (`a` its "print"
# attribute): its widest entry (values, sums, the BY label of a subtotal in
# the first column; one more position for the sign of an unformatted number),
# at least the width of its format.
print_field_widths <- function(a) {
  sums <- a$sums
  label_first <- !is.null(a$sub_label)
  vapply(
    seq_along(a$cols),
    function(j) {
      t <- a$text[[j]]
      e <- c(
        t$values,
        if (a$cols[[j]]$name %in% sums) c(t$sub, t$grand),
        if (label_first && j == 1L) a$sub_label
      )
      # an unformatted number: one more position when a value is negative
      sw <- if (!is.null(t$sfw) && length(e)) {
        max(nchar(sub("^-", "", e))) + any(startsWith(e, "-"), na.rm = TRUE)
      } else {
        0L
      }
      max(0L, nchar(e), a$cols[[j]]$fw, a$cols[[j]]$minw, sw)
    },
    1L
  )
}

# Whether the printed column `s` is a number under a user-defined format.
print_label_fmt <- function(s) {
  !s$char && !is.null(s$fmt) && !is.null(user_fmt(s$fmt$name, FALSE))
}

listing_base_print <- function(tb, ls) {
  a <- attr(tb, "print", exact = TRUE)
  sums <- a$sums
  nc <- length(a$cols)
  label_first <- !is.null(a$sub_label)
  fws <- print_field_widths(a)
  heads <- lapply(seq_len(nc), function(j) print_heading(a$cols[[j]], fws[j], a$split))
  widths <- pmax(fws, vapply(heads, function(h) max(nchar(h)), 1L))
  # the gap between columns: 4, or the widest of 3, 2, 1 that fits the table
  # on the line; a table that does not fit with a gap of
  # 1 is split into column panels, which is not implemented
  gap <- print_fit_gap(widths, ls)
  panels <- NULL
  if (is.na(gap)) {
    wide <- print_wide_plan(a, heads, fws, widths, attr(tb, "by", exact = TRUE), ls)
    heads <- wide$heads
    widths <- wide$widths
    panels <- wide$panels
    gap <- wide$gap
  }
  # c: character, f: formatted number (the field is the format width), n: unformatted number or Obs
  rounded <- vapply(a$text, function(t) t$rounded %||% FALSE, NA)
  if (
    anyNA(rounded) &&
      any(vapply(heads, function(h) max(nchar(h)), 1L)[is.na(rounded)] < fws[is.na(rounded)])
  ) {
    abort_unsupported("the PROC PRINT heading of an unformatted numeric column of large magnitudes")
  }
  # an unformatted column rounded to decimals held at 2 is laid out like a formatted one
  kind <- vapply(
    seq_len(nc),
    function(j) {
      c <- a$cols[[j]]
      if (isTRUE(c$char) || isTRUE(c$label_fmt)) {
        "c"
      } else if (!is.null(c$fw) || isTRUE(rounded[j])) {
        "f"
      } else {
        "n"
      }
    },
    ""
  )
  off <- ifelse(kind == "n", ceiling((widths - fws) / 2), floor((widths - fws) / 2))
  # a heading narrower than a character column whose non-blank values are
  # uneven starts in the first position when the shortest value is more than
  # D(fw) narrower than the widest; D by the widest value fw = 5..16 (wider
  # columns of uneven values depend on the heading too: fail loud)
  char_left <- vapply(
    seq_len(nc),
    function(j) {
      if (kind[j] != "c") {
        return(FALSE)
      }
      lf <- isTRUE(a$cols[[j]]$label_fmt)
      if (max(nchar(heads[[j]])) >= fws[j]) {
        return(FALSE)
      }
      # a character column that its format makes wider than its widest value
      tv <- nchar(a$text[[j]]$values)
      if (!is.null(a$cols[[j]]$minw) && a$cols[[j]]$minw > max(0L, tv)) {
        return(TRUE)
      }
      # the values of a number under a user-defined format count without
      # the blanks that pad them to the format width
      tx <- chr_rtrim(a$text[[j]]$values)
      tx <- tx[nzchar(tx)]
      v <- nchar(tx)
      if (lf) {
        # a number under a user-defined format, the heading narrower than the
        # field: with a width given, the heading starts in the first position
        if (isTRUE(a$cols[[j]]$label_fmt_w)) {
          return(TRUE)
        }
        # texts that start with blanks (a nested numeric format, a picture,
        # a label): centred when the widest text starts with blanks or all
        # texts are as wide; otherwise not supported
        blank <- startsWith(tx, " ")
        if (any(blank) && length(v) >= 2L && min(v) < max(v)) {
          if (any(blank[v == max(v)])) {
            return(FALSE)
          }
          abort_unsupported(paste0(
            "the PROC PRINT heading of a column under a user-defined format ",
            "with texts of uneven widths that start with blanks"
          ))
        }
      }
      if (length(v) < 2L) {
        return(FALSE)
      }
      if (min(v) == fws[j]) {
        return(FALSE)
      }
      # a one-character heading: D one more at fw = 9 and 12, the same at
      # fw = 5 and 6; other widths where the two differ are not supported
      d <- c(2L, 2L, 2L, 2L, 2L, 3L, 3L, 3L, 4L, 4L, 4L, 5L)[fws[j] - 4L]
      if (max(nchar(heads[[j]])) == 1L && fws[j] >= 5L && fws[j] <= 16L) {
        if (fws[j] %in% c(9L, 12L)) {
          d <- d + 1L
        } else if (!fws[j] %in% c(5L, 6L) && fws[j] - min(v) == d + 1L) {
          abort_unsupported(paste0(
            "the PROC PRINT heading of one character over a character column ",
            fws[j],
            " wide with values of several widths"
          ))
        }
      }
      if (fws[j] < 5L || fws[j] > 16L) {
        abort_unsupported(paste0(
          "the PROC PRINT heading of a character column ",
          fws[j],
          " wide with values of several widths"
        ))
      }
      fws[j] - min(v) > d
    },
    TRUE
  )
  # a heading narrower than an unformatted numeric field: right-aligned over uneven
  # values (the sums do not count): integers whose widths without the sign
  # differ by 2 or more, decimals whose widths differ by 3 or more; otherwise
  # centred rounding up, over integers without the sign position (hpos())
  num_head <- lapply(seq_len(nc), function(j) {
    t <- a$text[[j]]
    if (is.null(t$sfw) || kind[j] != "n") {
      return(NULL)
    }
    # (the ordinary missing value: '.' or the MISSING= character)
    ord <- unique(c(".", trimws(miss_text(1L))))
    miss <- function(x) is.na(x) | grepl("^(\\.[A-Z_]?|[A-Z_])$", x) | trimws(x) %in% ord
    # a special missing value (one letter) counts as a value one position
    # wide in the comparison of widths; the ordinary missing value does not
    v <- t$values[!(is.na(t$values) | trimws(t$values) %in% ord)]
    if (length(v) == 0L) {
      return(NULL)
    }
    dec <- isTRUE(t$hdec)
    w <- if (dec) nchar(v) else nchar(sub("^-", "", v))
    e <- c(t$values, t$sub, t$grand)
    e <- e[!miss(e)]
    uw_old <- if (dec) fws[j] else max(nchar(sub("^-", "", e)))
    # the rule of the widths of the values, and the rules below; where the
    # placements differ outside the values they were derived on, fail loud
    nh <- list(
      right = max(w) - min(w) >= (if (dec) 3L else 2L),
      minus0 = FALSE,
      unsure = NULL,
      uw = uw_old
    )
    old <- nh
    nv <- v[grepl("^-?[0-9]+\\.[0-9]+$", v)]
    if (dec && length(nv) == length(v)) {
      # decimals: the widths count without the zero before the point
      # (0.10 is 3 wide); right-aligned also when a sign position, the
      # widest integer part and the decimals make a field wider than the
      # widest value (-1.50 0.25 12.00: 6 > 5) and the values are of several
      # widths with two decimals, centred when they are as wide with one
      # decimal (-1.5 12.0); other such fields are not supported.  A
      # one-character heading is right-aligned over a column with a value
      # -0.d.  Values: up to 3 integer digits and 3 decimals, with negative
      # values up to 2 integer digits and 2 decimals; headings up to 4 wide.
      u <- nchar(sub("^(-?)0\\.", "\\1.", nv))
      d <- nchar(sub("^[^.]*\\.", "", nv[1L]))
      neg <- any(startsWith(nv, "-"))
      ip <- max(nchar(sub("\\..*$", "", sub("^-", "", nv))))
      wide <- neg + ip + 1L + d
      nh$right <- max(u) - min(u) >= 3L
      if (!nh$right && wide > max(nchar(nv))) {
        if (d >= 2L && max(u) > min(u)) {
          nh$right <- TRUE
        } else if (!(d == 1L && max(u) == min(u))) {
          nh$unsure <- paste(nv, collapse = " ")
        }
      }
      nh$minus0 <- d == 1L && any(grepl("^-0\\.[0-9]$", nv))
      nh$domain <- if (neg) ip <= 2L && d <= 2L else ip <= 3L && d <= 3L
    } else if (!dec && length(iv <- e[grepl("^-?[0-9]+$", e)]) && all(startsWith(iv, "-"))) {
      # integers that are all negative: the sign is part of every value
      # (up to 2 digits)
      nh$uw <- max(nchar(iv))
      nh$domain <- max(nchar(iv)) <= 3L
    }
    nh$old <- old
    nh
  })
  hpos <- function(j, h, gap) {
    # the Obs heading is right-aligned over a wider field
    if (isTRUE(a$cols[[j]]$obs) && max(nchar(heads[[j]])) < fws[j]) {
      return(gap)
    }
    nh <- num_head[[j]]
    if (is.null(nh) || max(nchar(heads[[j]])) >= fws[j]) {
      return(ceiling(gap / 2))
    }
    hw <- max(nchar(heads[[j]]))
    place <- function(r) {
      if (r$right || (r$minus0 && hw == 1L)) {
        return(gap)
      }
      # a field with a sign position beside its widest values (a placement not
      # implemented for these values): only where centring and right-aligning agree
      if (!is.null(r$unsure) && gap != ceiling(gap / 2)) {
        abort_unsupported(paste0(
          "the PROC PRINT heading of an unformatted numeric column with a sign position ",
          "beside its widest values (",
          r$unsure,
          ")"
        ))
      }
      if (nchar(h) > r$uw) {
        return(ceiling(gap / 2))
      }
      (fws[j] - r$uw) + ceiling((r$uw - nchar(h)) / 2)
    }
    pos <- place(nh)
    if (!is.null(nh$domain) && !(nh$domain && hw <= 4L) && pos != place(nh$old)) {
      abort_unsupported(paste0(
        "the PROC PRINT heading of an unformatted numeric column of these widths, ",
        "decimals and signs under a heading ",
        hw,
        " wide"
      ))
    }
    pos
  }
  # a missing value of an unformatted number sits in the decimal point column
  miss_pad <- vapply(a$text, function(t) as.integer(t$dec %||% 0L), 1L)
  # the cells of column `j` for values `s` (a vector: a whole column at once)
  cell <- function(j, s) {
    out <- rep(strrep(" ", widths[j]), length(s))
    ok <- which(!is.na(s) & nzchar(s))
    if (!length(ok)) {
      return(out)
    }
    v <- s[ok]
    if (miss_pad[j] > 0L) {
      m <- grepl("^(\\.[A-Z_]?|[A-Z_])$", v)
      v[m] <- paste0(v[m], strrep(" ", miss_pad[j]))
    }
    f <- if (kind[j] == "c") text_pad_right(v, fws[j]) else text_pad_left(v, fws[j])
    out[ok] <- text_pad_right(paste0(strrep(" ", off[j]), f), widths[j])
    out
  }
  # the cells of columns `js` joined by the gaps after each but the last (a
  # line of blank values stays a line of the page: its blanks are kept)
  line_of <- function(cells, gaps = rep(gap, length(cells) - 1L)) {
    l <- paste0(cells, c(strrep(" ", gaps), ""), collapse = "")
    t <- chr_rtrim(l)
    if (nzchar(t)) t else l
  }
  head_of <- function(js, gaps) {
    nl <- max(vapply(heads[js], length, 1L))
    vapply(
      seq_len(nl),
      function(i) {
        line_of(
          vapply(
            js,
            function(j) {
              h <- c(rep("", nl - length(heads[[j]])), heads[[j]])[i]
              if (!nzchar(h)) {
                return(strrep(" ", widths[j]))
              }
              gap <- widths[j] - nchar(h)
              # a formatted number: right-aligned, centred rounding down when its
              # widest heading line is as wide as the field or wider
              pos <- if (kind[j] == "f") {
                (if (max(nchar(heads[[j]])) >= fws[j]) floor(gap / 2) else gap)
              } else if (kind[j] == "n") {
                hpos(j, h, gap)
              } else if (char_left[j]) {
                0L
              } else {
                floor(gap / 2)
              }
              text_pad_right(paste0(strrep(" ", pos), h), widths[j])
            },
            ""
          ),
          gaps
        )
      },
      ""
    )
  }
  nr <- length(a$text[[1]]$values)
  # the lines of the observations: each column padded once, one paste per line
  body_of <- function(js, gaps) {
    if (nr == 0L) {
      return(character())
    }
    pieces <- vector("list", 2L * length(js) - 1L)
    pieces[seq(1L, by = 2L, length.out = length(js))] <- lapply(js, function(j) {
      cell(j, a$text[[j]]$values)
    })
    if (length(js) > 1L) {
      pieces[seq(2L, by = 2L, length.out = length(js) - 1L)] <- as.list(strrep(" ", gaps))
    }
    l <- do.call(paste0, pieces)
    t <- chr_rtrim(l)
    ifelse(nzchar(t), t, l)
  }
  if (!is.null(panels)) {
    # column panels, one after the other, a blank line between them
    lines <- unlist(lapply(seq_along(panels), function(k) {
      pn <- panels[[k]]
      c(if (k > 1L) "", head_of(pn$cols, pn$gaps), "", body_of(pn$cols, pn$gaps))
    }))
    return(lst_c(lst_lines(""), lst_unit(lines)))
  }
  all_gaps <- rep(gap, nc - 1L)
  head_lines <- head_of(seq_len(nc), all_gaps)
  body <- body_of(seq_len(nc), all_gaps)
  rule <- function(ch, first) {
    line_of(vapply(
      seq_len(nc),
      function(j) {
        if (a$cols[[j]]$name %in% sums || (first && j == 1L)) {
          strrep(ch, widths[j])
        } else {
          strrep(" ", widths[j])
        }
      },
      ""
    ))
  }
  totals <- function(what, lab) {
    line_of(vapply(
      seq_len(nc),
      function(j) {
        if (j == 1L && !is.null(lab)) {
          return(cell(j, lab))
        }
        if (a$cols[[j]]$name %in% sums) cell(j, a$text[[j]][[what]]) else strrep(" ", widths[j])
      },
      ""
    ))
  }
  out <- character()
  if (length(sums) > 0) {
    if (label_first) {
      out <- c(out, rule("-", TRUE), totals("sub", a$sub_label))
    }
    if (a$last) out <- c(out, rule("=", FALSE), totals("grand", NULL))
  }
  by <- attr(tb, "by", exact = TRUE)
  # two empty lines between BY groups
  top <- if (is.null(by)) lst_lines("") else lst_by_block(c(if (!a$first) "", ""), by$text)
  # the N line is centred on its own under CENTER
  lst_c(
    top,
    lst_unit(c(head_lines, "", body, out)),
    if (!is.null(a$n)) lst_lines(c("", paste0("N = ", a$n)))
  )
}

print_listing_tables <- function(tables, ls) {
  do.call(lst_c, lapply(tables, listing_base_print, ls = ls))
}

# The gap between columns of widths `w`: 4, or the widest of 3, 2, 1 that fits
# the columns on the line; NA when none does.
print_fit_gap <- function(w, ls) {
  g <- (4:1)[vapply(4:1, function(g) sum(w) + g * (length(w) - 1L) <= ls, NA)]
  if (length(g)) g[1] else NA_integer_
}

# A PROC PRINT table of one observation that does not fit the line with a gap
# of 1:
#   - variable names wider than their values (values one position wide): the
#     names are written down the columns, one character a line, and the gap is
#     chosen again for the narrower columns;
#   - otherwise column panels: as many as the columns need at a gap of 1, the
#     columns filled in order, ceiling(columns / panels) a panel (40 columns
#     in 14, 14, 12), the ID
#     column at the start of every panel; each panel has its own gap, the ID
#     column keeps the gap of the first panel.
# Returns list(heads, widths, gap, panels = NULL or list(list(cols, gaps))).
# Everything else (more than one observation, BY groups, sums, N, the Obs
# column, columns of different widths, names of different lengths, names in
# panels wider than the values ...) is not supported: fail loud.
print_wide_plan <- function(a, heads, fws, widths, by, ls) {
  nc <- length(a$cols)
  nr <- length(a$text[[1]]$values)
  no <- function(what) abort_unsupported(paste0("a PROC PRINT table wider than LINESIZE ", what))
  if (nr != 1L || !is.null(by) || length(a$sums) || !is.null(a$n)) {
    no(
      "with more than one observation, BY groups, SUM or N (column panels are implemented for one observation)"
    )
  }
  obs <- a$cols[[1]]$name == "Obs" && isTRUE(a$row_header) && identical(a$id_n, 0L)
  if (obs) {
    no("with the Obs column (column panels are implemented with NOOBS or ID only)")
  }
  lab <- vapply(a$cols, function(c) isTRUE(c$label), NA)
  char <- vapply(a$cols, function(c) isTRUE(c$char), NA)
  nms <- vapply(a$cols, function(c) c$head, "")
  if (!any(lab) && all(char) && all(fws == 1L) && !isTRUE(a$row_header)) {
    # names down the columns
    if (length(unique(nchar(nms))) != 1L) {
      no("with vertical headings of names of different lengths")
    }
    heads <- lapply(nms, function(h) strsplit(h, "", fixed = TRUE)[[1]])
    widths <- rep(1L, nc)
    gap <- print_fit_gap(widths, ls)
    if (is.na(gap)) {
      no("with vertical headings that do not fit either")
    }
    return(list(heads = heads, widths = widths, gap = gap, panels = NULL))
  }
  if (!(all(lab) || (!any(lab) && all(widths == fws)))) {
    no("with names wider than their values in column panels")
  }
  id <- isTRUE(a$row_header) && a$id_n == 1L
  if (isTRUE(a$row_header) && !id) {
    no("with more than one ID variable")
  }
  rest <- if (id) seq.int(2L, length.out = nc - 1L) else seq_len(nc)
  if (length(unique(widths[rest])) != 1L) {
    no("with columns of different widths (column panels)")
  }
  w <- widths[rest[1]]
  room <- ls + 1L - (if (id) widths[1] + 1L else 0L)
  cap <- room %/% (w + 1L)
  if (cap < 1L) {
    no("with a column wider than the line")
  }
  np <- ceiling(length(rest) / cap)
  per <- ceiling(length(rest) / np)
  ends <- pmin(seq_len(np) * per, length(rest))
  size <- diff(c(0L, ends))
  if (any(size < 1L)) {
    no("with an empty last column panel")
  }
  panels <- lapply(seq_len(np), function(k) {
    cols <- c(if (id) 1L, rest[seq.int(ends[k] - size[k] + 1L, ends[k])])
    list(cols = cols, gap = print_fit_gap(widths[cols], ls))
  })
  g1 <- panels[[1]]$gap
  panels <- lapply(panels, function(pn) {
    if (is.na(pn$gap) || (id && pn$gap < g1)) {
      no("with a later column panel narrower than the first")
    }
    n <- length(pn$cols) - 1L
    pn$gaps <- if (id) c(g1, rep(pn$gap, n - 1L)) else rep(pn$gap, n)
    pn
  })
  list(heads = heads, widths = widths, gap = g1, panels = panels)
}
