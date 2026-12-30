# PROC TRANSPOSE: parser, step specification and compute kernel.
#
# Two forms (spec 12): the procedure form sas_proc_transpose() on a data
# frame, and the step sas_proc_step(s, sas_proc_transpose(data = "a", ...))
# in a session; a step of a program translates through translate_proc_form()
# (registry `form`: transpose_step_spec(), transpose_form_outputs()).
#   transpose_compute(df, spec, settings)  the PROC registry entry: the input
#                                          in, the OUT= data set and the
#                                          WARNINGs out (no ODS table, no
#                                          listing)

parse_proc_transpose <- function(p, line) {
  advance(p)
  start <- p$pos
  opts <- parse_transpose_options(p, line, "transpose")
  # the text of the options (the R call of the step, proc_api.R)
  opt_text <- if (p$pos > start) tok_render(p, start, p$pos - 1L)
  advance(p)
  body <- proc_parse_body(p, "transpose", parse_transpose_stmt)
  list(
    type = "proc",
    name = "transpose",
    line = line,
    options = opts,
    stmts = body$stmts,
    titles = body$titles,
    opt_text = opt_text
  )
}

# The options of the PROC TRANSPOSE statement, up to its semicolon.
parse_transpose_options <- function(p, line, pname) {
  opts <- list()
  while (tk_type(p) != "semi") {
    if (at_eof(p)) {
      abort_syntax("missing semicolon after PROC TRANSPOSE", line)
    }
    if (tk_type(p) != "name") {
      abort_syntax(paste("unexpected", tok_desc(p), "in PROC TRANSPOSE"), line)
    }
    o <- tk_low(p)
    oline <- tk_line(p)
    if (is_op(p, "=", 1L)) {
      advance(p, 2L)
      if (o %in% c("data", "out")) {
        opts[[o]] <- parse_ds_ref(p, if (o == "data") "input" else "output")
        next
      }
      if (!o %in% c("prefix", "suffix", "delimiter", "delim", "name", "label")) {
        abort_unsupported(paste0("PROC TRANSPOSE option ", toupper(o), "="), oline)
      }
      v <- parse_opt_value(p, o, oline)
      if (o == "delim") {
        o <- "delimiter"
      }
      opts[[o]] <- v
      next
    }
    if (!o %in% c("let", "noprint")) {
      abort_unsupported(paste0("PROC TRANSPOSE option ", toupper(o)), oline)
    }
    opts[[o]] <- TRUE
    advance(p)
  }
  opts
}

# One statement of a PROC TRANSPOSE step (proc_parse_body()).
parse_transpose_stmt <- function(p, kw, sline) {
  switch(
    kw,
    var = parse_items_stmt(p, "var"),
    id = parse_items_stmt(p, "id"),
    idlabel = parse_items_stmt(p, "idlabel"),
    copy = parse_items_stmt(p, "copy"),
    by = parse_by(p),
    where = parse_where(p),
    format = parse_format_stmt(p),
    label = parse_label(p),
    attrib = parse_attrib(p),
    abort_syntax(
      paste0(
        "Statement ",
        toupper(kw),
        " is not valid in PROC TRANSPOSE ",
        "(ERROR 180-322: Statement is not valid or it is used out of proper order)"
      ),
      sline
    )
  )
}

# The specification of a PROC TRANSPOSE step (registry `form$step_spec`,
# shared by the translator and the procedure form sas_proc_transpose()):
# list(spec, inp, warnings).
transpose_step_spec <- function(step, meta, last) {
  o <- step$options
  inp <- proc_input(step, meta, last)
  st <- inp$st
  proc_apply_attr_stmts(step$stmts, st)
  of <- function(kind) Filter(function(s) identical(s$stmt, kind), step$stmts)
  vars_in <- inp$ds$out_names
  res_list <- function(kind) {
    unique(vctrs::list_unchop(
      lapply(of(kind), function(s) proc_resolve(s$items, st, s$line)),
      ptype = character(),
      name_spec = rlang::zap()
    ))
  }
  by <- of("by")
  by <- if (length(by) > 0) by[[length(by)]] else NULL
  if (!is.null(by)) {
    miss <- setdiff(by$vars, vars_in)
    if (length(miss) > 0) {
      abort_runtime(paste0("Variable ", toupper(miss[1]), " not found."), by$line)
    }
  }
  id <- res_list("id")
  idlabel <- res_list("idlabel")
  copy <- res_list("copy")
  if (length(idlabel) > 1) {
    abort_syntax("Only one IDLABEL variable is allowed", step$line)
  }
  if (length(idlabel) > 0 && length(id) == 0) {
    abort_syntax("IDLABEL requires an ID statement", step$line)
  }
  vars <- res_list("var")
  if (length(of("var")) == 0) {
    vars <- vars_in[vapply(vars_in, function(v) !identical(st$info[[v]]$type, "char"), TRUE)]
    vars <- setdiff(vars, c(by$vars, id, idlabel, copy))
  }
  out <- o$out
  if (is.null(out)) {
    abort_unsupported("PROC TRANSPOSE without OUT= (DATAn naming)", step$line)
  }
  plan <- transpose_plan(
    list(
      data = inp$ds$name,
      id = res_list("id"),
      idlabel = res_list("idlabel"),
      by = by$vars,
      prefix = o$prefix,
      suffix = o$suffix,
      delimiter = o$delimiter %||% ""
    ),
    cg_state$prog_steps,
    cg_state$step_at
  )
  spec <- list(
    line = step$line,
    data = inp$ds$name,
    vars = vars,
    by = by$vars,
    by_desc = by$descending,
    id = id,
    idlabel = idlabel,
    copy = copy,
    prefix = o$prefix,
    suffix = o$suffix,
    delimiter = o$delimiter %||% "",
    name = o$name %||% "_NAME_",
    label = o$label %||% "_LABEL_",
    let = isTRUE(o$let),
    info = proc_var_info(st, unique(c(vars, by$vars, id, idlabel, copy))),
    out = out$name,
    out_opts = out$options,
    # the schema-first plan (transpose_plan()); NULL: the runtime path
    plan = plan
  )
  list(spec = spec, inp = inp, warnings = character())
}

# A SAS variable name from an ID value: invalid characters become `_`, a
# leading digit gets a `_` in front, at most 32 characters.
transpose_valid_name <- function(s) {
  s <- gsub("[^A-Za-z0-9_]", "_", s)
  s[!nzchar(s)] <- "_"
  lead <- grepl("^[0-9]", s)
  s[lead] <- paste0("_", s[lead])
  substr(s, 1L, 32L)
}

# The column names of a TRANSPOSE output from the ID variables' display text
# (`id_txt`: one character vector per ID variable, row by row; a format's
# display value is already in the text): several ID variables are joined with
# `delimiter`; prefix and suffix; `transpose_valid_name()` (digits,
# `_` for other characters, 32 characters).  `nm` is the name matched for
# duplicates (lower case).  This is the one naming rule: the runtime path
# (transpose_compute) and the schema-first plan (transpose_plan) both call it.
transpose_names <- function(id_txt, prefix = NULL, suffix = NULL, delimiter = "") {
  ids <- if (length(id_txt) > 1L) {
    do.call(paste, c(id_txt, list(sep = delimiter)))
  } else {
    id_txt[[1L]]
  }
  disp <- transpose_valid_name(paste0(prefix %||% "", ids, suffix %||% ""))
  list(disp = disp, nm = tolower(disp))
}

# The output columns of a PROC TRANSPOSE step as descriptors (name, disp,
# char, len, fmt, informat, label): the BY variables, the COPY variables,
# _NAME_, _LABEL_ (when the VAR variables have labels) and the value columns
# `new_cols` (display names `new_disp`, labels `new_labels`).  The runtime
# path (transpose_compute) and the schema-first plan (transpose_form_outputs)
# both call it.
transpose_cols <- function(sp, new_cols, new_disp, new_labels = list()) {
  info <- sp$info
  vars <- sp$vars
  any_char <- any(vapply(vars, function(v) info[[v]]$char, TRUE))
  fmts <- lapply(vars, function(v) info[[v]]$fmt)
  col_len <- if (any_char) {
    max(vapply(
      vars,
      function(v) {
        i <- info[[v]]
        if (i$char) i$len else (if (is.null(i$fmt)) 12L else fmt_width(i$fmt, FALSE))
      },
      1L
    ))
  } else {
    8L
  }
  has_label <- any(vapply(vars, function(v) !is.null(info[[v]]$label), TRUE))
  col_of <- function(v) {
    i <- info[[v]]
    list(
      name = v,
      disp = i$disp,
      char = i$char,
      len = i$len,
      fmt = i$fmt,
      informat = i$informat,
      label = i$label
    )
  }
  name_len <- max(8L, chr_bytes(vapply(vars, function(v) info[[v]]$disp, "")))
  cols <- c(lapply(sp$by, col_of), lapply(sp$copy, col_of))
  if (length(vars) > 0 || length(sp$copy) > 0) {
    cols <- c(
      cols,
      list(list(
        name = tolower(sp$name),
        disp = sp$name,
        char = TRUE,
        len = name_len,
        label = "NAME OF FORMER VARIABLE"
      ))
    )
    if (has_label) {
      lab_len <- max(40L, chr_bytes(vapply(vars, function(v) info[[v]]$label %||% "", "")))
      cols <- c(
        cols,
        list(list(
          name = tolower(sp$label),
          disp = sp$label,
          char = TRUE,
          len = lab_len,
          label = "LABEL OF FORMER VARIABLE"
        ))
      )
    }
  }
  same_fmt <- length(unique(lapply(fmts, function(f) f$text))) == 1
  if (!same_fmt && !any_char) {
    abort_unsupported("PROC TRANSPOSE of variables with different formats")
  }
  cfmt <- if (!any_char && length(fmts) > 0) fmts[[1]] else NULL
  for (k in seq_along(new_cols)) {
    cols <- c(
      cols,
      list(list(
        name = new_cols[k],
        disp = new_disp[k],
        char = any_char,
        len = col_len,
        fmt = cfmt,
        label = new_labels[[new_cols[k]]]
      ))
    )
  }
  cols
}

# The layout of the output columns `cols` (transpose_cols()) as a sas_descriptor.
transpose_layout <- function(cols) {
  sas_descriptor(
    names = vapply(cols, `[[`, "", "name"),
    disp = vapply(cols, function(c) c$disp %||% c$name, "", USE.NAMES = FALSE),
    types = {
      is_chr <- vapply(cols, function(c) isTRUE(c$char), TRUE)
      types <- rep("num", length(is_chr))
      types[is_chr] <- "char"
      types
    },
    lengths = as.integer(vapply(
      cols,
      function(c) {
        l <- c$len
        if (is.null(l) || is.na(l)) 8L else as.integer(l)
      },
      1L
    )),
    formats = lapply(cols, function(c) c$fmt),
    informats = lapply(cols, function(c) c$informat),
    labels = lapply(cols, function(c) c$label)
  )
}

# The partially known layout of a TRANSPOSE without a schema-first plan: the
# fixed BY / COPY / _NAME_ / _LABEL_ columns, then one dynamic segment for the
# value columns (COL1..COLk, or PREFIX + sequence).  The type, length and
# format of the dynamic columns come from transpose_cols() itself.
transpose_partial_layout <- function(sp) {
  fixed <- transpose_cols(sp, character(), character())
  dyn <- transpose_cols(sp, "col1", "COL1")
  dyn <- dyn[[length(dyn)]]
  rule <- list(
    name_rule = "sequence",
    prefix = sp$prefix %||% "COL",
    suffix = sp$suffix %||% "",
    delimiter = sp$delimiter %||% "",
    start = 1L,
    type = if (isTRUE(dyn$char)) "char" else "num",
    length = as.integer(dyn$len),
    format = dyn$fmt,
    label = dyn$label
  )
  l <- layout_partial(
    list(
      list(kind = "fixed", layout = transpose_layout(fixed)),
      list(kind = "dynamic", rule = rule)
    ),
    "PROC TRANSPOSE without literal ID values"
  )
  if (length(sp$out_opts) > 0L) {
    fl <- l@segments[[1]]$layout
    o <- sp$out_opts
    fixed_names <- fl@names
    if (!is.null(o$keep)) {
      kept <- resolve_ds_items(o$keep, fixed_names, sp$line)
      kept <- kept[kept %in% fixed_names]
      o$keep <- lapply(kept, function(nm) list(kind = "name", name = nm))
    }
    if (!is.null(o$drop)) {
      dropped <- resolve_ds_items(o$drop, fixed_names, sp$line)
      dropped <- dropped[dropped %in% fixed_names]
      o$drop <- lapply(dropped, function(nm) list(kind = "name", name = nm))
    }
    if (!is.null(o$rename)) {
      o$rename <- o$rename[names(o$rename) %in% fixed_names]
    }
    df0 <- stats::setNames(
      lapply(fl@types, function(t) if (identical(t, "char")) character() else numeric()),
      fl@names
    )
    m <- proc_out_options(
      df0,
      descriptor_meta(fl),
      o,
      sp$line,
      file = sp$out,
      warned = TRUE
    )$meta
    l@segments[[1]]$layout <- descriptor_from_meta(m)
  }
  l
}

# The output data sets of a PROC TRANSPOSE computation `spec` as the
# translation knows them (registry `form$outputs`): OUT=.  With a schema-first
# plan (`spec$plan`, the ID values known at translation time) its metadata is
# known too (the columns transpose_cols() gives for the planned names, the
# OUT= data set options applied): the steps that read it translate.  Without
# a plan the variables come from the values of the ID variables, known only
# when the step has run (no metadata).
transpose_form_outputs <- function(spec) {
  if (is.null(spec$plan)) {
    l <- transpose_partial_layout(spec)
    return(list(
      names = spec$out,
      meta = stats::setNames(list(layout_partial_meta(l)), spec$out),
      warnings = character()
    ))
  }
  cols <- transpose_cols(spec, spec$plan$cols, spec$plan$cols)
  m <- descriptor_meta(transpose_layout(cols))
  if (length(spec$out_opts) > 0L) {
    df0 <- stats::setNames(
      lapply(cols, function(c) if (isTRUE(c$char)) character() else numeric()),
      vapply(cols, `[[`, "", "name")
    )
    m <- proc_out_options(df0, m, spec$out_opts, spec$line, file = spec$out, warned = TRUE)$meta
  }
  list(names = spec$out, meta = stats::setNames(list(m), spec$out), warnings = character())
}

# The schema-first plan of a PROC TRANSPOSE step (WP-12 B): the output
# columns fixed at translation time, list(cols = <column names>, text = <the
# ID values' display text, first-appearance order>, num = <TRUE numeric ID>),
# or NULL.  Only when the ID values are statically known (an_literal_values()
# of the step's program steps: one DATA step with DATALINES list input, only
# PROC SORT by a subset of the BY variables in between): the names are those
# transpose_names() gives, in the order of first appearance (never sorted).
# NULL: the runtime path (transpose_compute) is used as before; nothing is
# guessed.
transpose_plan <- function(spec, steps, at) {
  if (is.null(steps) || is.null(at) || length(spec$id) != 1L) {
    return(NULL)
  }
  if (length(spec$idlabel) > 0L) {
    return(NULL)
  }
  v <- an_literal_values(steps, spec$data, spec$id[[1L]], at, spec$by)
  if (is.null(v)) {
    return(NULL)
  }
  nm <- transpose_names(list(v$text), spec$prefix, spec$suffix, spec$delimiter)
  # two ID values may make the same name: the first one is kept
  first <- !duplicated(nm$nm)
  list(cols = nm$disp[first], text = v$text[first], num = v$num)
}

# The procedure (pure; registry `compute`): the input `df` (after the data
# set options and WHERE) and the spec of transpose_step_spec() in, the OUT=
# data set (`data`) and the WARNINGs of the step (`events`) out.  PROC
# TRANSPOSE has no ODS table and no listing.
transpose_compute <- function(df, sp, settings) {
  events <- character()
  info <- sp$info
  vars <- sp$vars
  groups <- if (length(sp$by) > 0) {
    proc_by_groups(df, sp$by, sp$by_desc, sp$data, info)
  } else {
    list(seq_len(nrow(df)))
  }
  if (length(groups) == 0) {
    groups <- list(integer())
  }
  any_char <- any(vapply(vars, function(v) info[[v]]$char, TRUE))
  fmts <- lapply(vars, function(v) info[[v]]$fmt)
  # values of the transposed variables (character when any of them is)
  value_of <- function(v, rows) {
    x <- df[[v]][rows]
    if (!any_char) {
      return(x)
    }
    if (info[[v]]$char) {
      return(chr_rtrim(x))
    }
    sas_fmt_apply(x, info[[v]]$fmt)
  }
  col_len <- if (any_char) {
    max(vapply(
      vars,
      function(v) {
        i <- info[[v]]
        if (i$char) i$len else (if (is.null(i$fmt)) 12L else fmt_width(i$fmt, FALSE))
      },
      1L
    ))
  } else {
    8L
  }
  has_label <- any(vapply(vars, function(v) !is.null(info[[v]]$label), TRUE))
  # the text of the ID variables: each formatted once over the values that
  # are not missing
  id_miss <- lapply(sp$id, function(v) sas_is_missing(df[[v]]))
  id_bad <- lapply(sp$id, function(v) {
    x <- df[[v]]
    if (!info[[v]]$char && is.null(info[[v]]$fmt)) {
      !is.na(x) & (x < 0 | x != trunc(x))
    } else {
      rep(FALSE, length(x))
    }
  })
  id_txt <- lapply(seq_along(sp$id), function(k) {
    v <- sp$id[k]
    t <- character(nrow(df))
    ok <- which(!id_miss[[k]])
    t[ok] <- proc_value_text(df[[v]][ok], info[[v]])
    t
  })
  pre <- sp$prefix %||% ""
  suf <- sp$suffix %||% ""
  dup_where <- if (length(sp$by) > 0) "same BY group." else "input data set."
  n_rows_g <- integer(length(groups))
  grp_nm <- vector("list", length(groups))
  grp_disp <- vector("list", length(groups))
  for (gi in seq_along(groups)) {
    g <- groups[[gi]]
    n_g <- length(g)
    if (length(sp$id) > 0) {
      # the first ID value (row by row, ID variable by ID variable) that is
      # missing or a negative or non-integer number without a format
      if (n_g > 0) {
        err <- matrix(0L, n_g, length(sp$id))
        for (k in seq_along(sp$id)) {
          err[, k] <- ifelse(id_miss[[k]][g], 1L, ifelse(id_bad[[k]][g], 2L, 0L))
        }
        e1 <- t(err)[t(err) > 0L]
        if (length(e1)) {
          if (e1[1] == 1L) {
            abort_unsupported("a missing value of an ID variable")
          }
          abort_unsupported("a negative or non-integer numeric ID value without a format")
        }
      }
      tx <- if (n_g > 0) {
        transpose_names(lapply(id_txt, function(t) t[g]), pre, suf, sp$delimiter)
      } else {
        list(disp = character(), nm = character())
      }
      nm_disp <- tx$disp
      nm <- tx$nm
    } else {
      nm_disp <- if (n_g > 0) {
        paste0(sp$prefix %||% "COL", seq_len(n_g), sp$suffix %||% "")
      } else {
        character()
      }
      nm <- tolower(nm_disp)
    }
    # duplicate ID values within a BY group
    dup <- duplicated(nm)
    if (any(dup)) {
      if (!sp$let) {
        abort_runtime(paste0(
          "The ID value \"",
          nm_disp[dup][1],
          "\" occurs twice in the ",
          dup_where
        ))
      }
      events <- c(
        events,
        paste0("WARNING: The ID value \"", nm_disp[dup][1], "\" occurs twice in the ", dup_where)
      )
    }
    grp_nm[[gi]] <- nm
    grp_disp[[gi]] <- nm_disp
    n_rows <- max(
      length(vars),
      if (length(sp$copy) > 0) n_g else 0L,
      if (length(sp$copy) > 0) 1L else 0L
    )
    if (length(vars) == 0 && length(sp$copy) == 0) {
      n_rows <- 0L
    }
    n_rows_g[gi] <- n_rows
  }
  # new column names (in order of first appearance)
  all_nm <- vctrs::list_unchop(grp_nm, ptype = character())
  all_disp <- vctrs::list_unchop(grp_disp, ptype = character())
  first <- which(!duplicated(all_nm))
  new_cols <- all_nm[first]
  new_disp <- all_disp[first]
  # the schema-first plan (transpose_plan()): the actual ID values' display
  # text (first-appearance order) must be the planned ones - the steps that
  # read the output were translated against the planned columns, so a
  # mismatch means the static derivation was wrong: fail loud (before the
  # output is computed)
  if (!is.null(sp$plan)) {
    # the actual ID values' display text, first-appearance order
    actual <- if (nrow(df) > 0) {
      unique(do.call(paste, c(id_txt, list(sep = sp$delimiter))))
    } else {
      character()
    }
    expected <- sp$plan$text
    if (!identical(actual, expected)) {
      abort_unsupported(
        paste0(
          "the ID values of PROC TRANSPOSE differ from the translation plan (expected ",
          paste(expected, collapse = ", "),
          ", found ",
          paste(actual, collapse = ", "),
          ")"
        ),
        sp$line
      )
    }
  }
  new_labels <- list()
  if (length(sp$idlabel) > 0 && length(first)) {
    labs <- proc_value_text(
      df[[sp$idlabel]][vctrs::list_unchop(groups, ptype = integer())[first]],
      info[[sp$idlabel]]
    )
    new_labels <- stats::setNames(as.list(labs), new_cols)
  }
  # the output rows: group gi gives n_rows_g[gi] rows, row i of a group
  # holds variable i (its values in the new columns) and observation i of the
  # COPY variables
  n_out <- sum(n_rows_g)
  out_g <- rep(seq_along(groups), n_rows_g)
  out_i <- sequence(n_rows_g)
  g_first <- vapply(groups, function(g) if (length(g)) as.integer(g[1]) else NA_integer_, 1L)
  g_len <- lengths(groups)
  all_rows <- vctrs::list_unchop(groups, ptype = integer())
  g_start <- cumsum(c(0L, g_len))[seq_along(groups)]
  # columns
  cols <- transpose_cols(sp, new_cols, new_disp, new_labels)
  nmc <- vapply(cols, `[[`, "", "name")
  if (anyDuplicated(nmc)) {
    abort_unsupported(paste0(
      "PROC TRANSPOSE output variable name collision (",
      nmc[duplicated(nmc)][1],
      ")"
    ))
  }
  is_var_row <- out_i <= length(vars)
  # the cells of the new columns: one assignment per value (a duplicate ID
  # value under LET: the last one stays)
  row_start <- cumsum(c(0L, n_rows_g))[seq_along(groups)]
  gs <- which(n_rows_g > 0L & g_len > 0L)
  n_vr <- pmin(length(vars), n_rows_g[gs])
  cell_r <- vector("list", sum(n_vr))
  cell_c <- cell_r
  cell_v <- cell_r
  p <- 0L
  for (q in seq_along(gs)) {
    gi <- gs[q]
    g <- groups[[gi]]
    ci <- match(grp_nm[[gi]], new_cols)
    for (i in seq_len(n_vr[q])) {
      p <- p + 1L
      cell_r[[p]] <- rep(row_start[gi] + i, length(g))
      cell_c[[p]] <- ci
      cell_v[[p]] <- value_of(vars[i], g)
    }
  }
  cr <- vctrs::list_unchop(cell_r, ptype = integer())
  cc <- vctrs::list_unchop(cell_c, ptype = integer())
  new_val <- if (any_char) {
    m <- matrix("", n_out, length(new_cols))
    if (length(cr)) {
      m[cbind(cr, cc)] <- as.character(vctrs::list_unchop(cell_v, ptype = character()))
    }
    m
  } else {
    m <- matrix(NA_real_, n_out, length(new_cols))
    if (length(cr)) {
      m[cbind(cr, cc)] <- as.numeric(vctrs::list_unchop(cell_v))
    }
    m
  }
  var_disp <- vapply(vars, function(v) info[[v]]$disp, "", USE.NAMES = FALSE)
  var_lab <- vapply(vars, function(v) info[[v]]$label %||% "", "", USE.NAMES = FALSE)
  col_values <- function(c) {
    if (c$name %in% sp$copy) {
      src <- rep(NA_integer_, n_out)
      have <- out_i <= g_len[out_g]
      src[have] <- all_rows[g_start[out_g[have]] + out_i[have]]
      return(list(idx = src))
    }
    if (c$name %in% sp$by) {
      return(list(idx = g_first[out_g]))
    }
    if (c$name == tolower(sp$name)) {
      return(list(val = ifelse(is_var_row, var_disp[pmin(out_i, length(vars))], "")))
    }
    if (has_label && c$name == tolower(sp$label)) {
      return(list(val = ifelse(is_var_row, var_lab[pmin(out_i, length(vars))], "")))
    }
    list(val = new_val[, match(c$name, new_cols)])
  }
  data <- lapply(cols, function(c) {
    cv <- col_values(c)
    if (!is.null(cv$idx)) {
      x <- df[[c$name]][cv$idx]
      return(if (c$char) ifelse(is.na(cv$idx), "", as.character(x)) else as.numeric(x))
    }
    if (c$char) as.character(cv$val) else as.numeric(cv$val)
  })
  names(data) <- nmc
  data <- tibble::as_tibble(data)
  res <- proc_out_options(data, proc_out_meta(cols), sp$out_opts, sp$line)
  if (is.null(sp$plan)) {
    res$meta$partial_layout <- transpose_partial_layout(sp)
  }
  out <- list()
  out[[sp$out]] <- res
  list(tables = list(), data = out, events = events)
}

# The options of the PROC TRANSPOSE statement (proc_option_types, proc_form.R):
# the formal arguments of sas_transpose_options().
proc_option_types$transpose <- c(
  prefix = "string",
  suffix = "string",
  delimiter = "string",
  name = "string",
  label = "string",
  let = "flag",
  noprint = "flag"
)

#' Options of the PROC TRANSPOSE statement
#'
#' Builds the `options` argument of [sas_proc_transpose()]: one argument per
#' option of the PROC TRANSPOSE statement that sasonr implements, with the
#' default of the statement. An option that is not an argument here is not
#' implemented. A plain list (`options = list(prefix = "v_")`) is accepted too
#' and checked by the same rules. The data sets (`data`, `out`) are arguments
#' of the procedure, not options.
#'
#' @param prefix The start of the names of the new variables (`COL` without
#'   an ID statement).
#' @param suffix The end of the names of the new variables.
#' @param delimiter The text between the values of several ID variables in a
#'   new variable name (DELIMITER=, also written DELIM=).
#' @param name The name of the variable that holds the names of the
#'   transposed variables (`_NAME_` by default).
#' @param label The name of the variable that holds their labels (`_LABEL_`
#'   by default).
#' @param let A duplicate ID value in a BY group is a WARNING and the last
#'   observation of the duplicates wins (without it, an ERROR).
#' @param noprint Accepted; PROC TRANSPOSE prints nothing.
#' @return A `sasonr_proc_options` object: the options given, in the order
#'   given (switches that are `FALSE` and values that are `NULL` left out).
#' @examples
#' sas_transpose_options(prefix = "v_", name = "param")
#' labs <- data.frame(subj = c("S01", "S01", "S02"), aval = c(25, 22, 31))
#' res <- labs |>
#'   sas_proc_transpose(
#'     out = "wide",
#'     options = sas_transpose_options(prefix = "v_"),
#'     by = subj,
#'     var = aval
#'   )
#' res@out[[1]]
#' @export
sas_transpose_options <- function(
  prefix = NULL,
  suffix = NULL,
  delimiter = NULL,
  name = NULL,
  label = NULL,
  let = FALSE,
  noprint = FALSE
) {
  nms <- proc_options_names(sys.call(), names(formals(sys.function())))
  proc_options_new("transpose", mget(nms, envir = environment()))
}

#' PROC TRANSPOSE
#'
#' The procedure form of PROC TRANSPOSE: one step on a data frame, without a
#' session. The result is a value (a `sasonr_proc_result`) that holds the
#' OUT= data set and the messages of the step. PROC TRANSPOSE prints nothing:
#' its product is the OUT= data set, which `res@out` gives.
#'
#' In a session the same call runs as a step inside [sas_proc_step()]: there
#' `data` names a data set of the session (`data = "labs"`, or with data set
#' options `data = sas_dataset("labs", where = sas_expr("aval > 0"))`), and
#' the step writes the log and the OUT= data set of the session. Inside
#' `sas_proc_step()` the call is not run as written: the step gives it the
#' data set of the session and the settings of the session.
#'
#' The options of the PROC statement are one argument, `options`
#' ([sas_transpose_options()] or a plain list). `data` and `out` are
#' arguments of their own. Each statement is an argument named after it, in
#' the order of the step: `var`, `id`, `idlabel`, `copy` and `by` as variable
#' names (`by = c(subj, visit)`) or as the statement's text
#' (`var = "x1-x5"`), a WHERE condition built by [sas_expr()], FORMAT and
#' LABEL as named vectors (`label = c(aval = "Value")`), and `attrib`. A
#' value held in a variable is injected with `!!`.
#'
#' The variables of the data frame take their label, format, informat and
#' length from the column attributes, as for [sas_proc_means()].
#'
#' @param data A data frame (the input data set).
#' @param ... The statements, as arguments named after them.
#' @param out The name of the OUT= data set (a string). Without it the step
#'   stops with an "unsupported" error: the default DATAn name of the data
#'   set is not implemented.
#' @param options The options of the PROC statement:
#'   [sas_transpose_options()], or a list of them.
#' @param .settings The settings the procedure reads (the user formats of ID
#'   values, ...): [sas_settings()].
#' @return A `sasonr_proc_result`: `res@out` the OUT= data set (with the
#'   label, format and length of each variable as column attributes),
#'   [sas_log()] the messages (the WARNING of a duplicate ID value with
#'   `let = TRUE`), `res$call` the call. PROC TRANSPOSE writes no ODS table
#'   and no listing, so `as_tibble()` and `res@ods` have no table to
#'   give; printing the result shows the log and the OUT= data set.
#' @examples
#' labs <- data.frame(
#'   subj = c("S01", "S01", "S02"),
#'   param = c("ALT", "AST", "ALT"),
#'   aval = c(25, 22, 31)
#' )
#' res <- labs |>
#'   sas_proc_transpose(
#'     out = "wide",
#'     by = subj,
#'     id = param,
#'     var = aval
#'   )
#' res@out[[1]]
#' @export
sas_proc_transpose <- function(
  data,
  ...,
  out = NULL,
  options = NULL,
  .settings = sas_settings()
) {
  proc_form_call(
    "transpose",
    list(data = data, out = out),
    list(data = substitute(data)),
    rlang::enexprs(...),
    options,
    NULL,
    .settings,
    match.call()
  )
}
