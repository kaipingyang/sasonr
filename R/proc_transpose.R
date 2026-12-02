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
    out_opts = out$options
  )
  list(spec = spec, inp = inp, warnings = character())
}

# A SAS variable name from an ID value: invalid characters become `_`, a
# leading digit gets a `_` in front, at most 32 characters.
transpose_valid_name <- function(s) {
  ch <- strsplit(s, "")[[1]]
  ok <- grepl("[A-Za-z0-9_]", ch)
  ch[!ok] <- "_"
  s <- paste(ch, collapse = "")
  if (!nzchar(s)) {
    s <- "_"
  }
  if (grepl("^[0-9]", s)) {
    s <- paste0("_", s)
  }
  substr(s, 1L, 32L)
}

# The output data sets of a PROC TRANSPOSE computation `spec` as the
# translation knows them (registry `form$outputs`): OUT=, without metadata
# (its variables come from the values of the ID variables, known when the
# step has run).
transpose_form_outputs <- function(spec) {
  list(names = spec$out, meta = list(), warnings = character())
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
      return(sas_rt_rtrim(x))
    }
    sas_format(x, info[[v]]$fmt)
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
  # new column names (in order of first appearance)
  new_cols <- character()
  new_disp <- character()
  new_labels <- list()
  rows_out <- list()
  has_label <- any(vapply(vars, function(v) !is.null(info[[v]]$label), TRUE))
  for (g in groups) {
    n_g <- length(g)
    if (length(sp$id) > 0) {
      ids <- vapply(
        seq_len(n_g),
        function(j) {
          r <- g[j]
          parts <- vapply(
            sp$id,
            function(v) {
              x <- df[[v]][r]
              if (sas_is_missing(x)) {
                abort_unsupported("a missing value of an ID variable")
              }
              t <- proc_value_text(x, info[[v]])
              if (!info[[v]]$char && is.null(info[[v]]$fmt) && (x < 0 || x != trunc(x))) {
                abort_unsupported("a negative or non-integer numeric ID value without a format")
              }
              t
            },
            ""
          )
          paste(parts, collapse = sp$delimiter)
        },
        ""
      )
      nm_disp <- vapply(
        ids,
        function(s) transpose_valid_name(paste0(sp$prefix %||% "", s, sp$suffix %||% "")),
        "",
        USE.NAMES = FALSE
      )
    } else {
      nm_disp <- if (n_g > 0) {
        paste0(sp$prefix %||% "COL", seq_len(n_g), sp$suffix %||% "")
      } else {
        character()
      }
    }
    nm <- tolower(nm_disp)
    # duplicate ID values within a BY group
    dup <- duplicated(nm)
    if (any(dup)) {
      if (!sp$let) {
        abort_runtime(paste0(
          "The ID value \"",
          nm_disp[dup][1],
          "\" occurs twice in the ",
          if (length(sp$by) > 0) "same BY group." else "input data set."
        ))
      }
      events <- c(
        events,
        paste0(
          "WARNING: The ID value \"",
          nm_disp[dup][1],
          "\" occurs twice in the ",
          if (length(sp$by) > 0) "same BY group." else "input data set."
        )
      )
    }
    for (j in seq_along(nm)) {
      if (!nm[j] %in% new_cols) {
        new_cols <- c(new_cols, nm[j])
        new_disp <- c(new_disp, nm_disp[j])
        if (length(sp$idlabel) > 0) {
          new_labels[[nm[j]]] <- proc_value_text(df[[sp$idlabel]][g[j]], info[[sp$idlabel]])
        }
      }
    }
    n_rows <- max(
      length(vars),
      if (length(sp$copy) > 0) n_g else 0L,
      if (length(sp$copy) > 0) 1L else 0L
    )
    if (length(vars) == 0 && length(sp$copy) == 0) {
      n_rows <- 0L
    }
    for (i in seq_len(n_rows)) {
      r <- list()
      for (v in sp$by) {
        r[[v]] <- if (n_g > 0) df[[v]][g[1]] else NULL
      }
      for (v in sp$copy) {
        r[[v]] <- if (i <= n_g) df[[v]][g[i]] else (if (info[[v]]$char) "" else NA_real_)
      }
      if (i <= length(vars)) {
        v <- vars[i]
        r$.name <- info[[v]]$disp
        r$.label <- info[[v]]$label %||% ""
        vals <- value_of(v, g)
        cells <- list()
        for (j in seq_len(n_g)) {
          cells[[nm[j]]] <- vals[j]
        }
        r$.cells <- cells
      } else {
        r$.name <- ""
        r$.label <- ""
        r$.cells <- list()
      }
      rows_out[[length(rows_out) + 1L]] <- r
    }
  }
  # columns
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
  nmc <- vapply(cols, `[[`, "", "name")
  if (anyDuplicated(nmc)) {
    abort_unsupported(paste0(
      "PROC TRANSPOSE output variable name collision (",
      nmc[duplicated(nmc)][1],
      ")"
    ))
  }
  data <- lapply(cols, function(c) {
    v <- lapply(rows_out, function(r) {
      if (c$name %in% sp$by || c$name %in% sp$copy) {
        return(r[[c$name]])
      }
      if (c$name == tolower(sp$name)) {
        return(r$.name)
      }
      if (has_label && c$name == tolower(sp$label)) {
        return(r$.label)
      }
      r$.cells[[c$name]]
    })
    if (c$char) {
      vapply(v, function(x) if (is.null(x)) "" else as.character(x), "")
    } else {
      vapply(v, function(x) if (is.null(x)) NA_real_ else as.numeric(x), 1)
    }
  })
  names(data) <- nmc
  data <- tibble::as_tibble(data)
  res <- proc_out_options(data, proc_out_meta(cols), sp$out_opts, sp$line)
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
#' sas_out(res)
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
#' its product is the OUT= data set, which [sas_out()] gives.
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
#' @return A `sasonr_proc_result`: [sas_out()] the OUT= data set (with the
#'   label, format and length of each variable as column attributes),
#'   [sas_log()] the messages (the WARNING of a duplicate ID value with
#'   `let = TRUE`), `res$call` the call. PROC TRANSPOSE writes no ODS table
#'   and no listing, so `as_tibble()` and `sas_tables()` have no table to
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
#' sas_out(res)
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
