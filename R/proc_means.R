# PROC MEANS / PROC SUMMARY: parser, translation and run-time engine.
#
# Statistics are computed in R from the observation values, frequencies and
# weights (grouped sequential sums through collapse::fsum()); the output data sets have the OUTPUT OUT=
# layout (_TYPE_ / _FREQ_ / _STAT_ or named statistics) and the listing the
# layout of the printed MEANS table.

# fmt: skip
means_stat_names <- c(
  "n", "nmiss", "mean", "std", "var", "min", "max", "range", "sum", "uss", "css", "stderr", "cv",
  "median", "p50", "q1", "p25", "q3", "p75", "qrange", "p1", "p5", "p10", "p20", "p30", "p40",
  "p60", "p70", "p80", "p90", "p95", "p99", "mode", "lclm", "uclm", "clm", "t", "prt", "sumwgt",
  "skew", "kurt"
)
means_stat_alias <- c(stddev = "std", probt = "prt", skewness = "skew", kurtosis = "kurt")

means_canon_stat <- function(kw) {
  kw <- tolower(kw)
  if (kw %in% names(means_stat_alias)) {
    kw <- unname(means_stat_alias[kw])
  }
  if (kw %in% means_stat_names) kw else NA_character_
}

# Heading parts in the listing (SAS split points) and AUTONAME suffixes.
means_stat_heading <- function(s, alpha = 0.05) {
  pct <- paste0(format_pct_level(alpha), "%")
  switch(
    s,
    n = "N",
    nmiss = c("N", "Miss"),
    mean = "Mean",
    std = "Std Dev",
    var = "Variance",
    min = "Minimum",
    max = "Maximum",
    range = "Range",
    sum = "Sum",
    uss = "USS",
    css = "Corrected SS",
    stderr = "Std Error",
    cv = c("Coeff of", "Variation"),
    median = "Median",
    p50 = "50th Pctl",
    q1 = c("Lower", "Quartile"),
    p25 = "25th Pctl",
    q3 = c("Upper", "Quartile"),
    p75 = "75th Pctl",
    qrange = c("Quartile", "Range"),
    p1 = "1st Pctl",
    p5 = "5th Pctl",
    p10 = "10th Pctl",
    p20 = "20th Pctl",
    p30 = "30th Pctl",
    p40 = "40th Pctl",
    p60 = "60th Pctl",
    p70 = "70th Pctl",
    p80 = "80th Pctl",
    p90 = "90th Pctl",
    p95 = "95th Pctl",
    p99 = "99th Pctl",
    mode = "Mode",
    lclm = c(paste("Lower", pct), "CL for Mean"),
    uclm = c(paste("Upper", pct), "CL for Mean"),
    t = "t Value",
    prt = "Pr > |t|",
    sumwgt = "Sum Wgts",
    skew = "Skewness",
    kurt = "Kurtosis"
  )
}

format_pct_level <- function(alpha) {
  if (is.na(alpha)) {
    return(".")
  }
  v <- (1 - alpha) * 100
  if (abs(v - round(v)) < 1e-9) display_fixed(v, 0L) else sub("0+$", "", display_fixed(v, 4L))
}

means_autoname <- c(
  n = "N",
  nmiss = "NMiss",
  mean = "Mean",
  std = "StdDev",
  var = "Var",
  min = "Min",
  max = "Max",
  range = "Range",
  sum = "Sum",
  uss = "USS",
  css = "CSS",
  stderr = "StdErr",
  cv = "CV",
  median = "Median",
  p50 = "P50",
  q1 = "Q1",
  p25 = "P25",
  q3 = "Q3",
  p75 = "P75",
  qrange = "QRange",
  p1 = "P1",
  p5 = "P5",
  p10 = "P10",
  p20 = "P20",
  p30 = "P30",
  p40 = "P40",
  p60 = "P60",
  p70 = "P70",
  p80 = "P80",
  p90 = "P90",
  p95 = "P95",
  p99 = "P99",
  mode = "Mode",
  lclm = "LCLM",
  uclm = "UCLM",
  t = "t",
  prt = "Probt",
  sumwgt = "SumWgt",
  skew = "Skew",
  kurt = "Kurt"
)

# Parser ------------------------------------------------------------------------

parse_proc_means <- function(p, line, pname) {
  advance(p)
  start <- p$pos
  opts <- parse_means_options(p, line, pname)
  # the text of the options (the R call of the step, proc_api.R)
  opt_text <- if (p$pos > start) tok_render(p, start, p$pos - 1L)
  advance(p)
  body <- proc_parse_body(p, pname, parse_means_stmt)
  list(
    type = "proc",
    name = pname,
    line = line,
    options = opts,
    stmts = body$stmts,
    titles = body$titles,
    opt_text = opt_text
  )
}

# The options of the PROC MEANS / SUMMARY statement, up to its semicolon.
parse_means_options <- function(p, line, pname) {
  opts <- list(stats = character())
  stat_parts <- list()
  n_stat <- 0L
  while (tk_type(p) != "semi") {
    if (at_eof(p)) {
      abort_syntax(paste("missing semicolon after PROC", toupper(pname)), line)
    }
    if (tk_type(p) != "name") {
      abort_syntax(paste("unexpected", tok_desc(p), "in PROC", toupper(pname)), line)
    }
    o <- tk_low(p)
    oline <- tk_line(p)
    if (is_op(p, "=", 1L)) {
      advance(p, 2L)
      if (o == "data") {
        opts$data <- parse_ds_ref(p, "input")
        next
      }
      if (o %in% c("maxdec", "fw", "alpha", "pctldef", "qntldef")) {
        v <- parse_opt_number(p, oline, int = o != "alpha")
      } else {
        v <- parse_opt_value(p, o, oline)
      }
      switch(
        o,
        maxdec = {
          if (v < 0) {
            # a negative MAXDEC= is ignored with a WARNING (the default BEST formats)
            opts$warnings <- c(
              opts$warnings,
              "WARNING: NDec value is inappropriate, BEST format will be used."
            )
            opts$maxdec <- NULL
          } else {
            if (v > 8) {
              abort_syntax("MAXDEC= must be 0 to 8", oline)
            }
            opts$maxdec <- as.integer(v)
          }
        },
        fw = {
          opts$fw <- as.integer(v)
        },
        alpha = {
          if (v <= 0 || v >= 1) {
            # out of range: a WARNING, and the confidence limits are missing
            opts$warnings <- c(
              opts$warnings,
              "WARNING: Invalid ALPHA value provided.  Confidence limits will be missing.  Valid range: 0 < ALPHA < 1."
            )
            v <- NA_real_
          }
          opts$alpha <- v
        },
        vardef = {
          v <- tolower(v)
          if (v == "wgt") {
            v <- "weight"
          }
          if (!v %in% c("df", "n", "wdf", "weight")) {
            abort_syntax(paste0("Invalid VARDEF= value ", toupper(v)), oline)
          }
          opts$vardef <- v
        },
        pctldef = ,
        qntldef = {
          opts$qntldef <- as.integer(v)
          if (!opts$qntldef %in% 1:5) abort_syntax("QNTLDEF= must be 1 to 5", oline)
        },
        qmethod = if (tolower(v) != "os") {
          abort_unsupported(paste0("PROC ", toupper(pname), " QMETHOD=", toupper(v)), oline)
        },
        order = {
          v <- tolower(v)
          if (v == "unformatted") {
            v <- "internal"
          }
          if (!v %in% c("internal", "formatted", "freq", "data")) {
            abort_syntax(paste0("Invalid ORDER= value ", toupper(v)), oline)
          }
          opts$order <- v
        },
        abort_unsupported(paste0("PROC ", toupper(pname), " option ", toupper(o), "="), oline)
      )
      next
    }
    st <- means_canon_stat(o)
    if (!is.na(st)) {
      stat_parts[[n_stat <- n_stat + 1L]] <- if (st == "clm") c("lclm", "uclm") else st
      if (st == "clm") {
        opts$clm <- TRUE
      }
      if (st == "lclm") {
        opts$lclm_kw <- TRUE
      }
      if (st == "uclm") opts$uclm_kw <- TRUE
    } else if (
      o %in%
        c(
          "noprint",
          "print",
          "nway",
          "missing",
          "descending",
          "nonobs",
          "exclnpwgt",
          "idmin",
          "threads",
          "nothreads",
          "notrap",
          "stackodsoutput"
        )
    ) {
      opts[[o]] <- TRUE
    } else {
      if (pname == "means") {
        proc_option_error("means", p)
      }
      abort_unsupported(paste0("PROC ", toupper(pname), " option ", toupper(o)), oline)
    }
    advance(p)
  }
  if (n_stat) {
    opts$stats <- unlist(stat_parts, use.names = FALSE)
  }
  opts
}

# One statement of a PROC MEANS / SUMMARY step (proc_parse_body()).
parse_means_stmt <- function(p, kw, sline) {
  switch(
    kw,
    var = parse_items_stmt(p, "var"),
    id = parse_items_stmt(p, "id"),
    class = parse_means_class(p),
    by = parse_by(p),
    where = parse_where(p),
    freq = ,
    weight = {
      s <- parse_items_stmt(p, kw)
      if (length(s$items) != 1 || s$items[[1]]$kind != "name") {
        abort_syntax(paste("expected one variable in the", toupper(kw), "statement"), sline)
      }
      s
    },
    types = parse_means_types(p),
    ways = {
      advance(p)
      w <- list()
      n_w <- 0L
      while (tk_type(p) == "num" || (is_op(p, "-") && tk_type(p, 1L) == "num")) {
        w[[n_w <- n_w + 1L]] <- as.integer(parse_opt_number(p, sline))
      }
      w <- as.integer(unlist(w, use.names = FALSE))
      expect_semi(p, "WAYS")
      list(stmt = "ways", ways = w, line = sline)
    },
    output = parse_means_output(p),
    format = parse_format_stmt(p),
    label = parse_label(p),
    attrib = parse_attrib(p),
    abort_syntax(
      "Statement is not valid or it is used out of proper order. (ERROR 180-322)",
      sline,
      tk_col(p),
      tk_val(p)
    )
  )
}

parse_means_class <- function(p) {
  line <- tk_line(p)
  advance(p)
  items <- list()
  n_items <- 0L
  while (tk_type(p) == "name") {
    items[[n_items <- n_items + 1L]] <- parse_varlist_item(p)
  }
  o <- list()
  if (is_op(p, "/")) {
    advance(p)
    while (tk_type(p) == "name") {
      k <- tk_low(p)
      if (is_op(p, "=", 1L)) {
        advance(p, 2L)
        v <- tolower(parse_opt_value(p, k, line))
        if (k != "order") {
          abort_unsupported(paste0("CLASS option ", toupper(k), "="), line)
        }
        if (v == "unformatted") {
          v <- "internal"
        }
        if (!v %in% c("internal", "formatted", "freq", "data")) {
          abort_syntax(paste0("Invalid ORDER= value ", toupper(v)), line)
        }
        o$order <- v
        next
      }
      if (k %in% c("missing", "descending", "ascending")) {
        o[[k]] <- TRUE
      } else {
        abort_unsupported(paste0("CLASS option ", toupper(k)), line)
      }
      advance(p)
    }
  }
  expect_semi(p, "CLASS")
  list(stmt = "class", items = items, opts = o, line = line)
}

# TYPES a a*b (a b)*c () ;  ->  list of character vectors of variable names
parse_means_types <- function(p) {
  line <- tk_line(p)
  advance(p)
  # one factor: a name or a parenthesised list of names (possibly empty)
  factor <- function() {
    if (tk_type(p) == "lparen") {
      advance(p)
      nm <- list()
      n_nm <- 0L
      while (tk_type(p) == "name") {
        nm[[n_nm <- n_nm + 1L]] <- tk_low(p)
        advance(p)
      }
      nm <- as.character(unlist(nm, use.names = FALSE))
      expect_type(p, "rparen", "')'")
      if (length(nm) == 0) {
        return(list(character()))
      }
      return(as.list(nm))
    }
    if (tk_type(p) != "name") {
      abort_syntax(paste("unexpected", tok_desc(p), "in TYPES"), line)
    }
    nm <- tk_low(p)
    advance(p)
    list(nm)
  }
  out <- list()
  n_out <- 0L
  while (tk_type(p) != "semi") {
    terms <- factor()
    while (is_op(p, "*")) {
      advance(p)
      f <- factor()
      terms <- vctrs::list_unchop(
        lapply(terms, function(a) lapply(f, function(b) c(a, b))),
        ptype = list(),
        name_spec = rlang::zap()
      )
    }
    out[[n_out <- n_out + 1L]] <- terms
  }
  out <- vctrs::list_unchop(out, ptype = list(), name_spec = rlang::zap())
  advance(p)
  list(stmt = "types", types = out, line = line)
}

parse_means_output <- function(p) {
  line <- tk_line(p)
  advance(p)
  out <- list(stmt = "output", specs = list(), line = line, opts = list())
  n_specs <- 0L
  while (tk_type(p) == "name") {
    kw <- tk_low(p)
    sline <- tk_line(p)
    if (kw == "out" && is_op(p, "=", 1L)) {
      advance(p, 2L)
      start <- p$pos
      out$out <- parse_ds_ref(p, "output")
      # the text of a reference with options (sas_means_output(), proc_api.R)
      if (length(out$out$options)) {
        out$out$text <- tok_render(p, start, p$pos - 1L)
      }
      next
    }
    if (kw %in% c("idgroup", "maxid", "minid")) {
      abort_unsupported(paste0("OUTPUT ", toupper(kw)), sline)
    }
    st <- means_canon_stat(kw)
    if (is.na(st)) {
      abort_syntax(
        paste0("Statistic keyword ", toupper(kw), " is not valid in the OUTPUT statement"),
        sline
      )
    }
    if (st == "clm") {
      abort_syntax("CLM is not valid in the OUTPUT statement; use LCLM= and UCLM=", sline)
    }
    advance(p)
    vars <- NULL
    if (tk_type(p) == "lparen") {
      advance(p)
      vars <- list()
      n_vars <- 0L
      while (tk_type(p) == "name") {
        vars[[n_vars <- n_vars + 1L]] <- parse_varlist_item(p)
      }
      expect_type(p, "rparen", "')'")
    }
    if (!is_op(p, "=")) {
      abort_syntax(paste0("expected '=' after ", toupper(kw), " in the OUTPUT statement"), sline)
    }
    advance(p)
    names <- list()
    disp <- list()
    n_names <- 0L
    while (tk_type(p) == "name" && !is_op(p, "=", 1L) && tk_type(p, 1L) != "lparen") {
      n_names <- n_names + 1L
      names[[n_names]] <- tk_low(p)
      disp[[n_names]] <- tk_val(p)
      advance(p)
    }
    names <- as.character(unlist(names, use.names = FALSE))
    disp <- as.character(unlist(disp, use.names = FALSE))
    out$specs[[n_specs <- n_specs + 1L]] <- list(
      stat = st,
      vars = vars,
      names = names,
      disp = disp,
      line = sline
    )
  }
  if (is_op(p, "/")) {
    advance(p)
    while (tk_type(p) == "name") {
      k <- tk_low(p)
      if (!k %in% c("autoname", "autolabel", "noinherit", "inherit", "keeplen", "levels", "ways")) {
        abort_unsupported(paste0("OUTPUT option ", toupper(k)), line)
      }
      out$opts[[k]] <- TRUE
      advance(p)
    }
  }
  expect_semi(p, "OUTPUT")
  out
}

# Translation -------------------------------------------------------------------

# (the step itself: translate_proc_form(), proc_form.R)

# The OUTPUT data sets of a PROC MEANS / SUMMARY computation `spec` as the
# translation knows them (registry `form$outputs`): list(names, meta,
# warnings).
means_form_outputs <- function(spec) {
  outputs <- spec$outputs
  outs <- vapply(outputs, `[[`, "", "name")
  # the layouts proc_plan() gives (KEEP=/DROP=/RENAME= of each OUTPUT data set
  # applied), so that a translation without a run (sas_translate(),
  # sas_script()) gives the following steps the variables the data set
  # will have
  ir <- means_ir_of(spec)
  lay <- proc_plan(ir, layout_of_info(spec$info))
  static_meta <- lapply(seq_along(outputs), function(k) layout_meta(lay[[k]]))
  names(static_meta) <- outs
  # the WARNINGs of KEEP=/DROP=/RENAME= on the OUTPUT data sets
  warns <- vctrs::list_unchop(
    lapply(outputs, function(x) {
      if (length(x$ds_opts) == 0) {
        return(character())
      }
      ds_out_plan(means_out_layout(spec, x)$meta$vars, x$ds_opts, x$name, x$line)$warnings
    }),
    ptype = character(),
    name_spec = rlang::zap()
  )
  list(names = outs, meta = static_meta, warnings = warns)
}

# The computation spec of a PROC MEANS / SUMMARY step (shared by the
# translator and the procedure form sas_proc_means()): list(spec, inp, warnings).
means_step_spec <- function(step, meta, last) {
  pname <- step$name
  o <- step$options
  inp <- proc_input(step, meta, last)
  st <- inp$st
  proc_apply_attr_stmts(step$stmts, st)
  of <- function(kind) Filter(function(s) identical(s$stmt, kind), step$stmts)
  vars_in <- inp$ds$out_names
  num_vars <- vars_in[vapply(
    vars_in,
    function(v) !identical(st$info[[v]]$type, "char"),
    logical(1)
  )]

  class_stmts <- of("class")
  class <- character()
  class_opts <- list()
  for (s in class_stmts) {
    vs <- proc_resolve(s$items, st, s$line)
    for (v in vs) {
      class <- c(setdiff(class, v), v)
      class_opts[[v]] <- s$opts
    }
  }
  by_stmts <- of("by")
  by <- if (length(by_stmts) > 0) by_stmts[[length(by_stmts)]] else NULL
  if (!is.null(by)) {
    miss <- setdiff(by$vars, vars_in)
    if (length(miss) > 0) {
      abort_runtime(paste0("Variable ", toupper(miss[1]), " not found."), by$line)
    }
  }
  one_var <- function(kind) {
    s <- of(kind)
    if (length(s) == 0) {
      return(NULL)
    }
    v <- proc_resolve(s[[length(s)]]$items, st, s[[length(s)]]$line)
    if (identical(st$info[[v]]$type, "char")) {
      abort_runtime(
        paste0("Variable ", toupper(v), " in list does not match type prescribed for this list."),
        s[[1]]$line
      )
    }
    v
  }
  freq <- one_var("freq")
  weight <- one_var("weight")
  ids <- unique(vctrs::list_unchop(
    lapply(of("id"), function(s) proc_resolve(s$items, st, s$line)),
    ptype = character(),
    name_spec = rlang::zap()
  ))
  var_stmts <- of("var")
  vars <- character()
  if (length(var_stmts) > 0) {
    vars <- vctrs::list_unchop(
      lapply(var_stmts, function(s) proc_resolve(s$items, st, s$line)),
      ptype = character(),
      name_spec = rlang::zap()
    )
    for (v in vars) {
      if (identical(st$info[[v]]$type, "char")) {
        abort_runtime(
          paste0("Variable ", toupper(v), " in list does not match type prescribed for this list."),
          var_stmts[[1]]$line
        )
      }
    }
  }
  # a VAR list that matches nothing (e.g. an unmatched prefix) analyses the default set
  if (length(vars) == 0) {
    vars <- setdiff(num_vars, c(by$vars, class, freq, weight, ids))
  }
  vars <- unique(vars)
  types_stmts <- of("types")
  ways_stmts <- of("ways")
  types <- NULL
  if (length(types_stmts) > 0) {
    types <- list()
    n_types <- 0L
    for (s in types_stmts) {
      for (t in s$types) {
        bad <- setdiff(t, class)
        if (length(bad) > 0) {
          abort_runtime(
            paste0(
              "Variable ",
              toupper(bad[1]),
              " in the TYPES statement is not a CLASS variable."
            ),
            s$line
          )
        }
        types[[n_types <- n_types + 1L]] <- t
      }
    }
  }
  ways <- vctrs::list_unchop(
    lapply(ways_stmts, `[[`, "ways"),
    ptype = integer(),
    name_spec = rlang::zap()
  )
  # a negative way value is ignored with a WARNING
  neg_ways <- ways[ways < 0]
  if (length(neg_ways)) {
    o$warnings <- c(
      o$warnings,
      paste0("WARNING: The way value ", neg_ways, " is out of range and will be ignored.")
    )
  }
  ways <- ways[ways >= 0]
  for (w in ways) {
    if (w > length(class)) abort_syntax("WAYS value out of range", ways_stmts[[1]]$line)
  }

  stats <- unique(o$stats)
  printing <- if (pname == "summary") isTRUE(o$print) else !isTRUE(o$noprint)
  if (!printing && length(of("output")) == 0 && pname == "summary") {
    abort_runtime(
      "Neither the PRINT option nor a valid output statement has been given.",
      step$line
    )
  }
  if (length(stats) == 0) {
    stats <- c("n", "mean", "std", "min", "max")
  }
  # The panel layout is implemented in means_listing() except the heading
  # split for a narrow FW=: below the default field width multi-word headings
  # are split again ("Std Error" -> "Std"/"Error") and single words are
  # abbreviated ("Minimum" -> "Min", "Coefficient of Variation" -> "Coeff of"/
  # "Variation"), which sasonr does not support.  Ten or more statistics are
  # split into panels.
  if (printing && !is.null(o$fw) && o$fw < 12L) {
    abort_unsupported(
      "PROC MEANS listing with FW= below the default 12 (re-split and abbreviated column headings are not supported)",
      step$line
    )
  }
  vardef <- o$vardef %||% "df"
  ci_stats <- intersect(stats, c("stderr", "t", "prt", "lclm", "uclm"))

  outputs <- lapply(of("output"), function(s) {
    if (is.null(s$out)) {
      abort_unsupported("OUTPUT statement without OUT= (DATAn naming)", s$line)
    }
    specs <- lapply(s$specs, function(sp) {
      if (!is.null(sp$vars)) {
        sv <- proc_resolve(sp$vars, st, sp$line)
        bad <- setdiff(sv, vars)
        if (length(bad) > 0) {
          abort_runtime(
            paste0(
              "Variable ",
              toupper(bad[1]),
              " in the OUTPUT statement is not an analysis variable."
            ),
            sp$line
          )
        }
      } else {
        sv <- vars
      }
      if (length(sp$names) > length(sv)) {
        abort_syntax("Too many names in the OUTPUT statement", sp$line)
      }
      list(stat = sp$stat, vars = sv, names = sp$names, disp = sp$disp)
    })
    if (isTRUE(s$opts$levels) || isTRUE(s$opts$ways)) {
      abort_unsupported("OUTPUT options LEVELS / WAYS", s$line)
    }
    list(
      name = s$out$name,
      ds_opts = s$out$options,
      specs = specs,
      opts = s$opts,
      line = s$line,
      two_sided = any(vapply(specs, function(sp) sp$stat == "lclm", TRUE)) &&
        any(vapply(specs, function(sp) sp$stat == "uclm", TRUE))
    )
  })
  if (
    length(vars) == 0 &&
      (printing || any(vapply(outputs, function(x) length(x$specs) > 0 || TRUE, TRUE)))
  ) {
    if (length(outputs) > 0 || printing) {
      abort_runtime(
        "No analysis variables are available (no numeric variables in the VAR list)",
        step$line
      )
    }
  }
  if (!is.null(o$alpha) && is.na(o$alpha) && length(outputs) > 0) {
    abort_unsupported("OUTPUT statement with an ALPHA= value outside 0 < ALPHA < 1", step$line)
  }
  info <- proc_var_info(st, unique(c(vars, class, by$vars, freq, weight, ids)))
  cls <- lapply(class, function(v) {
    co <- class_opts[[v]]
    list(
      name = v,
      missing = isTRUE(co$missing) || isTRUE(o$missing),
      order = co$order %||% o$order %||% "internal",
      descending = isTRUE(co$descending)
    )
  })
  spec <- list(
    pname = pname,
    line = step$line,
    data = inp$ds$name,
    print = printing,
    stats = stats,
    vars = vars,
    class = cls,
    by = by$vars,
    by_desc = by$descending,
    freq = freq,
    weight = weight,
    ids = ids,
    types = types,
    ways = ways,
    nway = isTRUE(o$nway),
    info = info,
    descendtypes = isTRUE(o$descending),
    maxdec = o$maxdec,
    fw = o$fw %||% 12L,
    alpha = o$alpha %||% 0.05,
    vardef = vardef,
    qntldef = o$qntldef %||% 5L,
    exclnpwgt = isTRUE(o$exclnpwgt),
    nonobs = isTRUE(o$nonobs),
    idmin = isTRUE(o$idmin),
    stackodsoutput = isTRUE(o$stackodsoutput),
    two_sided = isTRUE(o$clm) || (isTRUE(o$lclm_kw) && isTRUE(o$uclm_kw)),
    outputs = outputs
  )
  means_stat_gate(spec, step$line)
  # (the IR the spec declares: validated here for both the SAS step and the
  # R call)
  means_ir_of(spec)
  list(spec = spec, inp = inp, warnings = o$warnings)
}

# Every statistic the step computes (printed table and OUTPUT data sets) is
# checked against the PROC statistics registry (proc_stats_registry.R).
means_stat_gate <- function(spec, line) {
  out_stats <- lapply(spec$outputs, function(o) {
    st <- vapply(o$specs, `[[`, "", "stat")
    if (length(st)) st else c("n", "min", "max", "mean", "std")
  })
  stats <- c(
    if (spec$print) spec$stats else character(),
    unlist(out_stats, use.names = FALSE)
  )
  if ("clm" %in% stats) {
    stats <- c(setdiff(stats, "clm"), "lclm", "uclm")
  }
  qstats <- c(
    "median",
    "p50",
    "q1",
    "p25",
    "q3",
    "p75",
    "qrange",
    "p1",
    "p5",
    "p10",
    "p20",
    "p30",
    "p40",
    "p60",
    "p70",
    "p80",
    "p90",
    "p95",
    "p99"
  )
  vstats <- c(
    "std",
    "var",
    "stderr",
    "cv",
    "css",
    "uss",
    "skew",
    "kurt",
    "t",
    "prt",
    "lclm",
    "uclm"
  )
  # a statistic must be supported under every condition that applies
  for (s in unique(stats)) {
    conds <- c(
      if (!is.null(spec$weight)) "weight",
      if (!is.null(spec$freq)) "freq",
      if (isTRUE(spec$exclnpwgt)) "exclnpwgt",
      if (s %in% qstats && !identical(as.integer(spec$qntldef), 5L)) "qntldef",
      if (s %in% vstats && !identical(spec$vardef, "df")) "vardef"
    )
    for (cond in if (length(conds)) conds else "default") {
      proc_stat_check(spec$pname, switch(s, skew = "skewness", kurt = "kurtosis", s), line, cond)
    }
  }
  invisible()
}

# Run time ------------------------------------------------------------------------

# The TITLE lines of a procedure's output: the paging of the listing writes
# them and a blank line at the top of every page.
#' TITLE lines of a procedure's listing (none when the procedure writes no
#' listing)
#' @param titles The TITLE lines.
#' @param lst The listing lines of the procedure.
#' @export
#' @keywords internal
sas_rt_titles_once <- function(titles, lst) {
  if (length(lst) == 0) {
    return(character())
  }
  # the TITLE lines head every page of the listing (lst_paginate())
  lst_c(lst_title_mark(titles), lst)
}

# Quantile of sorted values `x` (frequencies already expanded) by QNTLDEF.
means_quantile <- function(x, p, def = 5L) {
  n <- length(x)
  if (n == 0) {
    return(NA_real_)
  }
  if (p <= 0) {
    return(x[1])
  }
  if (p >= 1) {
    return(x[n])
  }
  fuzz <- 1e-9
  if (def == 4L) {
    np <- (n + 1) * p
  } else {
    np <- n * p
  }
  j <- floor(np + fuzz)
  g <- np - j
  if (abs(g) < fuzz) {
    g <- 0
  }
  at <- function(k) x[min(max(k, 1L), n)]
  switch(
    as.character(def),
    "1" = (1 - g) * at(j) + g * at(j + 1L),
    "2" = {
      if (abs(g - 0.5) < fuzz) {
        if (j %% 2 == 0) at(j) else at(j + 1L)
      } else {
        at(round(np))
      }
    },
    "3" = if (g == 0) at(j) else at(j + 1L),
    "4" = if (j < 1) {
      x[1]
    } else if (j >= n) {
      x[n]
    } else {
      (1 - g) * at(j) + g * at(j + 1L)
    },
    # SAS 9.4 interpolates x[j] + gamma * (x[j+1] - x[j]) with gamma 1 or 1/2,
    # so a quantile that falls on x[j+1] can differ from it in the last bits
    "5" = if (j < 1) {
      x[1]
    } else if (j >= n) {
      x[n]
    } else {
      at(j) + (if (g == 0) 0.5 else 1) * (at(j + 1L) - at(j))
    }
  )
}

# Weighted percentile (SAS definition when a WEIGHT variable is used).
means_wquantile <- function(x, w, p) {
  keep <- w > 0
  x <- x[keep]
  w <- w[keep]
  if (length(x) == 0) {
    return(NA_real_)
  }
  o <- order(x)
  x <- x[o]
  w <- w[o]
  W <- sum(w)
  if (p <= 0) {
    return(x[1])
  }
  if (p >= 1) {
    return(x[length(x)])
  }
  cw <- cumsum(w)
  target <- p * W
  eq <- which(abs(cw - target) <= 1e-9 * W)
  if (length(eq) > 0 && eq[1] < length(x)) {
    return((x[eq[1]] + x[eq[1] + 1L]) / 2)
  }
  x[which(cw > target + 1e-9 * W)[1]]
}

pctl_of <- function(s) {
  switch(
    s,
    median = ,
    p50 = 0.5,
    q1 = ,
    p25 = 0.25,
    q3 = ,
    p75 = 0.75,
    as.numeric(substring(s, 2L)) / 100
  )
}

# Statistics of one analysis variable in one cell. `x` values, `f` integer
# frequencies (>= 1), `w` weights (NULL when there is no WEIGHT statement).
means_cell_stats <- function(x, f, w, stats, sp, two_sided) {
  miss <- is.na(x)
  out <- stats::setNames(rep(NA_real_, length(stats)), stats)
  if (!is.null(w)) {
    use_w <- !is.na(w)
    if (sp$exclnpwgt) {
      use_w <- use_w & w > 0
    }
    x <- x[use_w]
    f <- f[use_w]
    miss <- miss[use_w]
    w <- pmax(w[use_w], 0)
  }
  nmiss <- sum(f[miss])
  xv <- x[!miss]
  fv <- f[!miss]
  w_used <- if (is.null(w)) NULL else w[!miss]
  wv <- w_used %||% rep(1, length(xv))
  n <- sum(fv)
  wf <- wv * fv
  val <- list(n = n, nmiss = nmiss)
  if (n > 0) {
    # Moment statistics: the moment kernel (stats_exact.R, stats_moments()
    # with the PROC MEANS derivation, also with FREQ and WEIGHT).  It fails
    # loud outside its supported domain (magnitudes, intermediate overflow or
    # underflow, nearly constant data, the STD cut-off region).
    k <- stats_moments(
      xv,
      "means",
      freq = if (is.null(sp$freq)) NULL else fv,
      weight = w_used,
      vardef = sp$vardef,
      need = stats
    )
    sw <- k$W
    val$sumwgt <- sw
    val$sum <- k$sum
    # the sign of zero: SUM and MEAN are always +0, MIN / MAX keep the sign of
    # the first value of the group on ties
    if (!is.na(val$sum[1]) && val$sum[1] == 0) {
      val$sum <- 0
    }
    val$min <- xv[which(xv == min(xv))[1L]]
    val$max <- xv[which(xv == max(xv))[1L]]
    val$range <- val$max - val$min
    for (s in c("mean", "css", "uss", "var", "std", "stderr", "cv", "skew", "kurt")) {
      val[[s]] <- k[[s]]
    }
    if (!is.na(val$mean[1]) && val$mean[1] == 0) {
      val$mean <- 0
    }
    if (!is.na(val$stderr)) {
      df <- n - 1
      # T is capped at +-99999.99 (and PRT is computed from the capped value)
      val$t <- if (val$stderr > 0) {
        max(min(val$mean / val$stderr, 99999.99), -99999.99)
      } else {
        NA_real_
      }
      val$prt <- if (!is.na(val$t)) 2 * stats::pt(-abs(val$t), df) else NA_real_
      a <- sp$alpha
      q2 <- stats::qt(1 - a / 2, df)
      q1 <- stats::qt(1 - a, df)
      val$lclm2 <- val$mean - q2 * val$stderr
      val$uclm2 <- val$mean + q2 * val$stderr
      val$lclm1 <- val$mean - q1 * val$stderr
      val$uclm1 <- val$mean + q1 * val$stderr
      val$lclm <- if (two_sided) val$lclm2 else val$lclm1
      val$uclm <- if (two_sided) val$uclm2 else val$uclm1
    }
    q_stats <- intersect(
      stats,
      c(
        "median",
        "p50",
        "q1",
        "p25",
        "q3",
        "p75",
        "qrange",
        "p1",
        "p5",
        "p10",
        "p20",
        "p30",
        "p40",
        "p60",
        "p70",
        "p80",
        "p90",
        "p95",
        "p99"
      )
    )
    if (length(q_stats) > 0 || "mode" %in% stats) {
      o <- order(xv)
      xs <- rep(xv[o], fv[o])
      qf <- function(pp) {
        if (!is.null(w)) means_wquantile(xv, wf, pp) else means_quantile(xs, pp, sp$qntldef)
      }
      for (s in setdiff(q_stats, "qrange")) {
        val[[s]] <- qf(pctl_of(s))
      }
      if ("qrange" %in% stats) {
        val$qrange <- qf(0.75) - qf(0.25)
      }
      if ("mode" %in% stats) {
        r <- rle(xs)
        mx <- max(r$lengths)
        # the value of a run is its first observation (0 and -0 tie; the first is kept)
        k <- which(r$lengths == mx)[1]
        val$mode <- if (mx > 1 || length(r$values) == 1) {
          xs[sum(r$lengths[seq_len(k - 1L)]) + 1L]
        } else {
          NA_real_
        }
      }
      # the sign of a zero quantile of data with both 0 and -0 is not supported
      if (
        any(xv == 0 & 1 / xv < 0) && any(unlist(val[c(setdiff(q_stats, "qrange"), "mode")]) %in% 0)
      ) {
        abort_unsupported(
          "PROC MEANS quantile of 0 for data that contain both 0 and -0 (sign of the result not determined)"
        )
      }
    }
  }
  if (any(c("lclm", "uclm") %in% stats)) {
    stats[length(stats) + seq_len(4L)] <- c("lclm1", "uclm1", "lclm2", "uclm2")
    out <- stats::setNames(rep(NA_real_, length(stats)), stats)
  }
  for (s in stats) {
    if (!is.null(val[[s]])) out[[s]] <- as.numeric(val[[s]])
  }
  # NaN or an infinite value is an arithmetic accident, never a SAS missing value
  stats_finite_check(out, "a PROC MEANS statistic", nan = TRUE)
  out
}

# Level table of one CLASS variable within a BY group.  ORDER=FREQ: descending
# count, tied levels in the order of their first row (data order); ties under
# ORDER=FREQ DESCENDING are not supported and fail loud.
means_class_levels <- function(x, f, cl, info, proc = "MEANS") {
  key <- proc_group_key(x, info)
  u <- unique(key)
  first <- match(u, key)
  grp <- match(key, u)
  # representative value: the lowest internal value of the group (one stable
  # sort of all values: the first index of each group in that order is the
  # lowest value, ties at the first row, as sorting each group alone)
  o <- proc_internal_order(x)
  head_of <- !duplicated(grp[o])
  rep_idx <- integer(length(u))
  rep_idx[grp[o][head_of]] <- o[head_of]
  rep_val <- x[rep_idx]
  ord <- switch(
    cl$order,
    internal = proc_internal_order(rep_val),
    data = order(first),
    formatted = class_formatted_order(rep_val, info, proc),
    freq = {
      cnt <- vapply(split(f, factor(grp, levels = seq_along(u))), sum, 1)
      if (cl$descending && anyDuplicated(cnt)) {
        abort_unsupported(paste("PROC", proc, "ORDER=FREQ DESCENDING with tied counts"))
      }
      order(-cnt, first)
    }
  )
  if (cl$descending) {
    ord <- rev(ord)
  }
  list(keys = u[ord], values = rep_val[ord], key = key)
}

# ORDER=FORMATTED: the levels sorted by their formatted text.  A numeric value
# without a format is written with BEST12., right-aligned, and TABULATE sorts
# that text with its leading blanks (9 before -1 before 10).  Where the
# alignment changes the order (texts of different lengths), the other
# built-in numeric formats and PROC MEANS / SUMMARY are not supported and
# fail loud.
class_formatted_order <- function(v, info, proc) {
  txt <- proc_value_text(v, info)
  builtin <- is.numeric(v) && (is.null(info$fmt) || is.null(user_fmt(info$fmt$name, FALSE)))
  if (builtin && length(unique(nchar(txt))) > 1L) {
    best <- is.null(info$fmt) || identical(info$fmt$name, "best")
    if (!identical(proc, "TABULATE") || !best) {
      abort_unsupported(paste0(
        "PROC ",
        proc,
        " ORDER=FORMATTED on numeric values whose formatted text differs in length",
        if (!is.null(info$fmt)) paste0(" (format ", info$fmt$text, ")")
      ))
    }
    txt <- sas_fmt_apply(v, info$fmt)
  }
  order(txt, method = "radix")
}

# The class-variable subsets (as logical masks over `class`) for each _TYPE_.
means_type_vars <- function(type, k) {
  if (k == 0) {
    return(logical())
  }
  bits <- rev(as.integer(intToBits(type))[seq_len(k)])
  bits == 1L
}

means_types_wanted <- function(sp, k, for_print) {
  all_max <- 2^k - 1
  if (sp$nway) {
    return(all_max)
  }
  explicit <- !is.null(sp$types) || length(sp$ways) > 0
  if (!explicit) {
    return(if (for_print) all_max else 0:all_max)
  }
  cn <- vapply(sp$class, `[[`, "", "name")
  from_types <- vapply(sp$types, function(t) sum(2^(k - match(t, cn))), numeric(1))
  from_ways <- integer()
  if (length(sp$ways)) {
    tys <- 0:all_max
    n_vars <- vapply(tys, function(ty) sum(means_type_vars(ty, k)), integer(1))
    from_ways <- tys[n_vars %in% sp$ways]
  }
  out <- c(from_types, from_ways)
  sort(unique(vctrs::vec_cast(out, integer())))
}

# PROC MEANS / SUMMARY compute step (proc_registry.R): the Summary tables of
# the printed output and the OUTPUT data sets.  `d` is the input data (after
# WHERE), `sp` the specification built by the translator.
means_compute <- function(df, sp) {
  events <- character()
  if (nrow(df) == 0L) {
    # an empty data set: no printed output, the NOTE "No observations in data
    # set"; with CLASS, BY, OUTPUT, WHERE or NOPRINT not known
    rt <- rt_diag()
    where <- any(vapply(rt$reads, function(r) !is.null(r$where), NA))
    if (length(sp$class) || !is.null(sp$by) || length(sp$outputs) || !sp$print || where) {
      abort_unsupported(
        "PROC MEANS of a data set without observations with CLASS, BY, OUTPUT, WHERE or NOPRINT"
      )
    }
    rt$no_obs_note <- TRUE
    return(list(tables = list(), data = list(), events = events))
  }
  cn <- vapply(sp$class, `[[`, "", "name")
  k <- length(cn)
  info <- sp$info
  if (!is.null(sp$by)) {
    groups <- proc_by_groups(df, sp$by, sp$by_desc, sp$data, info)
  } else {
    groups <- list(seq_len(nrow(df)))
  }
  if (sp$vardef != "df" && any(sp$stats %in% c("stderr", "t", "prt", "lclm", "uclm"))) {
    events <- c(
      events,
      "WARNING: STDERR and related statistics, T, PROBT, LCLM and UCLM can only be computed when VARDEF is set to its default value of DF."
    )
  }
  need_types <- sort(unique(c(
    if (sp$print) means_types_wanted(sp, k, TRUE),
    if (length(sp$outputs) > 0) means_types_wanted(sp, k, FALSE)
  )))
  # only what the step prints or writes (as means_stat_gate() checks)
  all_stats <- unique(c(
    if (sp$print) sp$stats,
    vctrs::list_unchop(
      lapply(sp$outputs, function(o) {
        if (length(o$specs) == 0) {
          c("n", "min", "max", "mean", "std")
        } else {
          vapply(o$specs, `[[`, "", "stat")
        }
      }),
      ptype = character(),
      name_spec = rlang::zap()
    )
  ))
  cells_by <- list()
  for (gi in seq_along(groups)) {
    rows <- groups[[gi]]
    db <- df[rows, , drop = FALSE]
    f <- if (is.null(sp$freq)) rep(1, nrow(db)) else trunc(db[[sp$freq]])
    keep <- !is.na(f) & f >= 1
    for (cl in sp$class) {
      if (!cl$missing) keep <- keep & !sas_is_missing(db[[cl$name]])
    }
    db <- db[keep, , drop = FALSE]
    f <- f[keep]
    lv <- lapply(sp$class, function(cl) means_class_levels(db[[cl$name]], f, cl, info[[cl$name]]))
    cells <- vector("list", length(need_types))
    for (ti in seq_along(need_types)) {
      cells[[ti]] <- means_type_cells(db, f, lv, need_types[ti], k, rows[1], all_stats, sp)
    }
    cells <- vctrs::list_unchop(cells, ptype = list())
    cells_by[[gi]] <- list(
      rows = rows,
      cells = cells,
      first = if (length(rows) > 0) rows[1] else NA_integer_
    )
  }
  out <- list()
  for (o in sp$outputs) {
    lay <- means_out_layout(sp, o)
    out_types <- means_types_wanted(sp, k, FALSE)
    o_two <- o$two_sided
    data <- means_out_data(df, sp, o, lay, cells_by, out_types, all_stats, o_two)
    res <- proc_out_options(data, lay$meta, o$ds_opts, o$line, file = o$name, warned = TRUE)
    out[[o$name]] <- res
  }
  tables <- if (sp$print) {
    means_tables(df, sp, cells_by, means_types_wanted(sp, k, TRUE))
  } else {
    list()
  }
  list(tables = tables, data = out, events = events)
}

# The cells of one _TYPE_ within a BY group (`db` its rows after the CLASS
# and FREQ filters, `lv` the CLASS level tables, `by_row` the first row of
# the BY group): one sort by the level indices of the type's CLASS
# variables, each cell its run of rows (in observation order); the statistics
# of every analysis variable for all cells at once (means_grouped_stats()),
# the cells it does not take computed by means_cell_stats() in cell order.
means_type_cells <- function(db, f, lv, ty, k, by_row, all_stats, sp) {
  sel <- means_type_vars(ty, k)
  nr <- nrow(db)
  if (k > 0 && any(sel)) {
    idx_per <- unname(lapply(which(sel), function(j) match(lv[[j]]$key, lv[[j]]$keys)))
    ord <- rlang::exec(order, !!!idx_per, method = "radix")
    if (nr == 0L) {
      return(list())
    }
    sorted <- lapply(idx_per, function(v) v[ord])
    change <- c(
      TRUE,
      !vctrs::vec_equal(
        vctrs::vec_slice(vctrs::new_data_frame(sorted), -1L),
        vctrs::vec_slice(vctrs::new_data_frame(sorted), -nr),
        na_equal = TRUE
      )
    )
  } else {
    if (nr == 0L && k > 0) {
      return(list())
    }
    ord <- seq_len(nr)
    change <- rep(c(TRUE, FALSE), c(min(nr, 1L), max(nr - 1L, 0L)))
    sorted <- list()
  }
  gid <- cumsum(change)
  G <- max(1L, sum(change))
  starts <- if (nr > 0L) which(change) else 1L
  ends <- c(starts[-1L] - 1L, nr)
  fo <- f[ord]
  freq <- if (nr > 0L) collapse::fsum(fo, g = gid, na.rm = FALSE, use.g.names = FALSE) else 0
  w <- if (is.null(sp$weight)) NULL else db[[sp$weight]]
  # (a count of 2^53 or more: the sum of the one-cell path)
  if (any(freq >= 2^53)) {
    freq <- vapply(split(fo, gid), sum, 1)
  }
  stats_of <- lapply(sp$vars, function(v) {
    s <- means_grouped_stats(
      db[[v]][ord],
      gid,
      G,
      if (is.null(sp$freq)) NULL else fo,
      all_stats,
      sp
    )
    s$var <- v
    s
  })
  sel_j <- which(sel)
  cells <- vector("list", G)
  for (g in seq_len(G)) {
    r <- if (nr > 0L) ord[starts[g]:ends[g]] else integer()
    class_vals <- vector("list", k)
    for (m in seq_along(sel_j)) {
      j <- sel_j[m]
      class_vals[j] <- list(lv[[j]]$values[sorted[[m]][starts[g]]])
    }
    x_stats <- lapply(stats_of, function(s) {
      if (s$bad[g]) {
        means_cell_stats(
          db[[s$var]][r],
          f[r],
          if (is.null(w)) NULL else w[r],
          all_stats,
          sp,
          two_sided = sp$two_sided
        )
      } else {
        s$value[g, ]
      }
    })
    names(x_stats) <- sp$vars
    cells[[g]] <- list(
      type = ty,
      by_row = by_row,
      freq = freq[g],
      class_vals = class_vals,
      stats = x_stats,
      ids = lapply(sp$ids, function(v) means_id_value(db[[v]][r], sp$idmin))
    )
  }
  cells
}

means_id_value <- function(x, idmin) {
  if (is.character(x)) {
    xs <- x
    if (length(xs) == 0) {
      return("")
    }
    s <- sort(xs, method = "radix")
    return(if (idmin) s[1] else s[length(s)])
  }
  v <- x[!is.na(x)]
  if (length(v) == 0) {
    return(NA_real_)
  }
  if (idmin) min(v) else max(v)
}

# Column layout (names + metadata) of one OUTPUT data set: the plan of the
# data set (proc_plan(), means_out_data() fills it).
means_out_layout <- function(sp, o) {
  info <- sp$info
  # KEEPLEN keeps the length of an analysis variable for its statistics: a
  # length below 8 would store shortened values (not supported)
  if (isTRUE(o$opts$keeplen)) {
    short <- Filter(function(v) !isTRUE(info[[v]]$char) && (info[[v]]$len %||% 8L) < 8L, sp$vars)
    if (length(short)) {
      abort_unsupported(
        paste0(
          "OUTPUT KEEPLEN with an analysis variable of length below 8 (",
          toupper(short[1]),
          ")"
        ),
        o$line
      )
    }
  }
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
  cols <- c(
    lapply(sp$by, col_of),
    lapply(vapply(sp$class, `[[`, "", "name"), col_of),
    lapply(sp$ids, col_of),
    list(
      list(name = "_type_", disp = "_TYPE_", char = FALSE, len = 8L),
      list(name = "_freq_", disp = "_FREQ_", char = FALSE, len = 8L)
    ),
    if (length(o$specs) == 0) {
      list(list(name = "_stat_", disp = "_STAT_", char = TRUE, len = 8L))
    }
  )
  stat_cols <- list()
  n_sc <- 0L
  if (length(o$specs) == 0) {
    for (v in sp$vars) {
      i <- info[[v]]
      stat_cols[[n_sc <- n_sc + 1L]] <- list(
        name = v,
        disp = i$disp,
        char = FALSE,
        len = 8L,
        fmt = i$fmt,
        label = i$label,
        var = v,
        stat = NA_character_
      )
    }
  } else {
    for (spc in o$specs) {
      for (j in seq_along(spc$vars)) {
        v <- spc$vars[j]
        i <- info[[v]]
        if (j <= length(spc$names)) {
          nm <- spc$names[j]
          disp <- spc$disp[j]
        } else if (length(spc$names) > 0) {
          next
        } else if (isTRUE(o$opts$autoname)) {
          disp <- paste0(i$disp, "_", means_autoname[[spc$stat]])
          nm <- tolower(disp)
        } else {
          nm <- v
          disp <- i$disp
        }
        inherit <- !isTRUE(o$opts$noinherit)
        lab <- if (isTRUE(o$opts$autolabel)) {
          paste0(i$label %||% i$disp, "_", means_autoname[[spc$stat]])
        } else if (inherit) {
          i$label
        }
        stat_cols[[n_sc <- n_sc + 1L]] <- list(
          name = nm,
          disp = disp,
          char = FALSE,
          len = 8L,
          fmt = if (inherit) i$fmt,
          label = lab,
          var = v,
          stat = spc$stat
        )
      }
    }
  }
  nms <- vapply(c(cols, stat_cols), `[[`, "", "name")
  dup <- nms[duplicated(nms)]
  if (length(dup) > 0) {
    # the first is kept, with a WARNING that the variable already exists
    keep <- !duplicated(vapply(stat_cols, `[[`, "", "name")) &
      !vapply(stat_cols, `[[`, "", "name") %in% vapply(cols, `[[`, "", "name")
    stat_cols <- stat_cols[keep]
  }
  list(cols = cols, stat_cols = stat_cols, meta = proc_out_meta(c(cols, stat_cols)))
}

means_out_data <- function(df, sp, o, lay, cells_by, out_types, all_stats, two_sided) {
  rows <- list()
  n_rows <- 0L
  cn <- vapply(sp$class, `[[`, "", "name")
  default_stats <- c("n", "min", "max", "mean", "std")
  for (g in cells_by) {
    gcells <- g$cells
    if (isTRUE(sp$descendtypes) && length(gcells) > 0) {
      ty <- vapply(gcells, `[[`, 1, "type")
      gcells <- gcells[order(-ty, seq_along(ty))]
    }
    for (cell in gcells) {
      if (!cell$type %in% out_types) {
        next
      }
      base <- list()
      for (v in sp$by) {
        base[[v]] <- df[[v]][cell$by_row]
      }
      for (j in seq_along(cn)) {
        v <- cn[j]
        val <- cell$class_vals[[j]]
        base[[v]] <- if (is.null(val)) (if (sp$info[[v]]$char) "" else NA_real_) else val
      }
      for (j in seq_along(sp$ids)) {
        base[[sp$ids[j]]] <- cell$ids[[j]]
      }
      base[["_type_"]] <- as.numeric(cell$type)
      base[["_freq_"]] <- as.numeric(cell$freq)
      st_of <- function(v, s) {
        key <- if (s %in% c("lclm", "uclm")) paste0(s, if (two_sided) "2" else "1") else s
        cell$stats[[v]][[key]]
      }
      if (length(o$specs) == 0) {
        for (s in default_stats) {
          r <- base
          r[["_stat_"]] <- toupper(s)
          for (sc in lay$stat_cols) {
            r[[sc$name]] <- cell$stats[[sc$var]][[s]]
          }
          rows[[n_rows <- n_rows + 1L]] <- r
        }
      } else {
        r <- base
        for (sc in lay$stat_cols) {
          r[[sc$name]] <- st_of(sc$var, sc$stat)
        }
        rows[[n_rows <- n_rows + 1L]] <- r
      }
    }
  }
  nm <- lay$meta$vars
  if (length(rows) == 0) {
    cols <- lapply(c(lay$cols, lay$stat_cols), function(c) if (c$char) character() else numeric())
    names(cols) <- nm
    return(tibble::as_tibble(cols))
  }
  cols <- lapply(c(lay$cols, lay$stat_cols), function(c) {
    v <- lapply(rows, function(r) r[[c$name]])
    if (c$char) {
      vapply(v, function(x) if (is.null(x)) "" else as.character(x), "")
    } else {
      vapply(v, function(x) if (is.null(x)) NA_real_ else as.numeric(x), 1)
    }
  })
  names(cols) <- nm
  tibble::as_tibble(cols)
}

# Listing --------------------------------------------------------------------------

# Default decimals of the printed table with the default FW=12 and no MAXDEC=.
means_default_text <- function(v, w) {
  if (v == 0) {
    return("0")
  }
  a <- abs(v)
  if (a < .Machine$double.xmin) {
    # the text of a subnormal statistic is not supported; do not guess.
    abort_unsupported(
      "PROC MEANS default display of a subnormal statistic value (not supported; use MAXDEC=)"
    )
  }
  neg <- v < 0
  sign_txt <- if (neg) "-" else ""
  e_text <- function(a) {
    ex <- floor(log10(a))
    repeat {
      m <- a / 10^ex
      expstr <- paste0("E", ex)
      dec <- 12L - 2L - nchar(expstr) - if (neg) 1L else 0L
      if (dec < 0L) {
        dec <- 0L
      }
      # the width probe (edge "up") decides the exponent; only the text written can fail loud
      if (as.numeric(display_fixed(m, dec, edge = "up")) >= 10) {
        ex <- ex + 1L
        next
      }
      s <- display_fixed(m, dec)
      s <- sub("0+$", "", s)
      s <- sub("\\.$", "", s)
      return(paste0(sign_txt, s, "E", ex))
    }
  }
  if (a < 1e-5) {
    return(e_text(a))
  }
  # one display engine (display_fixed); branch decisions probe with edge "up"
  if (a < 1e-3) {
    return(paste0(sign_txt, display_fixed(a, 9L)))
  }
  if (a >= 1000 || as.numeric(display_fixed(a, 7L, edge = "up")) >= 1000) {
    intdigits <- floor(log10(floor(a))) + 1
    if (intdigits <= 8) {
      return(paste0(sign_txt, display_fixed(a, 2L)))
    }
    int_txt <- display_fixed(a, 0L)
    if (nchar(paste0(sign_txt, int_txt)) <= 12L) {
      return(paste0(sign_txt, int_txt))
    }
    return(e_text(a))
  }
  paste0(sign_txt, display_fixed(a, 7L))
}

# Default (no MAXDEC=) display of a statistic in a field of width w: a fixed
# number of decimals for values of ordinary magnitude, fewer for large values.
means_num_text <- function(v, w, maxdec) {
  if (is.na(v)) {
    return(".")
  }
  if (!is.null(maxdec)) {
    # too wide: fewer decimals first (12345678.500 with MAXDEC=4), then BEST
    for (dd in seq(maxdec, 0L)) {
      # MAXDEC= text is the w.d display engine (MAXDEC=, PUT w.d and PROC
      # PRINT w.d write the same text).  The width is probed first, so only
      # the text written fails loud.
      s <- display_fixed(v, dd, edge = "up")
      if (nchar(s) <= w) return(display_fixed(v, dd))
    }
    return(trimws(sas_fmt_apply(v, w)))
  }
  if (v == 0) {
    return("0")
  }
  if (identical(as.integer(w), 12L)) {
    # the default decimals of the printed table (FW=12, no MAXDEC=)
    return(means_default_text(v, w))
  }
  if (v != trunc(v) && (abs(v) >= 1e6 || abs(v) < 1e-4)) {
    # these magnitudes get other decimals (1622403.34, 0.000012500); the rule
    # for other field widths is not implemented
    abort_unsupported(
      "PROC MEANS default decimals for a non-integer statistic of 1E6 or more or below 1E-4 (not supported; use MAXDEC=)"
    )
  }
  dec <- max(0L, as.integer(round((w - 2) * 0.7)))
  for (dd in dec:0) {
    # the minus sign does not count against the field (-218.9158575); the
    # width is probed first, so that only the text written can fail loud
    s <- display_fixed(v, dd, edge = "up")
    if (nchar(sub("^-", "", s)) <= w - 1L) return(display_fixed(v, dd))
  }
  trimws(sas_fmt_apply(v, w))
}

means_stat_text <- function(s, v, sp) {
  if (s %in% c("n", "nmiss")) {
    return(if (is.na(v)) "." else sprintf("%.0f", v))
  }
  if (s == "t") {
    return(if (is.na(v)) "." else display_fixed(v, 2L))
  }
  if (s == "prt") {
    return(if (is.na(v)) "." else trimws(fmt_pvalue(v, 6L, 4L)))
  }
  means_num_text(v, sp$fw, sp$maxdec)
}

# The text of a statistic in the listing: with MAXDEC=d a missing value
# sits in the decimal point column, d positions left of the field's end
# (STD, STDERR, VAR); under MAXDEC=2 a missing T sits two positions and a
# missing PRT four positions left of it.  Missing values of other
# statistics, and of T and PRT under another MAXDEC=, fail loud.
means_miss_cell <- function(s, v, sp) {
  x <- means_stat_text(s, v, sp)
  if (!identical(x, ".") || is.null(sp$maxdec) || s %in% c("n", "nmiss")) {
    return(x)
  }
  pad <- if (s %in% c("std", "stderr", "var")) {
    sp$maxdec
  } else if (s %in% c("t", "prt") && identical(as.integer(sp$maxdec), 2L)) {
    if (s == "t") 2L else 4L
  }
  if (is.null(pad)) {
    abort_unsupported(paste0(
      "a missing ",
      toupper(s),
      " in the PROC MEANS listing with MAXDEC=",
      sp$maxdec
    ))
  }
  paste0(x, strrep(" ", pad))
}

means_stat_col <- function(s, cells, sp, by_nw = NULL) {
  parts <- means_stat_heading(s, sp$alpha)
  minw <- max(nchar(parts))
  vw <- if (s %in% c("n", "nmiss")) {
    (if (!is.null(sp$freq)) sp$fw else means_count_width(cells, by_nw))
  } else if (s == "t") {
    7L
  } else if (s == "prt") {
    6L
  } else {
    sp$fw
  }
  list(parts = parts, width = max(vw, minw), right = TRUE, cells = cells)
}

# N / N Miss: as wide as the printed counts.  With BY groups the field is
# sized for the whole data set, not for the counts of the group (13
# observations in single-digit BY groups give a 2-column field).  That is
# supported without CLASS and when every analysis variable
# is non-missing in as many digits as there are observations; otherwise a
# wider data set fails loud.
means_count_width <- function(cells, by_nw) {
  w <- max(c(1L, nchar(cells)))
  if (is.null(by_nw) || by_nw$w <= w) {
    return(w)
  }
  if (!by_nw$ok) {
    abort_unsupported(
      "PROC MEANS N field with BY groups and CLASS variables or missing values (width rule not determined)"
    )
  }
  by_nw$w
}

means_by_count_width <- function(df, sp, k) {
  if (is.null(sp$by) || !is.null(sp$freq)) {
    return(NULL)
  }
  w <- nchar(sprintf("%.0f", nrow(df)))
  nonmiss <- vapply(sp$vars, function(v) sum(!is.na(df[[v]])), 1)
  list(w = w, ok = k == 0L && all(nchar(sprintf("%.0f", nonmiss)) == w))
}

# Printed-table geometry ------------------------------------------------------------
#
# With and without CLASS.  The line is filled
# left to right as follows.
#
#  * Every statistic column is a field of FW= columns (default 12), except
#    N / N Miss (as wide as the printed counts) and t Value / Pr > |t|; a
#    column is never narrower than its heading.  The field width does *not*
#    depend on MAXDEC= or on how many characters a value actually uses: the
#    same 12-statistic table is 128 + 28 columns wide with MAXDEC=0 and 7.
#  * The fixed columns (CLASS levels, "N Obs", Variable/Label) and the gap
#    between the fixed part and the first statistic use the same gap as panel 1
#    of that table; a CLASS variable keeps its declared length as field width
#    ("grp $8" prints in 8 columns even though the levels are one character).
#  * A panel takes as many statistics as fit with two-blank gaps; the gap is
#    then widened to 4, or 3, if the panel still fits (so consecutive values
#    are 16, 15 or 14 columns apart).  Remaining statistics go to the next
#    panel, which repeats the fixed columns.
#  * The dashes under a table are exactly the table width, so a 12-statistic
#    table at LINESIZE=132 is 128 + 28 (no CLASS) or 129 + 59 (one CLASS
#    variable of length 8).
means_panel_layout <- function(widths, fixed_widths, ls, min_gap = 2L, max_gap = 4L) {
  n <- length(widths)
  fixed_width <- function(g) {
    if (length(fixed_widths) > 0) sum(fixed_widths) + g * length(fixed_widths) else 0L
  }
  fit <- function(from, g, F) {
    take <- 0L
    acc <- 0L
    for (j in seq.int(from, n)) {
      acc <- acc + widths[j]
      if (F + acc + (j - from) * g <= ls) take <- j - from + 1L else break
    }
    take
  }
  # panel 1 also fixes the gap used by the fixed columns
  best <- NULL
  for (g in seq.int(max_gap, min_gap)) {
    F <- fixed_width(g)
    take <- fit(1L, g, F)
    if (is.null(best) || take > best$take) best <- list(take = take, gap = g, fixed = F)
  }
  g_fixed <- best$gap
  F0 <- best$fixed
  if (best$take == 0L) {
    best$take <- 1L
  }
  panels <- list()
  n_panels <- 0L
  pos <- 1L
  first <- TRUE
  while (pos <= n) {
    if (first) {
      take <- best$take
      gap <- best$gap
    } else {
      take <- fit(pos, min_gap, F0)
      if (take == 0L) {
        take <- 1L
      }
      acc <- sum(widths[pos:(pos + take - 1L)])
      gap <- min_gap
      for (g in seq.int(max_gap, min_gap)) {
        if (F0 + acc + (take - 1L) * g <= ls) {
          gap <- g
          break
        }
      }
    }
    acc <- sum(widths[pos:(pos + take - 1L)])
    panels[[n_panels <- n_panels + 1L]] <- list(
      first = pos,
      last = pos + take - 1L,
      gap = gap,
      fixed_gap = g_fixed,
      width = F0 + acc + (take - 1L) * gap
    )
    pos <- pos + take
    first <- FALSE
  }
  panels
}

# render_table() with one gap per column boundary: the fixed part keeps the gap
# of panel 1, the statistics use each panel's own gap.  With `cell_rows` > 0
# the body rows come in cells of that many rows (one class level combination)
# and an empty line separates two cells.
means_render <- function(cols, gaps, cell_rows = 0L) {
  heads <- lapply(cols, function(c) heading_lines(c$parts, c$width))
  nh <- max(vapply(heads, length, 1L))
  heads <- lapply(heads, function(h) c(rep("", nh - length(h)), h))
  widths <- vapply(cols, function(c) vctrs::vec_cast(c$width, integer()), 1L)
  right <- vapply(cols, `[[`, TRUE, "right")
  join <- function(vals) {
    cells <- mapply(function(x, w, r) formatC(x, width = if (r) w else -w), vals, widths, right)
    if (length(cells) == 1L) {
      return(cells)
    }
    pieces <- character(2L * length(cells) - 1L)
    pieces[seq.int(1L, 2L * length(cells) - 1L, 2L)] <- cells
    pieces[seq.int(2L, 2L * length(cells) - 2L, 2L)] <- strrep(" ", gaps)
    paste(pieces, collapse = "")
  }
  hl <- vapply(seq_len(nh), function(j) chr_rtrim(join(vapply(heads, `[`, "", j))), "")
  n <- length(cols[[1L]]$cells)
  body <- if (n > 0) {
    vapply(seq_len(n), function(i) chr_rtrim(join(vapply(cols, function(c) c$cells[i], ""))), "")
  } else {
    character()
  }
  if (cell_rows > 0L && length(body) > cell_rows) {
    cell <- (seq_along(body) - 1L) %/% cell_rows
    body <- unlist(lapply(split(body, cell), c, ""), use.names = FALSE)
    body <- body[-length(body)]
  }
  rule <- strrep("-", sum(widths) + sum(gaps))
  c(hl, rule, body, rule)
}

# ODS tables ------------------------------------------------------------------------
#
# The printed MEANS output is the ODS table Summary: one table per BY group
# (and per printed _TYPE_), one row per class level combination, the
# statistics as columns <var>_<statistic> with raw values.  The listing is
# rendered from it by the base.summary template (render_listing()).
means_tables <- function(df, sp, cells_by, print_types) {
  info <- sp$info
  cn <- vapply(sp$class, `[[`, "", "name")
  k <- length(cn)
  stats <- sp$stats
  multi <- length(sp$vars) > 1
  has_label <- any(vapply(sp$vars, function(v) !is.null(info[[v]]$label), TRUE))
  by_nw <- means_by_count_width(df, sp, k)
  stat_fmt <- function(s, vals) {
    list(
      engine = "means",
      stat = s,
      fw = sp$fw,
      maxdec = sp$maxdec,
      alpha = sp$alpha,
      freq = !is.null(sp$freq),
      count_width = by_nw,
      text = vapply(vals, function(x) means_stat_text(s, x, sp), "")
    )
  }
  tables <- list()
  n_tables <- 0L
  for (gi in seq_along(cells_by)) {
    g <- cells_by[[gi]]
    by <- NULL
    if (!is.null(sp$by)) {
      if (length(g$rows) == 0) {
        next
      }
      by <- list(
        values = stats::setNames(lapply(sp$by, function(v) df[[v]][g$first]), sp$by),
        text = proc_by_line(df, g$first, sp$by, info),
        group = gi
      )
    }
    for (ty in print_types) {
      cells <- Filter(function(c) c$type == ty, g$cells)
      sel <- means_type_vars(ty, k)
      tvars <- cn[sel]
      x <- list()
      cols <- list()
      n_cols <- 0L
      header <- list()
      n_head <- 0L
      add_head <- function(text, columns, role) {
        n_head <<- n_head + 1L
        header[[n_head]] <<- list(text = text, columns = columns, role = role)
      }
      for (j in which(sel)) {
        v <- cn[j]
        x[[info[[v]]$disp]] <- vctrs::vec_c(
          df[[v]][0],
          !!!lapply(cells, function(c) c$class_vals[[j]])
        )
        cols[[n_cols <- n_cols + 1L]] <- ods_cols(
          info[[v]]$disp,
          label = info[[v]]$label %||% NA_character_,
          format = list(info[[v]]$fmt),
          role = "class",
          var = v,
          info = list(info[[v]])
        )
        add_head(info[[v]]$disp, info[[v]]$disp, "class")
      }
      if (k > 0 && any(sel) && !sp$nonobs) {
        vals <- vctrs::vec_c(numeric(), !!!lapply(cells, `[[`, "freq"))
        x[["NObs"]] <- vals
        cols[[n_cols <- n_cols + 1L]] <- ods_cols(
          "NObs",
          label = "N Obs",
          format = list(list(
            engine = "count",
            text = ifelse(is.na(vals), ".", sprintf("%.0f", vals))
          )),
          stat = "nobs"
        )
        add_head(c("N", "Obs"), "NObs", "stat")
      }
      if (multi) {
        add_head("Variable", character(), "var")
        if (has_label) add_head("Label", character(), "label")
      }
      stat_cols <- list()
      for (v in sp$vars) {
        for (s in stats) {
          nm <- paste0(info[[v]]$disp, "_", means_autoname[[s]])
          vals <- vctrs::vec_c(
            numeric(),
            !!!lapply(cells, function(c) as.numeric(c$stats[[v]][[s]]))
          )
          x[[nm]] <- vals
          cols[[n_cols <- n_cols + 1L]] <- ods_cols(
            nm,
            label = paste(means_stat_heading(s, sp$alpha), collapse = " "),
            format = list(stat_fmt(s, vals)),
            var = v,
            stat = s,
            info = list(info[[v]])
          )
        }
      }
      if (length(sp$vars)) {
        disps <- vapply(sp$vars, function(v) info[[v]]$disp, "", USE.NAMES = FALSE)
        for (s in unique(stats)) {
          stat_cols[[s]] <- rep(
            paste0(disps, "_", means_autoname[[s]]),
            each = sum(stats == s)
          )
        }
      }
      for (s in stats) {
        add_head(means_stat_heading(s, sp$alpha), stat_cols[[s]], "stat")
      }
      level <- rep(1L, length(header))
      span <- rep(1L, length(header))
      if (!multi) {
        # one analysis variable: a spanning heading above the column headings
        v1 <- info[[sp$vars[[1]]]]
        header <- c(
          list(list(
            text = paste0("Analysis Variable : ", v1$disp, " ", v1$label %||% ""),
            columns = names(x),
            role = "title"
          )),
          header
        )
        span <- c(length(level), span)
        level <- c(1L, level + 1L)
      }
      path <- if (is.null(by)) "Means.Summary" else paste0("Means.ByGroup", gi, ".Summary")
      tb <- new_sasonr_ods_table(
        tibble::new_tibble(x, nrow = length(cells)),
        name = "Summary",
        label = "Summary statistics",
        path = path,
        proc = "Means",
        template = "base.summary",
        by = by,
        cols = vctrs::vec_rbind(ods_cols(), !!!cols),
        header = ods_header(
          level = level,
          text = lapply(header, `[[`, "text"),
          span = span,
          columns = lapply(header, `[[`, "columns"),
          role = vapply(header, `[[`, "", "role")
        )
      )
      tables[[n_tables <- n_tables + 1L]] <- validate_sasonr_ods_table(tb)
    }
  }
  tables
}

# Printed text of a CLASS value: a character value without a format keeps its
# leading blanks (" a" and "a" are two levels with two labels).
means_class_text <- function(x, info) {
  if (is.character(x) && is.null(info$fmt)) {
    return(chr_rtrim(x))
  }
  proc_value_text(x, info)
}

# Listing template base.summary: the printed MEANS table of one Summary table
# (panels of statistics after the class, N Obs, Variable and Label columns).
listing_base_summary <- function(tb, ls) {
  cols <- attr(tb, "cols", exact = TRUE)
  header <- attr(tb, "header", exact = TRUE)
  ccols <- cols[cols$role == "class", ]
  # the heading of a CLASS variable with a label (the label split over the
  # heading lines) is not implemented
  if (nrow(ccols) && any(!is.na(ccols$label))) {
    abort_unsupported("the PROC MEANS listing heading of a CLASS variable with a label")
  }
  scols <- cols[cols$role == "stat" & !is.na(cols$var), ]
  vars <- unique(scols$var)
  vinfo <- scols$info[match(vars, scols$var)]
  stats <- unique(scols$stat)
  f1 <- scols$format[[1]]
  sp <- list(fw = f1$fw, maxdec = f1$maxdec, alpha = f1$alpha, freq = if (isTRUE(f1$freq)) TRUE)
  by_nw <- f1$count_width
  multi <- length(vars) > 1
  has_label <- "label" %in% header$role
  nobs <- "NObs" %in% cols$name
  n <- nrow(tb)
  nrow_cell <- if (multi) length(vars) else 1L
  # one block of nrow_cell lines per row: the first line carries the row's
  # CLASS and N Obs cells, the others are blank
  first_line <- (seq_len(n) - 1L) * nrow_cell + 1L
  block_cells <- function(v) {
    out <- rep("", n * nrow_cell)
    out[first_line] <- v
    out
  }
  # a CLASS value is blanked while it and every CLASS value to its left
  # repeat the previous row
  same <- seq_len(n) > 1L
  class_cells <- vector("list", nrow(ccols))
  for (z in seq_len(nrow(ccols))) {
    txt <- vapply(
      seq_len(n),
      function(i) means_class_text(tb[[ccols$name[z]]][i], ccols$info[[z]]),
      ""
    )
    same <- same & txt == c(NA_character_, txt[-n])
    txt[same] <- ""
    class_cells[[z]] <- block_cells(txt)
  }
  nobs_cells <- if (nobs) block_cells(sprintf("%.0f", tb[["NObs"]])) else character()
  used <- if (multi) seq_along(vars) else seq_len(min(1L, length(vars)))
  var_cells <- rep(vapply(vinfo[used], function(v) v$disp, ""), times = n)
  lab_cells <- rep(vapply(vinfo[used], function(v) v$label %||% "", ""), times = n)
  stat_vals <- lapply(seq_along(stats), function(si) {
    per_var <- lapply(used, function(vi) {
      nm <- scols$name[scols$var == vars[vi] & scols$stat == stats[si]]
      vapply(seq_len(n), function(i) means_miss_cell(stats[si], tb[[nm]][i], sp), "")
    })
    if (length(per_var) == 0L) {
      return(character())
    }
    # row-major: all variables of row 1, then of row 2, ...
    as.vector(do.call(rbind, per_var))
  })
  fixed <- vector("list", nrow(ccols) + nobs + multi * (1L + has_label))
  n_fixed <- 0L
  for (z in seq_len(nrow(ccols))) {
    i <- ccols$info[[z]]
    w <- if (i$char) {
      (if (is.null(i$fmt)) i$len else fmt_width(i$fmt, TRUE) %|NA|% i$len)
    } else if (is.null(i$fmt)) {
      12L
    } else {
      fmt_width(i$fmt, FALSE)
    }
    w <- max(w, nchar(i$disp), nchar(class_cells[[z]]))
    fixed[[n_fixed <- n_fixed + 1L]] <- list(
      parts = i$disp,
      width = w,
      right = proc_right_align(i),
      cells = class_cells[[z]]
    )
  }
  if (nobs) {
    fixed[[n_fixed <- n_fixed + 1L]] <- list(
      parts = c("N", "Obs"),
      width = max(3L, nchar(nobs_cells)),
      right = TRUE,
      cells = nobs_cells
    )
  }
  if (multi) {
    fixed[[n_fixed <- n_fixed + 1L]] <- list(
      parts = "Variable",
      width = max(8L, nchar(var_cells)),
      right = FALSE,
      cells = var_cells
    )
    if (has_label) {
      fixed[[n_fixed <- n_fixed + 1L]] <- list(
        parts = "Label",
        width = max(5L, nchar(lab_cells)),
        right = FALSE,
        cells = lab_cells
      )
    }
  }
  scl <- lapply(seq_along(stats), function(si) {
    means_stat_col(stats[si], stat_vals[[si]], sp, by_nw)
  })
  # panel layout (means_panel_layout())
  panels <- means_panel_layout(
    vapply(scl, function(c) vctrs::vec_cast(c$width, integer()), 1L),
    vapply(fixed, function(c) vctrs::vec_cast(c$width, integer()), 1L),
    ls
  )
  bad <- Filter(function(p) p$width > ls, panels)
  if (length(bad) > 0) {
    # an over-long fixed part (a CLASS variable with a long length, or a
    # very wide Variable column) would have to be narrowed and the spare
    # columns redistributed; that rule is not implemented
    abort_unsupported(
      "PROC MEANS listing wider than LINESIZE= (narrowing the class/fixed columns is not supported)"
    )
  }
  if (length(fixed) > 0 && (length(panels) >= 3L || ls < 120L)) {
    # The fixed columns follow this layout for one or two panels and
    # LINESIZE= 120 or more.  Below LINESIZE=120 and across three or more
    # statistic panels the fixed part (the "N Obs" field and the gaps
    # around the CLASS columns) is narrowed by a rule that is not
    # implemented.
    abort_unsupported(
      "PROC MEANS class table with three or more panels or LINESIZE= below 120 (fixed-column layout not supported)"
    )
  }
  # centring units: the "Analysis Variable" line, each panel of the table
  mark <- TRUE
  # the pieces of every panel, combined once after the loop
  pieces <- vector("list", 2L * length(panels))
  n_pieces <- 0L
  for (p in panels) {
    pcols <- c(fixed, scl[p$first:p$last])
    gaps <- c(rep.int(p$fixed_gap, length(fixed)), rep.int(p$gap, p$last - p$first))
    # with CLASS columns an empty line separates two class level combinations
    tb_lines <- c(means_render(pcols, gaps, if (nrow(ccols) > 0L) nrow_cell else 0L), "")
    if (!multi) {
      # the heading is centred over the table, rounding down (over the table
      # width less 1 when a class column is left-aligned), with the table one
      # centring unit; a heading wider than its
      # table and the table are units of their own (NOCENTER and CENTER)
      av <- chr_rtrim(paste0(
        "Analysis Variable : ",
        vinfo[[1]]$disp,
        " ",
        vinfo[[1]]$label %||% ""
      ))
      tw <- sum(vapply(pcols, function(c) vctrs::vec_cast(c$width, integer()), 1L)) +
        sum(gaps) -
        if (any(vapply(fixed, function(c) !isTRUE(c$right), TRUE))) 1L else 0L
      if (nchar(av) <= tw) {
        # over the table: one centring unit with it
        pieces[[n_pieces <- n_pieces + 1L]] <- lst_unit(c(
          paste0(strrep(" ", (tw - nchar(av)) %/% 2L), av),
          "",
          tb_lines
        ))
        next
      }
      pieces[[n_pieces <- n_pieces + 1L]] <- lst_lines(c(av, ""))
    }
    pieces[[n_pieces <- n_pieces + 1L]] <- if (mark) lst_unit(tb_lines) else tb_lines
  }
  if (n_pieces == 0L) {
    return(character())
  }
  do.call(lst_c, pieces[seq_len(n_pieces)])
}
