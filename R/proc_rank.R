# PROC RANK: parser, step specification and compute kernel.
#
# Two forms (spec 12): the procedure form sas_proc_rank() on a data frame,
# and the step sas_proc_step(s, sas_proc_rank(data = "a", ...)) in a session;
# a step of a program translates through translate_proc_form() (registry
# `form`: rank_step_spec(), rank_form_outputs()).
#   rank_compute(df, spec, settings)  the PROC registry entry: the input in,
#                                     the OUT= data set out (no ODS table,
#                                     no listing)
#
# Implemented: DATA=, OUT=, TIES=MEAN|HIGH|LOW|DENSE (CONDENSE), DESCENDING,
# GROUPS=, FRACTION (F), PERCENT, NPLUS1 (FN1, N1), SAVAGE; the VAR, RANKS,
# BY and WHERE statements, and LABEL for the RANKS variables; NORMAL=BLOM,
# TUKEY and VW with TIES=MEAN (scores through the inverse normal, PROBIT,
# whose last bits may differ: gated by the PROC statistics registry, RANK
# statistic NORMAL).  NORMAL= with another TIES=, several methods in one step,
# character VAR variables and the other options fail loud.

parse_proc_rank <- function(p, line) {
  advance(p)
  start <- p$pos
  opts <- parse_rank_options(p, line, "rank")
  # the text of the options (the R call of the step, proc_api.R)
  opt_text <- if (p$pos > start) tok_render(p, start, p$pos - 1L)
  advance(p)
  body <- proc_parse_body(p, "rank", parse_rank_stmt)
  list(
    type = "proc",
    name = "rank",
    line = line,
    options = opts,
    stmts = body$stmts,
    titles = body$titles,
    opt_text = opt_text
  )
}

# The ranking methods of the PROC RANK statement (one at most) and their
# aliases.
rank_method_alias <- c(
  fraction = "fraction",
  f = "fraction",
  percent = "percent",
  nplus1 = "nplus1",
  fn1 = "nplus1",
  n1 = "nplus1",
  savage = "savage"
)

# The options of the PROC RANK statement, up to its semicolon.
parse_rank_options <- function(p, line, pname) {
  opts <- list()
  while (tk_type(p) != "semi") {
    if (at_eof(p)) {
      abort_syntax("missing semicolon after PROC RANK", line)
    }
    if (tk_type(p) != "name") {
      abort_syntax(paste("unexpected", tok_desc(p), "in PROC RANK"), line)
    }
    o <- tk_low(p)
    oline <- tk_line(p)
    if (is_op(p, "=", 1L)) {
      advance(p, 2L)
      if (o %in% c("data", "out")) {
        opts[[o]] <- parse_ds_ref(p, if (o == "data") "input" else "output")
        next
      }
      if (o == "ties") {
        v <- tolower(parse_opt_value(p, o, oline))
        if (v == "condense") {
          v <- "dense"
        }
        if (!v %in% c("mean", "high", "low", "dense")) {
          abort_syntax(paste0("Invalid TIES= value ", toupper(v)), oline)
        }
        opts$ties <- v
        next
      }
      if (o == "groups") {
        v <- parse_opt_number(p, oline, int = TRUE)
        if (v < 1) {
          abort_unsupported(paste0("PROC RANK GROUPS=", v), oline)
        }
        opts$groups <- v
        next
      }
      if (o == "normal") {
        v <- tolower(parse_opt_value(p, o, oline))
        if (!v %in% c("blom", "tukey", "vw")) {
          abort_syntax(paste0("Invalid NORMAL= value ", toupper(v)), oline)
        }
        opts$normal <- v
        next
      }
      # PRESERVERAWBYVALUES and the rest
      abort_unsupported(paste0("PROC RANK option ", toupper(o), "="), oline)
    }
    if (o == "descending") {
      opts$descending <- TRUE
      advance(p)
      next
    }
    if (o %in% names(rank_method_alias)) {
      opts[[rank_method_alias[[o]]]] <- TRUE
      advance(p)
      next
    }
    abort_unsupported(paste0("PROC RANK option ", toupper(o)), oline)
  }
  m <- intersect(rank_methods, names(opts))
  if (length(m) > 1L) {
    abort_unsupported("PROC RANK with more than one ranking method", line)
  }
  opts
}

# The options that choose what a rank becomes (at most one per step).
rank_methods <- c("fraction", "percent", "nplus1", "savage", "groups", "normal")

# One statement of a PROC RANK step (proc_parse_body()).
parse_rank_stmt <- function(p, kw, sline) {
  switch(
    kw,
    var = parse_items_stmt(p, "var"),
    ranks = parse_items_stmt(p, "ranks"),
    by = parse_by(p),
    where = parse_where(p),
    label = parse_label(p),
    format = ,
    attrib = abort_unsupported(paste0("the ", toupper(kw), " statement in PROC RANK"), sline),
    abort_syntax(
      paste0(
        "Statement ",
        toupper(kw),
        " is not valid in PROC RANK ",
        "(ERROR 180-322: Statement is not valid or it is used out of proper order)"
      ),
      sline
    )
  )
}

# The specification of a PROC RANK step (registry `form$step_spec`, shared
# by the translator and the procedure form sas_proc_rank()): list(spec, inp,
# warnings).
rank_step_spec <- function(step, meta, last) {
  o <- step$options
  inp <- proc_input(step, meta, last)
  st <- inp$st
  of <- function(kind) Filter(function(s) identical(s$stmt, kind), step$stmts)
  vars_in <- inp$ds$out_names
  by <- of("by")
  by <- if (length(by) > 0) by[[length(by)]] else NULL
  if (!is.null(by)) {
    miss <- setdiff(by$vars, vars_in)
    if (length(miss) > 0) {
      abort_runtime(paste0("Variable ", toupper(miss[1]), " not found."), by$line)
    }
  }
  is_char <- function(v) identical(st$info[[v]]$type, "char")
  var_stmts <- of("var")
  if (length(var_stmts) > 1L) {
    abort_unsupported("PROC RANK with several VAR statements", step$line)
  }
  vars <- if (length(var_stmts)) {
    unique(proc_resolve(var_stmts[[1]]$items, st, var_stmts[[1]]$line))
  } else {
    # every numeric variable that is not a BY variable
    setdiff(vars_in[!vapply(vars_in, is_char, NA)], by$vars)
  }
  if (any(vapply(vars, is_char, NA))) {
    abort_unsupported("a character VAR variable in PROC RANK", step$line)
  }
  if (length(intersect(vars, by$vars))) {
    abort_unsupported("a BY variable in the VAR statement of PROC RANK", step$line)
  }
  rank_stmts <- of("ranks")
  if (length(rank_stmts) > 1L) {
    abort_unsupported("PROC RANK with several RANKS statements", step$line)
  }
  ranks <- NULL
  if (length(rank_stmts)) {
    items <- rank_stmts[[1]]$items
    if (!all(vapply(items, function(it) identical(it$kind, "name"), NA))) {
      abort_unsupported("a variable list in the RANKS statement", rank_stmts[[1]]$line)
    }
    ranks <- vapply(items, function(it) it$text %||% it$name, "")
    if (length(ranks) != length(vars)) {
      abort_unsupported(
        "a RANKS statement whose number of variables differs from the VAR statement",
        rank_stmts[[1]]$line
      )
    }
    low <- tolower(ranks)
    if (anyDuplicated(low) || any(low %in% vars_in)) {
      abort_unsupported(
        "a RANKS variable that names another RANKS variable or an input variable",
        rank_stmts[[1]]$line
      )
    }
  }
  # LABEL: only for the RANKS variables
  labels <- list()
  for (s in of("label")) {
    nm <- names(s$labels)
    if (is.null(ranks) || !all(nm %in% tolower(ranks))) {
      abort_unsupported("a LABEL statement in PROC RANK for a variable not in RANKS", s$line)
    }
    labels[nm] <- as.list(unname(s$labels))
  }
  if (length(vars) == 0) {
    abort_unsupported("PROC RANK without variables to rank", step$line)
  }
  if (
    is.null(ranks) && any(vapply(vars, function(v) !isTRUE((st$numlen[[v]] %||% 8L) == 8L), NA))
  ) {
    abort_unsupported("PROC RANK replacing a numeric variable shorter than 8 bytes", step$line)
  }
  out <- o$out
  if (is.null(out)) {
    abort_unsupported("PROC RANK without OUT= (DATAn naming)", step$line)
  }
  method <- intersect(rank_methods, names(o))
  method <- if (length(method)) method else "rank"
  # the default TIES= is HIGH with FRACTION, PERCENT and NPLUS1, else MEAN
  ties <- o$ties %||% (if (method %in% c("fraction", "percent", "nplus1")) "high" else "mean")
  if (identical(method, "normal")) {
    # the scores of tied values are known only for TIES=MEAN
    if (!identical(ties, "mean")) {
      abort_unsupported(paste0("PROC RANK NORMAL= with TIES=", toupper(ties)), step$line)
    }
    # PROBIT's last bits may differ: the registry level decides
    proc_stat_check("RANK", "NORMAL", step$line, condition = o$normal)
  }
  spec <- list(
    line = step$line,
    data = inp$ds$name,
    vars = vars,
    ranks = ranks,
    labels = labels,
    by = by$vars,
    by_desc = by$descending,
    ties = ties,
    descending = isTRUE(o$descending),
    method = method,
    groups = o$groups,
    normal = o$normal,
    info = proc_var_info(st, vars_in),
    out = out$name,
    out_opts = out$options
  )
  list(spec = spec, inp = inp, warnings = character())
}

# The output data sets of a PROC RANK computation `spec` as the translation
# knows them (registry `form$outputs`): OUT=, its metadata from the run.
rank_form_outputs <- function(spec) {
  list(names = spec$out, meta = list(), warnings = character())
}

# The ranks of one numeric variable `x` within the groups `gid` (an integer
# per observation, the groups consecutive or not): the order rank by
# `ties`, then the value of the method.  Missing values (special missing
# values too) stay as they are and do not count in n.  One pass over the
# sorted values, no loop over groups or values.
#
# SAVAGE: the score of order rank r of n values is the sum of 1/j for j
# from n down to n - r + 1, added in that order, minus 1 (one running sum per
# group: collapse::fcumsum() adds in double precision, as cumsum() does not);
# tied values get the scores of their ranks combined by TIES=: the first
# (LOW), the last (HIGH), or their sum in rank order divided by their number
# (MEAN); TIES=DENSE scores the dense ranks among the distinct values.
#
# NORMAL=: the score of order rank r of n values is PROBIT(p), with p =
# (r - 3/8) / (n + 1/4) (BLOM), (r - 1/3) / (n + 1/3) (TUKEY) or r / (n + 1)
# (VW); tied values (TIES=MEAN only) get the mean of the scores of their
# integer ranks, not the score of their mean rank.
rank_values <- function(x, gid, ties, descending, method, groups, normal = NULL) {
  out <- x
  ok <- which(!is.na(x))
  if (!length(ok)) {
    return(out)
  }
  if (has_subnormal(x[ok])) {
    abort_subnormal("PROC RANK")
  }
  key <- if (descending) -x[ok] else x[ok]
  g <- gid[ok]
  o <- order(g, key, method = "radix")
  gs <- g[o]
  ks <- key[o]
  m <- length(o)
  i <- seq_len(m)
  new_grp <- c(TRUE, gs[-1L] != gs[-m])
  new_run <- new_grp | c(TRUE, ks[-1L] != ks[-m])
  grp_start <- cummax(ifelse(new_grp, i, 0L))
  pos <- i - grp_start + 1L
  run_id <- cumsum(new_run)
  run_first <- which(new_run)
  run_last <- c(run_first[-1L] - 1L, m)
  lo <- pos[run_first][run_id]
  hi <- pos[run_last][run_id]
  grp_id <- cumsum(new_grp)
  grp_size <- tabulate(grp_id)
  grp_runs <- tabulate(grp_id[run_first])
  r <- switch(
    ties,
    mean = (lo + hi) / 2,
    low = lo,
    high = hi,
    dense = run_id - run_id[grp_start] + 1L
  )
  r <- as.numeric(r)
  # n: the nonmissing values of the group (TIES=DENSE: the distinct ones)
  n <- as.numeric(if (identical(ties, "dense")) grp_runs[grp_id] else grp_size[grp_id])
  v <- switch(
    method,
    rank = r,
    savage = rank_savage(ties, pos, grp_id, grp_size, grp_runs, run_id, run_first, run_last),
    normal = rank_normal(normal, pos, n, run_id, run_first, run_last),
    groups = floor(r * groups / (n + 1)),
    fraction = r * (1 / n),
    percent = r * (100 / n),
    nplus1 = r * (1 / (n + 1))
  )
  res <- numeric(m)
  res[o] <- v
  out[ok] <- res
  out
}

# The SAVAGE scores of the sorted values (rank_values()).
rank_savage <- function(ties, pos, grp_id, grp_size, grp_runs, run_id, run_first, run_last) {
  if (identical(ties, "dense")) {
    rg <- grp_id[run_first]
    d <- seq_along(run_first) - match(rg, rg) + 1L
    sc <- collapse::fcumsum(1 / (grp_runs[rg] - d + 1), rg) - 1
    return(sc[run_id])
  }
  sc <- collapse::fcumsum(1 / (grp_size[grp_id] - pos + 1), grp_id) - 1
  switch(
    ties,
    low = sc[run_first][run_id],
    high = sc[run_last][run_id],
    mean = (collapse::fcumsum(sc, run_id)[run_last] / (run_last - run_first + 1))[run_id]
  )
}

# The NORMAL= scores of the sorted values (rank_values(), TIES=MEAN): the
# score of each integer rank `pos` among `n`, then per run of tied values the
# sum of its scores in rank order divided by their number.
rank_normal <- function(normal, pos, n, run_id, run_first, run_last) {
  p <- switch(
    normal,
    blom = (pos - 3 / 8) / (n + 1 / 4),
    tukey = (pos - 1 / 3) / (n + 1 / 3),
    vw = pos / (n + 1)
  )
  sc <- sas_fn_probit(p)
  size <- run_last - run_first + 1L
  if (all(size == 1L)) {
    return(sc)
  }
  (collapse::fcumsum(sc, run_id)[run_last] / size)[run_id]
}

# The procedure (pure; registry `compute`): the input `df` (after the data
# set options and WHERE) and the spec of rank_step_spec() in, the OUT= data
# set (`data`) out.  PROC RANK has no ODS table and no listing; it writes the
# read NOTE only with a BY statement (`reads_reset` otherwise).
rank_compute <- function(df, sp, settings) {
  info <- sp$info
  n <- nrow(df)
  gid <- rep(1L, n)
  if (length(sp$by) > 0 && n > 0) {
    groups <- proc_by_groups(df, sp$by, sp$by_desc, sp$data, info)
    gid[vctrs::list_unchop(groups, ptype = integer())] <- rep(seq_along(groups), lengths(groups))
  }
  vals <- lapply(sp$vars, function(v) {
    rank_values(
      as.numeric(df[[v]]),
      gid,
      sp$ties,
      sp$descending,
      sp$method,
      sp$groups,
      sp$normal
    )
  })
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
  in_vars <- names(info)
  cols <- lapply(in_vars, col_of)
  data <- lapply(in_vars, function(v) df[[v]])
  names(data) <- in_vars
  if (is.null(sp$ranks)) {
    # the VAR variables replaced by their ranks: a new label, no format
    for (k in seq_along(sp$vars)) {
      v <- sp$vars[k]
      j <- match(v, in_vars)
      data[[v]] <- vals[[k]]
      cols[[j]]$fmt <- NULL
      cols[[j]]$informat <- NULL
      cols[[j]]$len <- 8L
      cols[[j]]$label <- paste0("Values of ", info[[v]]$disp, " Were Replaced by Ranks")
    }
  } else {
    for (k in seq_along(sp$ranks)) {
      nm <- tolower(sp$ranks[k])
      data[[nm]] <- vals[[k]]
      cols <- c(
        cols,
        list(list(
          name = nm,
          disp = sp$ranks[k],
          char = FALSE,
          len = 8L,
          label = sp$labels[[nm]] %||% paste0("Rank for Variable ", info[[sp$vars[k]]]$disp)
        ))
      )
    }
  }
  data <- tibble::as_tibble(data)
  res <- proc_out_options(data, proc_out_meta(cols), sp$out_opts, sp$line)
  out <- list()
  out[[sp$out]] <- res
  list(tables = list(), data = out, events = character(), reads_reset = length(sp$by) == 0)
}

# The options of the PROC RANK statement (proc_option_types, proc_form.R):
# the formal arguments of sas_rank_options().
proc_option_types$rank <- c(
  ties = "string",
  descending = "flag",
  groups = "number",
  fraction = "flag",
  percent = "flag",
  nplus1 = "flag",
  savage = "flag",
  normal = "string"
)

#' Options of the PROC RANK statement
#'
#' Builds the `options` argument of [sas_proc_rank()]: one argument per
#' option of the PROC RANK statement that sasonr implements, with the
#' default of the statement. An option that is not an argument here is not
#' implemented. A
#' plain list (`options = list(ties = "low")`) is accepted too and checked by
#' the same rules. The data sets (`data`, `out`) are arguments of the
#' procedure, not options.
#'
#' At most one of `groups`, `fraction`, `percent`, `nplus1`, `savage` and
#' `normal` is given.
#'
#' @param ties How tied values are ranked: `"mean"` (the mean of their
#'   ranks), `"low"`, `"high"` or `"dense"` (consecutive ranks for the
#'   distinct values; `"condense"` is the same). The default is `"high"`
#'   with `fraction`, `percent` and `nplus1`, else `"mean"`.
#' @param descending The largest value gets rank 1.
#' @param groups The number of groups: the rank becomes a group number from
#'   0 to `groups - 1` (quartiles with `groups = 4`).
#' @param fraction Each rank divided by the number of nonmissing values.
#' @param percent The fraction times 100.
#' @param nplus1 Each rank divided by the number of nonmissing values plus
#'   one.
#' @param savage Savage (exponential) scores: for rank r of n values, the
#'   sum of 1/j for j from n - r + 1 to n, minus 1. Tied values get the mean
#'   of the scores of their ranks (`ties = "mean"`), the first or the last.
#' @param normal Normal scores through the inverse normal (PROBIT) of a
#'   fraction of rank r of n values: `"blom"` (r - 3/8) / (n + 1/4),
#'   `"tukey"` (r - 1/3) / (n + 1/3) or `"vw"` (van der Waerden) r / (n + 1).
#'   Tied values get the mean of the scores of their ranks; only
#'   `ties = "mean"` is implemented. The last bits of a score may differ
#'   from exact values, so the scores run only when the accepted numeric
#'   precision includes their level (see [sasonr_strict]).
#' @return A `sasonr_proc_options` object: the options given, in the order
#'   given (switches that are `FALSE` and values that are `NULL` left out).
#' @examples
#' sas_rank_options(groups = 4)
#' scores <- data.frame(subj = c("S01", "S02", "S03", "S04"), aval = c(12, 7, 12, 3))
#' res <- scores |>
#'   sas_proc_rank(
#'     out = "ranked",
#'     options = sas_rank_options(ties = "low"),
#'     var = aval,
#'     ranks = raval
#'   )
#' res@out[[1]]
#' @export
sas_rank_options <- function(
  ties = NULL,
  descending = FALSE,
  groups = NULL,
  fraction = FALSE,
  percent = FALSE,
  nplus1 = FALSE,
  savage = FALSE,
  normal = NULL
) {
  nms <- proc_options_names(sys.call(), names(formals(sys.function())))
  proc_options_new("rank", mget(nms, envir = environment()))
}

#' PROC RANK
#'
#' The procedure form of PROC RANK: one step on a data frame, without a
#' session. The result is a value (a `sasonr_proc_result`) that holds the
#' OUT= data set and the messages of the step. PROC RANK prints nothing: its
#' product is the OUT= data set, which `res@out` gives.
#'
#' In a session the same call runs as a step inside [sas_proc_step()]: there
#' `data` names a data set of the session (`data = "scores"`, or with data
#' set options `data = sas_dataset("scores", where = sas_expr("aval > 0"))`),
#' and the step writes the log and the OUT= data set of the session. Inside
#' `sas_proc_step()` the call is not run as written: the step gives it the
#' data set of the session and the settings of the session.
#'
#' The options of the PROC statement are one argument, `options`
#' ([sas_rank_options()] or a plain list). `data` and `out` are arguments of
#' their own. Each statement is an argument named after it, in the order of
#' the step: `var`, `ranks` and `by` as variable names (`by = c(trt, desc(visit))`)
#' or as the statement's text, a WHERE condition built by [sas_expr()], and
#' LABEL as a named vector for the RANKS variables
#' (`label = c(raval = "Rank of value")`). A value held in a variable is
#' injected with `!!`.
#'
#' Without `ranks` the VAR variables are replaced by their ranks (with the
#' label "Values of x Were Replaced by Ranks" and no format); with it the
#' ranks are new variables at the end, labelled "Rank for Variable x".
#' Without `var` every numeric variable that is not a BY variable is ranked.
#' Missing values are not ranked: they stay missing (a special missing value
#' stays the same) and do not count as values.
#'
#' @param data A data frame (the input data set).
#' @param ... The statements, as arguments named after them.
#' @param out The name of the OUT= data set (a string). Without it the step
#'   stops with an "unsupported" error: the default DATAn name of the data
#'   set is not implemented.
#' @param options The options of the PROC statement: [sas_rank_options()],
#'   or a list of them.
#' @param .settings The settings the procedure reads: [sas_settings()].
#' @return A `sasonr_proc_result`: `res@out` the OUT= data set (with the
#'   label, format and length of each variable as column attributes),
#'   [sas_log()] the messages, `res$call` the call. PROC RANK writes no ODS
#'   table and no listing, so `as_tibble()` and `sas_ods_output()` have no table
#'   to give; printing the result shows the log and the OUT= data set.
#' @examples
#' scores <- data.frame(
#'   trt = c("A", "A", "A", "B", "B"),
#'   aval = c(12, 7, 12, 3, 9)
#' )
#' res <- scores |>
#'   sas_proc_rank(
#'     out = "ranked",
#'     options = sas_rank_options(groups = 2),
#'     by = trt,
#'     var = aval,
#'     ranks = grp
#'   )
#' res@out[[1]]
#' @export
sas_proc_rank <- function(
  data,
  ...,
  out = NULL,
  options = NULL,
  .settings = sas_settings()
) {
  proc_form_call(
    "rank",
    list(data = data, out = out),
    list(data = substitute(data)),
    rlang::enexprs(...),
    options,
    NULL,
    .settings,
    match.call()
  )
}
