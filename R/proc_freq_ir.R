# The IR of PROC FREQ (spec 20, D11) ----------------------------------------------
# freq_step_spec() reads the step (from the SAS parser, or from the R call
# sas_proc_freq(), which builds the same step) into a computation spec;
# freq_ir_of() makes it a `freq_ir`, the declaration proc_plan() and
# proc_execute() act on.  The translated code carries the spec as a list
# (r_lit()); the procedure makes it an IR again when it runs.
#
# The plan covers the OUT= data sets of the TABLES requests and the data set of
# the OUTPUT statement.  Their variables follow the PROC FREQ chapter ("Output
# Data Sets"): the BY variables, the table variables (with their attributes),
# COUNT and PERCENT, then PCT_ROW and PCT_COL (OUTPCT, two-way tables) or
# CUM_FREQ and CUM_PCT (OUTCUM, one-way tables); the OUTPUT statement keeps the
# BY variables and the variables of its statistics.  SPARSE, MISSING and
# WEIGHT change the rows only.

#' @noRd
freq_ir <- S7::new_class(
  "freq_ir",
  package = "sasonr",
  parent = sas_proc_ir,
  properties = list(
    # the step prints its tables (not NOPRINT)
    print = S7::class_logical,
    # ORDER=, NLEVELS
    order = S7::class_character,
    nlevels = S7::class_logical,
    # WEIGHT variable and its ZEROS option
    weight = NULL | S7::class_character,
    zeros = S7::class_logical,
    # the table requests: vars, opts (TABLES options, OUT=), line
    requests = S7::class_list,
    # EXACT statement keywords
    exact = S7::class_character,
    # the attributes of the variables the step reads (proc_var_info())
    info = S7::class_list,
    # the OUTPUT statement: name, ds_opts, kws
    output = NULL | S7::class_list
  ),
  validator = function(self) {
    if (length(self@weight) > 1L) {
      return("@weight names one variable at most")
    }
    rq_vars <- unlist(lapply(self@requests, `[[`, "vars"), use.names = FALSE)
    if (!all(c(rq_vars, self@by, self@weight) %in% names(self@info))) {
      return("@info must describe every variable the step reads")
    }
    if (!is.null(self@output) && !rlang::is_string(self@output$name)) {
      return("the OUTPUT statement names its data set")
    }
    NULL
  }
)

# The fields of a FREQ spec that are not IR properties (added for the run).
freq_spec_extra <- "inputs"

# The IR of computation spec `sp` (freq_step_spec()).
freq_ir_of <- function(sp) {
  if (S7::S7_inherits(sp, freq_ir)) {
    return(sp)
  }
  props <- setdiff(names(sp), freq_spec_extra)
  rlang::exec(freq_ir, !!!sp[props])
}

# The computation spec of IR `ir` (the list freq_compute() reads).
freq_spec_of <- function(ir) S7::props(ir)

# The variables of the OUT= data set of table request `rq` after the BY
# variables (the column specs of proc_out_meta()), or a string: why the layout
# is not planned.
freq_out_cols <- function(rq, info) {
  o <- rq$opts
  vars <- rq$vars
  k <- length(vars)
  num <- function(name, disp, label) {
    list(name = name, disp = disp, char = FALSE, len = 8L, label = label)
  }
  cols <- c(
    lapply(vars, freq_col_of, info = info),
    list(
      num("count", "COUNT", "Frequency Count"),
      num("percent", "PERCENT", "Percent of Total Frequency")
    )
  )
  if (k == 1L && isTRUE(o$outcum)) {
    cols <- c(
      cols,
      list(
        num("cum_freq", "CUM_FREQ", "Cumulative Frequency Count"),
        num("cum_pct", "CUM_PCT", "Cumulative Percent")
      )
    )
  }
  if (k > 1L && isTRUE(o$outpct)) {
    if (k > 2L || isTRUE(o$list)) {
      # (freq_nway() fails loud)
      return("OUTPCT for an n-way or LIST table is not supported")
    }
    cols <- c(
      cols,
      list(
        num("pct_row", "PCT_ROW", "Percent of Row Frequency"),
        num("pct_col", "PCT_COL", "Percent of Column Frequency")
      )
    )
  }
  cols
}

# The OUTPUT statement keywords as the variables they write: keyword, name as
# written, label.
freq_output_map <- list(
  n = list(c("n", "N", "Number of Subjects")),
  nmiss = list(c("nmiss", "NMISS", "Number of Missing Observations")),
  pchi = list(
    c("pchi", "_PCHI_", "Chi-Square"),
    c("df_pchi", "DF_PCHI", "DF for Chi-Square"),
    c("p_pchi", "P_PCHI", "P-value for Chi-Square")
  ),
  lrchi = list(
    c("lrchi", "_LRCHI_", "Likelihood Ratio Chi-Square"),
    c("df_lrchi", "DF_LRCHI", "DF for Likelihood Ratio Chi-Square"),
    c("p_lrchi", "P_LRCHI", "P-value for Likelihood Ratio Chi-Square")
  ),
  ajchi = list(
    c("ajchi", "_AJCHI_", "Continuity Adj. Chi-Square"),
    c("df_ajchi", "DF_AJCHI", "DF for Continuity Adj. Chi-Square"),
    c("p_ajchi", "P_AJCHI", "P-value for Continuity Adj. Chi-Square")
  ),
  mhchi = list(
    c("mhchi", "_MHCHI_", "Mantel-Haenszel Chi-Square"),
    c("df_mhchi", "DF_MHCHI", "DF for Mantel-Haenszel Chi-Square"),
    c("p_mhchi", "P_MHCHI", "P-value for Mantel-Haenszel Chi-Square")
  ),
  phi = list(c("phi", "_PHI_", "Phi Coefficient")),
  contgy = list(c("contgy", "_CONTGY_", "Contingency Coefficient")),
  cramv = list(c("cramv", "_CRAMV_", "Cramer's V")),
  cmhcor = list(
    c("cmhcor", "_CMHCOR_", "CMH Nonzero Correlation"),
    c("df_cmhcor", "DF_CMHCOR", "DF for CMH Nonzero Correlation"),
    c("p_cmhcor", "P_CMHCOR", "P-value for CMH Nonzero Correlation")
  ),
  cmhrms = list(
    c("cmhrms", "_CMHRMS_", "CMH Row Mean Scores Differ"),
    c("df_cmhrms", "DF_CMHRMS", "DF for CMH Row Mean Scores Differ"),
    c("p_cmhrms", "P_CMHRMS", "P-value for CMH Row Mean Scores Differ")
  ),
  cmhga = list(
    c("cmhga", "_CMHGA_", "CMH General Association"),
    c("df_cmhga", "DF_CMHGA", "DF for CMH General Association"),
    c("p_cmhga", "P_CMHGA", "P-value for CMH General Association")
  )
)

# The statistics the OUTPUT keywords `kws` write, in order.
freq_output_stats <- function(kws) {
  exp <- vctrs::list_unchop(
    lapply(kws, function(k) {
      switch(
        k,
        chisq = c("pchi", "lrchi", "ajchi", "mhchi", "phi", "contgy", "cramv"),
        cmh = c("cmhcor", "cmhrms", "cmhga"),
        cmh1 = "cmhcor",
        cmh2 = c("cmhcor", "cmhrms"),
        binomial = abort_unsupported(
          "PROC FREQ OUTPUT BINOMIAL (output variable layout not supported)"
        ),
        k
      )
    }),
    ptype = character(),
    name_spec = rlang::zap()
  )
  unique(exp)
}

# The variables of the OUTPUT statement data set (column specs with `key`, the
# statistic): the BY variables, then the statistics of `stats`
# (freq_output_stats()); `ajchi` whether the continuity-adjusted chi-square is
# written (a 2x2 table only).
freq_output_cols <- function(sp, stats, ajchi) {
  cols <- lapply(sp$by, function(v) freq_col_of(v, sp$info))
  for (e in stats) {
    if (e == "ajchi" && !ajchi) {
      next
    }
    for (m in freq_output_map[[e]]) {
      cols <- c(
        cols,
        list(list(
          name = tolower(m[2]),
          disp = m[2],
          char = FALSE,
          len = 8L,
          label = m[3],
          key = m[1]
        ))
      )
    }
  }
  cols
}

# The layout of the data set with variables `cols` and data set options
# `ds_opts` (KEEP=/DROP=/RENAME=).
freq_layout_of <- function(cols, ds_opts, line, name) {
  nms <- vapply(cols, `[[`, "", "name")
  if (anyDuplicated(nms)) {
    return(sas_layout_undetermined(reason = "a table variable has the name of a statistic"))
  }
  m <- proc_out_meta(cols)
  if (length(ds_opts) > 0) {
    d0 <- tibble::as_tibble(stats::setNames(rep(list(logical()), length(m@names)), m@names))
    m <- proc_out_options(d0, m, ds_opts, line, name, warned = TRUE)$meta
  }
  m
}

# The layouts of the OUT= data sets and the OUTPUT statement data set, after
# their KEEP=/DROP=/RENAME=.
S7::method(proc_plan, freq_ir) <- function(ir, input_layout, ...) {
  sp <- freq_spec_of(ir)
  layout_check_input(sp$info, input_layout, sp$line)
  by_cols <- lapply(sp$by, function(v) freq_col_of(v, sp$info))
  outs <- list()
  rq_out <- Filter(function(r) !is.null(r$opts$out), sp$requests)
  names_out <- vapply(rq_out, function(r) r$opts$out$name, "")
  for (r in rq_out) {
    nm <- r$opts$out$name
    cols <- freq_out_cols(r, sp$info)
    outs[[nm]] <- if (sum(names_out == nm) > 1L) {
      sas_layout_undetermined(reason = "several table requests write the same OUT= data set")
    } else if (is.character(cols)) {
      sas_layout_undetermined(reason = cols)
    } else {
      freq_layout_of(c(by_cols, cols), r$opts$out$options, r$line, nm)
    }
  }
  if (!is.null(sp$output)) {
    nm <- sp$output$name
    stats <- if (!"binomial" %in% sp$output$kws) freq_output_stats(sp$output$kws)
    outs[[nm]] <- if ("binomial" %in% sp$output$kws) {
      # (freq_output_stats() fails loud when the step runs)
      sas_layout_undetermined(reason = "OUTPUT BINOMIAL is not supported")
    } else if (nm %in% names_out) {
      sas_layout_undetermined(reason = "the OUTPUT data set is also an OUT= data set")
    } else if (length(sp$requests) > 1L && length(sp$by) == 0L) {
      # (freq_output_data() fails loud)
      sas_layout_undetermined(reason = "OUTPUT statement with more than one table request")
    } else if ("ajchi" %in% stats) {
      sas_layout_undetermined(
        reason = "the continuity-adjusted chi-square is written for a 2x2 table only"
      )
    } else {
      freq_layout_of(freq_output_cols(sp, stats, FALSE), sp$output$ds_opts, sp$line, nm)
    }
  }
  outs
}

# The result of the step (tables, data, events: freq_compute()); every output
# data set is checked against proc_plan().
S7::method(proc_execute, freq_ir) <- function(ir, data, ...) {
  sp <- freq_spec_of(ir)
  lay <- proc_plan(ir, layout_of_input(data, sp$info))
  res <- freq_compute(data, sp)
  for (nm in names(res$data)) {
    descriptor_assert(lay[[nm]], res$data[[nm]]$data, res$data[[nm]]$meta, nm, sp$line)
  }
  res
}
