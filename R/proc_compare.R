# PROC COMPARE (spec 05 2.5): parser, step specification, compute kernel and
# listing.
#
# Two forms (spec 12): the procedure form sas_proc_compare() on two data
# frames, and the step sas_proc_step(s, sas_proc_compare(base = "a", compare =
# "b", ...)) in a session; a step of a program translates through
# translate_proc_form() (registry `form`: compare_step_spec(),
# compare_form_outputs()).
#   compare_kernel(base_df, comp_df, ...)  pure: two data frames in, the
#                                          comparison result out
#   compare_compute(df, spec, settings)    the PROC registry entry: BASE= in
#                                          `df`, COMPARE= in
#                                          `spec$inputs$compare`; the ODS
#                                          tables, OUT=/OUTSTATS= and &SYSINFO
#                                          out
# The listing is rendered from the result; the program text is never rebuilt.

# ---- parser ------------------------------------------------------------------

parse_proc_compare <- function(p, line, pname = "compare") {
  advance(p)
  start <- p$pos
  opts <- parse_compare_options(p, line, pname)
  # the text of the options (the R call of the step, proc_api.R)
  opt_text <- if (p$pos > start) tok_render(p, start, p$pos - 1L)
  advance(p)
  body <- proc_parse_body(p, pname, parse_compare_stmt)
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

# The options of the PROC COMPARE statement, up to its semicolon.
# BASE=, COMPARE=, OUT= and OUTSTATS= take a data set name; OUTNOEQUAL,
# OUTBASE, OUTCOMP, OUTDIF, OUTALL, OUTPERCENT, NOPRINT, BRIEF, NOSUMMARY,
# LISTALL, ALLSTATS and EQUAL are switches.
parse_compare_options <- function(p, line, pname = "compare") {
  opts <- list()
  while (tk_type(p) != "semi") {
    if (at_eof(p)) {
      abort_syntax("missing semicolon after PROC COMPARE", line)
    }
    if (tk_type(p) != "name") {
      abort_syntax(paste("unexpected", tok_desc(p), "in PROC COMPARE"), line)
    }
    o <- tk_low(p)
    oline <- tk_line(p)
    if (is_op(p, "=", 1L)) {
      advance(p, 2L)
      if (o %in% c("base", "compare")) {
        opts[[o]] <- parse_ds_ref(p, "input")
        next
      }
      if (o %in% c("out", "outstats")) {
        opts[[o]] <- parse_ds_ref(p, "output")
        next
      }
      if (o == "maxprint") {
        opts[["maxprint"]] <- parse_compare_maxprint(p, oline)
        next
      }
      if (
        o %in%
          c(
            "allstats",
            "allvars",
            "allobs",
            "printall",
            "transpose",
            "briefsummary",
            "novalues",
            "listequalvar",
            "fuzz",
            "nomissbase",
            "nomisscomp",
            "nomissing",
            "nomiss",
            "warning",
            "error",
            "note"
          )
      ) {
        abort_unsupported(paste0("PROC COMPARE option ", toupper(o), "="), oline)
      }
      if (o == "criterion") {
        opts[[o]] <- as.numeric(parse_opt_number(p, oline, int = FALSE))
        next
      }
      if (o == "method") {
        v <- tolower(parse_opt_value(p, o, oline))
        if (!v %in% c("exact", "absolute", "relative", "percent")) {
          abort_syntax(paste0("Invalid METHOD= value ", toupper(v)), oline)
        }
        opts[[o]] <- v
        next
      }
      abort_unsupported(paste0("PROC COMPARE option ", toupper(o), "="), oline)
    }
    if (
      o %in%
        c(
          "noprint",
          "brief",
          "nosummary",
          "outnoequal",
          "outbase",
          "outcomp",
          "outdif",
          "outall",
          "outpercent",
          "listall"
        )
    ) {
      opts[[o]] <- TRUE
      advance(p)
      next
    }
    # (doc) documented but not implemented: fail loud, never ignored
    if (
      o %in%
        c(
          "allstats",
          "allvars",
          "allobs",
          "printall",
          "transpose",
          "briefsummary",
          "novalues",
          "listequalvar",
          "warning",
          "error",
          "note"
        )
    ) {
      abort_unsupported(paste0("PROC COMPARE option ", toupper(o)), oline)
    }
    abort_unsupported(paste0("PROC COMPARE option ", toupper(o)), oline)
  }
  if (is.null(opts[["base"]]) || is.null(opts[["compare"]])) {
    # without COMPARE= SAS compares the data set with itself (VAR/WITH), and
    # without BASE= it uses _LAST_: not implemented, so not a syntax error either
    abort_unsupported("PROC COMPARE without BASE= or COMPARE=", line)
  }
  # (review) data set options on COMPARE= would have to apply to that read
  if (length(opts[["compare"]][["options"]])) {
    abort_unsupported("PROC COMPARE with data set options on COMPARE=", line)
  }
  opts
}

# One statement of PROC COMPARE.
parse_compare_stmt <- function(p, kw, sline) {
  if (kw %in% c("var", "with", "id")) {
    return(parse_items_stmt(p, kw))
  }
  if (kw == "by") {
    return(parse_by(p))
  }
  abort_unsupported(paste0("PROC COMPARE statement ", toupper(kw)), sline)
}

# ---- the step (registry `form`) ----------------------------------------------

# The specification of a PROC COMPARE step (registry `form$step_spec`, shared
# by the translator and the procedure form sas_proc_compare()):
# list(spec, inp, reads, warnings).  `inp` reads BASE= (the main input, with
# its data set options), `reads$compare` reads COMPARE= (after BASE=, with its
# read NOTE); the metadata of both data sets (type, length, format and label
# of each variable) is part of the spec.
compare_step_spec <- function(step, meta, last) {
  o <- step$options
  line <- step$line
  # the parser requires both data sets; the procedure and step forms check here
  if (is.null(o[["base"]]) || is.null(o[["compare"]])) {
    abort_unsupported("PROC COMPARE without BASE= or COMPARE=", line)
  }
  # (review) data set options on COMPARE= would have to apply to that read
  if (length(o[["compare"]][["options"]])) {
    abort_unsupported("PROC COMPARE with data set options on COMPARE=", line)
  }
  inp <- proc_input(step, meta, last)
  st <- inp$st
  cstep <- step
  cstep$options[["base"]] <- o[["compare"]]
  cstep$stmts <- list()
  cinp <- proc_input(cstep, meta, NULL)
  resolve <- function(kind) {
    ss <- Filter(function(s) identical(s$stmt, kind), step$stmts)
    if (length(ss) == 0) {
      return(character())
    }
    unique(vctrs::list_unchop(
      lapply(ss, function(s) proc_resolve(s$items, st, s$line)),
      ptype = character(),
      name_spec = rlang::zap()
    ))
  }
  vars <- resolve("var")
  # WITH variables belong to COMPARE=, so they cannot be resolved against BASE=.
  with <- unique(vctrs::list_unchop(
    lapply(Filter(function(s) identical(s$stmt, "with"), step$stmts), function(s) {
      vapply(s$items, function(it) as.character(it$name %||% ""), "")
    }),
    ptype = character(),
    name_spec = rlang::zap()
  ))
  with <- with[nzchar(with)]
  ids <- resolve("id")
  by <- unique(unlist(lapply(Filter(function(s) identical(s$stmt, "by"), step$stmts), function(s) {
    s$vars
  })))
  # CRITERION= without METHOD= compares RELATIVE.
  method <- if (!is.null(o[["method"]])) {
    o[["method"]]
  } else if (!is.null(o[["criterion"]])) {
    "relative"
  } else {
    "exact"
  }
  spec <- list(
    name = "compare",
    line = line,
    base = o[["base"]][["name"]],
    compare = o[["compare"]][["name"]],
    vars = vars,
    with = with,
    ids = ids,
    by = by,
    method = method,
    explicit_method = !is.null(o[["method"]]),
    criterion_given = !is.null(o[["criterion"]]),
    criterion = if (is.null(o[["criterion"]])) 1e-5 else o[["criterion"]],
    maxprint = o[["maxprint"]],
    brief = isTRUE(o[["brief"]]),
    nosummary = isTRUE(o[["nosummary"]]),
    listall = isTRUE(o[["listall"]]),
    noprint = isTRUE(o[["noprint"]]),
    out = if (is.null(o[["out"]])) NULL else o[["out"]][["name"]],
    outstats = if (is.null(o[["outstats"]])) NULL else o[["outstats"]][["name"]],
    outnoequal = isTRUE(o[["outnoequal"]]),
    out_base = isTRUE(o[["outbase"]]),
    out_comp = isTRUE(o[["outcomp"]]),
    out_dif = isTRUE(o[["outdif"]]),
    out_all = isTRUE(o[["outall"]]),
    out_percent = isTRUE(o[["outpercent"]]),
    info = proc_var_info(st, inp$ds$out_names),
    meta_base = proc_meta(st, inp$ds$out_names),
    meta_comp = proc_meta(cinp$st, cinp$ds$out_names)
  )
  list(spec = spec, inp = inp, reads = list(compare = cinp), warnings = character())
}

# The output data sets of a PROC COMPARE computation `spec` as the
# translation knows them (registry `form$outputs`): OUT= and OUTSTATS=,
# without metadata (their variables are known when the step has run).
compare_form_outputs <- function(spec) {
  list(names = c(spec$out, spec$outstats), meta = list(), warnings = character())
}

#' Options of the PROC COMPARE statement
#'
#' Builds the `options` argument of [sas_proc_compare()]: one argument per
#' option of the PROC COMPARE statement that sasonr implements, with the
#' default of the statement. An option that is not an argument here is not
#' implemented. A plain list (`options = list(brief = TRUE)`) is accepted too
#' and checked by the same rules. The data sets (`base`, `compare`, `out`,
#' `outstats`) are arguments of the procedure, not options.
#'
#' @param noprint No printed output (OUT= and OUTSTATS= are still written).
#' @param brief The short report.
#' @param nosummary No summary reports.
#' @param listall List the variables and observations found in one data set
#'   only.
#' @param maxprint The most differences printed, per variable and in total.
#' @param method How two numbers are compared: `"exact"` (the default),
#'   `"absolute"`, `"relative"` or `"percent"`.
#' @param criterion The criterion of `method` (with a criterion and no
#'   method the comparison is relative).
#' @param outnoequal Only the observations with a difference in the OUT=
#'   data set.
#' @param outbase,outcomp,outdif,outall,outpercent The observations the OUT=
#'   data set holds for each pair: the BASE= values, the COMPARE= values, the
#'   differences (the default), all four, the percent differences.
#' @return A `sasonr_proc_options` object: the options given, in the order
#'   given (switches that are `FALSE` and values that are `NULL` left out).
#' @examples
#' sas_compare_options(brief = TRUE, method = "absolute", criterion = 0.01)
#' a <- data.frame(id = c(1, 2, 3), x = c(1, 2, 3))
#' b <- data.frame(id = c(1, 2, 3), x = c(1, 2, 3.001))
#' res <- a |>
#'   sas_proc_compare(
#'     compare = b,
#'     id = id,
#'     out = "diffs",
#'     options = sas_compare_options(noprint = TRUE, outnoequal = TRUE)
#'   )
#' sas_out(res, "diffs")
#' @export
sas_compare_options <- function(
  noprint = FALSE,
  brief = FALSE,
  nosummary = FALSE,
  listall = FALSE,
  maxprint = NULL,
  method = NULL,
  criterion = NULL,
  outnoequal = FALSE,
  outbase = FALSE,
  outcomp = FALSE,
  outdif = FALSE,
  outall = FALSE,
  outpercent = FALSE
) {
  nms <- proc_options_names(sys.call(), names(formals(sys.function())))
  proc_options_new("compare", mget(nms, envir = environment()))
}

#' PROC COMPARE
#'
#' The procedure form of PROC COMPARE: one step on two data frames, without a
#' session. The result is a value (a `sasonr_proc_result`) that holds the ODS
#' tables, the OUT= and OUTSTATS= data sets, the listing, the messages and
#' the SYSINFO return code of the step; nothing is printed until the result
#' is printed.
#'
#' In a session the same call runs as a step inside [sas_proc_step()]: there
#' `base` and `compare` name data sets of the session (`base = "adsl"`, or
#' with data set options `base = sas_dataset("adsl", where = sas_expr("age >
#' 60"))`), and the step writes the log, the listing, the output data sets
#' and the macro variable SYSINFO of the session. Inside `sas_proc_step()`
#' the call is not run as written: the step gives it the data sets of the
#' session and the settings of the session.
#'
#' The options of the PROC statement are one argument, `options`
#' ([sas_compare_options()] or a plain list). `base`, `compare`, `out` and
#' `outstats` are arguments of their own. Each statement is an argument named
#' after it, in the order of the step: `id`, `by`, `var` and `with` as
#' variable names (`id = c(usubjid, visitnum)`) or as the statement's text
#' (`var = "x1-x5"`). A value held in a variable is injected with `!!`.
#'
#' The data frames are compared as two data sets named after the variables
#' they were given as (`a |> sas_proc_compare(compare = b)` compares WORK.A
#' with WORK.B); their variables take their label, format, informat and
#' length from the column attributes, as for [sas_proc_means()]. Both data
#' sets must be given: without `compare` the call fails.
#'
#' @param base A data frame (the BASE= data set).
#' @param compare A data frame (the COMPARE= data set).
#' @param ... The statements, as arguments named after them.
#' @param out,outstats The OUT= and OUTSTATS= data sets (names).
#' @param options The options of the PROC statement: [sas_compare_options()],
#'   or a list of them.
#' @param .settings The settings the procedure reads (LINESIZE, the user
#'   formats, the TITLE lines that head the listing, ...): [sas_settings()].
#' @return A `sasonr_proc_result`, with the parts and the printing of the
#'   result of [sas_proc_means()]: [sas_listing()] the report, [sas_out()] the
#'   OUT= and OUTSTATS= data sets, `res$macro$sysinfo$value` the SYSINFO
#'   return code (`"0"` when the data sets are equal). The ODS tables of PROC
#'   COMPARE have no HTML view yet: `sas_html()` fails, and printing shows the
#'   listing.
#' @examples
#' a <- data.frame(id = c(1, 2, 3), x = c(1, 2, 3))
#' b <- data.frame(id = c(1, 2, 3), x = c(1, 2, 9))
#' res <- a |> sas_proc_compare(compare = b, id = id)
#' cat(sas_listing(res)[1:12], sep = "\n")
#' res$macro$sysinfo$value
#' @export
sas_proc_compare <- function(
  base,
  compare = NULL,
  ...,
  out = NULL,
  outstats = NULL,
  options = NULL,
  .settings = sas_settings()
) {
  proc_form_call(
    "compare",
    list(base = base, compare = compare, out = out, outstats = outstats),
    list(base = substitute(base), compare = substitute(compare)),
    rlang::enexprs(...),
    options,
    NULL,
    .settings,
    match.call()
  )
}

# ---- comparison kernel (pure) ------------------------------------------------

cmp_char <- function(x) chr_rtrim(as.character(x))
cmp_missing <- function(x) if (is.numeric(x)) is.na(x) else is.na(x) | cmp_char(x) == ""
cmp_equal <- function(a, b, char, method, criterion) {
  # a missing character value is a blank: NA and "" are equal
  if (char) {
    return(identical(cmp_char(a), cmp_char(b)))
  }
  an <- is.na(a)
  bn <- is.na(b)
  if (an || bn) {
    # two missing values are equal only when their missing codes agree
    ac <- tryCatch(sas_miss_code(a), error = function(e) NA_integer_)
    bc <- tryCatch(sas_miss_code(b), error = function(e) NA_integer_)
    return(identical(ac, bc))
  }
  diff <- abs(as.numeric(a) - as.numeric(b))
  if (method == "exact") {
    return(diff == 0)
  }
  if (method == "absolute") {
    return(diff <= criterion)
  }
  if (method == "relative") {
    return(diff <= criterion * (abs(as.numeric(a)) + abs(as.numeric(b))) / 2)
  }
  if (method == "percent") {
    if (as.numeric(a) == 0) {
      return(diff == 0)
    }
    return(100 * diff / abs(as.numeric(a)) <= criterion)
  }
  FALSE
}

# The comparison of two data frames the way PROC COMPARE compares two data
# sets (the kernel of compare_compute()): the matched pairs, the
# per-variable and per-observation counts, the differences, the attribute
# differences and `sysinfo`.  `id` the ID variables (without them the
# observations match by position), `var`/`with` the VAR and WITH variables
# (by default the ones in common), `method`/`criterion` METHOD= and
# CRITERION= (with a criterion and no method the comparison is relative:
# `explicit_method` FALSE).
compare_kernel <- function(
  base_df,
  comp_df,
  id = character(),
  var = character(),
  with = character(),
  method = c("exact", "absolute", "relative", "percent"),
  criterion = 1e-5,
  explicit_method = TRUE
) {
  method <- match.arg(method)
  base_df <- tibble::as_tibble(base_df)
  comp_df <- tibble::as_tibble(comp_df)
  # a factor compares as its labels (SAS has no factor)
  unfactor <- function(d) {
    for (v in names(d)) {
      if (is.factor(d[[v]])) d[[v]] <- as.character(d[[v]])
    }
    d
  }
  base_df <- unfactor(base_df)
  comp_df <- unfactor(comp_df)
  id <- as.character(id)
  var <- as.character(var)
  with <- as.character(with)
  common <- intersect(names(base_df), names(comp_df))
  if (length(var) > 0) {
    if (length(with) > 0) {
      if (length(with) != length(var)) {
        abort_syntax("VAR and WITH lists must have the same number of variables")
      }
      pairs <- data.frame(base = var, compare = with, stringsAsFactors = FALSE)
    } else {
      pairs <- data.frame(base = var, compare = var, stringsAsFactors = FALSE)
    }
  } else {
    pairs <- data.frame(base = common, compare = common, stringsAsFactors = FALSE)
  }
  # ID variables are not compared as values
  if (length(id) > 0 && length(var) == 0) {
    pairs <- pairs[!(pairs$base %in% id), , drop = FALSE]
  }
  miss <- setdiff(c(pairs$base, pairs$compare), c(names(base_df), names(comp_df)))
  if (length(miss) > 0) {
    abort_runtime(paste0("Variable ", toupper(miss[1]), " not found"))
  }
  for (i in seq_len(nrow(pairs))) {
    bv <- pairs$base[i]
    cv <- pairs$compare[i]
    if (!bv %in% names(base_df) || !cv %in% names(comp_df)) {
      abort_unsupported(paste0(
        "PROC COMPARE with a variable present in only one data set (",
        toupper(bv),
        ")"
      ))
    }
  }
  conflicting <- character()
  keep <- rep(TRUE, nrow(pairs))
  for (i in seq_len(nrow(pairs))) {
    bv <- pairs$base[i]
    cv <- pairs$compare[i]
    if (is.character(base_df[[bv]]) != is.character(comp_df[[cv]])) {
      conflicting <- c(conflicting, bv)
      keep[i] <- FALSE
    }
  }
  pairs <- pairs[keep, , drop = FALSE]
  n_common <- 0L
  dup_base <- character()
  dup_comp <- character()
  dup_b <- integer()
  dup_c <- integer()
  if (length(id) > 0) {
    key_of <- function(d) {
      parts <- lapply(id, function(v) {
        x <- d[[v]]
        if (is.numeric(x)) {
          # one value at a time: the missing code, then the double itself
          vapply(x, function(e) paste0(sas_miss_code(e), "\r", sprintf("%.17g", e)), "")
        } else {
          # a missing character value is a blank, and `.` is not `NA`
          vapply(x, function(e) if (is.na(e)) "\r\001" else paste0("\r", cmp_char(e)), "")
        }
      })
      do.call(paste, c(parts, list(sep = "\v")))
    }
    bk <- key_of(base_df)
    ck <- key_of(comp_df)
    # duplicate ID values and an ID the input had to sort are not implemented:
    # fail loud rather than drop or reorder observations
    dup_lines <- function(keys, d, nm) {
      out <- character()
      d2 <- which(duplicated(keys))
      if (!length(d2)) {
        return(out)
      }
      k0 <- d2[1L]
      idv <- id[1L]
      out <- c(
        out,
        sprintf(
          "WARNING: The data set WORK.%s contains a duplicate observation at observation number %d.",
          nm,
          k0
        ),
        sprintf("NOTE: At observation %d the current and previous ID values are:", k0),
        sprintf("      %s=%s.", idv, cmp_char(d[[idv]][k0])),
        "NOTE: Further warnings for duplicate observations in this data set will not be printed."
      )
      out
    }
    dup_base <- dup_lines(bk, base_df, "BASE")
    dup_comp <- dup_lines(ck, comp_df, "COMPARE")
    sorted_by_id <- function(d) {
      for (v in id) {
        x <- d[[v]]
        if (is.numeric(x)) {
          xx <- x
          xx[is.na(xx)] <- Inf
          if (is.unsorted(xx)) return(FALSE)
        } else if (is.unsorted(cmp_char(x))) {
          return(FALSE)
        }
      }
      TRUE
    }
    if (!sorted_by_id(base_df)) {
      abort_unsupported("PROC COMPARE with an ID the input had to sort (BASE=)")
    }
    if (!sorted_by_id(comp_df)) {
      abort_unsupported("PROC COMPARE with an ID the input had to sort (COMPARE=)")
    }
    # the first observation with a repeated ID takes part
    idx_b <- which(!duplicated(bk))
    idx_c <- which(!duplicated(ck))
    dup_b <- which(duplicated(bk))
    dup_c <- which(duplicated(ck))
    kb <- bk[idx_b]
    kc <- ck[idx_c]
    mc <- match(kb, kc)
    only_b <- setdiff(seq_along(bk), idx_b[!is.na(mc)])
    mc2 <- match(kc, kb)
    only_c <- setdiff(seq_along(ck), idx_c[!is.na(mc2)])
    idx <- data.frame(b = idx_b[!is.na(mc)], c = idx_c[mc[!is.na(mc)]])
    id_mode <- TRUE
  } else {
    n <- min(nrow(base_df), nrow(comp_df))
    idx <- data.frame(b = seq_len(n), c = seq_len(n))
    only_b <- if (nrow(base_df) > n) (n + 1L):nrow(base_df) else integer()
    only_c <- if (nrow(comp_df) > n) (n + 1L):nrow(comp_df) else integer()
    id_mode <- FALSE
  }
  n_common <- nrow(idx)
  ndiff <- integer(nrow(pairs))
  maxdiff <- rep(NA_real_, nrow(pairs))
  missdiff <- integer(nrow(pairs))
  unequal <- rep(FALSE, n_common)
  diffs <- list()
  # the largest difference over every pair of non-missing values, also the
  # ones inside the criterion (the Maximum Difference line)
  maxdiff_all <- 0
  for (vi in seq_len(nrow(pairs))) {
    vb <- base_df[[pairs$base[vi]]]
    vc <- comp_df[[pairs$compare[vi]]]
    char <- is.character(vb)
    nd <- 0L
    mx <- NA_real_
    md <- 0L
    for (k in seq_len(n_common)) {
      a <- vb[idx$b[k]]
      b <- vc[idx$c[k]]
      amiss <- cmp_missing(a)
      bmiss <- cmp_missing(b)
      if (!char && !amiss && !bmiss) {
        maxdiff_all <- max(maxdiff_all, abs(as.numeric(a) - as.numeric(b)))
      }
      if (!cmp_equal(a, b, char, method, criterion)) {
        nd <- nd + 1L
        unequal[k] <- TRUE
        if (amiss || bmiss) {
          md <- md + 1L
        }
        if (!char) {
          dd <- if (amiss || bmiss) NA_real_ else abs(as.numeric(a) - as.numeric(b))
          if (length(dd) > 0L && !is.na(dd)) {
            mx <- if (is.na(mx)) dd else max(mx, dd)
          }
          if (is.na(mx)) mx <- 0
        }
        diffs[[length(diffs) + 1L]] <- list(
          var = vi,
          obs = idx$b[k],
          base = a,
          compare = b,
          diff = if (char || amiss || bmiss) NA_real_ else as.numeric(a) - as.numeric(b),
          char = char
        )
      }
    }
    ndiff[vi] <- nd
    maxdiff[vi] <- if (is.na(mx)) 0 else mx
    missdiff[vi] <- md
  }
  total_exact <- 0L
  max_criterion <- 0
  max_crit_var <- rep(0, nrow(pairs))
  if (method != "exact") {
    for (vi in seq_len(nrow(pairs))) {
      vb <- base_df[[pairs$base[vi]]]
      vc <- comp_df[[pairs$compare[vi]]]
      if (is.character(vb)) {
        next
      }
      for (k in seq_len(n_common)) {
        a <- vb[idx$b[k]]
        b <- vc[idx$c[k]]
        if (is.na(a) || is.na(b)) {
          if (!identical(sas_miss_code(a), sas_miss_code(b))) {
            total_exact <- total_exact + 1L
          }
          next
        }
        av <- as.numeric(a)
        bv2 <- as.numeric(b)
        if (av != bv2) {
          total_exact <- total_exact + 1L
          r <- switch(
            method,
            relative = abs(av - bv2) / ((abs(av) + abs(bv2)) / 2),
            percent = 100 * abs(av - bv2) / abs(av),
            abs(av - bv2)
          )
          if (length(r) == 1L && is.finite(r)) {
            max_criterion <- max(max_criterion, r)
            max_crit_var[vi] <- max(max_crit_var[vi], r)
          }
        }
      }
    }
  }
  sysinfo <- 0L
  # (review) a variable in only one data set has a SYSINFO bit we do not know
  # with VAR= or WITH= the compared set is explicit and the two
  # bits below are not set; without them: 1024 for a variable
  # only in BASE, 2048 for one only in COMPARE, 3072 for one of each
  only_base_vars <- length(var) == 0L && length(setdiff(names(base_df), names(comp_df))) > 0L
  only_comp_vars <- length(var) == 0L && length(setdiff(names(comp_df), names(base_df))) > 0L
  if (only_base_vars) {
    sysinfo <- sysinfo + 1024L
  }
  if (only_comp_vars) {
    sysinfo <- sysinfo + 2048L
  }
  vars_one_side <- FALSE
  if (sum(ndiff) > 0L) {
    sysinfo <- sysinfo + 4096L
  }

  # 192 covers a pair of data sets where each has an observation the
  # other lacks (64 and 128 together); one side alone is not implemented
  if (length(only_b) > 0L) {
    sysinfo <- sysinfo + 64L
  }
  if (length(only_c) > 0L) {
    sysinfo <- sysinfo + 128L
  }
  list(
    pairs = pairs,
    idx = idx,
    n_common = n_common,
    id_mode = id_mode,
    only_b = only_b,
    only_c = only_c,
    dup_b = dup_b,
    dup_c = dup_c,
    ndiff = ndiff,
    maxdiff = maxdiff,
    maxdiff_all = maxdiff_all,
    missdiff = missdiff,
    unequal = unequal,
    diffs = diffs,
    total_unequal = sum(ndiff),
    total_exact = total_exact,
    max_criterion = max_criterion,
    max_crit_var = max_crit_var,
    nunequal_vars = sum(ndiff > 0L),
    nequal_vars = sum(ndiff == 0L),
    nunequal_obs = sum(unequal),
    nequal_obs = n_common - sum(unequal),
    sysinfo = sysinfo,
    method = method,
    criterion = criterion,
    explicit_method = explicit_method,
    nobs_base = nrow(base_df),
    nobs_comp = nrow(comp_df),
    nvar_base = ncol(base_df),
    nvar_comp = ncol(comp_df),
    nvar_common = length(common),
    ids = id,
    sysinfo_unknown = vars_one_side,
    conflicting = conflicting,
    dup_base = dup_base,
    dup_comp = dup_comp,
    n_var_stmt = length(var),
    n_with_stmt = length(with),
    vars_base_only = setdiff(names(base_df), names(comp_df)),
    vars_comp_only = setdiff(names(comp_df), names(base_df))
  )
}

# ---- registry entry ----------------------------------------------------------

compare_attr_rows <- function(base_df, comp_df, bmeta, cmeta, pairs) {
  rows <- list()
  for (i in seq_len(nrow(pairs))) {
    v <- pairs$base[i]
    cv <- pairs$compare[i]
    if (is.null(bmeta) || is.null(cmeta)) {
      next
    }
    bt <- bmeta$type[[v]] %||% if (is.character(base_df[[v]])) "char" else "num"
    ct <- cmeta$type[[cv]] %||% if (is.character(comp_df[[cv]])) "char" else "num"
    bl <- bmeta$len[[v]] %||% NA_integer_
    cl <- cmeta$len[[cv]] %||% NA_integer_
    bf <- fmt_text_of(bmeta$formats[[v]])
    cf <- fmt_text_of(cmeta$formats[[cv]])
    blab <- bmeta$labels[[v]] %||% ""
    clab <- cmeta$labels[[cv]] %||% ""
    if (!identical(bt, ct) || !identical(bl, cl) || !identical(bf, cf) || !identical(blab, clab)) {
      rows[[length(rows) + 1L]] <- list(
        variable = v,
        dataset = "WORK.BASE",
        type = toupper(as.character(bt)),
        len = as.character(bl),
        fmt = bf,
        lab = blab
      )
      rows[[length(rows) + 1L]] <- list(
        variable = v,
        dataset = "WORK.COMP",
        type = toupper(as.character(ct)),
        len = as.character(cl),
        fmt = cf,
        lab = clab
      )
    }
  }
  rows
}
fmt_text_of <- function(f) {
  if (is.null(f)) {
    return("")
  }
  if (is.list(f)) {
    return(f$text %||% "")
  }
  as.character(f)
}

compare_out_labels <- c("_TYPE_" = "Type of Observation", "_OBS_" = "Observation Number")
# the OUTSTATS= data set labels its columns as statistics
compare_outstats_labels <- c(
  "_VAR_" = "Base Variable Name",
  "_TYPE_" = "Name of Statistic",
  "_BASE_" = "Statistic for Base Values",
  "_COMP_" = "Statistic for Comparison Values",
  "_DIF_" = "Statistic for Difference Values",
  "_PCTDIF_" = "Statistic for Percent Difference Values"
)
compare_out_lens <- c("_TYPE_" = 8L, "_OBS_" = 8L)
compare_out_label <- function(nm, typemem = "COMP") {
  v <- unname((if (identical(typemem, "STAT")) compare_outstats_labels else compare_out_labels)[nm])
  if (length(v) == 0L || is.na(v)) NULL else v
}
compare_out_len <- function(nm, ch, v) {
  l <- unname(compare_out_lens[nm])
  if (length(l) && !is.na(l)) {
    return(l)
  }
  if (ch) max(nchar(v), 1L) else 8L
}
# WORK names are lower case; the display case (`_TYPE_`, ...) is in the metadata
compare_out_store <- function(d, typemem = "COMP", memlabel = "") {
  cols <- lapply(names(d), function(nm) {
    v <- d[[nm]]
    ch <- is.character(v)
    list(
      name = tolower(nm),
      disp = nm,
      char = ch,
      len = compare_out_len(nm, ch, v),
      label = compare_out_label(nm, typemem)
    )
  })
  names(d) <- tolower(names(d))
  m <- proc_out_meta(cols)
  m$typemem <- typemem
  m$memlabel <- memlabel
  list(data = d, meta = m)
}

# The procedure (pure): BASE= in `df`, COMPARE= in `spec$inputs$compare`
# (read by the step, compare_step_spec() `reads`), the metadata of both in
# `spec$meta_base` and `spec$meta_comp`; SYSINFO goes to the result
# (`macro`) for the session merge.
compare_compute <- function(df, spec, settings) {
  comp_df <- spec$inputs$compare
  if (is.null(comp_df)) {
    rlang::abort("PROC COMPARE was given no COMPARE= input", class = "sasonr_internal_error")
  }
  comp_df <- tibble::as_tibble(comp_df)
  spec$inputs <- NULL
  input <- list(meta_base = spec$meta_base, meta_comp = spec$meta_comp)
  bn <- spec$base
  cn <- spec$compare
  byv <- spec$by %||% character()
  if (length(byv) > 0L) {
    # the ODS side of a BY step is not implemented: the tables are group 1 only
    if (isTRUE(settings$ods_trace)) {
      abort_unsupported("PROC COMPARE BY with ODS TRACE", spec$line)
    }
    # the output data sets of a BY step are not implemented
    if (!is.null(spec$out) || !is.null(spec$outstats)) {
      abort_unsupported("PROC COMPARE BY with OUT= or OUTSTATS=", spec$line)
    }
    # the groups come out in the order of the input, which SAS only
    # produces for an input sorted by them
    key_order <- function(d, v) {
      x <- d[[v]]
      if (is.numeric(x)) {
        if (is.unsorted(x)) {
          abort_unsupported(
            paste0("PROC COMPARE BY on an unsorted data set (", toupper(v), ")"),
            spec$line
          )
        }
      } else if (is.unsorted(cmp_char(x))) {
        abort_unsupported(
          paste0("PROC COMPARE BY on an unsorted data set (", toupper(v), ")"),
          spec$line
        )
      }
    }
    for (v in byv) {
      key_order(df, v)
      key_order(comp_df, v)
    }
    key <- function(d) {
      do.call(paste, c(lapply(byv, function(v) cmp_char(d[[v]])), list(sep = "\r")))
    }
    kb <- key(df)
    kc <- key(comp_df)
    groups <- lapply(unique(kb), function(g) {
      b <- df[kb == g, , drop = FALSE]
      cv <- comp_df[kc == g, , drop = FALSE]
      gvar <- if (length(spec$vars)) {
        spec$vars
      } else {
        setdiff(intersect(names(b), names(cv)), c(byv, spec$ids))
      }
      r <- compare_kernel(
        b,
        cv,
        id = spec$ids,
        var = gvar,
        with = spec$with,
        method = spec$method,
        criterion = spec$criterion,
        explicit_method = isTRUE(spec$explicit_method)
      )
      r$base <- toupper(bn)
      r$compare <- toupper(cn)
      # duplicate ID values inside a BY group: the warning and the summary
      # lines of a group are not implemented
      if (length(r$dup_b) || length(r$dup_c)) {
        abort_unsupported("PROC COMPARE BY with duplicate ID values", spec$line)
      }
      r$obs_b <- which(kb == g)[r$idx$b]
      r$obs_c <- which(kc == g)[r$idx$c]
      r$only_b <- which(kb == g)[r$only_b]
      r$only_c <- which(kc == g)[r$only_c]
      r$id_values <- if (length(spec$ids)) {
        stats::setNames(lapply(spec$ids, function(v) b[[v]][r$idx$b]), spec$ids)
      } else {
        list()
      }
      r$id_base <- if (length(spec$ids)) {
        stats::setNames(lapply(spec$ids, function(v) b[[v]]), spec$ids)
      } else {
        list()
      }
      r$id_comp <- if (length(spec$ids)) {
        stats::setNames(lapply(spec$ids, function(v) cv[[v]]), spec$ids)
      } else {
        list()
      }
      r$vinfo <- lapply(r$pairs$base, function(v) {
        spec$info[[v]] %||% list(char = is.character(b[[v]]), len = NA_integer_)
      })
      r$by_label <- paste(
        paste(byv, vapply(byv, function(v) cmp_char(b[[v]][1]), ""), sep = "="),
        collapse = " "
      )
      r$frame <- list(base = b, comp = cv)
      r
    })
    res <- groups[[1L]]
    res$groups <- groups
    res$by <- byv
    res$sysinfo <- Reduce(bitwOr, c(0L, lapply(groups, function(g) as.integer(g$sysinfo))))
    # the global block reports the whole data sets
    res$nobs_base <- nrow(df)
    res$nobs_comp <- nrow(comp_df)
    res$nvar_base <- ncol(df)
    res$nvar_comp <- ncol(comp_df)
    res$nvar_common <- length(intersect(names(df), names(comp_df)))
  } else {
    res <- compare_kernel(
      df,
      comp_df,
      id = spec$ids,
      var = spec$vars,
      with = spec$with,
      method = spec$method,
      criterion = spec$criterion,
      explicit_method = isTRUE(spec$explicit_method)
    )
    # the duplicate-ID warning names the data set
    res$dup_base <- sub("WORK.BASE ", paste0("WORK.", toupper(bn), " "), res$dup_base, fixed = TRUE)
    res$dup_comp <- sub(
      "WORK.COMPARE ",
      paste0("WORK.", toupper(cn), " "),
      res$dup_comp,
      fixed = TRUE
    )
  }
  attr_diff <- compare_attr_rows(df, comp_df, input$meta_base, input$meta_comp, res$pairs)
  sysinfo <- res$sysinfo
  if (length(attr_diff) > 0L) {
    sysinfo <- sysinfo + 56L
  }
  # the PROBT row of OUTSTATS= comes from PROBT, which the registry
  # holds as approximate: strict mode refuses the step before SYSINFO is set
  if (!is.null(spec$outstats)) {
    feature_check("function", "probt", spec$line)
  }
  # (review) an unknown SYSINFO fails loud when it is read, not silently wrong
  macro <- list(
    sysinfo = list(
      value = as.character(sysinfo),
      unknown = if (isTRUE(res$sysinfo_unknown)) "PROC COMPARE with a variable in one data set only"
    )
  )

  info <- spec$info
  vinfo <- lapply(res$pairs$base, function(v) {
    inf <- info[[v]]
    if (is.null(inf)) list(char = is.character(df[[v]]), len = NA_integer_) else inf
  })
  id_values <- if (length(spec$ids)) {
    stats::setNames(lapply(spec$ids, function(v) df[[v]][res$idx$b]), spec$ids)
  } else {
    list()
  }
  id_base <- if (length(spec$ids)) {
    stats::setNames(lapply(spec$ids, function(v) df[[v]]), spec$ids)
  } else {
    list()
  }
  id_comp <- if (length(spec$ids)) {
    stats::setNames(lapply(spec$ids, function(v) comp_df[[v]]), spec$ids)
  } else {
    list()
  }
  ds_time <- sas_datetime_now()
  report <- c(
    res,
    list(
      base = toupper(bn),
      compare = toupper(cn),
      vinfo = vinfo,
      ds_time = ds_time,
      meta_base = input$meta_base %||% list(),
      meta_comp = input$meta_comp %||% list(),
      id_values = id_values,
      id_base = id_base,
      id_comp = id_comp,
      attr_diff = attr_diff,
      sysinfo = sysinfo,
      spec = spec
    )
  )

  tb <- new_sasonr_ods_table(
    tibble::tibble(
      dataset = c(toupper(bn), toupper(cn)),
      nobs = c(res$nobs_base, res$nobs_comp),
      nvar = c(res$nvar_base, res$nvar_comp)
    ),
    name = "CompareDatasets",
    label = "Datasets",
    path = "Compare.CompareDatasets",
    proc = "Compare",
    template = "compare.datasets",
    cols = ods_cols(name = c("dataset", "nobs", "nvar"), role = "stat")
  )
  tables <- list(validate_sasonr_ods_table(tb))
  if (length(attr_diff) > 0L) {
    cv <- new_sasonr_ods_table(
      tibble::tibble(variable = vapply(attr_diff, `[[`, "", "variable")),
      name = "CompareVariables",
      label = "Variables",
      path = "Compare.CompareVariables",
      proc = "Compare",
      template = "compare.empty",
      cols = ods_cols(name = "variable", role = "stat")
    )
    tables[[length(tables) + 1L]] <- validate_sasonr_ods_table(cv)
  }
  sm <- new_sasonr_ods_table(
    tibble::tibble(key = "summary"),
    name = "CompareSummary",
    label = "Summary",
    path = "Compare.CompareSummary",
    proc = "Compare",
    template = "compare.empty",
    cols = ods_cols(name = "key", role = "stat")
  )
  tables[[length(tables) + 1L]] <- validate_sasonr_ods_table(sm)
  out <- list()
  if (res$total_unequal > 0L) {
    d <- tibble::tibble(
      varnum = vapply(res$diffs, `[[`, 1L, "var"),
      obs = vapply(res$diffs, `[[`, 1L, "obs")
    )
    tables[[length(tables) + 1L]] <- validate_sasonr_ods_table(new_sasonr_ods_table(
      d,
      name = "CompareDifferences",
      label = "Differences",
      path = "Compare.CompareDifferences",
      proc = "Compare",
      template = "compare.empty",
      cols = ods_cols(name = names(d), role = "stat")
    ))
  }
  # OUT= / OUTSTATS= data sets
  memlab <- sprintf("Comparison of WORK.%s with WORK.%s", toupper(bn), toupper(cn))
  if (!is.null(spec$out)) {
    out[[spec$out]] <- compare_out_store(compare_out_data(res, report, df, comp_df), "COMP", memlab)
  }
  if (!is.null(spec$outstats)) {
    out[[spec$outstats]] <- compare_out_store(
      compare_outstats(res, report, df, comp_df),
      "STAT",
      memlab
    )
  }
  attr(tables[[1L]], "report") <- report
  list(tables = tables, data = out, events = character(), macro = macro)
}

# _TYPE_ rows of OUT=: DIF by default, plus BASE/COMPARE/PERCENT
# when the matching switch is given; OUTALL is all four.
# OUT= layout: _TYPE_, _OBS_, the ID variables, then every other
# variable of BASE in its order.  Numeric comparison variables hold the
# difference, ABASE/COMPARE hold the values, PERCENT the percent difference;
# a character variable holds dots, or the COMPARE value padded with dots when
# it differs.
compare_out_data <- function(res, report, base_df, comp_df) {
  spec <- report$spec
  types <- character()
  if (isTRUE(spec$out_all)) {
    types <- c("BASE", "COMPARE", "DIF", "PERCENT")
  } else {
    if (isTRUE(spec$out_base)) {
      types <- c(types, "BASE")
    }
    if (isTRUE(spec$out_comp)) {
      types <- c(types, "COMPARE")
    }
    if (isTRUE(spec$out_dif)) {
      types <- c(types, "DIF")
    }
    if (isTRUE(spec$out_percent)) {
      types <- c(types, "PERCENT")
    }
    if (!length(types)) types <- "DIF"
  }
  idx <- res$idx
  idv <- res$ids
  others <- setdiff(names(base_df), idv)
  unequal_of <- function(vi, k) {
    any(vapply(res$diffs, function(z) identical(z$var, vi) && identical(z$obs, idx$b[k]), NA))
  }
  rows <- list()
  for (k in seq_len(nrow(idx))) {
    if (isTRUE(spec$outnoequal) && !res$unequal[k]) {
      next
    }
    for (ty in types) {
      row <- list("_TYPE_" = ty, "_OBS_" = as.numeric(idx$b[k]))
      for (v in idv) {
        row[[v]] <- base_df[[v]][idx$b[k]]
      }
      for (v in others) {
        if (!v %in% names(comp_df)) {
          next
        }
        a <- base_df[[v]][idx$b[k]]
        b <- comp_df[[v]][idx$c[k]]
        vi <- match(v, res$pairs$base)
        eq <- if (is.na(vi)) {
          if (is.character(a)) {
            identical(cmp_char(a), cmp_char(b))
          } else {
            identical(sas_miss_code(a), sas_miss_code(b)) &&
              (is.na(a) || as.numeric(a) == as.numeric(b))
          }
        } else {
          res$ndiff[vi] >= 0L && !unequal_of(vi, k)
        }
        if (is.character(a)) {
          # a character variable shows dots, or the COMPARE value
          # padded with dots when the values differ
          vlen <- as.integer(report$vinfo[[match(v, res$pairs$base)]]$len %||% nchar(a))
          row[[v]] <- if (eq) {
            strrep(".", vlen)
          } else {
            paste0(cmp_char(b), strrep(".", max(0L, vlen - nchar(cmp_char(b)))))
          }
        } else {
          av <- as.numeric(a)
          bv <- as.numeric(b)
          row[[v]] <- switch(
            ty,
            BASE = av,
            COMPARE = bv,
            DIF = bv - av,
            PERCENT = 100 * (bv - av) / av
          )
          # with OUTNOEQUAL only the variables that differ keep a value
          if (isTRUE(spec$outnoequal) && ty %in% c("DIF", "PERCENT")) {
            if (is.na(vi) || !unequal_of(vi, k)) row[[v]] <- sas_missing(".E")
          }
        }
      }
      rows[[length(rows) + 1L]] <- row
    }
  }
  if (!length(rows)) {
    return(tibble::tibble())
  }
  alln <- unique(unlist(lapply(rows, names)))
  rows <- lapply(rows, function(r) {
    for (n in setdiff(alln, names(r))) {
      r[[n]] <- NA
    }
    r[alln]
  })
  df <- do.call(
    rbind,
    lapply(rows, function(r) as.data.frame(r, stringsAsFactors = FALSE, check.names = FALSE))
  )
  names(df) <- sub("^X_", "_", names(df))
  tibble::as_tibble(df)
}

# OUTSTATS= layout: _VAR_, _TYPE_, _BASE_, _COMP_, _DIF_, _PCTDIF_;
# eleven statistics per compared variable.
compare_outstat_names <- c(
  "N",
  "MEAN",
  "STD",
  "MAX",
  "MIN",
  "STDERR",
  "T",
  "PROBT",
  "NDIF",
  "DIFMEANS",
  "R,RSQ"
)
# the values of the OUTSTATS= data set:
# _DIF_ holds the statistic of the difference series (comp - base), _PCTDIF_ is
# 100 * _DIF_ / MEAN(base) for the statistics that carry a unit and the raw
# difference for the dimensionless ones (N, T, PROBT).  NDIF counts the unequal
# values on BASE and their percentage on COMPARE; DIFMEANS is the percent
# difference of the means; R,RSQ holds R on BASE and R squared on COMPARE.
compare_outstats <- function(res, report, base_df, comp_df) {
  tstat <- function(x) {
    n <- length(x)
    if (n < 2L) {
      return(NA_real_)
    }
    sdv <- stats::sd(x)
    if (!is.finite(sdv) || sdv == 0) {
      return(NA_real_)
    }
    mean(x) / (sdv / sqrt(n))
  }
  ptval <- function(t, n) {
    if (is.na(t) || n < 2L) {
      return(NA_real_)
    }
    # PROBT is approximate in the registry; feature_check() above is what gates it
    2 * stats::pt(-abs(t), df = n - 1L)
  }
  rows <- list()
  for (vi in seq_len(nrow(res$pairs))) {
    v <- res$pairs$base[vi]
    # OUTSTATS= statistics of a character variable: no defined result yet
    if (
      (v %in% names(base_df) && is.character(base_df[[v]])) ||
        (res$pairs$compare[vi] %in%
          names(comp_df) &&
          is.character(comp_df[[res$pairs$compare[vi]]]))
    ) {
      abort_unsupported(paste0("PROC COMPARE OUTSTATS= with the character variable ", toupper(v)))
    }
    a <- if (v %in% names(base_df)) as.numeric(base_df[[v]][res$idx$b]) else rep(NA_real_, 0)
    b <- if (v %in% names(comp_df)) as.numeric(comp_df[[v]][res$idx$c]) else rep(NA_real_, 0)
    n <- min(length(a), length(b))
    if (length(a)) {
      a <- a[seq_len(n)]
    }
    if (length(b)) {
      b <- b[seq_len(n)]
    }
    ok <- !is.na(a) & !is.na(b)
    av <- a[ok]
    bv <- b[ok]
    d <- bv - av
    ma <- if (length(av)) mean(av) else NA_real_
    mb <- if (length(bv)) mean(bv) else NA_real_
    md <- if (length(d)) mean(d) else NA_real_
    r <- if (length(av) > 1L && stats::sd(av) > 0 && stats::sd(bv) > 0) {
      stats::cor(av, bv)
    } else {
      NA_real_
    }
    ndif <- sum(av != bv)
    add_row <- function(type, base_v, comp_v, dif_v, pct_v) {
      rows[[length(rows) + 1L]] <<- list(
        "_VAR_" = v,
        "_TYPE_" = type,
        "_BASE_" = base_v,
        "_COMP_" = comp_v,
        "_DIF_" = dif_v,
        "_PCTDIF_" = pct_v
      )
    }
    unit <- list(
      MEAN = list(ma, mb, md),
      STD = list(
        if (length(av) > 1L) stats::sd(av) else NA_real_,
        if (length(bv) > 1L) stats::sd(bv) else NA_real_,
        if (length(d) > 1L) stats::sd(d) else NA_real_
      ),
      MAX = list(
        if (length(av)) max(av) else NA_real_,
        if (length(bv)) max(bv) else NA_real_,
        if (length(d)) max(d) else NA_real_
      ),
      MIN = list(
        if (length(av)) min(av) else NA_real_,
        if (length(bv)) min(bv) else NA_real_,
        if (length(d)) min(d) else NA_real_
      ),
      STDERR = list(
        if (length(av) > 1L) stats::sd(av) / sqrt(length(av)) else NA_real_,
        if (length(bv) > 1L) stats::sd(bv) / sqrt(length(bv)) else NA_real_,
        if (length(d) > 1L) stats::sd(d) / sqrt(length(d)) else NA_real_
      )
    )
    pct <- function(x) if (is.na(x) || is.na(ma) || ma == 0) NA_real_ else 100 * x / ma
    nv <- as.numeric(n)
    add_row("N", nv, nv, nv, nv)
    for (st in names(unit)) {
      u <- unit[[st]]
      add_row(st, u[[1]][1], u[[2]][1], u[[3]][1], pct(u[[3]][1]))
    }
    t_a <- tstat(av)
    t_b <- tstat(bv)
    t_d <- tstat(d)
    add_row("T", t_a, t_b, t_d, t_d)
    add_row(
      "PROBT",
      ptval(t_a, length(av)),
      ptval(t_b, length(bv)),
      ptval(t_d, length(d)),
      ptval(t_d, length(d))
    )
    add_row("NDIF", as.numeric(ndif), if (n) 100 * ndif / n else NA_real_, NA_real_, NA_real_)
    add_row(
      "DIFMEANS",
      if (is.na(md) || is.na(ma) || ma == 0) NA_real_ else 100 * md / ma,
      if (is.na(md) || is.na(mb) || mb == 0) NA_real_ else 100 * md / mb,
      md,
      NA_real_
    )
    add_row("R,RSQ", r, if (is.na(r)) NA_real_ else r * r, NA_real_, NA_real_)
  }
  if (!length(rows)) {
    return(tibble::tibble())
  }
  df <- do.call(
    rbind,
    lapply(rows, function(r) as.data.frame(r, stringsAsFactors = FALSE, check.names = FALSE))
  )
  names(df) <- sub("^X_", "_", names(df))
  tibble::as_tibble(df)
}

# ---- listing -----------------------------------------------------------------

compare_render <- function(tb, ls, ps = NULL) {
  rep <- attr(tb, "report", exact = TRUE)
  if (is.null(rep)) {
    return(character())
  }
  spec <- rep$spec
  if (isTRUE(spec$noprint)) {
    return(character())
  }
  mtxt <- if (rep$method == "relative" && !isTRUE(rep$explicit_method)) {
    "RELATIVE(2.21E-12)"
  } else {
    toupper(rep$method)
  }
  crit <- if (rep$method != "exact") {
    sprintf(", Criterion=%s", format(rep$criterion, scientific = FALSE, trim = TRUE))
  } else {
    ""
  }
  byv <- rep$by %||% character()
  head <- c(
    "The COMPARE Procedure",
    sprintf("Comparison of WORK.%s with WORK.%s", rep$base, rep$compare),
    sprintf("(Method=%s%s)", mtxt, crit),
    ""
  )
  if (!length(byv)) {
    return(c(head, compare_render_one(rep, spec, mtxt, crit)))
  }
  # with BY: one global block, then one block per BY group
  o <- c(
    "The COMPARE Procedure",
    sprintf("Comparison of WORK.%s with WORK.%s", rep$base, rep$compare),
    sprintf("(Method=%s%s)", mtxt, crit),
    "",
    "Data Set Summary",
    "",
    "Dataset             Created          Modified  NVar    NObs",
    "",
    sprintf(
      "WORK.%-5s  %s  %s %6d %7d",
      rep$base,
      rep$ds_time,
      rep$ds_time,
      rep$nvar_base,
      rep$nobs_base
    ),
    sprintf(
      "WORK.%-5s  %s  %s %6d %7d",
      rep$compare,
      rep$ds_time,
      rep$ds_time,
      rep$nvar_comp,
      rep$nobs_comp
    ),
    "",
    "",
    "Variables Summary",
    "",
    sprintf("Number of Variables in Common: %d.", rep$nvar_common),
    sprintf("Number of BY Variables: %d.", length(byv)),
    if (length(rep$ids)) sprintf("Number of ID Variables: %d.", length(rep$ids)),
    ""
  )
  # each BY group starts a new page
  for (g in rep$groups) {
    o <- c(
      o,
      as.character(lst_page_break()),
      "The COMPARE Procedure",
      sprintf("Comparison of WORK.%s with WORK.%s", g$base, g$compare),
      sprintf("(Method=%s%s)", mtxt, crit),
      "",
      g$by_label,
      "",
      compare_render_one(g, g$spec, mtxt, crit, by_label = g$by_label, skip_ds = TRUE)
    )
  }
  o
}
compare_render_one <- function(rep, spec, mtxt, crit, by_label = NULL, skip_ds = FALSE) {
  spec <- rep$spec
  o <- character()
  add <- function(...) o <<- c(o, ...)
  mtxt <- if (rep$method == "relative" && !isTRUE(rep$explicit_method)) {
    "RELATIVE(2.21E-12)"
  } else {
    toupper(rep$method)
  }
  # a non-EXACT comparison always shows the criterion, given or default
  crit <- if (rep$method != "exact") {
    sprintf(", Criterion=%s", format(rep$criterion, scientific = FALSE, trim = TRUE))
  } else {
    ""
  }
  unequal_vars <- which(rep$ndiff > 0L)
  short <- isTRUE(spec$brief) || isTRUE(spec$nosummary)
  ml <- function(x) {
    code <- tryCatch(sas_miss_code(x), error = function(e) 1L)
    if (is.na(code) || code == 1L) "." else LETTERS[code - 1L]
  }
  if (!short) {
    if (!skip_ds) {
      add("Data Set Summary", "", "Dataset             Created          Modified  NVar    NObs", "")
      add(
        sprintf(
          "WORK.%-5s  %s  %s %6d %7d",
          rep$base,
          rep$ds_time,
          rep$ds_time,
          rep$nvar_base,
          rep$nobs_base
        ),
        sprintf(
          "WORK.%-5s  %s  %s %6d %7d",
          rep$compare,
          rep$ds_time,
          rep$ds_time,
          rep$nvar_comp,
          rep$nobs_comp
        ),
        "",
        ""
      )
      add("Variables Summary", "")
      add(sprintf("Number of Variables in Common: %d.", rep$nvar_common))
      if (length(rep$conflicting %||% character())) {
        add(sprintf("Number of Variables with Conflicting Types: %d.", length(rep$conflicting)))
      }
      if (length(rep$ids)) {
        add(sprintf("Number of ID Variables: %d.", length(rep$ids)))
      }
      if (length(rep$dup_base %||% character())) {
        add(rep$dup_base)
      }
      if (length(rep$dup_comp %||% character())) {
        add(rep$dup_comp)
      }
      if (length(rep$vars_base_only)) {
        add(sprintf(
          "Number of Variables in WORK.%s but not in WORK.%s: %d.",
          rep$base,
          rep$compare,
          length(rep$vars_base_only)
        ))
      }
      if (length(rep$vars_comp_only)) {
        add(sprintf(
          "Number of Variables in WORK.%s but not in WORK.%s: %d.",
          rep$compare,
          rep$base,
          length(rep$vars_comp_only)
        ))
      }
      # the listing of the variables whose type differs
      if (length(rep$conflicting %||% character())) {
        add(
          "",
          "",
          "Listing of Common Variables with Conflicting Types",
          "",
          "Variable  Dataset    Type  Length",
          ""
        )
        for (v in rep$conflicting) {
          bt <- rep$meta_base$type[[v]] %||% "num"
          ct <- rep$meta_comp$type[[v]] %||% "num"
          bl <- rep$meta_base$len[[v]] %||% 8L
          cl <- rep$meta_comp$len[[v]] %||% 8L
          add(sprintf(
            "%-9s %-10s %-5s %7s",
            v,
            sprintf("WORK.%s", rep$base),
            if (identical(bt, "char")) "Char" else "Num",
            as.character(bl)
          ))
          add(sprintf(
            "%-9s %-10s %-5s %7s",
            "",
            sprintf("WORK.%s", rep$compare),
            if (identical(ct, "char")) "Char" else "Num",
            as.character(cl)
          ))
        }
        add("")
      }
      # LISTALL lists the one-sided variables by name
      if (isTRUE(spec[["listall"]])) {
        for (sd in list(
          list(v = rep$vars_base_only, a = rep$base, b = rep$compare, m = rep$meta_base),
          list(v = rep$vars_comp_only, a = rep$compare, b = rep$base, m = rep$meta_comp)
        )) {
          if (!length(sd$v)) {
            next
          }
          add(
            "",
            "",
            sprintf("Listing of Variables in WORK.%s but not in WORK.%s", sd$a, sd$b),
            "",
            "Variable  Type  Length",
            ""
          )
          for (v in sd$v) {
            ty <- sd$m$type[[v]] %||% "num"
            add(sprintf(
              "%-9s %-5s %7s",
              v,
              if (identical(ty, "char")) "Char" else "Num",
              as.character(sd$m$len[[v]] %||% 8L)
            ))
          }
        }
        add("")
      }
      if (rep$n_var_stmt > 0L) {
        add(sprintf("Number of VAR Statement Variables: %d.", rep$n_var_stmt))
      }
      if (rep$n_with_stmt > 0L) {
        add(sprintf("Number of WITH Statement Variables: %d.", rep$n_with_stmt))
      }
      add("", "")
    }
    if (length(rep$attr_diff) > 0L) {
      add(sprintf(
        "Number of Variables with Differing Attributes: %d.",
        length(unique(vapply(rep$attr_diff, `[[`, "", "variable")))
      ))
      add(
        "Listing of Common Variables with Differing Attributes",
        "",
        "Variable  Dataset    Type  Length  Format  Label",
        ""
      )
      for (k in seq_along(rep$attr_diff)) {
        r <- rep$attr_diff[[k]]
        vn <- if (k %% 2L == 0L) "" else r$variable
        ty <- if (identical(r$type, "CHAR")) "Char" else "Num"
        add(sprintf("%-9s %-10s %-5s  %5s  %-7s %s", vn, r$dataset, ty, r$len, r$fmt, r$lab))
      }
      add("")
    }
    obs_hdr <- if (length(rep$ids)) {
      "Observation      Base  Compare  ID"
    } else {
      "Observation      Base  Compare"
    }
    add("Observation Summary", "", obs_hdr, "")
    idval <- function(k) {
      if (!length(rep$ids)) {
        return("")
      }
      v <- rep$ids[1L]
      paste0("  ", v, "=", cmp_char(rep$id_values[[v]][k]))
    }
    uq <- which(rep$unequal)
    nrows <- nrow(rep$idx)
    ob <- rep$obs_b %||% rep$idx$b
    oc <- rep$obs_c %||% rep$idx$c
    ev <- compare_obs_ends(rep, ob, oc)
    if ((!ev$first$match || !ev$last$match) && length(uq)) {
      abort_unsupported(
        "PROC COMPARE Observation Summary with both First/Last Match and First/Last Unequal lines (their order)"
      )
    }
    obs_cell <- function(x) if (is.na(x)) "." else as.character(x)
    add(sprintf("First Obs %11s %8s%s", obs_cell(ev$first$b), obs_cell(ev$first$c), ev$first$id))
    if (!ev$first$match) {
      add(sprintf("First Match %9d %8d%s", ob[1], oc[1], idval(1)))
    }
    if (length(uq)) {
      add(sprintf("First Unequal %7d %8d%s", ob[uq[1]], oc[uq[1]], idval(uq[1])))
      add(sprintf(
        "Last  Unequal %7d %8d%s",
        ob[utils::tail(uq, 1L)],
        oc[utils::tail(uq, 1L)],
        idval(utils::tail(uq, 1L))
      ))
    }
    if (!ev$last$match) {
      add(sprintf("Last  Match %9d %8d%s", ob[nrows], oc[nrows], idval(nrows)))
    }
    add(sprintf("Last  Obs %11s %8s%s", obs_cell(ev$last$b), obs_cell(ev$last$c), ev$last$id))
    add("")
    add(sprintf("Number of Observations in Common: %d.", rep$n_common))
    if (length(rep$only_b)) {
      add(sprintf(
        "Number of Observations in WORK.%s but not in WORK.%s: %d.",
        rep$base,
        rep$compare,
        length(rep$only_b)
      ))
    }
    if (length(rep$only_c)) {
      add(sprintf(
        "Number of Observations in WORK.%s but not in WORK.%s: %d.",
        rep$compare,
        rep$base,
        length(rep$only_c)
      ))
    }
    if (length(rep$dup_b)) {
      add(sprintf(
        "Number of Duplicate Observations found in WORK.%s: %d.",
        rep$base,
        length(rep$dup_b)
      ))
    }
    add(sprintf("Total Number of Observations Read from WORK.%s: %d.", rep$base, rep$nobs_base))
    add(
      sprintf("Total Number of Observations Read from WORK.%s: %d.", rep$compare, rep$nobs_comp),
      ""
    )
    add(sprintf(
      "Number of Observations with Some Compared Variables Unequal: %d.",
      rep$nunequal_obs
    ))
    add(
      sprintf("Number of Observations with All Compared Variables Equal: %d.", rep$nequal_obs),
      ""
    )
  }
  # only when every value is exactly equal does the report stop
  # with the NOTE; a comparison inside CRITERION still prints the summary
  if (rep$total_unequal == 0L && rep$total_exact == 0L) {
    add("NOTE: No unequal values were found. All values compared are exactly equal.")
    return(o)
  }
  if (short) {
    add(sprintf(
      "NOTE: Values of the following %d variables compare unequal: %s",
      length(unequal_vars),
      paste(rep$pairs$base[unequal_vars], collapse = " ")
    ))
    add("", "")
  } else {
    add("Values Comparison Summary", "")
    add(sprintf("Number of Variables Compared with All Observations Equal: %d.", rep$nequal_vars))
    add(sprintf(
      "Number of Variables Compared with Some Observations Unequal: %d.",
      rep$nunequal_vars
    ))
    mv <- sum(rep$missdiff > 0L)
    if (mv > 0L) {
      add(sprintf("Number of Variables with Missing Value Differences: %d.", mv))
    }
    add(sprintf("Total Number of Values which Compare Unequal: %d.", rep$total_unequal))
    if (rep$method != "exact" && rep$total_exact > rep$total_unequal) {
      add(sprintf("Total Number of Values not EXACTLY Equal: %d.", rep$total_exact))
    }
    if (rep$method %in% c("relative", "percent")) {
      add(sprintf("Maximum Difference Criterion Value: %s.", crit_text(rep$max_criterion)))
    } else {
      add(sprintf("Maximum Difference: %s.", dif_text(rep$maxdiff_all %||% max(rep$maxdiff))))
    }
    add("", "")
    # every value inside the criterion: no table and no value listing
    if (!length(unequal_vars)) {
      return(o)
    }
    has_miss <- any(rep$missdiff > 0L)
    has_with <- any(rep$pairs$base != rep$pairs$compare)
    crit_cols <- rep$method %in% c("relative", "percent")
    if (!length(unequal_vars)) {
      # every value is inside the criterion: no table at all
    } else if (rep$nunequal_vars == nrow(rep$pairs)) {
      add("All Variables Compared have Unequal Values", "")
    } else {
      add("Variables with Unequal Values", "")
    }
    add(
      if (crit_cols) {
        "Variable  Type  Len  Ndif  MaxCrit"
      } else if (has_with) {
        "Variable  Type  Len  Compare Len  Ndif   MaxDif"
      } else if (has_miss) {
        "Variable  Type  Len  Ndif   MaxDif  MissDif"
      } else {
        "Variable  Type  Len  Ndif   MaxDif"
      }
    )
    for (vi in unequal_vars) {
      inf <- rep$vinfo[[vi]]
      ty <- if (isTRUE(inf$char)) "CHAR" else "NUM"
      ln <- inf$len %||% 8L
      mdf <- if (has_miss) sprintf(" %7d", rep$missdiff[vi]) else ""
      withcell <- if (has_with) sprintf(" %-6s %3d", rep$pairs$compare[vi], ln) else ""
      if (isTRUE(inf$char)) {
        add(sprintf(
          "%-9s %-5s %3d%s %5d%s",
          rep$pairs$base[vi],
          ty,
          ln,
          withcell,
          rep$ndiff[vi],
          mdf
        ))
      } else {
        mdtxt <- if (crit_cols) {
          compare_d(rep$max_crit_var[vi], 7L, 2L)
        } else {
          maxdif_text(rep$maxdiff[vi])
        }
        add(sprintf(
          "%-9s %-5s %3d%s %5d %8s%s",
          rep$pairs$base[vi],
          ty,
          ln,
          withcell,
          rep$ndiff[vi],
          mdtxt,
          mdf
        ))
      }
    }
    add("")
  }
  # three blank lines above the value comparison (on the same page)
  add("", "", "Value Comparison Results for Variables", "")
  line <- strrep("_", if (length(rep$ids)) 57L else 58L)
  obs_lab <- if (length(rep$ids)) rep$ids[1L] else "Obs"
  valtxt <- function(x) {
    if (is.na(x)) {
      return(ml(x))
    }
    compare_d(as.numeric(x), 9L, 3L)
  }
  rawval <- function(v, k) v[k]
  # the row label: the observation number, or the value of the ID variable
  # (an integer number; other ID values and several ID variables are not
  # implemented, nor an observation number that differs inside a BY group)
  row_label <- function(obs) {
    if (!length(rep$ids)) {
      if (
        !is.null(rep$obs_b) &&
          !identical(as.integer(rep$obs_b[match(obs, rep$idx$b)]), as.integer(obs))
      ) {
        abort_unsupported(
          "PROC COMPARE BY value table (the observation numbers of a later BY group)"
        )
      }
      return(sprintf("%9d", obs))
    }
    if (length(rep$ids) > 1L) {
      abort_unsupported("PROC COMPARE value table with several ID variables")
    }
    x <- rep$id_base[[rep$ids]][obs]
    if (!is.numeric(x) || is.na(x) || x != trunc(x) || abs(x) >= 1e7) {
      abort_unsupported("PROC COMPARE value table with an ID value that is not an integer number")
    }
    sprintf("%8s", sprintf("%.0f", x))
  }
  mp <- spec[["maxprint"]]
  # without MAXPRINT= the documented limits are 50 values per variable and
  # 500 in total; the output when they are reached is not implemented, and
  # character values are printed without a limit
  dvars <- vapply(rep$diffs, function(x) as.character(x$var), "")
  per_var <- if (length(dvars)) max(tabulate(match(dvars, unique(dvars)))) else 0L
  if (is.null(mp) && (per_var > 50L || length(dvars) > 500L)) {
    abort_unsupported(
      "PROC COMPARE value table with more than 50 differences for a variable or 500 in total without MAXPRINT="
    )
  }
  if (!is.null(mp)) {
    chr_vars <- unequal_vars[vapply(unequal_vars, function(vi) isTRUE(rep$vinfo[[vi]]$char), TRUE)]
    chr_n <- sum(dvars %in% as.character(chr_vars))
    if (chr_n > 0L && (per_var > mp$per || length(dvars) > mp$total)) {
      abort_unsupported(
        "PROC COMPARE value table of a character variable when MAXPRINT= limits are reached"
      )
    }
  }
  printed <- 0L
  stopped <- FALSE
  for (vi in unequal_vars) {
    if (stopped) {
      break
    }
    inf <- rep$vinfo[[vi]]
    v <- rep$pairs$base[vi]
    cv <- rep$pairs$compare[vi]
    add(line)
    if (isTRUE(inf$char)) {
      add("           ||  Base Value           Compare Value")
      add(sprintf("%10s ||  %-9s            %-9s", obs_lab, v, cv))
      # the value column is as wide as the variable
      cw <- as.integer(inf$len %||% 8L)
      und <- function(n) strrep("_", as.integer(n))
      add(
        if (length(rep$ids)) {
          paste0("  _______  ||  ", und(cw), "              ", und(cw))
        } else {
          paste0("  ________  ||  ", und(cw), "              ", und(cw))
        },
        "            ||"
      )
      for (d in Filter(function(x) identical(x$var, vi), rep$diffs)) {
        add(sprintf(
          "%s  ||  %-9s            %-9s",
          row_label(d$obs),
          cmp_char(d$base),
          cmp_char(d$compare)
        ))
      }
    } else {
      add("           ||       Base    Compare")
      add(sprintf("%10s ||          %-9s %-9s Diff.     %% Diff", obs_lab, v, cv))
      add(
        if (length(rep$ids)) {
          "  _______  ||  _________  _________  _________  _________"
        } else {
          "  ________  ||  _________  _________  _________  _________"
        },
        "            ||"
      )
      var_printed <- 0L
      for (d in Filter(function(x) identical(x$var, vi), rep$diffs)) {
        if (!is.null(mp)) {
          if (printed >= mp$total) {
            stopped <- TRUE
            break
          }
          if (var_printed >= mp$per) break
        }
        printed <- printed + 1L
        var_printed <- var_printed + 1L
        rb <- d$base
        rc <- d$compare
        num <- !is.na(rb) && !is.na(rc)
        dfv <- if (num) as.numeric(rc) - as.numeric(rb) else NA_real_
        # the sign of % Diff for a BASE value below zero is not implemented
        if (num && as.numeric(rb) < 0) {
          abort_unsupported("PROC COMPARE value table with a BASE value below zero")
        }
        pcv <- if (num && as.numeric(rb) != 0) 100 * dfv / as.numeric(rb) else NA_real_
        add(sprintf(
          "%s  ||  %9s  %9s  %9s  %9s",
          row_label(d$obs),
          valtxt(rb),
          valtxt(rc),
          if (is.na(dfv)) "." else compare_diff_text(dfv),
          if (is.na(pcv)) "." else compare_diff_text(pcv)
        ))
      }
    }
    if (!is.null(mp)) {
      reached_total <- printed >= mp$total
      reached_var <- var_printed >= mp$per
      if (reached_total) {
        add(
          "",
          sprintf(
            "NOTE: The MAXPRINT=(%d,%d) printing limit has been reached. No more values will be printed.",
            mp$per,
            mp$total
          )
        )
        stopped <- TRUE
      } else if (reached_var) {
        add(
          "",
          sprintf(
            "NOTE: The MAXPRINT=%d printing limit has been reached for the variable %s. No more values will be printed for this comparison.",
            mp$per,
            v
          )
        )
      }
    }
    add(line, "")
  }
  o
}

# The first and the last observation of the Observation Summary.  The
# observations are read in the order of the ID values (by position without
# ID): the first (last) one is the first (last) matched pair unless an
# observation without a partner comes before (after) it.  The First / Last
# Match line is written only when the matched pair is not that observation.
compare_obs_ends <- function(rep, ob, oc) {
  if (!length(ob)) {
    abort_unsupported("PROC COMPARE Observation Summary without a matching observation")
  }
  dup_b <- rep$dup_b %||% integer()
  dup_c <- rep$dup_c %||% integer()
  # one duplicate in BASE= is the documented case; more, or duplicates in
  # COMPARE=, and the order of their summary lines are not implemented
  if (length(dup_c)) {
    abort_unsupported("PROC COMPARE with duplicate ID values in the COMPARE= data set")
  }
  if (length(dup_b) > 1L) {
    abort_unsupported("PROC COMPARE with more than one duplicate ID value")
  }
  if (length(dup_b) && length(rep$only_c)) {
    abort_unsupported(
      "PROC COMPARE with duplicate ID values and observations only in the COMPARE= data set"
    )
  }
  all_b <- sort(c(ob, rep$only_b))
  all_c <- sort(c(oc, rep$only_c))
  idtxt <- function(vals, k) {
    if (!length(rep$ids)) {
      return("")
    }
    v <- rep$ids[1L]
    paste0("  ", v, "=", cmp_char(vals[[v]][k]))
  }
  pair <- function(k) list(match = TRUE, b = ob[k], c = oc[k], id = idtxt(rep$id_values, k))
  lone_b <- function(i) {
    # a duplicate ID read last: where it falls among the summary lines is not implemented
    if (i %in% dup_b) {
      abort_unsupported("PROC COMPARE with a duplicate ID value at the end of the BASE= data set")
    }
    list(match = FALSE, b = all_b[i], c = NA_integer_, id = idtxt(rep$id_base, i))
  }
  lone_c <- function(j) {
    list(match = FALSE, b = NA_integer_, c = all_c[j], id = idtxt(rep$id_comp, j))
  }
  end <- function(i, j, k, last) {
    if (ob[k] == all_b[i] && oc[k] == all_c[j]) {
      return(pair(k))
    }
    b_lone <- !(all_b[i] %in% ob)
    c_lone <- !(all_c[j] %in% oc)
    if (b_lone && !c_lone) {
      return(lone_b(i))
    }
    if (c_lone && !b_lone) {
      return(lone_c(j))
    }
    if (!b_lone && !c_lone) {
      abort_unsupported("PROC COMPARE Observation Summary (matched observations out of order)")
    }
    s <- compare_key_order(rep, i, j)
    if ((s < 0) != last) lone_b(i) else lone_c(j)
  }
  list(first = end(1L, 1L, 1L, FALSE), last = end(length(all_b), length(all_c), length(ob), TRUE))
}

# The order of the ID values of observation i of BASE= and j of COMPARE=:
# -1 when the BASE= one sorts first.  Numbers compare as numbers, character
# values byte by byte with trailing blanks; a missing value fails loud.
compare_key_order <- function(rep, i, j) {
  if (!length(rep$ids)) {
    abort_unsupported("PROC COMPARE Observation Summary (unmatched observations on both sides)")
  }
  for (v in rep$ids) {
    a <- rep$id_base[[v]][i]
    b <- rep$id_comp[[v]][j]
    if (is.numeric(a) && is.numeric(b)) {
      if (is.na(a) || is.na(b)) {
        abort_unsupported("PROC COMPARE Observation Summary with a missing ID value")
      }
      if (a != b) return(if (a < b) -1L else 1L)
    } else {
      ra <- charToRaw(enc2native(cmp_char(a)))
      rb <- charToRaw(enc2native(cmp_char(b)))
      n <- max(length(ra), length(rb))
      ra <- c(ra, rep(as.raw(32L), n - length(ra)))
      rb <- c(rb, rep(as.raw(32L), n - length(rb)))
      d <- which(ra != rb)
      if (length(d)) return(if (as.integer(ra[d[1L]]) < as.integer(rb[d[1L]])) -1L else 1L)
    }
  }
  abort_unsupported("PROC COMPARE Observation Summary (equal ID values not matched)")
}

# The numbers of the Values Comparison Summary table (MaxDif, MaxCrit) are
# written with D7.2., the values of the Value Comparison Results with D9.3.
# D7.2. takes its E form from BEST7., which the format kernel has no rule for
# below 1E-3: the BEST8. text is taken when its mantissa is one digit (a
# narrower BESTw. cannot show more digits), otherwise it fails loud.
compare_d <- function(x, w, p) {
  best <- function(v, w) {
    if (w >= 8L) {
      return(sas_fmt_best(v, w))
    }
    # the BEST8. text of each value (an error of one is raised in order with
    # the values whose text does not fit)
    t <- character(length(v))
    err <- rep(NA_character_, length(v))
    code <- sas_miss_code(v)
    mi <- !is.na(code)
    t[mi] <- miss_text(code[mi])
    tiny <- !mi & (v == 0 | abs(v) < sas_double_min)
    t[tiny] <- "0"
    i <- which(!mi & !tiny)
    if (length(i)) {
      r <- best_values(v[i], 8L)
      t[i] <- trimws(r$text)
      err[i] <- r$err
    }
    bad <- is.na(err) & (!grepl("^-?[1-9]E-?[0-9]+$", t) | nchar(t) > w)
    err[bad] <- paste0(
      "format D",
      w,
      ".",
      p,
      " of ",
      fmt17(v[bad]),
      " in PROC COMPARE (E form)"
    )
    raise_first(err)
    just_right_each(t, w)
  }
  fmt_d(x, w, p, best = best)
}
# a difference below zero in the value table: its sign is not implemented
compare_diff_text <- function(x) {
  if (x < 0) {
    abort_unsupported("PROC COMPARE value table with a COMPARE value below the BASE value")
  }
  compare_d(x, 9L, 3L)
}
# the MaxDif column (D7.2.)
maxdif_text <- function(x) {
  if (is.na(x)) {
    return(".")
  }
  compare_d(x, 7L, 2L)
}
# The Maximum Difference line shows the value without trailing zeros.  The
# number of digits is known only to lie between 7 and 8 significant digits or
# 7 and 14 decimals; a value whose text depends on which fails loud.
dif_text <- function(x) {
  if (is.na(x)) {
    return(".")
  }
  if (x == 0) {
    return("0")
  }
  trim <- function(s) if (grepl(".", s, fixed = TRUE)) sub("[.]$", "", sub("0+$", "", s)) else s
  sig <- function(s) {
    d <- s - 1L - floor(log10(abs(x)))
    if (d >= 0) sprintf("%.*f", as.integer(d), x) else sprintf("%.0f", signif(x, s))
  }
  cand <- unique(c(
    vapply(7:8, function(s) trim(sig(s)), ""),
    vapply(7:14, function(d) trim(sprintf("%.*f", d, x)), "")
  ))
  if (length(cand) != 1L) {
    abort_unsupported(paste0(
      "PROC COMPARE Maximum Difference of ",
      format(x, digits = 17),
      " (the number of digits)"
    ))
  }
  cand
}
# the criterion value prints with its significant digits (0.024691).
crit_text <- function(x) {
  if (is.na(x)) {
    return(".")
  }
  t <- sprintf("%.6f", x)
  sub("[.]$", "", sub("0+$", "", t))
}

# The SAS DATETIME form of the current time (ddMONyy:hh:mm:ss), independent of the
# R locale.
sas_datetime_now <- function(t = Sys.time()) {
  mono <- toupper(month.abb[as.integer(format(t, "%m"))])
  sprintf(
    "%02d%s%02d:%s",
    as.integer(format(t, "%d")),
    mono,
    as.integer(format(t, "%y")),
    format(t, "%H:%M:%S")
  )
}

# MAXPRINT= takes one number, which limits the values printed per
# variable and in total, or a pair `(per variable, total)`.
parse_compare_maxprint <- function(p, line) {
  if (tk_type(p) == "lparen") {
    advance(p)
    per <- as.integer(parse_opt_number(p, line))
    tot <- as.integer(parse_opt_number(p, line))
    expect_type(p, "rparen", "')'")
    return(list(per = per, total = tot))
  }
  n <- as.integer(parse_opt_number(p, line))
  list(per = n, total = n)
}
