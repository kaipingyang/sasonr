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
      # FUZZ=number, "range 0-1, default 0" (procedures.md §2): numbers less
      # than it print as 0 and differences less than it print blank
      if (o == "fuzz") {
        v <- as.numeric(parse_opt_number(p, oline, int = FALSE))
        if (is.na(v) || v < 0 || v > 1) {
          abort_syntax(
            paste0("The parameter value ", v, " is not within the required range of 0 and 1."),
            oline
          )
        }
        opts[[o]] <- v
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
          "listall",
          "novalues",
          "briefsummary",
          "listequalvar",
          "transpose"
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
    # BRIEFSUMMARY produces the same listing as BRIEF, so it sets the same
    # flag rather than a second path.
    brief = isTRUE(o[["brief"]]) || isTRUE(o[["briefsummary"]]),
    nosummary = isTRUE(o[["nosummary"]]),
    listall = isTRUE(o[["listall"]]),
    novalues = isTRUE(o[["novalues"]]),
    fuzz = o[["fuzz"]] %||% 0,
    listequalvar = isTRUE(o[["listequalvar"]]),
    transpose = isTRUE(o[["transpose"]]),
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
    meta_comp = proc_meta(cinp$st, cinp$ds$out_names),
    # The Data Set Summary reports each data set's OWN NObs, before that
    # reference's data set options narrowed the read; "Total Number of
    # Observations Read" reports the rows read.  The member names travel here
    # because the compute side reaches the session's WORK through .active.
    member_base = inp$ds$name,
    member_comp = cinp$ds$name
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
#' res@out$diffs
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
#'   result of [sas_proc_means()]: [sas_ods_listing()] the report, `res@out` the
#'   OUT= and OUTSTATS= data sets, `res$macro$sysinfo$value` the SYSINFO
#'   return code (`"0"` when the data sets are equal). The ODS tables of PROC
#'   COMPARE have no HTML view yet: `sas_ods_html()` fails, and printing shows the
#'   listing.
#' @examples
#' a <- data.frame(id = c(1, 2, 3), x = c(1, 2, 3))
#' b <- data.frame(id = c(1, 2, 3), x = c(1, 2, 9))
#' res <- a |> sas_proc_compare(compare = b, id = id)
#' cat(sas_ods_listing(res)[1:12], sep = "\n")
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
    # one key string per observation, built a column at a time
    key_of <- function(d) {
      parts <- lapply(id, function(v) {
        x <- d[[v]]
        if (!length(x)) {
          return(character())
        }
        if (is.numeric(x)) {
          # the missing code, then the double itself
          paste0(sas_miss_code(x), "\r", sprintf("%.17g", x))
        } else {
          # a missing character value is a blank, and `.` is not `NA`
          out <- paste0("\r", cmp_char(x))
          out[is.na(x)] <- "\r\001"
          out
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
    db <- duplicated(bk)
    dc <- duplicated(ck)
    idx_b <- which(!db)
    idx_c <- which(!dc)
    dup_b <- which(db)
    dup_c <- which(dc)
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
  npair <- nrow(pairs)
  ndiff <- integer(npair)
  maxdiff <- numeric(npair)
  missdiff <- integer(npair)
  unequal <- rep(FALSE, n_common)
  # the differences, one piece per variable in variable order, each in
  # observation order; combined once into a long table below
  pieces <- vector("list", npair)
  # the largest difference over every pair of non-missing values, also the
  # ones inside the criterion (the Maximum Difference line)
  maxdiff_all <- 0
  total_exact <- 0L
  max_criterion <- 0
  max_crit_var <- rep(0, npair)
  ib <- idx$b
  ic <- idx$c
  for (vi in seq_len(npair)) {
    vb <- base_df[[pairs$base[vi]]][ib]
    vc <- comp_df[[pairs$compare[vi]]][ic]
    char <- is.character(vb)
    if (char) {
      # a missing character value is a blank: trailing blanks do not count,
      # NA equals only NA; the blanks are trimmed only where == says unequal
      eq <- vb == vc
      na_e <- which(is.na(eq))
      if (length(na_e)) {
        eq[na_e] <- is.na(vb[na_e]) & is.na(vc[na_e])
      }
      ne <- which(!eq)
      ne <- ne[!(ne %in% na_e)]
      if (length(ne)) {
        eq[ne] <- cmp_char(vb[ne]) == cmp_char(vc[ne])
      }
      u <- which(!eq)
      nu <- length(u)
      if (nu) {
        ua <- vb[u]
        uc <- vc[u]
        mu <- is.na(ua) | cmp_char(ua) == "" | is.na(uc) | cmp_char(uc) == ""
        missdiff[vi] <- sum(mu)
        pieces[[vi]] <- list(
          var = rep(vi, nu),
          k = u,
          chr = rep(TRUE, nu),
          nb = rep(NA_real_, nu),
          nc = rep(NA_real_, nu),
          cb = as.character(ua),
          cc = as.character(uc)
        )
      }
    } else {
      an <- is.na(vb)
      bn <- is.na(vc)
      av <- as.numeric(vb)
      bv <- as.numeric(vc)
      both <- which(!an & !bn)
      m <- which(an | bn)
      eq <- logical(n_common)
      # two missing values are equal only when their missing codes agree (a
      # missing and a non-missing value never are)
      eq_m <- logical(0)
      if (length(m)) {
        ac <- sas_miss_code(vb[m])
        bc <- sas_miss_code(vc[m])
        eq_m <- (is.na(ac) & is.na(bc)) | (!is.na(ac) & !is.na(bc) & ac == bc)
        eq_m[is.na(eq_m)] <- FALSE
        eq[m] <- eq_m
      }
      if (length(both)) {
        a1 <- av[both]
        b1 <- bv[both]
        d1 <- abs(a1 - b1)
        maxdiff_all <- max(maxdiff_all, d1)
        e1 <- switch(
          method,
          exact = d1 == 0,
          absolute = d1 <= criterion,
          relative = d1 <= criterion * (abs(a1) + abs(b1)) / 2,
          percent = ifelse(a1 == 0, d1 == 0, 100 * d1 / abs(a1) <= criterion)
        )
        if (anyNA(e1)) {
          abort_unsupported("PROC COMPARE of an infinite or not-a-number value")
        }
        eq[both] <- e1
        if (method != "exact") {
          # the values not EXACTLY equal and the largest criterion value
          ne1 <- which(a1 != b1)
          total_exact <- total_exact + length(ne1)
          if (length(ne1)) {
            dd <- d1[ne1]
            r <- switch(
              method,
              relative = dd / ((abs(a1[ne1]) + abs(b1[ne1])) / 2),
              percent = 100 * dd / abs(a1[ne1]),
              dd
            )
            r <- r[is.finite(r)]
            if (length(r)) {
              mr <- max(r)
              max_criterion <- max(max_criterion, mr)
              max_crit_var[vi] <- max(max_crit_var[vi], mr)
            }
          }
        }
      }
      if (method != "exact") {
        total_exact <- total_exact + sum(!eq_m)
      }
      u <- which(!eq)
      nu <- length(u)
      if (nu) {
        mu <- an[u] | bn[u]
        missdiff[vi] <- sum(mu)
        dd <- abs(av[u] - bv[u])[!mu]
        if (length(dd)) {
          maxdiff[vi] <- max(dd)
        }
        pieces[[vi]] <- list(
          var = rep(vi, nu),
          k = u,
          chr = rep(FALSE, nu),
          nb = av[u],
          nc = bv[u],
          cb = rep(NA_character_, nu),
          cc = rep(NA_character_, nu)
        )
      }
    }
    if (nu) {
      ndiff[vi] <- nu
      unequal[u] <- TRUE
    }
  }
  pieces <- pieces[lengths(pieces) > 0L]
  col_of <- function(nm, ptype) {
    if (!length(pieces)) {
      return(ptype)
    }
    unlist(lapply(pieces, `[[`, nm), use.names = FALSE)
  }
  # the long table of differences: the variable (row of `pairs`), the row `k`
  # of `idx`, the BASE= observation, and the two values (numeric or character)
  dk <- col_of("k", integer())
  diffs <- data.frame(
    var = col_of("var", integer()),
    k = dk,
    obs = ib[dk],
    chr = col_of("chr", logical()),
    nb = col_of("nb", double()),
    nc = col_of("nc", double()),
    cb = col_of("cb", character()),
    cc = col_of("cc", character()),
    stringsAsFactors = FALSE
  )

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
    # the rows the kernel compared, which a data set option may have narrowed;
    # nobs_base / nobs_comp become the data sets' own counts in compare_compute()
    read_base = nrow(base_df),
    read_comp = nrow(comp_df),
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

compare_meta_at <- function(m, prop, v, default = NULL) {
  if (is.null(m) || !descriptor_known(m)) {
    return(default)
  }
  i <- match(v, m@names)
  if (is.na(i)) {
    return(default)
  }
  val <- S7::prop(m, prop)[[i]]
  if (is.null(val)) default else val
}

compare_attr_rows <- function(base_df, comp_df, bmeta, cmeta, pairs) {
  rows <- list()
  for (i in seq_len(nrow(pairs))) {
    v <- pairs$base[i]
    cv <- pairs$compare[i]
    if (is.null(bmeta) || is.null(cmeta)) {
      next
    }
    bt <- compare_meta_at(
      bmeta,
      "types",
      v,
      if (is.character(base_df[[v]])) "char" else "num"
    )
    ct <- compare_meta_at(
      cmeta,
      "types",
      cv,
      if (is.character(comp_df[[cv]])) "char" else "num"
    )
    bl <- compare_meta_at(bmeta, "lengths", v, NA_integer_)
    cl <- compare_meta_at(cmeta, "lengths", cv, NA_integer_)
    bf <- fmt_text_of(compare_meta_at(bmeta, "formats", v))
    cf <- fmt_text_of(compare_meta_at(cmeta, "formats", cv))
    blab <- compare_meta_at(bmeta, "labels", v, "") %||% ""
    clab <- compare_meta_at(cmeta, "labels", cv, "") %||% ""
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
# The SYSINFO bits an attribute difference sets, one bit per attribute:
#   1     the data set LABEL differs
#   2     the data set TYPE differs (not set)
#   4     an INFORMAT differs
#   8     a FORMAT differs
#   16    a LENGTH differs
#   32    a variable LABEL differs
#   8192  a TYPE differs
# Every one of them is reported in the "Listing of Common Variables with
# Differing Attributes" table, so the bits come from the same comparison.
# A data set LABEL difference is a property of the whole data set, not of a
# variable, so it is checked separately.
compare_attr_sysinfo <- function(base_df, comp_df, bmeta, cmeta, pairs) {
  bits <- 0L
  # Bit 1 is a data set LABEL difference.  The engine does not keep data set
  # labels anywhere, so this one cannot be computed and stays unset.
  for (i in seq_len(nrow(pairs))) {
    v <- pairs$base[i]
    cv <- pairs$compare[i]
    bt <- compare_meta_at(
      bmeta,
      "types",
      v,
      if (is.character(base_df[[v]])) "char" else "num"
    )
    ct <- compare_meta_at(
      cmeta,
      "types",
      cv,
      if (is.character(comp_df[[cv]])) "char" else "num"
    )
    if (!identical(bt, ct)) {
      bits <- bitwOr(bits, 8192L)
      next
    }
    bl <- compare_meta_at(bmeta, "lengths", v, NA_integer_)
    cl <- compare_meta_at(cmeta, "lengths", cv, NA_integer_)
    if (!identical(as.character(bl), as.character(cl))) {
      bits <- bitwOr(bits, 16L)
    }
    bf <- fmt_text_of(compare_meta_at(bmeta, "formats", v))
    cf <- fmt_text_of(compare_meta_at(cmeta, "formats", cv))
    if (!identical(bf, cf)) {
      bits <- bitwOr(bits, 8L)
    }
    bi <- fmt_text_of(compare_meta_at(bmeta, "informats", v))
    ci <- fmt_text_of(compare_meta_at(cmeta, "informats", cv))
    if (!identical(bi, ci)) {
      bits <- bitwOr(bits, 4L)
    }
    blab <- compare_meta_at(bmeta, "labels", v, "") %||% ""
    clab <- compare_meta_at(cmeta, "labels", cv, "") %||% ""
    if (!identical(blab, clab)) {
      bits <- bitwOr(bits, 32L)
    }
  }
  bits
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
  m@typemem <- typemem
  m@memlabel <- memlabel
  attr(m, "sasonr_meta_order") <- c(
    "vars",
    "type",
    "len",
    "formats",
    "informats",
    "labels",
    "disp",
    "typemem",
    "memlabel"
  )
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
    # the rows of every group, found once (a group only in COMPARE= is not read)
    ukb <- unique(kb)
    rows_b <- split(seq_along(kb), factor(kb, levels = ukb))
    rows_c <- split(seq_along(kc), factor(kc, levels = ukb))
    groups <- lapply(seq_along(ukb), function(gi) {
      gb <- rows_b[[gi]]
      gc <- rows_c[[gi]]
      b <- df[gb, , drop = FALSE]
      cv <- comp_df[gc, , drop = FALSE]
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
      r$spec <- spec
      # duplicate ID values inside a BY group: the warning and the summary
      # lines of a group are not implemented
      if (length(r$dup_b) || length(r$dup_c)) {
        abort_unsupported("PROC COMPARE BY with duplicate ID values", spec$line)
      }
      r$obs_b <- gb[r$idx$b]
      r$obs_c <- gc[r$idx$c]
      r$only_b <- gb[r$only_b]
      r$only_c <- gc[r$only_c]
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
    res$read_base <- nrow(df)
    res$read_comp <- nrow(comp_df)
    res$nvar_base <- ncol(df)
    res$nvar_comp <- ncol(comp_df)
    res$nvar_common <- length(intersect(names(df), names(comp_df)))
  } else {
    # A VAR variable that only one side has: a WARNING, then either the
    # "only n" NOTE when some variable can be compared or the ERROR when none
    # can.
    pair_b <- if (length(spec$with)) spec$vars else spec$vars
    pair_c <- if (length(spec$with)) spec$with else spec$vars
    miss_each <- (nzchar(pair_b) & !pair_b %in% names(df)) |
      (nzchar(pair_c) & !pair_c %in% names(comp_df))
    missing_var <- unique(c(pair_b[miss_each], pair_c[miss_each]))
    if (length(spec$vars) && length(missing_var) && !length(spec$with)) {
      rt <- rt_diag()
      rt$proc_notes <- c(
        rt$proc_notes,
        paste0(
          "WARNING: The following ",
          length(missing_var),
          " variables are not in WORK.",
          toupper(spec$compare),
          ": ",
          paste(missing_var, collapse = " ")
        )
      )
      comparable <- intersect(spec$vars, intersect(names(df), names(comp_df)))
      if (!length(comparable)) {
        abort_runtime(
          paste0(
            "No matching variables were found in the comparison dataset WORK.",
            toupper(spec$compare)
          ),
          syserr = 2000
        )
      }
      rt$proc_notes <- c(
        rt$proc_notes,
        paste0("NOTE: Values for only ", length(comparable), " of the variables will be compared.")
      )
    }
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
    # The Data Set Summary reports each data set's OWN NObs, before a data set
    # option on BASE= or COMPARE= narrowed the read; "Total Number of
    # Observations Read" keeps the rows read.  For example COMPARE=comp(where=
    # (id=1)) reports NObs 2 while one observation is read and compared.
    whole_n <- function(member) {
      if (is.null(member)) {
        return(NA_integer_)
      }
      w <- tryCatch(.active$session$work, error = function(e) NULL)
      if (is.null(w)) {
        return(NA_integer_)
      }
      d <- get0(member, envir = w, inherits = FALSE)
      if (is.null(d)) NA_integer_ else nrow(d)
    }
    nb <- whole_n(spec$member_base)
    nc <- whole_n(spec$member_comp)
    if (!is.na(nb)) {
      res$nobs_base <- as.integer(nb)
    }
    if (!is.na(nc)) {
      res$nobs_comp <- as.integer(nc)
    }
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
  sysinfo <- res$sysinfo +
    compare_attr_sysinfo(
      df,
      comp_df,
      input$meta_base,
      input$meta_comp,
      res$pairs
    )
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
      meta_base = input$meta_base %||% descriptor_empty(),
      meta_comp = input$meta_comp %||% descriptor_empty(),
      id_values = id_values,
      id_base = id_base,
      id_comp = id_comp,
      attr_diff = attr_diff,
      sysinfo = sysinfo,
      spec = spec
    )
  )

  tb <- sas_ods_table(
    tibble::tibble(
      dataset = c(toupper(bn), toupper(cn)),
      nobs = c(res$nobs_base, res$nobs_comp),
      nvar = c(res$nvar_base, res$nvar_comp)
    ),
    name = "CompareDatasets",
    label = "Datasets",
    path = "Compare.CompareDatasets",
    context = sas_ods_context(proc = "Compare"),
    kind = "compare.datasets",
    cols = sas_ods_cols(name = c("dataset", "nobs", "nvar"), role = "stat"),
    options = list(report = report)
  )
  tables <- vector("list", 4L)
  tables[[1L]] <- tb
  n_tables <- 1L
  if (length(attr_diff) > 0L) {
    cv <- sas_ods_table(
      tibble::tibble(variable = vapply(attr_diff, `[[`, "", "variable")),
      name = "CompareVariables",
      label = "Variables",
      path = "Compare.CompareVariables",
      context = sas_ods_context(proc = "Compare"),
      kind = "compare.empty",
      cols = sas_ods_cols(name = "variable", role = "stat")
    )
    n_tables <- n_tables + 1L
    tables[[n_tables]] <- cv
  }
  sm <- sas_ods_table(
    tibble::tibble(key = "summary"),
    name = "CompareSummary",
    label = "Summary",
    path = "Compare.CompareSummary",
    context = sas_ods_context(proc = "Compare"),
    kind = "compare.empty",
    cols = sas_ods_cols(name = "key", role = "stat")
  )
  n_tables <- n_tables + 1L
  tables[[n_tables]] <- sm
  out <- list()
  if (res$total_unequal > 0L) {
    d <- tibble::tibble(
      varnum = res$diffs$var,
      obs = res$diffs$obs
    )
    n_tables <- n_tables + 1L
    tables[[n_tables]] <- sas_ods_table(
      d,
      name = "CompareDifferences",
      label = "Differences",
      path = "Compare.CompareDifferences",
      context = sas_ods_context(proc = "Compare"),
      kind = "compare.empty",
      cols = sas_ods_cols(name = names(d), role = "stat")
    )
  }
  tables <- tables[seq_len(n_tables)]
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
  # a BY step writes every group's rows, in group order
  if (length(res$groups %||% list()) > 1L) {
    parts <- lapply(res$groups, function(g) {
      r <- report
      r$groups <- NULL
      r$by <- report$by
      for (nm in c(
        "idx",
        "diffs",
        "pairs",
        "ndiff",
        "unequal",
        "ids",
        "vinfo",
        "obs_b",
        "obs_c",
        "id_values"
      )) {
        r[[nm]] <- g[[nm]]
      }
      compare_out_data(g, r, g$frame$base, g$frame$comp)
    })
    parts <- Filter(function(d) nrow(d) > 0L, parts)
    if (!length(parts)) {
      return(tibble::tibble())
    }
    return(do.call(rbind, parts))
  }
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
  # the BY variables precede the ID variables in the OUT= data set (_TYPE_,
  # _OBS_, g, id, x for a BY g with ID id)
  byv <- setdiff(report$by %||% character(), idv)
  lead <- c(byv, idv)
  others <- setdiff(names(base_df), lead)
  # the rows written: every matched pair, or with OUTNOEQUAL the unequal ones;
  # each pair gives one row per _TYPE_, column by column
  ks <- seq_len(nrow(idx))
  if (isTRUE(spec$outnoequal)) {
    ks <- ks[res$unequal]
  }
  if (!length(ks)) {
    return(tibble::tibble())
  }
  nt <- length(types)
  kk <- rep(ks, each = nt)
  ty <- rep(types, times = length(ks))
  is_dp <- ty %in% c("DIF", "PERCENT")
  rb <- idx$b[kk]
  rc <- idx$c[kk]
  # BASE and COMPARE rows carry the observation number in the whole input; DIF
  # and PERCENT rows carry the number within the BY group
  obs_all <- (res$obs_b %||% idx$b)[kk]
  cols <- list("_TYPE_" = ty, "_OBS_" = as.numeric(ifelse(is_dp, rb, obs_all)))
  for (v in lead) {
    if (!is.null(base_df[[v]])) {
      cols[[v]] <- base_df[[v]][rb]
    }
  }
  # whether variable `vi` (row of `pairs`) is unequal in each written row
  diffs <- res$diffs
  unequal_in <- function(vi) {
    if (is.na(vi)) {
      return(rep(FALSE, length(kk)))
    }
    u <- logical(nrow(idx))
    u[diffs$k[diffs$var == vi]] <- TRUE
    u[kk]
  }
  for (v in others) {
    if (!v %in% names(comp_df)) {
      next
    }
    a <- base_df[[v]][rb]
    b <- comp_df[[v]][rc]
    vi <- match(v, res$pairs$base)
    if (is.character(a)) {
      # A character variable writes its own value on the BASE and COMPARE
      # rows, blank padded to the variable length.  DIF and PERCENT write a
      # per-character mask over that length: '.' where the two characters
      # agree and 'X' where they differ.  "apple" against "apricot" is
      # "..XXXXX." (the blanks past "apple" compare against "ricot"), and
      # PERCENT is identical to DIF because a character variable has no
      # percent difference.
      vlen <- report$vinfo[[vi]]$len
      vlen <- if (is.null(vlen)) nchar(a) else rep(as.integer(vlen), length(a))
      vlen[is.na(vlen)] <- nchar(a)[is.na(vlen)]
      chpad <- function(s, w) {
        s <- cmp_char(s)
        paste0(s, strrep(" ", pmax(0L, w - nchar(s))))
      }
      val <- character(length(kk))
      j <- which(ty == "BASE")
      val[j] <- chpad(a[j], vlen[j])
      j <- which(ty == "COMPARE")
      val[j] <- chpad(b[j], vlen[j])
      j <- which(is_dp)
      if (length(j)) {
        val[j] <- compare_char_mask(chpad(a[j], vlen[j]), chpad(b[j], vlen[j]), vlen[j])
      }
      cols[[v]] <- val
    } else {
      av <- as.numeric(a)
      bv <- as.numeric(b)
      val <- av
      j <- which(ty == "COMPARE")
      val[j] <- bv[j]
      j <- which(ty == "DIF")
      val[j] <- bv[j] - av[j]
      j <- which(ty == "PERCENT")
      val[j] <- 100 * (bv[j] - av[j]) / av[j]
      # with OUTNOEQUAL only the variables that differ keep a value
      if (isTRUE(spec$outnoequal)) {
        val[is_dp & !unequal_in(vi)] <- sas_na(".E")
      }
      cols[[v]] <- val
    }
  }
  tibble::as_tibble(cols)
}

# The DIF mask of character values `a` and `b` already padded to `len`
# (a length per value): for each of the first `len` characters '.' where they
# agree and 'X' where they differ.  One substring() over all values of a length.
compare_char_mask <- function(a, b, len) {
  out <- character(length(a))
  if (anyNA(len)) {
    abort_unsupported("PROC COMPARE OUT= mask of a character value without a length")
  }
  for (L in unique(len)) {
    j <- which(len == L)
    if (L <= 0L) {
      out[j] <- ""
      next
    }
    m <- length(j)
    pos <- rep(seq_len(L), times = m)
    sa <- substring(rep(a[j], each = L), pos, pos)
    sb <- substring(rep(b[j], each = L), pos, pos)
    mk <- ifelse(sa == sb, ".", "X")
    # character i of every value, then pasted across
    parts <- lapply(seq_len(L), function(i) mk[seq.int(i, by = L, length.out = m)])
    out[j] <- do.call(paste0, parts)
  }
  out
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
  # The sample standard deviation in the sum of squares form
  # sqrt((sum(x^2) - sum(x)^2 / n) / (n - 1)).  It differs from R's two-pass
  # sd() in the last bits, so sd() is not used.
  sd_sas <- function(x) {
    n <- length(x)
    if (n < 2L) {
      return(NA_real_)
    }
    s <- sum(x)
    sqrt((sum(x * x) - s * s / n) / (n - 1))
  }
  tstat <- function(x) {
    n <- length(x)
    if (n < 2L) {
      return(NA_real_)
    }
    sdv <- sd_sas(x)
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
        sd_sas(av),
        sd_sas(bv),
        sd_sas(d)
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
        sd_sas(av) / sqrt(length(av)),
        sd_sas(bv) / sqrt(length(bv)),
        sd_sas(d) / sqrt(length(d))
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

# The Data Set Summary heading: the `Dataset` column is as wide as the longest
# of the two printed `WORK.<member>` names, with a floor at the literal
# "Dataset" (7), plus 4 blanks.
compare_ds_heading <- function(base, compare) {
  nm <- paste0("WORK.", c(base, compare))
  strrep(" ", max(nchar("Dataset"), nchar(nm)) + 4L)
}

# The Data Set Summary block:
#   name field W = max(9, longest printed "WORK.<member>" + 2)
#   heading      = "Dataset" + (W + 2) blanks + "Created          Modified  NVar    NObs"
#   row          = the name left-aligned in W, the Created datetime, two blanks,
#                  the Modified datetime, then NVar in 6 and NObs in 8.
# A fixed 13-blank heading (and a fixed 5-character member field) fits member
# names of exactly 5 characters; every other length came out one or more
# columns wrong.
compare_ds_name_width <- function(base, compare) {
  nm <- paste0("WORK.", c(base, compare))
  max(9L, max(nchar(nm)) + 2L)
}

compare_ds_heading <- function(base, compare) {
  strrep(" ", compare_ds_name_width(base, compare) + 2L)
}

compare_ds_row <- function(name, dt, nvar, nobs, width) {
  sprintf("%-*s%s  %s%6d%8d", width, paste0("WORK.", name), dt, dt, nvar, nobs)
}

compare_render <- function(tb, ls, ps = NULL) {
  rep <- ods_table_get(tb, "report")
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
    paste0(
      "Dataset",
      compare_ds_heading(rep$base, rep$compare),
      "Created          Modified  NVar    NObs"
    ),
    "",
    compare_ds_row(
      rep$base,
      rep$ds_time,
      rep$nvar_base,
      rep$nobs_base,
      compare_ds_name_width(rep$base, rep$compare)
    ),
    compare_ds_row(
      rep$compare,
      rep$ds_time,
      rep$nvar_comp,
      rep$nobs_comp,
      compare_ds_name_width(rep$base, rep$compare)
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
  # Printing limits under BY: the rules of a single comparison apply in every
  # group, and a limit reached by the whole run (BY groups counted together)
  # fails loud, as the counting across BY groups is not documented.
  if (!isTRUE(spec$novalues)) {
    mp <- spec[["maxprint"]]
    lim_per <- if (is.null(mp)) 50L else mp$per
    lim_tot <- if (is.null(mp)) 500L else mp$total
    dv <- unlist(
      lapply(rep$groups, function(g) g$pairs$base[g$diffs$var]),
      use.names = FALSE
    )
    tot <- length(dv)
    mx <- if (tot) max(table(dv)) else 0L
    if (mx >= lim_per || tot >= lim_tot) {
      abort_unsupported("PROC COMPARE with BY when a printing limit (MAXPRINT=) is reached")
    }
  }
  # each BY group starts a new page; the blocks are joined once
  blocks <- lapply(rep$groups, function(g) {
    c(
      as.character(lst_page_break()),
      "The COMPARE Procedure",
      sprintf("Comparison of WORK.%s with WORK.%s", g$base, g$compare),
      sprintf("(Method=%s%s)", mtxt, crit),
      "",
      g$by_label,
      "",
      compare_render_one(g, g$spec, mtxt, crit, by_label = g$by_label, skip_ds = TRUE)
    )
  })
  c(o, unlist(blocks, use.names = FALSE))
}
compare_render_one <- function(rep, spec, mtxt, crit, by_label = NULL, skip_ds = FALSE) {
  spec <- rep$spec
  # the lines are collected as pieces in a list and joined once at the end
  o <- vector("list", 64L)
  no <- 0L
  add <- function(...) {
    x <- c(...)
    if (is.null(x)) {
      return(invisible())
    }
    no <<- no + 1L
    if (no > length(o)) {
      length(o) <<- 2L * length(o)
    }
    o[[no]] <<- x
    invisible()
  }
  lines_out <- function() {
    x <- unlist(o[seq_len(no)], use.names = FALSE)
    if (is.null(x)) character() else x
  }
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
  if (!short) {
    if (!skip_ds) {
      add(
        "Data Set Summary",
        "",
        paste0(
          "Dataset",
          compare_ds_heading(rep$base, rep$compare),
          "Created          Modified  NVar    NObs"
        ),
        ""
      )
      add(
        compare_ds_row(
          rep$base,
          rep$ds_time,
          rep$nvar_base,
          rep$nobs_base,
          compare_ds_name_width(rep$base, rep$compare)
        ),
        compare_ds_row(
          rep$compare,
          rep$ds_time,
          rep$nvar_comp,
          rep$nobs_comp,
          compare_ds_name_width(rep$base, rep$compare)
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
          bt <- compare_meta_at(rep$meta_base, "types", v, "num")
          ct <- compare_meta_at(rep$meta_comp, "types", v, "num")
          bl <- compare_meta_at(rep$meta_base, "lengths", v, 8L)
          cl <- compare_meta_at(rep$meta_comp, "lengths", v, 8L)
          add(sprintf(
            "%-9s %-10s %-5s%7s",
            v,
            sprintf("WORK.%s", rep$base),
            if (identical(bt, "char")) "Char" else "Num",
            as.character(bl)
          ))
          add(sprintf(
            "%-9s %-10s %-5s%7s",
            "",
            sprintf("WORK.%s", rep$compare),
            if (identical(ct, "char")) "Char" else "Num",
            as.character(cl)
          ))
        }
        # no blank here: the two before "Observation Summary" come from the
        # Observation Summary block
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
            ty <- compare_meta_at(sd$m, "types", v, "num")
            add(sprintf(
              "%-9s %-5s%7s",
              v,
              if (identical(ty, "char")) "Char" else "Num",
              as.character(compare_meta_at(sd$m, "lengths", v, 8L))
            ))
          }
        }
      }
      if (rep$n_var_stmt > 0L) {
        add(sprintf("Number of VAR Statement Variables: %d.", rep$n_var_stmt))
      }
      if (rep$n_with_stmt > 0L) {
        add(sprintf("Number of WITH Statement Variables: %d.", rep$n_with_stmt))
      }
      # the two blanks go AFTER the differing-attributes line
      if (!length(rep$attr_diff)) add("", "")
    }
    if (length(rep$attr_diff) > 0L) {
      add(sprintf(
        "Number of Variables with Differing Attributes: %d.",
        length(unique(vapply(rep$attr_diff, `[[`, "", "variable")))
      ))
      add("", "")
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
      # two blanks before "Observation Summary"; the path without an
      # attribute block already has them
      add("", "")
    }
    # TRANSPOSE replaces the per-variable value tables with one table per
    # observation: three blank lines above the block, the heading
    # "Comparison Results for Observations", a blank, then for each unequal
    # observation a line "id=<value>:", the column names, one row per differing
    # variable, and a blank.  Two blanks follow before Observation Summary.  The
    # line is 64 wide: %8s%14s%14s%14s%14s.
    dd <- rep$diffs
    if (isTRUE(spec$transpose) && nrow(dd)) {
      # one blank on top of the two the summary already added, then the heading
      add("", "Comparison Results for Observations", "")
      tv <- function(x) {
        a <- abs(x)
        p <- if (a < 1e-4) {
          9L
        } else if (a < 1e4) {
          6L
        } else {
          0L
        }
        r <- display_round_v(x, p)
        if (!is.na(r$err)) {
          abort_unsupported(paste0(
            "PROC COMPARE TRANSPOSE of a value whose text is not implemented: ",
            r$err
          ))
        }
        txt <- if (x < 0) paste0("-", r$text) else r$text
        formatC(txt, width = 14L)
      }
      head_txt <- sprintf(
        "%8s%14s%14s%14s%14s",
        "Variable",
        "Base Value",
        "Compare",
        "Diff.",
        "% Diff"
      )
      # one table per unequal observation, in observation order
      raw_obs <- unique(dd$obs)
      ord <- order(match(raw_obs, rep$idx$b, nomatch = length(rep$idx$b) + 1L))
      obs_seen <- raw_obs[ord]
      by_obs <- split(seq_len(nrow(dd)), factor(dd$obs, levels = raw_obs))
      for (ob_i in obs_seen) {
        lab <- if (length(rep$ids)) {
          v <- rep$ids[1L]
          paste0(v, "=", cmp_char(rep$id_values[[v]][match(ob_i, rep$idx$b)]), ":")
        } else {
          paste0("_OBS_1=", ob_i, ":")
        }
        add(lab, head_txt)
        for (j in by_obs[[match(ob_i, raw_obs)]]) {
          rb <- if (dd$chr[j]) dd$cb[j] else dd$nb[j]
          rc <- if (dd$chr[j]) dd$cc[j] else dd$nc[j]
          num <- !is.na(rb) && !is.na(rc)
          dfv <- if (num) as.numeric(rc) - as.numeric(rb) else NA_real_
          pcv <- if (num && as.numeric(rb) != 0) 100 * dfv / as.numeric(rb) else NA_real_
          add(paste0(
            sprintf("%8s", rep$pairs$base[dd$var[j]]),
            if (is.na(rb)) formatC(".", width = 14L) else tv(as.numeric(rb)),
            if (is.na(rc)) formatC(".", width = 14L) else tv(as.numeric(rc)),
            if (is.na(dfv)) formatC(".", width = 14L) else tv(dfv),
            if (is.na(pcv)) formatC(".", width = 14L) else tv(pcv)
          ))
        }
        add("")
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
      txt <- vapply(
        rep$ids,
        function(v) paste0(v, "=", cmp_char(rep$id_values[[v]][k])),
        ""
      )
      paste0("  ", paste(txt, collapse = " "))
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
    add(sprintf(
      "Total Number of Observations Read from WORK.%s: %d.",
      rep$base,
      rep$read_base %||% rep$nobs_base
    ))
    add(
      sprintf(
        "Total Number of Observations Read from WORK.%s: %d.",
        rep$compare,
        rep$read_comp %||% rep$nobs_comp
      ),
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
    return(lines_out())
  }
  if (short) {
    add(sprintf(
      "NOTE: Values of the following %d variables compare unequal: %s",
      length(unequal_vars),
      paste(rep$pairs$base[unequal_vars], collapse = " ")
    ))
    # the blank lines above the value-comparison heading are emitted with it
  } else {
    # two blank lines before this heading
    add("")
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
    # The Maximum Difference line appears only when a numeric variable takes part
    # in the comparison: a comparison of character variables alone has no
    # such line, while one character and one numeric variable (even when the
    # numeric values are all equal) prints "Maximum Difference: 0.".
    any_num <- any(
      !vapply(
        seq_len(nrow(rep$pairs)),
        function(i) isTRUE(rep$vinfo[[i]]$char),
        logical(1)
      )
    )
    if (rep$method %in% c("relative", "percent")) {
      add(sprintf("Maximum Difference Criterion Value: %s.", crit_text(rep$max_criterion)))
    } else if (any_num) {
      add(sprintf("Maximum Difference: %s.", dif_text(rep$maxdiff_all %||% max(rep$maxdiff))))
    }
    add("", "")
    # every value inside the criterion: no table and no value listing
    if (!length(unequal_vars)) {
      return(lines_out())
    }
    has_miss <- any(rep$missdiff > 0L)
    has_with <- any(rep$pairs$base != rep$pairs$compare)
    crit_cols <- rep$method %in% c("relative", "percent")
    # LISTEQUALVAR lists the equal variables in a table of their own, before the
    # unequal ones: the block is headed "Variables with All Equal
    # Values", has the columns of the unequal table without Ndif and MaxDif, and
    # is followed by three blank lines before the unequal heading.
    if (isTRUE(spec$listequalvar)) {
      eq_vars <- setdiff(seq_len(nrow(rep$pairs)), unequal_vars)
      if (length(eq_vars)) {
        add("Variables with All Equal Values", "")
        add(
          if (has_with) {
            "Variable  Type  Len   Compare   Len"
          } else {
            "Variable  Type  Len"
          }
        )
        add("")
        for (vi in eq_vars) {
          inf <- rep$vinfo[[vi]]
          ty <- if (isTRUE(inf$char)) "CHAR" else "NUM"
          ln <- inf$len %||% 8L
          add(
            if (has_with) {
              sprintf(
                "%-9s %-5s %3d   %-10s%3d",
                rep$pairs$base[vi],
                ty,
                ln,
                rep$pairs$compare[vi],
                ln
              )
            } else {
              sprintf("%-9s %-5s %3d", rep$pairs$base[vi], ty, ln)
            }
          )
        }
        add("")
      }
    }
    if (!length(unequal_vars)) {
      # every value is inside the criterion: no table at all
    } else if (rep$nunequal_vars == nrow(rep$pairs)) {
      add("All Variables Compared have Unequal Values", "")
    } else {
      add("Variables with Unequal Values", "")
    }
    # The Variable column is max(9, longest name + 2) wide with no blank of its
    # own after it, so the heading is that width plus the rest: with names of
    # 1, 10 and 32 characters in one comparison the column is 34 wide and Type
    # starts at column 35.
    nm_field <- max(10L, max(nchar(rep$pairs$base), 0L) + 2L)
    nm_head <- sprintf("%-*s", nm_field, "Variable")
    add(
      if (crit_cols) {
        paste0(nm_head, "Type  Len  Ndif  MaxCrit")
      } else if (has_with) {
        paste0(nm_head, "Type  Len   Compare   Len  Ndif   MaxDif")
      } else if (has_miss) {
        paste0(nm_head, "Type  Len  Ndif   MaxDif  MissDif")
      } else {
        paste0(nm_head, "Type  Len  Ndif   MaxDif")
      }
    )
    # a blank line between this heading row and the first data row
    add("")
    for (vi in unequal_vars) {
      inf <- rep$vinfo[[vi]]
      ty <- if (isTRUE(inf$char)) "CHAR" else "NUM"
      ln <- inf$len %||% 8L
      mdf <- if (has_miss) sprintf(" %8d", rep$missdiff[vi]) else ""
      withcell <- if (has_with) sprintf("   %-10s%3d", rep$pairs$compare[vi], ln) else ""
      if (isTRUE(inf$char)) {
        add(sprintf(
          "%-*s%-5s %3d%s %5d%s",
          nm_field,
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
          "%-*s%-5s %3d%s %5d %8s%s",
          nm_field,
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
  # NOVALUES suppresses the value comparison tables entirely: the summary
  # tables above still print and the listing ends after them.
  # TRANSPOSE prints its own block above and then the same summary, with no
  # per-variable value tables.
  if (isTRUE(spec$novalues) || isTRUE(spec$transpose)) {
    return(lines_out())
  }
  # three blank lines above the value comparison (on the same page)
  add("", "", "Value Comparison Results for Variables", "")
  obs_lab <- if (length(rep$ids)) rep$ids[1L] else "Obs"
  # The label field geometry.  A numeric ID is right aligned in a field of
  # max(8, nchar(name) + 1) and an unlabelled table uses 10; a character ID is
  # left aligned with one leading blank in a field of max(9, nchar(name) + 1).
  # A character ID value longer than that field widens it to the longest value
  # plus one: a 2-character name with a 20-character value puts the `||` at
  # column 24 instead of 12.
  # Each ID variable is a segment: a numeric one max(8, nchar(name) + 1) wide,
  # right aligned; a character one 1 + its declared length, left aligned after
  # one blank.  The segments are joined by one blank and the last is followed by
  # two, so the pipes sit at 2 + sum(segment widths) + (count - 1) + 1.
  # For example one numeric ID gives 10, one $3 gives 6, one $5 gives 8, two
  # numerics 19, numeric + $3 15, and numeric + $3 + numeric 24.
  id_seg_w <- function(v) {
    nm <- nchar(v) + 1L
    if (is.numeric(rep$id_base[[v]])) {
      max(8L, nm)
    } else {
      len <- as.integer(compare_meta_at(rep$meta_base, "lengths", v, nchar(v)))
      max(nm, 1L + len)
    }
  }
  id_segw <- if (length(rep$ids)) vapply(rep$ids, id_seg_w, 1L) else integer()
  id_chr <- length(rep$ids) > 0L && !is.numeric(rep$id_base[[rep$ids[1L]]])
  id_lab_w <- if (!length(rep$ids)) {
    10L
  } else {
    id_segw[1L]
  }
  id_pad_w <- if (length(rep$ids)) 2L else 1L
  # Everything left of the `||`.  A character ID uses
  # max(nchar(name), declared length) + 3, with no floor: with a
  # 1-character name and the value AB, a $2 variable puts the pipes at column 6,
  # $6 at 10 and $10 at 14, and a 10-character name on a $6 variable also gives
  # 14, so the name and the declared length are a max with the same +3.  A
  # numeric ID keeps the name field plus its two blanks.
  id_tot_w <- if (!length(rep$ids)) {
    # the observation-number table: a 9-wide number then two blanks
    id_lab_w + id_pad_w
  } else {
    sum(id_segw) + (length(rep$ids) - 1L) + 2L
  }
  # the row of underscores under the ID segments: a blank then (width - 1)
  # underscores per segment, joined by one blank and followed by two
  id_seg_rule <- function() {
    parts <- vapply(id_segw, function(w) paste0(" ", strrep("_", w - 1L)), "")
    paste0(paste(parts, collapse = " "), "  ")
  }
  # the rule above each value table: 46 wider than the pipe column
  line <- strrep("_", if (length(rep$ids)) 46L + id_tot_w + 1L else 58L)
  # A value column carrying a format prints at that format's decimals and drops
  # one decimal at a time until the text fits nine characters (16.6 goes from
  # 6 decimals down to 0; 8.2 and 8.4 keep theirs).  Without a format the D9.3
  # text stays.
  fmt_dec <- function(v) {
    f <- compare_meta_at(rep$meta_base, "formats", v)
    if (is.null(f)) {
      return(NA_integer_)
    }
    d <- f$d
    if (is.null(d) || is.na(d)) NA_integer_ else as.integer(d)
  }
  # the value cells of a column, all at once
  valtxt <- function(x, dec = NA_integer_) {
    out <- character(length(x))
    mi <- which(is.na(x))
    if (length(mi)) {
      code <- sas_miss_code(x[mi])
      if (any(code %in% 0L)) {
        abort_unsupported("PROC COMPARE value table with the special missing value ._")
      }
      out[mi] <- ifelse(is.na(code) | code == 1L, ".", LETTERS[pmax(code - 1L, 1L)])
    }
    i <- which(!is.na(x))
    if (!length(i)) {
      return(out)
    }
    x <- as.numeric(x[i])
    # FUZZ=: "numbers less than number print as 0" (procedures.md §2)
    fz <- abs(x) < (spec$fuzz %||% 0)
    x[!is.na(fz) & fz] <- 0
    if (is.na(dec)) {
      out[i] <- compare_d(x, 9L, 3L)
      return(out)
    }
    txt <- rep(NA_character_, length(x))
    for (d in seq(dec, 0L)) {
      j <- which(is.na(txt))
      if (!length(j)) {
        break
      }
      s <- sprintf(paste0("%.", d, "f"), x[j])
      ok <- nchar(s) <= 9L
      txt[j[ok]] <- s[ok]
    }
    j <- which(is.na(txt))
    txt[j] <- sprintf("%.0f", x[j])
    out[i] <- formatC(txt, width = 9L)
    out
  }
  # the row labels: the observation number, or the value of the ID variable.
  # A numeric ID has to be an integer below 1e7; a character ID is written as
  # its value, blank padded to the label field.  Several ID variables are not
  # implemented, nor an observation number that differs inside a BY group.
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
    parts <- vector("list", length(rep$ids))
    for (j in seq_along(rep$ids)) {
      v <- rep$ids[j]
      x <- rep$id_base[[v]][obs]
      w <- id_segw[j]
      if (is.numeric(rep$id_base[[v]])) {
        if (!is.numeric(x) || anyNA(x) || any(x != trunc(x) | abs(x) >= 1e7)) {
          abort_unsupported(
            "PROC COMPARE value table with an ID value that is not an integer number"
          )
        }
        parts[[j]] <- sprintf(paste0("%", w, "s"), sprintf("%.0f", x))
      } else {
        parts[[j]] <- paste0(" ", sprintf("%-*s", w - 1L, cmp_char(x)))
      }
    }
    do.call(paste, c(parts, list(sep = " ")))
  }
  mp <- spec[["maxprint"]]
  # without MAXPRINT= the documented limits are 50 values per variable and
  # 500 in total; the output when they are reached is not implemented, and
  # character values are printed without a limit
  dd <- rep$diffs
  dvar <- dd$var
  per_var <- if (length(dvar)) max(tabulate(dvar)) else 0L
  if (is.null(mp) && (per_var > 50L || length(dvar) > 500L)) {
    abort_unsupported(
      "PROC COMPARE value table with more than 50 differences for a variable or 500 in total without MAXPRINT="
    )
  }
  if (!is.null(mp)) {
    chr_vars <- unequal_vars[vapply(unequal_vars, function(vi) isTRUE(rep$vinfo[[vi]]$char), TRUE)]
    chr_n <- sum(dvar %in% chr_vars)
    if (chr_n > 0L && (per_var > mp$per || length(dvar) > mp$total)) {
      abort_unsupported(
        "PROC COMPARE value table of a character variable when MAXPRINT= limits are reached"
      )
    }
  }
  # the rows of the difference table of each variable, in observation order
  rows_of <- split(seq_along(dvar), factor(dvar, levels = seq_len(nrow(rep$pairs))))
  # The rows each numeric table prints (MAXPRINT= cuts them first), then the
  # cells of all of them formatted at once, one call per column and not one
  # per variable: the lines of variable `vi` are `num_lines[[vi]]`.
  sel <- vector("list", nrow(rep$pairs))
  printed <- 0L
  for (vi in unequal_vars) {
    if (!is.null(mp) && printed >= mp$total) {
      break
    }
    if (isTRUE(rep$vinfo[[vi]]$char)) {
      next
    }
    j <- rows_of[[vi]]
    m <- length(j)
    if (!is.null(mp)) {
      m <- min(m, mp$per, max(0L, mp$total - printed))
    }
    sel[[vi]] <- j[seq_len(m)]
    printed <- printed + m
  }
  num_lines <- vector("list", nrow(rep$pairs))
  jj <- unlist(sel, use.names = FALSE)
  if (length(jj)) {
    n_all <- length(jj)
    rb <- dd$nb[jj]
    rc <- dd$nc[jj]
    num <- !is.na(rb) & !is.na(rc)
    dfv <- rep(NA_real_, n_all)
    dfv[num] <- rc[num] - rb[num]
    pcv <- rep(NA_real_, n_all)
    p_ok <- num & rb != 0
    p_ok[is.na(p_ok)] <- FALSE
    pcv[p_ok] <- 100 * dfv[p_ok] / rb[p_ok]
    # Diff. and % Diff: missing prints `.`; below FUZZ= prints blank, while
    # % Diff still prints (% Diff is a difference too: 0.004 percent is
    # blank)
    diff_cells <- function(x) {
      out <- rep(".", n_all)
      ok <- which(!is.na(x))
      fz <- abs(x[ok]) < (spec$fuzz %||% 0)
      fz[is.na(fz)] <- FALSE
      out[ok[fz]] <- ""
      k <- ok[!fz]
      if (length(k)) {
        out[k] <- compare_diff_text(x[k])
      }
      out
    }
    # the value cells at the decimals of each variable's format
    row_var <- dd$var[jj]
    uv <- unique(row_var)
    dec_of <- vapply(rep$pairs$base[uv], fmt_dec, 1L, USE.NAMES = FALSE)
    row_dec <- dec_of[match(row_var, uv)]
    value_cells <- function(x) {
      out <- character(n_all)
      for (dv in unique(row_dec)) {
        k <- which(row_dec %in% dv)
        out[k] <- valtxt(x[k], dv)
      }
      out
    }
    txt <- sub(
      "[ ]+$",
      "",
      sprintf(
        "%s  ||  %9s  %9s  %9s  %9s",
        row_label(dd$obs[jj]),
        value_cells(rb),
        value_cells(rc),
        diff_cells(dfv),
        diff_cells(pcv)
      )
    )
    num_lines[uv] <- split(txt, factor(row_var, levels = uv))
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
      # The `||` sits at column 11 when the value table has an ID variable and
      # at column 12 when it shows the observation number instead - the same
      # label field the numeric table below uses, so it is computed the same
      # way rather than hard-coded.  With an ID the heading is 48
      # characters and without one it is 49, differing only in that column.
      lab_w <- id_lab_w
      pad_w <- id_pad_w
      # the label as it appears in this table: a numeric ID is right aligned in
      # the field, a character ID one leading blank then left aligned
      lab_txt <- function(s) {
        if (!length(rep$ids)) {
          return(sprintf("%*s%s", lab_w, s, strrep(" ", pad_w)))
        }
        if (id_chr) {
          return(paste0(" ", sprintf("%-*s", id_tot_w - 1L, s)))
        }
        sprintf("%*s%s", lab_w, s, strrep(" ", pad_w))
      }
      add(paste0(strrep(" ", id_tot_w), "||  Base Value           Compare Value"))
      # A name wider than the 20-column field continues on the lines below, left
      # aligned in the same field: a 32-character name prints 20 then
      # 12, a 25-character name 20 then 5, a 21-character name 20 then 1, and a
      # 20-character name does not wrap at all - the field is 20 whatever the
      # variable's length is.
      cw_field <- 20L
      chunks <- function(x) {
        n <- nchar(x)
        if (n <= cw_field) {
          return(x)
        }
        s <- seq(1L, n, by = cw_field)
        substring(x, s, pmin(s + cw_field - 1L, n))
      }
      pv <- chunks(v)
      pcv <- chunks(cv)
      add(paste0(
        lab_txt(obs_lab),
        "||  ",
        sprintf("%-*s  %s", cw_field, pv[1L], pcv[1L])
      ))
      for (kk in seq_len(max(length(pv), length(pcv)))[-1]) {
        add(paste0(
          strrep(" ", id_tot_w),
          "||  ",
          sprintf(
            "%-*s  %s",
            cw_field,
            if (kk <= length(pv)) pv[kk] else "",
            if (kk <= length(pcv)) pcv[kk] else ""
          )
        ))
      }
      # the value column is as wide as the variable
      cw <- as.integer(inf$len %||% 8L)
      und <- function(n) strrep("_", as.integer(n))
      add(
        if (length(rep$ids)) {
          paste0(" _______  ||  ", und(cw), strrep(" ", 22L - as.integer(cw)), und(cw))
        } else {
          paste0(" ________  ||  ", und(cw), strrep(" ", 22L - as.integer(cw)), und(cw))
        },
        paste0(strrep(" ", id_tot_w), "||")
      )
      j <- rows_of[[vi]]
      if (length(j)) {
        chr <- dd$chr[j]
        add(sprintf(
          "%s  ||  %-9s             %s",
          row_label(dd$obs[j]),
          cmp_char(ifelse(chr, dd$cb[j], as.character(dd$nb[j]))),
          cmp_char(ifelse(chr, dd$cc[j], as.character(dd$nc[j])))
        ))
      }
    } else {
      # with an ID variable the label column is one narrower (the heading is 56
      # characters and 10, not 11, before the "||").  A long ID
      # variable name widens it: the name is right-aligned in a field of
      # max(8, nchar(name) + 1) followed by two blanks, so `id` puts `||` at 11,
      # `abcdefgh` at 12, `abcdefghi` at 13 and `abcdefghijkl` at 16.
      lab_w <- id_lab_w
      pad_w <- id_pad_w
      # the label as it appears in this table: a numeric ID is right aligned in
      # the field, a character ID one leading blank then left aligned.  Both
      # occupy lab_w + pad_w columns so the pipes land in the same place.
      id_seg_txt <- function(vals, names_only = FALSE) {
        parts <- character(length(rep$ids))
        for (j in seq_along(rep$ids)) {
          w <- id_segw[j]
          nm <- rep$ids[j]
          val <- if (names_only) nm else cmp_char(vals[[nm]])
          parts[j] <- if (is.numeric(rep$id_base[[nm]])) {
            if (names_only) {
              sprintf(paste0("%", w, "s"), nm)
            } else {
              sprintf(paste0("%", w, "s"), val)
            }
          } else {
            paste0(" ", sprintf("%-*s", w - 1L, val))
          }
        }
        paste0(paste(parts, collapse = " "), "  ")
      }
      lab_txt <- function(s) {
        if (!length(rep$ids)) {
          return(paste0(sprintf("%*s", lab_w, s), strrep(" ", pad_w)))
        }
        id_seg_txt(rep$id_base, names_only = TRUE)
      }
      add(paste0(strrep(" ", id_tot_w), "||       Base    Compare"))
      # a name longer than the 9-wide field continues on the lines below,
      # right-aligned in the same field (part15 14-16); sprintf() pads but does
      # not truncate, so the heading line takes the first part only
      nm_parts <- function(x) {
        n <- nchar(x)
        if (n <= 9L) {
          return(x)
        }
        s <- seq(1L, n, by = 9L)
        substring(x, s, pmin(s + 8L, n))
      }
      pv1 <- nm_parts(v)
      pv2 <- nm_parts(cv)
      add(paste0(
        lab_txt(obs_lab),
        "||  ",
        sprintf("%9s  %9s  %9s  %9s", pv1[1], pv2[1], "Diff.", "% Diff")
      ))
      for (kk in seq_along(pv1)[-1]) {
        add(sprintf(
          "%s||  %9s  %9s",
          strrep(" ", id_tot_w),
          pv1[kk],
          if (kk <= length(pv2)) pv2[kk] else ""
        ))
      }
      if (length(pv2) > length(pv1)) {
        for (kk in seq_along(pv2)) {
          if (kk <= length(pv1)) {
            next
          }
          add(sprintf("%s||  %9s  %9s", strrep(" ", id_tot_w), "", pv2[kk]))
        }
      }
      add(
        # the rule row: a blank then (width - 1) underscores per segment,
        # joined by one blank and followed by two (k, s and d give
        # `_______  ___  _______`)
        if (length(rep$ids)) {
          paste0(
            id_seg_rule(),
            "||  _________  _________  _________  _________"
          )
        } else {
          " ________  ||  _________  _________  _________  _________"
        },
        sprintf("%s||", strrep(" ", id_tot_w))
      )
      # the rows printed: the MAXPRINT= cut made above
      j <- rows_of[[vi]]
      m <- length(j)
      if (!is.null(mp)) {
        m <- min(m, mp$per, max(0L, mp$total - printed))
      }
      j <- j[seq_len(m)]
      printed <- printed + m
      var_printed <- m
      if (m) {
        add(num_lines[[vi]])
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
    add(line, "", "")
  }
  lines_out()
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
    txt <- vapply(
      rep$ids,
      function(v) paste0(v, "=", cmp_char(vals[[v]][k])),
      ""
    )
    paste0("  ", paste(txt, collapse = " "))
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
      return(sas_fmt_apply(v, w))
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
# the Diff. / % Diff cell: compare_d(9, 3) keeps a column for the sign, so a
# negative value prints in the same nine columns.
compare_diff_text <- function(x) {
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
