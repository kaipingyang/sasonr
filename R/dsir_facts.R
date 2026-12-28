# Data-flow facts of a lowered DATA step and the level they give.
#
# The control-flow graph (dsir_lower()), its facts (dsir_facts()) and the
# graph part of the level run in C++ (src/cfg.cpp) in one call, dsir_cfg();
# the parts of the level that read only the analysis stay here
# (dsir_level()). sas_analyze() takes the level from dsir_level();
# classify_step() builds the L2 plans and decides only where dsir_level()
# returns NA.

#' The control-flow graph of an analysed step and its facts (C++)
#'
#' Prepares what the graph needs from the analysis (output data sets, the
#' variables each read sets, arrays, variables the PDV does not reset, BY,
#' the plans of classify_step()) and calls `dsir_cfg_cpp()`.
#'
#' @param an The result of [sas_analyze()] (with `an$dsir`, else the slots
#'   are built).
#' @param ir Also return the graph as R lists (for [dsir_lower()]).
#' @return `list(l3, l2, na, facts, ir)`: the reasons of the graph part of the
#'   level by kind, the summary facts ([dsir_facts()]) and, with `ir = TRUE`,
#'   the graph.
#' @noRd
dsir_cfg <- function(an, ir = FALSE) {
  d <- an$dsir %||% dsir_slots(an)
  outs <- d$slots$outputs
  by_vars <- an$by$vars
  first_last <- if (!is.null(an$by)) paste0(c("first.", "last."), rep(by_vars, each = 2))
  # the variables each read sets, in the order of the source slot
  reader_kills <- lapply(d$slots$source, function(src) {
    if (src$kind == "input") {
      return(input_var_names(src$stmt))
    }
    c(
      vctrs::list_unchop(
        lapply(src$datasets, `[[`, "out_names"),
        ptype = character(),
        name_spec = rlang::zap()
      ),
      vctrs::list_unchop(
        lapply(src$datasets, function(x) x$options$in_var),
        ptype = character(),
        name_spec = rlang::zap()
      ),
      src$end,
      first_last
    )
  })
  arrays <- an$arrays
  # the variables the PDV does not reset at the top of an iteration
  # (looked up once for all variables: hashed matches)
  order_infs <- list_lookup(an$info, an$order)
  not_reset <- an$order[which(vapply(
    seq_along(an$order),
    function(j) {
      v <- an$order[j]
      inf <- order_infs[[j]]
      !v %in% c("_n_", "_error_") && !is.null(inf) && !(inf$kind == "data" && !isTRUE(inf$retained))
    },
    NA
  ))]
  ctx <- list(
    out_names = vapply(outs, `[[`, "", "name"),
    out_vars = lapply(outs, `[[`, "vars"),
    reader_kills = reader_kills,
    arr_names = as.character(names(arrays)),
    arr_temp = vapply(arrays, function(a) isTRUE(a$temporary), NA, USE.NAMES = FALSE),
    arr_elems = lapply(unname(arrays), function(a) as.character(a$elems)),
    not_reset = as.character(not_reset),
    no_lags = identical(an$lag_sites, 0L),
    n_readers = length(an$readers),
    array_stmt = !isTRUE(an$unrolled) &&
      any(vapply(d$slots$attrs, function(a) a$kind == "array", NA)) &&
      tree_has_string_cpp(an$stmts, "array_ref"),
    has_by = !is.null(an$by),
    by_vars = as.character(by_vars),
    recur_names = as.character(names(an$recur_plan)),
    sum_resets = as.character(names(Filter(
      function(p) !is.null(p$reset_stmt),
      an$sum_plan
    ))),
    retain_vars = as.character(an$retain_stmt_vars)
  )
  r <- dsir_cfg_cpp(an$stmts, ctx, ir)
  if (!is.null(r$error)) {
    rlang::abort(r$error, .internal = TRUE)
  }
  r$facts <- structure(r$facts, class = "sas_dsir_facts")
  r
}

#' Data-flow facts of a lowered DATA step
#'
#' Every instruction, branch condition and iteration end becomes an event with
#' the variables it reads (`uses`), the variables it surely sets (`kills`) and
#' those it may set (`may`: an array element, a CALL routine argument). The
#' end of an iteration (`end_iteration`, `return`) reads the variables of every
#' output data set when the step has no OUTPUT statement (implicit output); an
#' `output` instruction reads those of its targets. A read sets the variables
#' of its data sets, the IN= and END= variables and FIRST./LAST.; an INPUT
#' sets its variables.
#'
#' \describe{
#'   \item{explicit_output}{An `output` instruction anywhere.}
#'   \item{cross_row_live}{Variables read on some path from the entry before
#'     they are set, that the PDV does not reset at the top of an iteration
#'     (retained, sum and input data set variables; not `_N_`, `_ERROR_`)
#'     and that the step sets somewhere: values carried from the previous
#'     row that are used. A temporary array is one variable `.ta_<name>`.}
#'   \item{exposed}{Per variable of `cross_row_live`, the events (`"B3:2"`:
#'     block, position) where it is read so.}
#'   \item{read_dominates}{One read (SET, MERGE, INPUT) that is the first
#'     instruction of its block, whose block dominates every block that holds
#'     an instruction or a branch, outside any loop and executed on every row
#'     that completes the iteration; NA without a read.}
#'   \item{conditional}{Sites not executed exactly once on every row that
#'     completes the iteration (not post-dominating the entry, or inside a
#'     loop): `lag` (site ids), `sum` (target variables), `output` (block
#'     ids), `read` (TRUE/FALSE/NA).}
#'   \item{needs_state_machine}{Always FALSE: the parser rejects LINK and
#'     GOTO.}
#'   \item{iteration_ends}{Blocks ending in `end_iteration` or `return` (the
#'     two are equivalent iteration ends).}
#' }
#' Post-dominance is taken over the rows that complete the iteration: the
#' end-of-input edge of a read and the blocks ending in DELETE, STOP or the
#' SELECT error do not count as paths.
#'
#' Computed in C++ by [dsir_cfg()] on the graph of [dsir_lower()].
#'
#' @param an The result of [sas_analyze()].
#' @return A list of class `sas_dsir_facts`.
#' @noRd
dsir_facts <- function(an) {
  dsir_cfg(an)$facts
}

#' L1/L2/L3 classification from the CFG facts
#'
#' The level `sas_analyze()` uses, derived from [dsir_facts()] (spec 01 section 4.2 "Classification becomes"): L1 when no
#' variable is carried across rows, the read dominates (or there is none)
#' and there is no conditional state site; L2 when every cross-row variable
#' and every state site is covered by a recognised pattern (sum statement
#' with an optional FIRST. reset, retained value carried forward, OUTPUT at
#' the end, unconditional LAG/DIF, BY, END=, interleaving SET); otherwise L3.
#' Limits of the vectorised generator that are not data-flow facts (arrays,
#' CALL, STOP, loops, several outputs, ...) are taken from the IR and the
#' analysis; the generators do not emit RETURN, so it forces L3. A carried
#' variable assigned under nested conditions is not decided (NA).
#'
#' The limits read from the analysis are checked here; the graph part
#' (from "array references" on) comes from [dsir_cfg()], in the same order
#' as before.
#'
#' @param an The result of [sas_analyze()].
#' @return `list(level, reasons)`; `level` is `"L1"`, `"L2"`, `"L3"` or
#'   `NA` (`reasons` then says what is not covered).
#' @noRd
dsir_level <- function(an) {
  l3 <- character()
  l2 <- character()
  readers <- an$readers
  rd <- if (length(readers)) readers[[1]]

  # limits of the vectorised generator (not data-flow facts)
  if (length(readers) > 1) {
    l3 <- c(l3, "more than one SET/MERGE/INPUT statement")
  }
  if (length(an$objects)) {
    l3 <- c(l3, "component objects (DECLARE HASH)")
  }
  if (isTRUE(an$put_all)) {
    l3 <- c(l3, "PUT _ALL_")
  }
  if (isTRUE(an$has_point)) {
    l3 <- c(l3, "SET with POINT=")
  }
  if ("_error_" %in% an$uses) {
    l3 <- c(l3, "_ERROR_ is referenced")
  }
  if (!is.null(an$infile) && !is.null(an$infile$opts$end)) {
    l3 <- c(l3, "INFILE END= variable")
  }
  if (!is.null(rd)) {
    if (rd$stmt == "input") {
      in_vars <- input_var_names(rd)
      ptr <- vctrs::list_unchop(
        lapply(Filter(function(it) !is.null(it$v), rd$items), function(it) expr_reads(it$v)),
        ptype = character(),
        name_spec = rlang::zap()
      )
      if (length(setdiff(ptr, in_vars))) l3 <- c(l3, "INPUT pointer depends on non-INPUT variables")
    }
    if (rd$stmt == "update") {
      l3 <- c(l3, "UPDATE (row by row)")
    }
    if (rd$stmt == "merge") {
      l3 <- c(
        l3,
        if (is.null(rd$by_spec)) "MERGE without BY (one-to-one, row by row)",
        merge_row_reasons(an)
      )
    }
    if (!is.null(rd$nobs)) {
      l3 <- c(l3, "NOBS= variable")
    }
    if (!is.null(rd$end)) {
      l2 <- c(l2, "END= variable")
    }
    if (rd$stmt == "set" && length(rd$datasets) > 1 && !is.null(an$by)) {
      l2 <- c(l2, "interleaving SET with BY")
    }
  }
  if (!is.null(an$by)) {
    l2 <- c(l2, "BY-group processing (FIRST./LAST.)")
  }
  g <- dsir_cfg(an)
  # OUTPUT statements that name output data sets
  # (sas_rt_snap() routes the rows; not in a DO loop, which stays L3 by
  # itself) and a STOP statement that cuts the rows (stop_cut_at())
  g_l3 <- g$l3
  if ("explicit OUTPUT" %in% g_l3 && !"DO loop" %in% g_l3 && output_route_ok(an)) {
    g_l3 <- setdiff(g_l3, "explicit OUTPUT")
    l2 <- c(l2, "OUTPUT statements (each writes the output columns where it stands)")
  }
  put_l3 <- "PUT followed by other executable statements"
  if (put_l3 %in% g_l3 && !"DO loop" %in% g_l3 && put_mid_ok(an)) {
    g_l3 <- setdiff(g_l3, put_l3)
    l2 <- c(l2, "PUT before other statements (lines kept by row)")
  }
  if ("STOP statement" %in% g_l3 && !is.null(stop_cut_at(an))) {
    g_l3 <- setdiff(g_l3, "STOP statement")
    l2 <- c(l2, "STOP as a row cut")
  }
  l3 <- c(l3, g_l3)
  l2 <- c(l2, g$l2)
  na <- g$na
  if (length(l3)) {
    list(level = "L3", reasons = unique(l3))
  } else if (length(na)) {
    list(level = NA_character_, reasons = unique(na))
  } else if (length(l2)) {
    list(level = "L2", reasons = unique(l2))
  } else {
    list(level = "L1", reasons = "no cross-row state")
  }
}
