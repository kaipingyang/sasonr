# Data-flow facts of a lowered DATA step and a shadow classification.
#
# dsir_facts() answers the questions of spec 01 section 4.2 on the control-flow
# graph of dsir_lower(); dsir_level() derives the L1/L2/L3 level from them.
# sas_analyze() takes the level from dsir_level(); classify_step() builds the
# L2 plans and decides only where dsir_level() returns NA.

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
#' The other elements (`events`, `succ`, `dom`, `pdom`, `sites`) are the
#' working data `dsir_level()` reads.
#'
#' Post-dominance is taken over the rows that complete the iteration: the
#' end-of-input edge of a read and the blocks ending in DELETE, STOP or the
#' SELECT error do not count as paths.
#'
#' @param ir The result of [dsir_lower()].
#' @param an The result of [sas_analyze()].
#' @return A list of class `sas_dsir_facts`.
#' @noRd
dsir_facts <- function(ir, an) {
  blocks <- ir$blocks
  ids <- names(blocks)
  out_vars <- lapply(ir$slots$outputs, `[[`, "vars")
  all_instrs <- vctrs::list_unchop(
    lapply(blocks, `[[`, "instrs"),
    ptype = list(),
    name_spec = rlang::zap()
  )
  explicit_output <- any(vapply(all_instrs, function(i) i$op == "output", NA))

  arr_vars <- function(name) {
    a <- an$arrays[[name]]
    if (is.null(a) || isTRUE(a$temporary)) paste0(".ta_", name) else a$elems
  }
  reads <- function(e) {
    if (is.null(e) || !is.list(e)) {
      return(character())
    }
    switch(
      e$node %||% "",
      loop_test = ,
      loop_next = if (identical(ir$loops[[e$loop]]$kind, "iter")) {
        ir$loops[[e$loop]]$var
      } else {
        character()
      },
      when_test = unique(vctrs::list_unchop(
        lapply(e$values, reads),
        ptype = character(),
        name_spec = rlang::zap()
      )),
      loop_value = ,
      loop_first = ,
      loop_temp = ,
      select_temp = ,
      eof = character(),
      {
        out <- expr_reads(e)
        walk_expr(e, function(x) if (x$node == "array_ref") out <<- c(out, arr_vars(x$name)))
        unique(out)
      }
    )
  }
  has_array_ref <- FALSE
  note_arrays <- function(e) {
    if (
      is.list(e) &&
        !is.null(e$node) &&
        !e$node %in%
          c(
            "loop_test",
            "loop_next",
            "when_test",
            "loop_value",
            "loop_first",
            "loop_temp",
            "select_temp",
            "eof"
          )
    ) {
      walk_expr(e, function(x) if (x$node == "array_ref") has_array_ref <<- TRUE)
    }
    if (is.list(e) && identical(e$node, "when_test")) {
      for (v in e$values) {
        note_arrays(v)
      }
    }
  }
  read_kills <- function(i) {
    src <- ir$slots$source[[i$reader]]
    if (i$op == "input") {
      return(input_var_names(i$stmt))
    }
    c(
      vctrs::list_unchop(
        lapply(src$datasets, `[[`, "out_names"),
        ptype = character(),
        name_spec = rlang::zap()
      ),
      vctrs::list_unchop(
        lapply(src$datasets, function(d) d$options$in_var),
        ptype = character(),
        name_spec = rlang::zap()
      ),
      src$end,
      if (!is.null(an$by)) paste0(c("first.", "last."), rep(an$by$vars, each = 2))
    )
  }
  instr_event <- function(i) {
    ev <- list(uses = character(), kills = character(), may = character(), op = i$op, instr = i)
    switch(
      i$op,
      assign = {
        t <- i$target
        ev$uses <- c(reads(i$expr), if (isTRUE(i$substr)) c(t$name, reads(i$pos), reads(i$len)))
        if (t$node == "var") {
          if (isTRUE(i$substr)) ev$may <- t$name else ev$kills <- t$name
        } else if (t$node == "array_ref") {
          ev$uses <- c(
            ev$uses,
            vctrs::list_unchop(
              lapply(t$index, reads),
              ptype = character(),
              name_spec = rlang::zap()
            )
          )
          ev$may <- arr_vars(t$name)
          has_array_ref <<- TRUE
        }
        note_arrays(i$expr)
      },
      sum = {
        ev$uses <- c(i$target$name, reads(i$expr))
        ev$kills <- i$target$name
        note_arrays(i$expr)
      },
      read = ev$kills <- read_kills(i),
      input = {
        ev$kills <- read_kills(i)
        ev$uses <- vctrs::list_unchop(
          lapply(Filter(function(it) !is.null(it$v), i$items), function(it) reads(it$v)),
          ptype = character(),
          name_spec = rlang::zap()
        )
      },
      output = ev$uses <- unique(vctrs::list_unchop(
        out_vars[stats::na.omit(i$index)],
        ptype = character(),
        name_spec = rlang::zap()
      )),
      put = ev$uses <- unique(vctrs::list_unchop(
        lapply(Filter(Negate(is.null), stmt_exprs(i$stmt)), reads),
        ptype = character(),
        name_spec = rlang::zap()
      )),
      # a look-up reads its keys and sets its return code; FIND sets the data
      # variables (to missing on a miss in form A, else they keep their value)
      hlookup = {
        s <- i$stmt
        ev$uses <- c(s$keys, if (!isTRUE(s$missing)) s$data)
        ev$kills <- c(s$rc, if (isTRUE(s$missing)) s$data)
        ev$may <- if (!isTRUE(s$missing)) s$data else character()
      },
      call = {
        ev$uses <- unique(vctrs::list_unchop(
          lapply(i$args, reads),
          ptype = character(),
          name_spec = rlang::zap()
        ))
        ev$may <- vctrs::list_unchop(
          lapply(i$targets, function(t) if (t$node == "var") t$name),
          ptype = character(),
          name_spec = rlang::zap()
        )
      }
    )
    ev$uses <- unique(ev$uses)
    ev
  }
  implicit_uses <- if (explicit_output) {
    character()
  } else {
    unique(vctrs::list_unchop(out_vars, ptype = character(), name_spec = rlang::zap()))
  }
  events <- lapply(blocks, function(b) {
    evs <- lapply(b$instrs, instr_event)
    t <- b$term
    if (t$term == "branch") {
      note_arrays(t$cond)
      evs <- c(
        evs,
        list(list(uses = reads(t$cond), kills = character(), may = character(), op = "branch"))
      )
    } else if (t$term %in% c("end_iteration", "return")) {
      evs <- c(
        evs,
        list(list(uses = implicit_uses, kills = character(), may = character(), op = "end"))
      )
    }
    evs
  })
  succ <- lapply(blocks, function(b) dsir_succ(b$term))

  # dominators (all paths, the end-of-input edges included)
  # predecessors from one pass over the edges (a %in% per block pair took
  # time n^2 in the blocks of a long IF/ELSE chain)
  preds <- dsir_preds(ids, succ)
  # (the greatest fixpoint, iterated in reverse postorder over integer sets:
  # the name sets in block order took time n^3 for a step of n DO loops)
  rpo <- dsir_rpo(ids, ir$entry, succ)
  dom <- dsir_dom_fixpoint(ids, preds, fixed = ids == ir$entry, none = "self", order = rpo)
  # post-dominators over the rows that complete the iteration
  is_end <- vapply(blocks, function(b) b$term$term %in% c("end_iteration", "return"), NA)
  rsucc <- lapply(blocks, function(b) {
    t <- b$term
    if (t$term == "branch" && isTRUE(t$eof)) t$false else dsir_succ(t)
  })
  pdom <- dsir_dom_fixpoint(ids, rsucc, fixed = is_end, none = "all", order = rev(rpo))
  once <- function(id) id %in% pdom[[ir$entry]] && is.null(blocks[[id]]$loop)

  # variables read before they are set, carried from the previous row
  exposed_of <- function(v) {
    hit <- character()
    seen <- character()
    todo <- ir$entry
    while (length(todo)) {
      b <- todo[1]
      todo <- todo[-1]
      if (b %in% seen) {
        next
      }
      seen <- c(seen, b)
      killed <- FALSE
      for (k in seq_along(events[[b]])) {
        e <- events[[b]][[k]]
        if (v %in% e$uses) {
          hit <- c(hit, paste0(b, ":", k))
        }
        if (v %in% e$kills) {
          killed <- TRUE
          break
        }
      }
      if (!killed) todo <- c(todo, succ[[b]])
    }
    hit
  }
  set_somewhere <- unique(vctrs::list_unchop(
    lapply(unlist(events, recursive = FALSE), function(e) c(e$kills, e$may)),
    ptype = character(),
    name_spec = rlang::zap()
  ))
  # looked up once for all variables (hashed matches, not a scan per variable)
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
  cand <- intersect(union(not_reset, grep("^[.]ta_", set_somewhere, value = TRUE)), set_somewhere)
  exposed <- Filter(length, lapply(stats::setNames(cand, cand), exposed_of))

  # sites
  site_rows <- list()
  for (id in ids) {
    for (k in seq_along(blocks[[id]]$instrs)) {
      i <- blocks[[id]]$instrs[[k]]
      site_rows[[length(site_rows) + 1L]] <- list(
        block = id,
        pos = k,
        op = i$op,
        line = i$line,
        var = if (i$op == "sum") i$target$name else NA_character_
      )
    }
  }
  # (columns built directly: binding one data frame per instruction was slow
  # for steps with thousands of statements)
  col <- function(nm) unlist(lapply(site_rows, `[[`, nm), use.names = FALSE)
  sites <- if (length(site_rows)) {
    data.frame(
      block = col("block"),
      pos = col("pos"),
      op = col("op"),
      line = col("line"),
      var = col("var"),
      stringsAsFactors = FALSE
    )
  } else {
    data.frame(
      block = character(),
      pos = integer(),
      op = character(),
      line = integer(),
      var = character()
    )
  }
  sites$once <- vapply(sites$block, once, NA)
  lags <- ir$lag_sites[!is.na(ir$lag_sites$block), ]
  rd <- sites[sites$op %in% c("read", "input"), ]
  read_dom <- if (nrow(rd) == 0) {
    NA
  } else if (nrow(rd) > 1) {
    FALSE
  } else {
    rb <- rd$block
    others <- setdiff(ids, rb)
    free <- vapply(
      others,
      function(id) {
        rb %in% dom[[id]] || (length(blocks[[id]]$instrs) == 0 && blocks[[id]]$term$term == "jump")
      },
      NA
    )
    rd$pos == 1 && all(free) && rd$once
  }
  structure(
    list(
      explicit_output = explicit_output,
      cross_row_live = names(exposed),
      exposed = exposed,
      read_dominates = read_dom,
      conditional = list(
        lag = lags$id[!vapply(lags$block, once, NA)],
        sum = unique(sites$var[sites$op == "sum" & !sites$once]),
        output = unique(sites$block[sites$op == "output" & !sites$once]),
        read = if (nrow(rd) == 1) {
          !rd$once
        } else if (nrow(rd)) {
          TRUE
        } else {
          NA
        }
      ),
      needs_state_machine = FALSE,
      iteration_ends = ids[is_end],
      array_refs = has_array_ref,
      events = events,
      succ = succ,
      dom = dom,
      pdom = pdom,
      sites = sites,
      lags = lags,
      ir = ir
    ),
    class = "sas_dsir_facts"
  )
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
#' @param facts The result of [dsir_facts()].
#' @param an The result of [sas_analyze()].
#' @return `list(level, reasons)`; `level` is `"L1"`, `"L2"`, `"L3"` or
#'   `NA` (`reasons` then says what is not covered).
#' @noRd
dsir_level <- function(facts, an) {
  l3 <- character()
  l2 <- character()
  na <- character()
  ir <- facts$ir
  blocks <- ir$blocks
  sites <- facts$sites
  terms <- vapply(blocks, function(b) b$term$term, "")
  readers <- an$readers
  rd <- if (length(readers)) readers[[1]]

  # limits of the vectorised generator (not data-flow facts)
  if (length(ir$slots$outputs) > 1) {
    l3 <- c(l3, "multiple output data sets")
  }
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
  if (facts$array_refs) {
    l3 <- c(l3, "array references")
  }
  if (!isTRUE(an$unrolled) && any(vapply(ir$slots$attrs, function(a) a$kind == "array", NA))) {
    l3 <- c(l3, "ARRAY statement")
  }
  if (length(ir$loops)) {
    l3 <- c(l3, "DO loop")
  }
  if ("abort" %in% terms) {
    l3 <- c(l3, "SELECT without OTHERWISE (runtime error semantics)")
  }
  if (any(sites$op == "call")) {
    l3 <- c(l3, "CALL routine")
  }
  if (any(vapply(blocks, function(b) b$term$term == "stop" && !isTRUE(b$term$eof), NA))) {
    l3 <- c(l3, "STOP statement")
  }
  if (facts$needs_state_machine) {
    l3 <- c(l3, "LINK/GOTO (state machine)")
  }
  if ("return" %in% terms) {
    l3 <- c(l3, "RETURN statement")
  }

  # reachable successors of a block (itself excluded unless on a cycle)
  reach <- function(from) {
    seen <- character()
    todo <- facts$succ[[from]]
    while (length(todo)) {
      b <- todo[1]
      todo <- todo[-1]
      if (b %in% seen) {
        next
      }
      seen <- c(seen, b)
      todo <- c(todo, facts$succ[[b]])
    }
    seen
  }
  # only PUT instructions and plain control flow from position `pos` of block `id` on
  tail_only <- function(id, pos) {
    b <- blocks[[id]]
    rest <- if (pos < length(b$instrs)) b$instrs[(pos + 1L):length(b$instrs)] else list()
    if (!all(vapply(rest, function(i) i$op == "put", NA))) {
      return(FALSE)
    }
    for (r in c(id, reach(id))) {
      bb <- blocks[[r]]
      if (r != id && !all(vapply(bb$instrs, function(i) i$op == "put", NA))) {
        return(FALSE)
      }
      if (!bb$term$term %in% c("jump", "end_iteration", "return")) return(FALSE)
    }
    TRUE
  }
  for (k in which(sites$op == "put")) {
    if (!tail_only(sites$block[k], sites$pos[k])) {
      l3 <- c(l3, "PUT followed by other executable statements")
      break
    }
  }

  # the read
  if (isFALSE(facts$read_dominates) && length(readers) == 1) {
    l3 <- c(l3, "the read does not dominate the step (conditional, repeated or late read)")
  }

  # LAG/DIF
  if (length(facts$conditional$lag)) {
    # under conditions on the current row only (outside loops): the queue
    # advances on the rows where the call runs (a lag over those rows);
    # every branch that leads to the call tests values of the current row.
    # The branches that do not ("bad") are found once, and the blocks they
    # lead to in one walk from all of them (time linear in the graph).
    state <- facts$cross_row_live
    ids <- names(blocks)
    bad <- vapply(
      ids,
      function(p) {
        t <- blocks[[p]]$term
        if (!identical(t$term, "branch") || isTRUE(t$eof)) {
          return(FALSE)
        }
        evs <- facts$events[[p]]
        uses <- if (length(evs)) evs[[length(evs)]]$uses
        has_lag_call(t$cond) || any(uses %in% state)
      },
      NA
    )
    tainted <- bad
    if (any(bad)) {
      # successors as block positions, matched once
      sl <- facts$succ[ids]
      to <- match(unlist(sl, use.names = FALSE), ids)
      from <- rep(seq_along(ids), lengths(sl))
      keep <- !is.na(to)
      nxt <- split(to[keep], factor(from[keep], levels = seq_along(ids)))
      seen <- logical(length(ids))
      todo <- unlist(nxt[bad], use.names = FALSE)
      while (length(todo)) {
        b <- unique(todo[!seen[todo]])
        if (!length(b)) {
          break
        }
        seen[b] <- TRUE
        todo <- unlist(nxt[b], use.names = FALSE)
      }
      tainted <- bad | seen
    }
    names(tainted) <- ids
    cond_ok <- all(vapply(
      facts$conditional$lag,
      function(id) {
        lb <- facts$lags$block[facts$lags$id == id][1]
        !is.na(lb) && is.null(blocks[[lb]]$loop) && !tainted[[lb]]
      },
      NA
    ))
    if (cond_ok) {
      l2 <- c(l2, "LAG/DIF under conditions on the current row")
    } else {
      l3 <- c(l3, "conditional LAG/DIF (queue updated only when executed)")
    }
  } else if (nrow(facts$lags)) {
    l2 <- c(l2, "unconditional LAG/DIF")
  }

  # a branch on FIRST./LAST. whose true successor is `id` (`prefix = ""`: a
  # branch on any condition)
  flag_branch <- function(id, prefix = c("first.", "last.")) {
    for (p in names(blocks)) {
      t <- blocks[[p]]$term
      if (
        t$term == "branch" &&
          identical(t$true, id) &&
          !isTRUE(t$eof) &&
          (identical(prefix, "") ||
            identical(t$cond$node, "var") && any(startsWith(t$cond$name, prefix)))
      ) {
        return(list(block = p, var = t$cond$name))
      }
    }
    NULL
  }

  # explicit OUTPUT
  outs <- which(sites$op == "output")
  if (length(outs)) {
    ok <- FALSE
    if (length(outs) == 1 && length(ir$slots$outputs) <= 1) {
      o <- sites[outs, ]
      ins <- blocks[[o$block]]$instrs[[o$pos]]
      if (
        length(ins$targets) == 0 && is.null(blocks[[o$block]]$loop) && tail_only(o$block, o$pos)
      ) {
        if (o$once) {
          ok <- TRUE
        } else {
          # `if c then output;` alone in its block, on every completed row
          # (P1-13: the output is a filter on c)
          fb <- flag_branch(o$block, prefix = "")
          ok <- !is.null(fb) &&
            fb$block %in% facts$pdom[[ir$entry]] &&
            length(blocks[[o$block]]$instrs) == 1
        }
      }
    }
    if (ok) {
      l2 <- c(l2, "OUTPUT at the end of the step")
    } else if (
      length(ir$slots$outputs) <= 1 &&
        all(vapply(
          outs,
          function(k) {
            b <- blocks[[sites$block[k]]]
            length(b$instrs[[sites$pos[k]]]$targets) == 0 && is.null(b$loop)
          },
          NA
        ))
    ) {
      # P1-13: OUTPUT statements outside loops, each writing the output
      # columns where it stands
      l2 <- c(l2, "OUTPUT statements (each writes the output columns where it stands)")
    } else {
      l3 <- c(l3, "explicit OUTPUT")
    }
  }

  # the variables carried across rows
  ev_of <- function(key) {
    p <- strsplit(key, ":", fixed = TRUE)[[1]]
    facts$events[[p[1]]][[as.integer(p[2])]]
  }
  defs_of <- function(v) {
    out <- character()
    for (id in names(blocks)) {
      for (k in seq_along(facts$events[[id]])) {
        e <- facts$events[[id]][[k]]
        if (v %in% c(e$kills, e$may)) out <- c(out, paste0(id, ":", k))
      }
    }
    out
  }
  blk <- function(key) sub(":.*$", "", key)
  state <- facts$cross_row_live
  # the vectorised generator emits a sum statement only as an accumulator
  if (length(setdiff(sites$var[sites$op == "sum"], state))) {
    l3 <- c(l3, "sum statement on a variable not carried across rows")
  }
  for (v in state) {
    defs <- defs_of(v)
    sum_defs <- Filter(function(k) identical(ev_of(k)$op, "sum"), defs)
    if (startsWith(v, ".ta_")) {
      l3 <- c(l3, "temporary array state")
    } else if (length(sum_defs)) {
      if (length(sum_defs) > 1) {
        l3 <- c(l3, "several sum statements on one variable")
        next
      }
      sb <- blk(sum_defs)
      exposed_ok <- identical(facts$exposed[[v]], sum_defs)
      if (v %in% facts$conditional$sum) {
        # under conditions on the current row only (outside loops): a row
        # where the sum statement does not run adds 0. The carried value is
        # read there only after the place of the sum statement (blocks
        # reachable from it), where the running total is the column's value.
        guards <- Filter(
          function(p) {
            identical(blocks[[p]]$term$term, "branch") && (p == sb || sb %in% reach(p))
          },
          names(blocks)
        )
        cond_ok <- is.null(blocks[[sb]]$loop) &&
          !any(vapply(
            guards,
            function(p) {
              evs <- facts$events[[p]]
              uses <- evs[[length(evs)]]$uses
              !isTRUE(blocks[[p]]$term$eof) &&
                (p %in% facts$lags$block || any(uses %in% c(state, v)))
            },
            NA
          ))
        after <- reach(sb)
        exposed_ok <- sum_defs %in%
          facts$exposed[[v]] &&
          all(vapply(setdiff(facts$exposed[[v]], sum_defs), function(k) blk(k) %in% after, NA))
        if (!cond_ok) {
          l3 <- c(l3, "conditional or nested sum statement")
          next
        }
      }
      if (!exposed_ok) {
        l3 <- c(l3, paste0("sum variable ", v, " is used outside the accumulate pattern"))
        next
      }
      resets <- setdiff(defs, sum_defs)
      if (length(resets) > 1) {
        l3 <- c(l3, paste0("sum variable ", v, " is used outside the accumulate pattern"))
        next
      }
      if (length(resets) == 1) {
        r <- ev_of(resets)
        rb <- blk(resets)
        fb <- flag_branch(rb, "first.")
        shape <- identical(r$op, "assign") &&
          length(r$kills) == 1 &&
          r$instr$expr$node %in% c("num", "missing") &&
          length(blocks[[rb]]$instrs) == 1 &&
          !is.null(fb) &&
          is.null(blocks[[rb]]$loop) &&
          sb %in% reach(rb)
        if (!shape) {
          l3 <- c(l3, paste0("sum variable ", v, " is used outside the accumulate pattern"))
          next
        }
        if (is.null(an$by) || !sub("first.", "", fb$var, fixed = TRUE) %in% an$by$vars) {
          l3 <- c(l3, "sum reset not tied to a BY variable")
          next
        }
        if (is.na(const_value(r$instr$expr)) && !identical(r$instr$expr$code, ".")) {
          l3 <- c(l3, "sum reset to a special missing value")
          next
        }
      }
      l2 <- c(l2, "sum statement (RETAIN + accumulate)")
    } else if (v %in% names(an$recur_plan)) {
      # `t = t + e;` on a retained t, checked by recur_plan_for()
      l2 <- c(l2, "retained running value (v = v + e)")
    } else if (v %in% an$retain_stmt_vars) {
      # carried forward: no assignment follows a read of the carried value
      # (v is not read before its first or between its assignments), every
      # assignment is `v = e` or `if c then v = e` on current-row values
      def_after <- function(key) {
        bk <- blk(key)
        pos <- as.integer(sub("^.*:", "", key))
        any(vapply(
          defs,
          function(d) {
            (blk(d) == bk && as.integer(sub("^.*:", "", d)) > pos) || blk(d) %in% reach(bk)
          },
          NA
        ))
      }
      uses_ok <- !any(vapply(facts$exposed[[v]], def_after, NA))
      shapes <- vapply(
        defs,
        function(k) {
          e <- ev_of(k)
          b <- blk(k)
          if (!identical(e$op, "assign") || !identical(e$kills, v) || !is.null(blocks[[b]]$loop)) {
            return("no")
          }
          conds <- list(e$instr$expr)
          if (!b %in% facts$pdom[[ir$entry]]) {
            p <- Filter(
              function(id) {
                identical(blocks[[id]]$term$true, b) && identical(blocks[[id]]$term$term, "branch")
              },
              names(blocks)
            )
            if (length(p) != 1 || !p %in% facts$pdom[[ir$entry]]) {
              return("nested")
            }
            # the generator's shape: `if c then v = e;` alone, without ELSE
            if (
              length(blocks[[b]]$instrs) != 1 ||
                !identical(blocks[[p]]$term$false, blocks[[b]]$term$to)
            ) {
              return("no")
            }
            conds <- c(conds, list(blocks[[p]]$term$cond))
          }
          bad <- any(vapply(
            conds,
            function(x) has_lag_call(x) || any(expr_reads(x) %in% c(state, v)),
            NA
          ))
          if (bad) "no" else "ok"
        },
        ""
      )
      # a DELETE (or subsetting IF) that can end the row after one
      # assignment and before another: reachable from the first and not from
      # the second (no back edges: assignments in loops are "no" above)
      dels <- names(blocks)[terms == "delete"]
      del_between <- length(defs) > 1 &&
        length(dels) > 0 &&
        any(vapply(
          defs,
          function(k) {
            r <- reach(blk(k))
            d_k <- dels[dels %in% r]
            if (!length(d_k)) {
              return(FALSE)
            }
            later <- setdiff(blk(setdiff(defs, k)), blk(k))
            any(vapply(
              later[later %in% r],
              function(b2) !all(d_k %in% reach(b2)),
              NA
            ))
          },
          NA
        ))
      if (!uses_ok || any(shapes == "no") || del_between) {
        l3 <- c(l3, paste0("RETAIN of assigned variable ", v))
      } else if (any(shapes == "nested")) {
        na <- c(na, paste0("carried variable ", v, " assigned under nested conditions"))
      } else {
        l2 <- c(l2, "retained value carried forward (baseline / LOCF)")
      }
    } else {
      l3 <- c(l3, paste0("cross-row variable ", v, " not covered by a pattern"))
    }
  }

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

# The predecessors of each block (named by `ids`, in the order of `ids`) from
# the successor lists `succ` (parallel to `ids`): one pass over the edges.
dsir_preds <- function(ids, succ) {
  from <- rep(seq_along(succ), lengths(succ))
  to <- as.character(unlist(succ, use.names = FALSE))
  keep <- to %in% ids
  by_to <- split(from[keep], factor(to[keep], levels = ids))
  lapply(by_to, function(f) ids[sort(unique(f))])
}

# Blocks in reverse postorder from `entry` over `succ` (parallel to `ids`),
# then the blocks not reached, in block order.
dsir_rpo <- function(ids, entry, succ) {
  n <- length(ids)
  nxt <- lapply(succ, function(s) {
    k <- match(s, ids)
    k[!is.na(k)]
  })
  seen <- logical(n)
  post <- integer(n)
  np <- 0L
  start <- match(entry, ids)
  if (!is.na(start)) {
    # iterative depth-first search (a step of thousands of blocks would
    # overflow the C stack in a recursive one)
    stack <- integer(n + 1L)
    pos <- integer(n + 1L)
    top <- 1L
    stack[1] <- start
    pos[1] <- 0L
    seen[start] <- TRUE
    while (top > 0L) {
      v <- stack[top]
      k <- pos[top] + 1L
      ch <- nxt[[v]]
      while (k <= length(ch) && seen[ch[k]]) {
        k <- k + 1L
      }
      if (k <= length(ch)) {
        pos[top] <- k
        w <- ch[k]
        seen[w] <- TRUE
        top <- top + 1L
        stack[top] <- w
        pos[top] <- 0L
      } else {
        np <- np + 1L
        post[np] <- v
        top <- top - 1L
      }
    }
  }
  c(rev(post[seq_len(np)]), which(!seen))
}

# Dominator sets as the greatest fixpoint of
#   D(b) = {b} union intersect(D(p) for p in edges[[b]])
# over the blocks `ids`, starting from the set of all blocks: `edges` (parallel
# to `ids`, block names) are the predecessors for dominators, the successors
# for post-dominators; a block with `fixed` TRUE keeps {b}; a block without
# edges gets {b} (`none = "self"`) or all blocks (`none = "all"`); an edge to a
# name that is not a block makes the intersection empty.  The fixpoint does
# not depend on the order of the updates; `order` (block indices, reverse
# postorder) makes it converge in a few passes.  Returns the sets as block
# names, a list named by `ids`.
dsir_dom_fixpoint <- function(ids, edges, fixed, none = c("self", "all"), order = seq_along(ids)) {
  none <- match.arg(none)
  n <- length(ids)
  # each set as a logical vector over the blocks: an intersection is one `&`
  # and a comparison one identical() (integer sets took a hashed %in% each)
  all <- rep(TRUE, n)
  self <- function(b) {
    x <- logical(n)
    x[b] <- TRUE
    x
  }
  ed <- lapply(edges, function(s) match(s, ids))
  d <- rep(list(all), n)
  for (b in which(fixed)) {
    d[[b]] <- self(b)
  }
  order <- order[!fixed[order]]
  repeat {
    changed <- FALSE
    for (b in order) {
      p <- ed[[b]]
      new <- if (!length(p)) {
        if (none == "self") self(b) else all
      } else if (anyNA(p)) {
        self(b)
      } else {
        s <- d[[p[1]]]
        for (q in p[-1]) {
          s <- s & d[[q]]
        }
        s[b] <- TRUE
        s
      }
      if (!identical(new, d[[b]])) {
        d[[b]] <- new
        changed <- TRUE
      }
    }
    if (!changed) break
  }
  stats::setNames(lapply(d, function(x) ids[which(x)]), ids)
}
