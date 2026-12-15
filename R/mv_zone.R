# Arithmetic of an assignment and its missing-value places.
#
# The value of an assignment statement (also under IF ... THEN, in a DO block
# or a SELECT group) and the increment of a sum statement are evaluated as a
# unit (here a "zone"): the operators + - * / ** and the MIN / MAX operators
# (<> ><) and the unary minus reached from the top of the value through such
# operators only.  Everywhere else (the operands of a comparison, of AND / OR,
# of IN or of concatenation, function arguments, IF and WHERE conditions) every
# operation is evaluated on its own and records its place whenever an operand
# is missing.  Inside a zone:
#
# - A missing value made by + - * / or a unary minus (a missing operand, a
#   division by 0) is "generated"; + - * / with a missing operand record their
#   place only while no generated missing value exists in the zone (a + b + c
#   with a missing: one place); ** records its place whenever it runs with a
#   missing operand; MIN / MAX record nothing.
# - The evaluation stops ("jumps to the end of the zone": the value is
#   missing, nothing after it runs or records) at these checks, when a
#   generated missing value exists: after the left operand of an operator
#   that is not the top of the zone, or of the top operator whose right
#   operand is an operation of + - * / MIN MAX or unary minus, or a function
#   call (except LAG / DIF; for ** not a function call); after the right
#   operand of an operator, when that operand made the generated value and
#   the operator is not the top or its left operand is such an operation; and
#   after the operand of a unary minus that made one.
# - A value with a LAG or DIF call evaluated after an operation of the zone is
#   evaluated as everywhere else (no zone).
#
# A zone in which the stop can be seen (some operator has two operands that
# are not variables or constants, ** / MIN / MAX is below the top, or a unary
# minus below the top has an operand that is evaluated) runs
# through sas_rt_zone(); other zones keep the plain operators, whose record
# rule (.gen_a / .gen_b, gen_missing_node()) gives the same places there.
# Measured shapes: docs/measured/mv_operand_skip.md (private repository).

# Node kinds -----------------------------------------------------------------

mvz_bin_ops <- c("+", "-", "*", "/", "**", "min", "max")

# An operator of a zone.
mvz_node <- function(x) {
  is.list(x) &&
    (is.null(x$ct$k) || identical(x$ct$k, "no")) &&
    ((identical(x$node, "binary") && x$op %in% mvz_bin_ops && !isTRUE(x$sc_cond)) ||
      (identical(x$node, "unary") && x$op %in% c("-", "+")))
}

# A variable, constant or array element (an operand that is read, not
# evaluated; a hoisted method call reads its return code).
mvz_leaf <- function(x) {
  is.list(x) &&
    (x$node %in%
      c("var", "num", "str", "missing", "array_ref", "method", "obj_attr") ||
      # a constant operation (ct_annotate(): folded at compile time)
      (!is.null(x$ct$k) && !identical(x$ct$k, "no")))
}

# An operation that makes a generated missing value or passes one on.
mvz_fcap <- function(x) {
  (identical(x$node, "binary") && x$op %in% c("+", "-", "*", "/", "min", "max")) ||
    (identical(x$node, "unary") && identical(x$op, "-"))
}

mvz_lag_call <- function(x) {
  identical(x$node, "call") && grepl("^(lag|dif)[0-9]*$", x$name %||% "")
}

# Whether an operand `t` of operator `n` (the top of its zone) makes the
# check after the other operand stop the evaluation.
mvz_qualifies <- function(n, t) {
  if (mvz_fcap(t)) {
    return(TRUE)
  }
  !mvz_leaf(t) && !mvz_node(t) && !mvz_lag_call(t) && !identical(n$op, "**")
}

# The statements -------------------------------------------------------------

# The values of the assignments and sum statements of `stmts` (also in their
# blocks) with their zones marked (mvz_mark()).
mv_zone_stmts <- function(stmts) {
  lapply(stmts, mv_zone_stmt)
}

mv_zone_stmt <- function(s) {
  if (!is.list(s) || is.null(s$stmt)) {
    return(s)
  }
  if (s$stmt %in% c("assign", "sum") && !is.null(s$value)) {
    s$value <- mvz_mark(s$value)
  }
  switch(
    s$stmt,
    "if" = {
      if (!is.null(s$then)) {
        s$then <- mv_zone_stmt(s$then)
      }
      if (!is.null(s[["else"]])) s[["else"]] <- mv_zone_stmt(s[["else"]])
    },
    do = {
      s$body <- lapply(s$body, mv_zone_stmt)
    },
    select = {
      s$whens <- lapply(s$whens, function(w) {
        w$body <- mv_zone_stmt(w$body)
        w
      })
      if (!is.null(s$otherwise)) s$otherwise <- mv_zone_stmt(s$otherwise)
    }
  )
  s
}

# The scan of a zone: list(machine, lag_first) on an explicit stack.
# `machine`: the stop can be seen (two operands of an operator that are not
# leaves, or ** / MIN / MAX below the top); `lag_b`: an operation comes before
# the first LAG / DIF call in the order of evaluation (no zone).
mvz_scan <- function(e) {
  machine <- FALSE
  # post-order over the whole value (for LAG / DIF), noting the zone
  # operators; frames: list(node, in_zone, top, state)
  stack <- list(list(e, TRUE, TRUE, FALSE))
  top <- 1L
  seen_op <- FALSE
  lag_b <- NA
  while (top > 0L) {
    fr <- stack[[top]]
    x <- fr[[1L]]
    if (!fr[[4L]]) {
      stack[[top]][[4L]] <- TRUE
      kids <- expr_children(x)
      zone <- fr[[2L]] && mvz_node(x)
      if (zone && identical(x$node, "binary")) {
        if (!mvz_leaf(x$lhs) && !mvz_leaf(x$rhs)) {
          machine <- TRUE
        }
        if (!fr[[3L]] && x$op %in% c("**", "min", "max")) machine <- TRUE
      }
      # a unary minus below the top whose operand is evaluated: its stop
      # skips the operators above it ((- (a + b)) ** c)
      if (zone && identical(x$node, "unary") && !fr[[3L]] && !mvz_leaf(x$arg)) {
        machine <- TRUE
      }
      k <- length(kids)
      if (k) {
        if (top + k > length(stack)) {
          length(stack) <- 2L * (top + k)
        }
        for (j in seq_len(k)) {
          # children are evaluated left to right: pushed last to first
          stack[[top + j]] <- list(kids[[k - j + 1L]], zone, FALSE, FALSE)
        }
        top <- top + k
      }
      next
    }
    # post-order visit
    stack[top] <- list(NULL)
    top <- top - 1L
    if (is.na(lag_b)) {
      if (mvz_lag_call(x)) {
        lag_b <- seen_op
      } else if (mvz_node(x)) {
        seen_op <- TRUE
      }
    }
  }
  list(machine = machine, lag_b = isTRUE(lag_b))
}

# The value `e` with its zone marked: field `mvz` ("s": plain operators, "m":
# sas_rt_zone()) on each operator of the zone, `mvz_top` on its top.
mvz_mark <- function(e) {
  if (!mvz_node(e)) {
    return(e)
  }
  # the constant operations first (a folded one is a constant operand)
  e <- ct_annotate(e)
  if (!mvz_node(e)) {
    return(e)
  }
  sc <- mvz_scan(e)
  if (sc$lag_b) {
    return(e)
  }
  mode <- if (sc$machine) "m" else "s"
  e$mvz_top <- TRUE
  e$mvz <- mode
  # `mvz_left`: the operator is reached from the top through left operands
  # only (its left operand is the first thing the zone evaluates)
  e$mvz_left <- TRUE
  ast_fold(e, function(x) {
    if (!identical(x$mvz, mode)) {
      return(x)
    }
    mark <- function(k, left) {
      if (mvz_node(k)) {
        k$mvz <- mode
        k$mvz_left <- left && isTRUE(x$mvz_left)
      }
      k
    }
    if (identical(x$node, "unary")) {
      return(ast_open(list(mark(x$arg, TRUE)), function(v) ast_set(x, "arg", v[[1L]])))
    }
    ast_open(list(mark(x$lhs, TRUE), mark(x$rhs, FALSE)), function(v) {
      x <- ast_set(x, "lhs", v[[1L]])
      ast_set(x, "rhs", v[[2L]])
    })
  })
}

# Code generation of a zone run by sas_rt_zone() ------------------------------

# The checks of binary operator `e` of a "m" zone: list(jl, jr).
mvz_checks <- function(e) {
  top <- isTRUE(e$mvz_top)
  list(
    jl = !top || mvz_qualifies(e, e$rhs),
    jr = mvz_node(e$rhs) && (!top || mvz_qualifies(e, e$lhs))
  )
}

# The code of an operand `x` (generated `v`) of a "m" zone operator: an operand
# that is evaluated (not a leaf, not an operator of the zone) runs in
# vectorised code only on the rows the zone has not stopped
# (sas_rt_zatom()); one whose code cannot be subset is kept as it is when it
# is the first thing the zone evaluates (`first`), and fails loud otherwise.
mvz_operand <- function(x, v, cx, first) {
  if (mvz_node(x) || mvz_leaf(x) || cx$mode == "row" || sc_effect_free(v)) {
    return(v)
  }
  cx$n_sc <- (cx$n_sc %||% 0L) + 1L
  i_sym <- rlang::sym(paste0(".zi", cx$n_sc))
  if (sc_positional(v) || mask_blocked(v)) {
    if (first) {
      return(v)
    }
    abort_unsupported(
      "an operand with LAG, DIF, a hash object or row positions inside nested arithmetic",
      x$line
    )
  }
  cols <- unique(c(cx$an$order, names(cx$an$info)))
  walk <- function(y) {
    if (is.symbol(y)) {
      if (as.character(y) %in% cols) {
        return(rlang::call2("[", y, i_sym))
      }
      return(y)
    }
    if (!is.call(y)) {
      return(y)
    }
    head <- y[[1]]
    if (identical(head, as.name("function"))) {
      y[[3]] <- walk(y[[3]])
      return(y)
    }
    if (identical(head, as.name("$")) && identical(y[[2]], as.name(".df"))) {
      return(rlang::call2("[", y, i_sym))
    }
    if (length(y) > 1L) {
      for (k in 2:length(y)) {
        if (!is.null(y[[k]]) && !rlang::is_missing(y[[k]])) y[[k]] <- walk(y[[k]])
      }
    }
    y
  }
  formals <- stats::setNames(as.pairlist(alist(,)[1]), as.character(i_sym))
  fn <- rlang::call2("(", as.call(list(as.name("function"), formals, walk(v), NULL)))
  rlang::call2("sas_rt_zatom", quote(.z), fn)
}

# The top of a "m" zone: the operator code `inner` run by sas_rt_zone().
mvz_wrap <- function(inner) {
  fn <- rlang::call2(
    "(",
    as.call(list(as.name("function"), as.pairlist(alist(.z = )), inner, NULL))
  )
  rlang::call2("sas_rt_zone", fn)
}

# Runtime --------------------------------------------------------------------

#' Arithmetic evaluated as one unit (translated code)
#'
#' `sas_rt_zone(f)` runs `f(.z)`, the code of the arithmetic of an assignment
#' whose evaluation may stop at a missing value made by an operation: `.z`
#' holds the rows still running (`live`) and the rows with such a missing
#' value (`f`).  `sas_rt_zop()` is a binary operator of it (`a`, `b` are
#' evaluated in turn, with the checks `.jl`, `.jr` after them),
#' `sas_rt_zneg()` its unary minus, `sas_rt_zatom()` an operand evaluated only
#' on the rows still running.  Rows where it stopped are missing.
#' @param f,fn A function of `.z` (of the rows `i` for `sas_rt_zatom()`).
#' @param .z The state of the unit.
#' @param a,b,x The operands.
#' @param op The operator: `"+"`, `"-"`, `"*"`, `"/"`, `"**"`, `"min"`, `"max"`.
#' @param .at `c(line, column)` of the place.
#' @param .jl,.jr Check after the left / right operand.
#' @param .exact `FALSE` when vectorised code may over-count.
#' @return A numeric vector.
#' @keywords internal
#' @export
sas_rt_zone <- function(f) {
  z <- new.env(parent = emptyenv(), size = 4L)
  z$live <- TRUE
  z$f <- FALSE
  r <- f(z)
  live <- z$live
  if (!all(live)) {
    n <- max(length(r), length(live))
    r <- rep_len(r, n)
    r[!rep_len(live, n)] <- NA_real_
  }
  r
}

# Stops the rows `m` of zone `z`.
z_stop <- function(z, m) {
  z$live <- z$live & !m
  invisible()
}

#' @rdname sas_rt_zone
#' @export
sas_rt_zop <- function(.z, a, b, op, .at = NULL, .jl = FALSE, .jr = FALSE, .exact = TRUE) {
  force(a)
  if (.jl && any(.z$f & .z$live)) {
    z_stop(.z, .z$f)
  }
  if (!any(.z$live)) {
    return(NA_real_)
  }
  f0 <- .z$f
  force(b)
  if (.jr) {
    nf <- .z$f & !f0
    if (any(nf & .z$live)) z_stop(.z, nf)
  }
  live <- .z$live
  if (!any(live)) {
    return(NA_real_)
  }
  if (op %in% c("min", "max")) {
    return(if (op == "max") sas_max_op(a, b) else sas_min_op(a, b))
  }
  n <- recycled_n(a, b)
  if (!all(live)) {
    n <- max(n, length(live))
    # the rows that stopped: no NOTE, no place, no data error
    a <- rep_len(a, n)
    b <- rep_len(b, n)
    dead <- !rep_len(live, n)
    a[dead] <- NA_real_
    b[dead] <- NA_real_
  } else {
    dead <- FALSE
  }
  miss <- rep_len(is.na(a), n) | rep_len(is.na(b), n)
  miss_live <- miss & !dead
  if (op == "**") {
    if (any(miss_live)) {
      .fn_sink$mv_count(.at, ifelse(miss_live, NA_real_, 0), .exact = .exact)
    }
    # (the kernel without its count: operands with a missing value are
    # missing in the result)
    return(op_pow(a, b, .at = .at, .exact = .exact, .count = FALSE))
  }
  if (any(miss_live)) {
    cnt <- miss_live & !rep_len(.z$f, n)
    if (any(cnt)) {
      .fn_sink$mv_count(.at, ifelse(cnt, NA_real_, 0), .exact = .exact)
    }
    .z$f <- .z$f | miss_live
  }
  if (op == "/") {
    dz <- !dead & rep_len(!is.na(a), n) & rep_len(!is.na(b) & b == 0, n)
    if (any(dz)) {
      .z$f <- .z$f | dz
    }
    return(op_div(a, b, .at = .at, .exact = .exact, .gen_a = TRUE, .gen_b = TRUE))
  }
  op_arith(a, b, op, .at = .at, .exact = .exact, .gen_a = TRUE, .gen_b = TRUE)
}

#' @rdname sas_rt_zone
#' @export
sas_rt_zneg <- function(.z, x, .at = NULL, .exact = TRUE) {
  f0 <- .z$f
  force(x)
  live <- .z$live
  if (!any(live)) {
    return(NA_real_)
  }
  m <- is.na(x) & live
  if (any(m)) {
    jump <- m & .z$f & !f0
    if (any(jump)) {
      z_stop(.z, jump)
    }
    rec <- m & !jump
    if (any(rec)) {
      if (is.null(.at)) {
        abort_unsupported(
          "missing-value NOTE of a unary minus whose operand has no source position"
        )
      }
      .fn_sink$mv_count(.at, ifelse(rec, NA_real_, 0), .exact = .exact)
      .z$f <- .z$f | rec
    }
  }
  op_neg(x, .at, .exact, .gen_a = TRUE)
}

#' @rdname sas_rt_zone
#' @export
sas_rt_zatom <- function(.z, fn) {
  live <- .z$live
  if (length(live) == 1L) {
    return(if (live) fn(TRUE) else NA_real_)
  }
  i <- which(live)
  if (length(i) == length(live)) {
    return(fn(TRUE))
  }
  v <- fn(i)
  out <- vctrs::vec_init(v, length(live))
  vctrs::vec_assign(out, i, v)
}
