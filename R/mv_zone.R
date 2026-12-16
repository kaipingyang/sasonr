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
    !mvz_const(x) &&
    ((identical(x$node, "binary") && x$op %in% mvz_bin_ops && !isTRUE(x$sc_cond)) ||
      (identical(x$node, "unary") && x$op %in% c("-", "+")))
}

# A variable, constant or array element (an operand that is read, not
# evaluated; a hoisted method call reads its return code).
mvz_leaf <- function(x) {
  is.list(x) &&
    (x$node %in%
      c("var", "num", "str", "missing", "array_ref", "method", "obj_attr") ||
      mvz_const(x))
}

# A constant operation: an arithmetic operation whose operands are numbers,
# missing value literals, signed numbers or constant operations (folded at
# compile time by the code generator, ct_annotate()).  Explicit stack.
mvz_const <- function(x) {
  ar <- c("+", "-", "*", "/", "**")
  if (!is.list(x) || !identical(x$node, "binary") || !x$op %in% ar || isTRUE(x$sc_cond)) {
    return(FALSE)
  }
  # inside mvz_mark(): the answer computed once for every operation of the
  # value (a walk per node made deep values quadratic)
  m <- .mvz_memo$m
  if (!is.null(m)) {
    hit <- m[[rlang::obj_address(x)]]
    if (!is.null(hit)) {
      return(hit)
    }
  }
  stack <- list(x$lhs, x$rhs)
  while (length(stack)) {
    y <- stack[[length(stack)]]
    stack[length(stack)] <- NULL
    if (y$node %in% c("num", "missing")) {
      next
    }
    if (identical(y$node, "unary") && y$op %in% c("-", "+") && identical(y$arg$node, "num")) {
      next
    }
    if (identical(y$node, "binary") && y$op %in% ar && !isTRUE(y$sc_cond)) {
      stack[length(stack) + 1:2] <- list(y$lhs, y$rhs)
      next
    }
    return(FALSE)
  }
  TRUE
}

# The constness of every arithmetic operation of value `e` (mvz_const()),
# keyed by node address: one pass, children before their parents (the
# reversed pre-order).  Valid while `e` is alive and unchanged: mvz_mark()
# holds it for the time of its own call only.
.mvz_memo <- new.env(parent = emptyenv())

mvz_const_memo <- function(e) {
  ar <- c("+", "-", "*", "/", "**")
  nodes <- vector("list", 64L)
  n <- 0L
  walk_expr(e, function(x) {
    if (identical(x$node, "binary") && x$op %in% ar && !isTRUE(x$sc_cond)) {
      n <<- n + 1L
      if (n > length(nodes)) {
        length(nodes) <<- 2L * n
      }
      nodes[[n]] <<- x
    }
  })
  m <- new.env(parent = emptyenv())
  operand <- function(y) {
    y$node %in%
      c("num", "missing") ||
      (identical(y$node, "unary") && y$op %in% c("-", "+") && identical(y$arg$node, "num")) ||
      (identical(y$node, "binary") && isTRUE(m[[rlang::obj_address(y)]]))
  }
  for (k in rev(seq_len(n))) {
    x <- nodes[[k]]
    assign(rlang::obj_address(x), operand(x$lhs) && operand(x$rhs), envir = m)
  }
  m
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
  if (!is.list(e) || !e$node %in% c("binary", "unary")) {
    return(e)
  }
  old <- .mvz_memo$m
  .mvz_memo$m <- mvz_const_memo(e)
  on.exit(.mvz_memo$m <- old, add = TRUE)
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
