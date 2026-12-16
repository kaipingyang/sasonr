# Unrolling of small iterative DO loops with constant bounds (spec 01 P1-12,
# `small_constant_loop`).
#
# `do i = 1 to 3; <body>; end;` becomes `i = 1; <body>; i = 2; <body>; i = 3;
# <body>; i = 4;` (a value list `do v = 0, 1;` likewise, without the final
# step: the index keeps the last value). The bounds are evaluated as the row
# loop does (the index starts at the start value and adds BY in double
# precision until the TO test fails), so the index takes the same values. A
# reference `a{i}` to a (non-temporary, one-dimensional) array whose
# subscript becomes a constant in a copy is the array element variable;
# a subscript out of range keeps the loop (the row loop raises the error).
# sas_analyze() keeps the unrolled statements only when they make the step
# vectorised (L1/L2).

# the largest number of iterations of one loop, and of statements in all
# copies of a step: `unroll_max_stmts`, or `unroll_max_growth` times the
# statements of the step when that is more (a fixed limit alone turned a step
# of many small loops row-wise at a size, a cliff in the step's time; the
# limit relative to the step keeps the copies proportional to the program)
unroll_max_trips <- 100L
unroll_max_stmts <- 2000L
unroll_max_growth <- 8L

# The statements of the step with every unrollable DO loop unrolled, or NULL
# when there is none.
unroll_loops <- function(an) {
  env <- new.env(parent = emptyenv())
  env$changed <- FALSE
  env$size <- 0L
  out <- unroll_splice(lapply(an$stmts, unroll_stmt, an = an, env = env))
  limit <- max(unroll_max_stmts, unroll_max_growth * stmt_count(an$stmts))
  if (!env$changed || env$size > limit) {
    return(NULL)
  }
  out
}

# The unrolled statements `us` (a statement or a "spliced" list each) as one
# list of statements, combined once (appending part by part copied the list
# built so far: time n^2 in the statements).
unroll_splice <- function(us) {
  parts <- lapply(us, function(u) if (isTRUE(attr(u, "spliced"))) unclass_spliced(u) else list(u))
  do.call(c, unname(parts)) %||% list()
}

# The number of statements of `stmts`, nested ones included (level by level:
# no recursion over the nesting depth).
stmt_count <- function(stmts) {
  n <- 0L
  level <- stmts
  while (length(level)) {
    n <- n + length(level)
    level <- unlist(lapply(level, stmt_children), recursive = FALSE, use.names = FALSE)
  }
  n
}

unclass_spliced <- function(u) {
  attr(u, "spliced") <- NULL
  u
}

# One statement with its loops unrolled. A loop at any level becomes a list of
# statements marked "spliced" (the caller puts them in place of the loop; in
# the branch of an IF or a SELECT, which holds one statement, they become a DO
# block).
unroll_stmt <- function(s, an, env) {
  block_of <- function(x) {
    if (isTRUE(attr(x, "spliced"))) {
      return(list(stmt = "do", kind = "block", body = unclass_spliced(x), line = s$line))
    }
    x
  }
  body_of <- function(ss) {
    unroll_splice(lapply(ss, unroll_stmt, an = an, env = env))
  }
  switch(
    s$stmt,
    "if" = {
      s$then <- block_of(unroll_stmt(s$then, an, env))
      if (!is.null(s[["else"]])) {
        s[["else"]] <- block_of(unroll_stmt(s[["else"]], an, env))
      }
      s
    },
    select = {
      for (k in seq_along(s$whens)) {
        s$whens[[k]]$body <- block_of(unroll_stmt(s$whens[[k]]$body, an, env))
      }
      if (!is.null(s$otherwise)) {
        s$otherwise <- block_of(unroll_stmt(s$otherwise, an, env))
      }
      s
    },
    do = {
      if (identical(s$kind, "block")) {
        s$body <- body_of(s$body)
        return(s)
      }
      vals <- unroll_values(s, an)
      if (is.null(vals) || !unroll_body_ok(s)) {
        s$body <- body_of(s$body)
        return(s)
      }
      env$changed <- TRUE
      idx_node <- function(v) {
        if (is.list(v)) {
          return(v)
        }
        structure(
          list(node = "num", value = v, text = format(v, digits = 17), kind = "num", line = s$line),
          class = c("sas_num", "sas_node")
        )
      }
      assign_idx <- function(v) {
        structure(
          list(
            stmt = "assign",
            target = structure(
              list(node = "var", name = s$var, text = s$var_text %||% s$var, line = s$line),
              class = c("sas_var", "sas_node")
            ),
            value = idx_node(v),
            line = s$line
          ),
          class = c("sas_stmt_assign", "sas_stmt")
        )
      }
      # the copies collected and combined once
      parts <- lapply(vals$values, function(v) {
        node <- idx_node(v)
        sub <- if (identical(node$node, "num") || !is.null(const_num_value(node))) {
          const_num_value(node) %||% node$value
        }
        copy <- lapply(s$body, unroll_subst, var = s$var, value = sub, an = an)
        c(list(assign_idx(v)), body_of(copy))
      })
      if (!is.null(vals$final)) {
        parts <- c(parts, list(list(assign_idx(vals$final))))
      }
      out <- do.call(c, parts)
      env$size <- env$size + length(out)
      structure(out, spliced = TRUE)
    },
    s
  )
}

# The values of the index of DO loop `s`: list(values, final) (`values` the
# index value of each iteration, a number or, for a value list, the constant
# node; `final` the value after the loop, NULL for a value list), or NULL
# when the loop is not unrollable.
unroll_values <- function(s, an) {
  if (identical(s$kind, "list")) {
    ok <- all(vapply(
      s$values,
      function(e) e$node %in% c("num", "str") || !is.null(const_num_value(e)),
      NA
    ))
    if (!ok || length(s$values) > unroll_max_trips) {
      return(NULL)
    }
    return(list(values = s$values, final = NULL))
  }
  if (!identical(s$kind, "iter") || !is.null(s$while_until)) {
    return(NULL)
  }
  num <- function(e) {
    if (is.null(e)) {
      return(1)
    }
    if (identical(e$node, "call") && identical(e$name, "dim") && length(e$args) == 1L) {
      a <- e$args[[1]]
      arr <- if (identical(a$node, "var")) an$arrays[[a$name]]
      if (!is.null(arr) && is.null(arr$dims)) {
        return(as.numeric(arr$dim))
      }
      return(NULL)
    }
    const_num_value(e)
  }
  from <- num(s$from)
  to <- num(s$to)
  by <- num(s$by)
  if (is.null(from) || is.null(to) || is.null(by) || by == 0) {
    return(NULL)
  }
  vals <- numeric()
  i <- from
  while ((if (by > 0) i <= to else i >= to) || do_within_fuzz(i, to, by)) {
    if (length(vals) >= unroll_max_trips) {
      return(NULL)
    }
    vals <- c(vals, i)
    i <- i + by
  }
  # a loop that runs no iteration keeps its statements out of the step (an
  # OUTPUT statement there still turns the implicit output off): not unrolled
  if (!length(vals)) {
    return(NULL)
  }
  list(values = as.list(vals), final = i)
}

# The body of a loop that can be copied: no reading statement, no LEAVE,
# CONTINUE, STOP, RETURN, no LAG/DIF (one queue per call), no assignment to
# the index, no WHILE/UNTIL loop inside and no declarative statement (WHERE,
# LENGTH, ARRAY ... act once, wherever they stand).
unroll_body_ok <- function(s) {
  bad <- function(x) {
    if (
      x$stmt %in%
        c("set", "merge", "update", "input", "leave", "continue", "stop", "return", "call") ||
        (is_decl(x) && !identical(x$stmt, "null")) ||
        (identical(x$stmt, "do") && x$kind %in% c("while", "until", "over"))
    ) {
      return(TRUE)
    }
    if (s$var %in% stmt_assigns(x)) {
      return(TRUE)
    }
    if (any(vapply(Filter(Negate(is.null), stmt_exprs(x)), has_lag_call, NA))) {
      return(TRUE)
    }
    any(vapply(stmt_children(x), bad, NA))
  }
  !any(vapply(s$body, bad, NA))
}

# A copy of a statement of the loop body for index value `value` (NULL: not
# a number): array subscripts that read the index use the value, and a
# reference to an element of a one-dimensional array whose subscript is then
# a constant in range is the element variable.
unroll_subst <- function(x, var, value, an) {
  if (!is.list(x)) {
    return(x)
  }
  # no array reference inside `x` (one pass in C++): the copy is `x` itself
  if (!tree_has_string_cpp(x, "array_ref")) {
    return(x)
  }
  if (identical(x$node, "array_ref")) {
    x$index <- lapply(x$index, function(e) unroll_index(e, var, value))
    arr <- an$arrays[[x$name]]
    if (!is.null(arr) && !isTRUE(arr$temporary) && is.null(arr$dims) && length(x$index) == 1L) {
      k <- const_num_value(x$index[[1]])
      if (!is.null(k) && k == trunc(k) && k >= arr$lo && k < arr$lo + length(arr$elems)) {
        return(structure(
          list(
            node = "var",
            name = arr$elems[k - arr$lo + 1],
            text = arr$elems[k - arr$lo + 1],
            line = x$line,
            col = x$col
          ),
          class = c("sas_var", "sas_node")
        ))
      }
    }
    return(x)
  }
  at <- attributes(x)
  out <- lapply(x, unroll_subst, var = var, value = value, an = an)
  attributes(out) <- at
  out
}

# Subscript expression `e` with the index variable replaced by `value`.
unroll_index <- function(e, var, value) {
  if (!is.list(e)) {
    return(e)
  }
  if (identical(e$node, "var") && identical(e$name, var) && !is.null(value)) {
    return(structure(
      list(node = "num", value = value, text = format(value, digits = 17), kind = "num"),
      class = c("sas_num", "sas_node")
    ))
  }
  at <- attributes(e)
  out <- lapply(e, unroll_index, var = var, value = value)
  attributes(out) <- at
  out
}
