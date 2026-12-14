# Walking expression trees without recursion.
#
# Long and deeply nested SAS expressions (thousands of terms or parentheses)
# make trees thousands of levels deep; a recursive walker exhausts R's
# evaluation stacks there.  ast_fold() runs a walker on an explicit stack: the
# walker's `step` handles one node and either finishes it (any value) or opens
# it with ast_open(): its children, visited in order (each child completely
# before the next, as recursion would), and `done`, which receives the list of
# the children's results and gives the node's result.  Side effects in `step`
# happen before the children, those in `done` after them, so a recursive
# walker keeps its order when split at its recursive calls.

ast_open <- function(kids, done) {
  structure(list(kids = kids, done = done), class = "sasonr_ast_open")
}

ast_fold <- function(e, step) {
  r <- step(e)
  if (!inherits(r, "sasonr_ast_open")) {
    return(r)
  }
  # frames: environments (their child results are stored by reference)
  stack <- vector("list", 16L)
  n <- 1L
  stack[[1L]] <- ast_frame(r)
  repeat {
    fr <- stack[[n]]
    if (fr$i < fr$n) {
      i <- fr$i + 1L
      fr$i <- i
      r <- step(fr$kids[[i]])
      if (inherits(r, "sasonr_ast_open")) {
        n <- n + 1L
        if (n > length(stack)) {
          length(stack) <- 2L * n
        }
        stack[[n]] <- ast_frame(r)
      } else if (!is.null(r)) {
        ast_frame_put(fr, i, r)
      }
      next
    }
    v <- fr$done(fr$vals)
    stack[n] <- list(NULL)
    n <- n - 1L
    if (n == 0L) {
      return(v)
    }
    p <- stack[[n]]
    if (!is.null(v)) ast_frame_put(p, p$i, v)
  }
}

# The result of child `i` of frame `fr` (the list is taken out of the frame so
# that it is changed in place, not copied).
ast_frame_put <- function(fr, i, v) {
  vals <- fr$vals
  fr$vals <- NULL
  vals[i] <- list(v)
  fr$vals <- vals
  invisible()
}

ast_frame <- function(r) {
  fr <- new.env(parent = emptyenv(), size = 8L)
  fr$kids <- r$kids
  fr$done <- r$done
  fr$n <- length(r$kids)
  fr$i <- 0L
  fr$vals <- vector("list", fr$n)
  fr
}

# `e[[name]] <- v` without walking v: assigning a referenced value into a list
# element makes R search the value for `e` (R_FixupRHS), a walk of the whole
# subtree; a value wrapped in a new list is not searched.  NULL drops the
# element, as `e$name <- NULL` does.
ast_set <- function(e, name, v) {
  if (is.null(v)) {
    e[[name]] <- NULL
  } else {
    e[name] <- list(v)
  }
  e
}

# The `field` element (`y[[field]]`) of `x` and of every list nested in it,
# NULL where a list has none; in no particular order.  The tree is taken one
# level at a time, each level with a few vectorised calls, instead of one R
# call per node as list_walk() makes (a step of a few hundred statements has
# tens of thousands of nodes).
list_field_values <- function(x, field) {
  if (!is.list(x)) {
    return(list())
  }
  out <- list()
  nodes <- list(x)
  while (length(nodes)) {
    out[[length(out) + 1L]] <- lapply(nodes, function(y) y[[field]])
    kids <- unlist(lapply(nodes, unclass), recursive = FALSE, use.names = FALSE)
    nodes <- kids[vapply(kids, is.list, NA)]
  }
  unlist(out, recursive = FALSE, use.names = FALSE)
}

# Calls f(y) for `x` and every list nested in it, in pre-order (a list before
# the lists inside it, those in their order), on an explicit stack.
list_walk <- function(x, f) {
  if (!is.list(x)) {
    return(invisible())
  }
  stack <- list(x)
  top <- 1L
  while (top > 0L) {
    y <- stack[[top]]
    stack[top] <- list(NULL)
    top <- top - 1L
    f(y)
    k <- which(vapply(unclass(y), is.list, logical(1)))
    if (length(k)) {
      if (top + length(k) > length(stack)) {
        length(stack) <- 2L * (top + length(k))
      }
      stack[top + seq_along(k)] <- unname(.subset(y, rev(k)))
      top <- top + length(k)
    }
  }
  invisible()
}
