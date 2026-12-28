# Temporary arrays as values.
#
# `array bign {4} _temporary_ (10 20 30 40); pct = count / bign{trtn};`: a
# _TEMPORARY_ array that the step never assigns has fixed values (its initial
# values, missing where none is given) for the whole step.  A read with a
# constant in-range subscript is the literal value; a read with a variable
# subscript and constant bounds calls the public sas_array() with the initial
# values, so the step can run vectorised.  The values are the initial values
# in the row-major element order and the lower bounds go with them.
#
# An array the step may assign (an assignment or sum target) or handles as a
# variable in a CALL, INPUT, PUT or variable list keeps the row-wise
# `.ta_<name>` path.  A constant subscript outside the bounds, or a malformed
# reference, also stays a reference so the row loop raises the runtime error.

# Whether the array references are read-only in `stmts`: temporary arrays
# declared at the top of the step that no statement assigns or uses as a
# variable in a CALL, INPUT, PUT or variable list.
array_temp_readonly <- function(stmts, arrays) {
  tmp <- names(arrays)[vapply(arrays, function(a) isTRUE(a$temporary), NA)]
  if (!length(tmp)) {
    return(character())
  }
  top <- vapply(
    Filter(function(s) identical(s$stmt, "array") && isTRUE(s$temporary), stmts),
    `[[`,
    "",
    "name"
  )
  tmp <- intersect(tmp, top)
  if (!length(tmp)) {
    return(character())
  }
  bad <- new.env(parent = emptyenv())
  bad$value <- character()
  array_walk_lists(stmts, function(x) {
    if (identical(x[["node"]], "of")) {
      env_append_vec(bad, "value", tmp)
    }
    if (identical(x[["node"]], "call") && x$name %in% var_info_fns) {
      env_append_vec(bad, "value", array_ref_names(x$args))
    }
    st <- x[["stmt"]]
    if (is.character(st) && length(st) == 1L) {
      if (st %in% c("assign", "sum")) {
        t <- x[["target"]]
        if (is.list(t) && identical(t$node, "array_ref")) {
          env_append_vec(bad, "value", t$name)
        }
      }
      if (st %in% c("call", "input", "substr_assign")) {
        env_append_vec(
          bad,
          "value",
          array_ref_names(x[setdiff(names(x), c("body", "then", "else"))])
        )
      }
      if (st == "do") {
        if (identical(x$kind, "over")) {
          env_append_vec(bad, "value", tmp)
        } else {
          env_append_vec(
            bad,
            "value",
            array_ref_names(x[setdiff(names(x), c("body", "then", "else"))])
          )
        }
      }
      if (st == "put") {
        env_append_vec(bad, "value", array_ref_names(x$items))
      }
    }
  })
  setdiff(tmp, unique(bad$value))
}

# Calls f on every list in `x` (pre-order, explicit stack).
array_walk_lists <- function(x, f) {
  stack <- list(x)
  top <- 1L
  while (top > 0L) {
    y <- stack[[top]]
    stack[top] <- list(NULL)
    top <- top - 1L
    if (!is.list(y)) {
      next
    }
    f(y)
    k <- length(y)
    if (k) {
      if (top + k > length(stack)) {
        length(stack) <- 2L * (top + k)
      }
      stack[top + seq_len(k)] <- y
      top <- top + k
    }
  }
  invisible()
}

# The names of the arrays referenced anywhere in `x`.
array_ref_names <- function(x) {
  out <- new.env(parent = emptyenv())
  out$value <- character()
  array_walk_lists(x, function(y) {
    if (identical(y[["node"]], "array_ref")) {
      env_append_vec(out, "value", y$name)
    }
  })
  unique(out$value)
}
