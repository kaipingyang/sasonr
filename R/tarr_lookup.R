# Temporary arrays of constants as look-ups.
#
# `array bign {4} _temporary_ (10 20 30 40); pct = count / bign{trtn};`: a
# one-dimensional numeric _TEMPORARY_ array with one constant initial value
# per element that the step never assigns is a table of constants. Each
# reference `bign{e}` becomes the call `.tarr(e)` (sas_rt_tarr(): the value
# at the position of e) and the ARRAY statement goes; the step no longer
# needs the row loop for the array. A subscript is truncated toward zero; one
# outside the bounds (also a missing one) re-runs the step row by row, where the row
# loop raises the out-of-range error with its place, _ERROR_ and the stop of
# the step. sas_analyze() keeps the form only when it makes the step L1/L2.

# The statements of the step with every such array a look-up, or NULL.
tarr_lookup_form <- function(an) {
  qual <- Filter(tarr_is_table, an$arrays)
  if (!length(qual)) {
    return(NULL)
  }
  names(qual) <- vapply(qual, `[[`, "", "name")
  # an array assigned, passed to a CALL routine, read by INPUT or named in a
  # variable list stays an array
  bad <- character()
  tarr_walk(an$stmts, function(x) {
    if (identical(x$node, "of")) {
      bad <<- names(qual)
    }
    if (is.character(x$stmt)) {
      tg <- c(list(x[["target"]]), if (is.list(x[["targets"]])) x[["targets"]])
      for (t in tg) {
        if (is.list(t) && identical(t$node, "array_ref")) {
          bad <<- c(bad, t$name)
        }
      }
      if (x$stmt %in% c("call", "input", "do")) {
        bad <<- c(bad, tarr_refs(x[setdiff(names(x), c("body", "then", "else"))]))
      }
    }
  })
  qual <- qual[setdiff(names(qual), bad)]
  if (!length(qual)) {
    return(NULL)
  }
  top_arr <- vapply(
    an$stmts,
    function(s) identical(s$stmt, "array") && s$name %in% names(qual),
    NA
  )
  # (an ARRAY statement inside a block keeps the array)
  qual <- qual[names(qual) %in% vapply(an$stmts[top_arr], `[[`, "", "name")]
  if (!length(qual)) {
    return(NULL)
  }
  top_arr <- vapply(
    an$stmts,
    function(s) identical(s$stmt, "array") && s$name %in% names(qual),
    NA
  )
  an$stmts <- lapply(an$stmts[!top_arr], tarr_subst, arrs = names(qual))
  an$tarr <- names(qual)
  an
}

# A one-dimensional numeric _TEMPORARY_ array with one number (not missing)
# as the initial value of each element.
tarr_is_table <- function(a) {
  isTRUE(a$temporary) &&
    is.null(a$dims) &&
    !isTRUE(a$implicit) &&
    identical(a$type, "num") &&
    length(a$init) == a$dim &&
    a$dim > 0 &&
    all(vapply(a$init, function(x) is.double(x) && length(x) == 1L && !is.na(x), NA))
}

# The names of the arrays referenced anywhere in `x`.
tarr_refs <- function(x) {
  out <- character()
  tarr_walk(x, function(y) {
    if (identical(y$node, "array_ref")) {
      out <<- c(out, y$name)
    }
  })
  out
}

# Calls f on every list in `x` (pre-order, explicit stack).
tarr_walk <- function(x, f) {
  stack <- list(x)
  while (length(stack)) {
    y <- stack[[length(stack)]]
    stack[[length(stack)]] <- NULL
    if (!is.list(y)) {
      next
    }
    f(y)
    kids <- Filter(is.list, unclass(y))
    if (length(kids)) {
      stack <- c(stack, rev(unname(kids)))
    }
  }
  invisible()
}

# `x` with each reference to one of the arrays `arrs` as the call `.tarr`.
tarr_subst <- function(x, arrs) {
  if (!is.list(x)) {
    return(x)
  }
  if (identical(x$node, "array_ref") && x$name %in% arrs) {
    return(structure(
      list(
        node = "call",
        name = ".tarr",
        args = lapply(x$index, tarr_subst, arrs = arrs),
        line = x$line,
        col = x$col %||% NA_integer_,
        tarr = x$name
      ),
      class = c("sas_call", "sas_node")
    ))
  }
  at <- attributes(x)
  out <- lapply(x, tarr_subst, arrs = arrs)
  attributes(out) <- at
  out
}
