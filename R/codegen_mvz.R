# The code of the arithmetic of an assignment whose evaluation can stop
# (zones, R/mv_zone.R): operators of a zone marked "m" become sas_rt_zop() /
# sas_rt_zneg() calls inside sas_rt_zone() (R/mv_zone_rt.R).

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

# The deepest nesting of zone operators below `e` (explicit stack).
mvz_depth_max <- 1000L
mvz_depth <- function(e) {
  stack <- list(list(e, 1L))
  best <- 0L
  while (length(stack)) {
    fr <- stack[[length(stack)]]
    stack[length(stack)] <- NULL
    x <- fr[[1L]]
    if (!mvz_node(x)) {
      next
    }
    best <- max(best, fr[[2L]])
    kids <- if (identical(x$node, "unary")) list(x$arg) else list(x$lhs, x$rhs)
    for (k in kids) {
      stack[[length(stack) + 1L]] <- list(k, fr[[2L]] + 1L)
    }
  }
  best
}
