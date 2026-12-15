# The run time of the arithmetic of an assignment whose evaluation can stop
# (zones, R/mv_zone.R, R/codegen_mvz.R).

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
