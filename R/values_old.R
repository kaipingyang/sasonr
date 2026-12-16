# Run-time helpers of earlier versions that are now public functions --------------
#
# Scripts that sas_script() wrote before the value layer (values.R) call these
# names; each forwards to the public function with the same values.

#' Run-time helpers of earlier versions (now public functions)
#'
#' Scripts written by earlier sasonr versions call these helpers; each one
#' forwards to the public function that replaced it: [sas_eq()] and the
#' other comparisons, [sas_in()], [sas_between()], [sas_true()],
#' [sas_and()], [sas_or()], [sas_not()], [sas_concat()], [sas_max_op()],
#' [sas_min_op()], [sas_by_first()], [sas_by_last()], [sas_fn_lag()] and
#' [sas_as_char()].
#' @param a,b,x,lo,hi,values,len,n,op,... The arguments of the earlier helper.
#' @return The value of the public function.
#' @keywords internal
#' @export
sas_rt_eq <- function(a, b) sas_eq(a, b)
#' @rdname sas_rt_eq
#' @export
sas_rt_ne <- function(a, b) sas_ne(a, b)
#' @rdname sas_rt_eq
#' @export
sas_rt_lt <- function(a, b) sas_lt(a, b)
#' @rdname sas_rt_eq
#' @export
sas_rt_le <- function(a, b) sas_le(a, b)
#' @rdname sas_rt_eq
#' @export
sas_rt_gt <- function(a, b) sas_gt(a, b)
#' @rdname sas_rt_eq
#' @export
sas_rt_ge <- function(a, b) sas_ge(a, b)
#' @rdname sas_rt_eq
#' @export
sas_rt_cmp_trunc <- function(op, a, b) {
  f <- switch(
    op,
    "=" = sas_eq,
    "^=" = sas_ne,
    "<" = sas_lt,
    "<=" = sas_le,
    ">" = sas_gt,
    ">=" = sas_ge
  )
  f(a, b, colon = TRUE)
}
#' @rdname sas_rt_eq
#' @export
sas_rt_in <- function(x, values) sas_in(x, values)
#' @rdname sas_rt_eq
#' @export
sas_rt_between <- function(x, lo, hi) sas_between(x, lo, hi)
#' @rdname sas_rt_eq
#' @export
sas_rt_true <- function(x) sas_true(x)
#' @rdname sas_rt_eq
#' @export
sas_rt_not <- function(x) sas_not(x)
#' @rdname sas_rt_eq
#' @export
sas_rt_and <- function(a, b) sas_and(a, b)
#' @rdname sas_rt_eq
#' @export
sas_rt_or <- function(a, b) sas_or(a, b)
#' @rdname sas_rt_eq
#' @export
sas_rt_concat <- function(a, b) sas_concat(a, b)
#' @rdname sas_rt_eq
#' @export
sas_rt_max_op <- function(a, b) sas_max_op(a, b)
#' @rdname sas_rt_eq
#' @export
sas_rt_min_op <- function(a, b) sas_min_op(a, b)
#' @rdname sas_rt_eq
#' @export
sas_rt_first <- function(...) sas_by_first(...)
#' @rdname sas_rt_eq
#' @export
sas_rt_last <- function(...) sas_by_last(...)
#' @rdname sas_rt_eq
#' @export
sas_rt_lag_vec <- function(x, n = 1L) sas_fn_lag(x, n)
#' @rdname sas_rt_eq
#' @export
sas_rt_char <- function(x, len) sas_as_char(x, len)
#' @rdname sas_rt_eq
#' @export
sas_rt_rtrim <- function(x) chr_rtrim(x)
