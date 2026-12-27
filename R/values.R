# The value layer: SAS operators and value rules as R functions --------------
#
# A pure vector function with SAS value semantics and no hidden state (no
# session, log context, program data vector or loop state) is public: the
# comparison, logical and arithmetic operators, concatenation, the MIN and MAX
# operators, FIRST./LAST. flags, LAG/DIF over a whole vector, the assignment to
# a character variable and the running total of a sum statement.  Translated
# code calls the same functions.  Anything that touches engine, session, log or
# PDV state stays a sas_rt_* helper.
#
# One kernel per operation.  The arithmetic operators of translated code also
# record the place of their missing-value and math NOTEs in the log of the
# step: that is log state, so translated code calls the place-recording forms
# sas_rt_arith(), sas_rt_div(), sas_rt_pow() and sas_rt_neg().  Each of them is
# the kernel itself (op_arith(), op_div(), op_pow(), op_neg()) under its
# exported name, with the execution arguments `.at` (the place), `.exact` and
# `.gen_*`; the public sas_add() ... sas_neg() call the same kernel without a
# place.  A call that needs no place (a hand-written step, the tidy form of a
# script) uses the public name.
#
# Every public function passes the checker of the function layer
# (zzz_fn_layer.R, fn_layer_value_wrap()): inside a submission or a step form
# its data errors go to the log of the step, in plain R they are warnings of
# class `sasonr_data_error`.  Values never depend on the context.
#
# Results are SAS values: a comparison or a logical operator gives the number
# 1 or 0 (never missing), as in a SAS program; sas_true() turns a SAS value
# into R's TRUE/FALSE for filter() and if_else().

# Arguments --------------------------------------------------------------------

# A SAS value given to a public function: a numeric or a character vector; a
# logical vector counts as numeric (NA is the missing value, TRUE/FALSE are 1
# and 0).
val_arg <- function(x, arg, fn) {
  if (is.double(x)) {
    return(x)
  }
  if (is.character(x)) {
    # a character value is never missing in SAS: NA is the blank value
    return(chr_blank_na(x))
  }
  if (is.logical(x) || is.integer(x)) {
    return(as.numeric(x))
  }
  rlang::abort(
    sprintf("`%s` of `%s()` must be a numeric or a character vector.", arg, fn),
    class = "sasonr_error"
  )
}

# A numeric value given to an arithmetic operator.
num_arg <- function(x, arg, fn) {
  if (is.double(x)) {
    return(x)
  }
  if (is.logical(x) || is.integer(x)) {
    return(as.numeric(x))
  }
  rlang::abort(
    sprintf("`%s` of `%s()` must be a numeric vector.", arg, fn),
    class = "sasonr_error"
  )
}

# The flag `colon` of a comparison.
colon_arg <- function(colon, fn) {
  if (!isTRUE(colon) && !isFALSE(colon)) {
    rlang::abort(sprintf("`colon` of `%s()` must be TRUE or FALSE.", fn), class = "sasonr_error")
  }
  colon
}

# Comparisons --------------------------------------------------------------------

# The three-way comparison (sas_cmp(), runtime.R) of two SAS values, with the
# colon modifier when `colon` is TRUE: -1, 0 or 1 per value.
cmp3 <- function(x, y, colon, fn, sub0 = FALSE) {
  if (!is.double(x)) {
    x <- val_arg(x, "x", fn)
  }
  if (!is.double(y)) {
    y <- val_arg(y, "y", fn)
  }
  if (identical(colon, FALSE)) {
    return(sas_cmp(x, y, sub0))
  }
  if (!isTRUE(colon_arg(colon, fn))) {
    return(sas_cmp(x, y, sub0))
  }
  ab <- colon_cut(x, y)
  sas_cmp(ab[[1]], ab[[2]])
}

# The colon modifier (`s =: 'AB'`): both values cut to the shorter length,
# counted in bytes (byte text: the cut may split a character).
colon_cut <- function(x, y) {
  if (!is.character(x) || !is.character(y)) {
    abort_unsupported_construct("the colon modifier on a comparison of numeric values")
  }
  ab <- recycle2(x, y)
  if (any(chr_wide(ab[[1]]) | chr_wide(ab[[2]]), na.rm = TRUE)) {
    ab <- lapply(ab, chr_to_bytes)
  }
  len <- pmin(nchar(ab[[1]]), nchar(ab[[2]]))
  list(substr(ab[[1]], 1L, len), substr(ab[[2]], 1L, len))
}

# The comparison operator `op` (sas_rt_chain()): 1 or 0.
cmp_value <- function(op, x, y, colon, fn) {
  r <- cmp3(x, y, colon, fn, sub0 = TRUE)
  as.numeric(switch(
    op,
    "=" = r == 0L,
    "^=" = r != 0L,
    "<" = r < 0L,
    "<=" = r <= 0L,
    ">" = r > 0L,
    ">=" = r >= 0L
  ))
}

#' SAS comparison operators
#'
#' `sas_eq(x, y)` is the SAS comparison `x = y`; `sas_ne()`, `sas_lt()`,
#' `sas_le()`, `sas_gt()` and `sas_ge()` are `^=`, `<`, `<=`, `>` and `>=`.
#' They compare by the documented rules of the SAS language:
#'
#' * A missing value is smaller than every number. The special missing
#'   values sort in their documented order: `._` first, then `.`, then `.A` to `.Z`.
#' * A missing value equals a missing value of the same kind: `.` equals
#'   `.`, `.A` equals `.A`, and `.A` does not equal `.`.
#' * A number below the smallest normal number (about `2.2e-308`) compares
#'   as 0 with any other number. Two such numbers compared with each other
#'   are not supported.
#' * Character values are compared without their trailing blanks, so
#'   `"AB  "` equals `"AB"`. A character variable holds its value padded
#'   with blanks to its length. Characters are ordered by their bytes.
#' * The result is the number 1 (true) or 0 (false), never missing, as in a
#'   SAS program. Use [sas_true()] to get `TRUE`/`FALSE` for `filter()` or
#'   `if_else()`.
#' * A character `NA` is the blank value `" "` (a sasonr character value is never
#'   missing): `sas_eq(NA_character_, " ")` is 1.
#'
#' Do not subset with the result directly: `df[sas_eq(df$x, "A"), ]` indexes
#' the rows by the numbers 1 and 0 (row 1 for every match, no row for the
#' others), not by a condition. Write `df[sas_true(sas_eq(df$x, "A")), ]` or
#' `dplyr::filter(df, sas_true(sas_eq(x, "A")))`.
#'
#' `colon = TRUE` is the colon modifier (`=:`, `<:` ...): both values are cut
#' to the length of the shorter one before the comparison, so
#' `sas_eq(x, "AB", colon = TRUE)` is true for every value that starts with
#' `"AB"`. Lengths count bytes. It compares character values only.
#'
#' A character value compared with a numeric value fails (in a SAS program
#' one of them is converted, with a NOTE; write the conversion in R).
#'
#' @param x,y Two character vectors or two numeric vectors; a value of
#'   length 1 is recycled. A logical vector counts as numeric (`NA` is the
#'   missing value).
#' @param colon `TRUE` for the colon modifier.
#' @return A numeric vector of 1 and 0.
#' @family SAS operators and values
#' @examples
#' # trailing blanks do not count
#' sas_eq("AB  ", "AB")
#' # 1
#' # a missing value is smaller than every number
#' sas_lt(NA, -1e300)
#' # 1
#' # a missing value equals a missing value of the same kind
#' sas_eq(c(NA, 1), NA)
#' # 1 0
#' sas_eq(sas_missing(".A"), NA)
#' # 0
#' # the colon modifier: compare the prefixes
#' sas_eq(c("ABC", "AXC"), "AB", colon = TRUE)
#' # 1 0
#' # keep the rows where a padded value equals "AB"
#' df <- data.frame(x = c("AB  ", "CD  "))
#' dplyr::filter(df, sas_true(sas_eq(x, "AB")))
#' @export
sas_eq <- function(x, y, colon = FALSE) {
  # two numbers (row-wise code): no argument checks
  if (is.double(x) && is.double(y) && identical(colon, FALSE)) {
    # one number each, neither missing, 0 or normal: the first branch of
    # sas_cmp() written out (one call less per comparison in the row loop)
    if (
      length(x) == 1L &&
        length(y) == 1L &&
        !is.na(x) &&
        !is.na(y) &&
        !is.object(x) &&
        !is.object(y) &&
        (x == 0 || abs(x) >= sas_double_min) &&
        (y == 0 || abs(y) >= sas_double_min)
    ) {
      return(as.numeric(as.integer(sign(x - y)) == 0L))
    }
    return(as.numeric(sas_cmp(x, y, sub0 = TRUE) == 0L))
  }
  as.numeric(cmp3(x, y, colon, "sas_eq", sub0 = TRUE) == 0L)
}

#' @rdname sas_eq
#' @export
sas_ne <- function(x, y, colon = FALSE) {
  # two numbers (row-wise code): no argument checks
  if (is.double(x) && is.double(y) && identical(colon, FALSE)) {
    # one number each, neither missing, 0 or normal: the first branch of
    # sas_cmp() written out (one call less per comparison in the row loop)
    if (
      length(x) == 1L &&
        length(y) == 1L &&
        !is.na(x) &&
        !is.na(y) &&
        !is.object(x) &&
        !is.object(y) &&
        (x == 0 || abs(x) >= sas_double_min) &&
        (y == 0 || abs(y) >= sas_double_min)
    ) {
      return(as.numeric(as.integer(sign(x - y)) != 0L))
    }
    return(as.numeric(sas_cmp(x, y, sub0 = TRUE) != 0L))
  }
  as.numeric(cmp3(x, y, colon, "sas_ne", sub0 = TRUE) != 0L)
}

#' @rdname sas_eq
#' @export
sas_lt <- function(x, y, colon = FALSE) {
  # two numbers (row-wise code): no argument checks
  if (is.double(x) && is.double(y) && identical(colon, FALSE)) {
    # one number each, neither missing, 0 or normal: the first branch of
    # sas_cmp() written out (one call less per comparison in the row loop)
    if (
      length(x) == 1L &&
        length(y) == 1L &&
        !is.na(x) &&
        !is.na(y) &&
        !is.object(x) &&
        !is.object(y) &&
        (x == 0 || abs(x) >= sas_double_min) &&
        (y == 0 || abs(y) >= sas_double_min)
    ) {
      return(as.numeric(as.integer(sign(x - y)) < 0L))
    }
    return(as.numeric(sas_cmp(x, y, sub0 = TRUE) < 0L))
  }
  as.numeric(cmp3(x, y, colon, "sas_lt", sub0 = TRUE) < 0L)
}

#' @rdname sas_eq
#' @export
sas_le <- function(x, y, colon = FALSE) {
  # two numbers (row-wise code): no argument checks
  if (is.double(x) && is.double(y) && identical(colon, FALSE)) {
    # one number each, neither missing, 0 or normal: the first branch of
    # sas_cmp() written out (one call less per comparison in the row loop)
    if (
      length(x) == 1L &&
        length(y) == 1L &&
        !is.na(x) &&
        !is.na(y) &&
        !is.object(x) &&
        !is.object(y) &&
        (x == 0 || abs(x) >= sas_double_min) &&
        (y == 0 || abs(y) >= sas_double_min)
    ) {
      return(as.numeric(as.integer(sign(x - y)) <= 0L))
    }
    return(as.numeric(sas_cmp(x, y, sub0 = TRUE) <= 0L))
  }
  as.numeric(cmp3(x, y, colon, "sas_le", sub0 = TRUE) <= 0L)
}

#' @rdname sas_eq
#' @export
sas_gt <- function(x, y, colon = FALSE) {
  # two numbers (row-wise code): no argument checks
  if (is.double(x) && is.double(y) && identical(colon, FALSE)) {
    # one number each, neither missing, 0 or normal: the first branch of
    # sas_cmp() written out (one call less per comparison in the row loop)
    if (
      length(x) == 1L &&
        length(y) == 1L &&
        !is.na(x) &&
        !is.na(y) &&
        !is.object(x) &&
        !is.object(y) &&
        (x == 0 || abs(x) >= sas_double_min) &&
        (y == 0 || abs(y) >= sas_double_min)
    ) {
      return(as.numeric(as.integer(sign(x - y)) > 0L))
    }
    return(as.numeric(sas_cmp(x, y, sub0 = TRUE) > 0L))
  }
  as.numeric(cmp3(x, y, colon, "sas_gt", sub0 = TRUE) > 0L)
}

#' @rdname sas_eq
#' @export
sas_ge <- function(x, y, colon = FALSE) {
  # two numbers (row-wise code): no argument checks
  if (is.double(x) && is.double(y) && identical(colon, FALSE)) {
    # one number each, neither missing, 0 or normal: the first branch of
    # sas_cmp() written out (one call less per comparison in the row loop)
    if (
      length(x) == 1L &&
        length(y) == 1L &&
        !is.na(x) &&
        !is.na(y) &&
        !is.object(x) &&
        !is.object(y) &&
        (x == 0 || abs(x) >= sas_double_min) &&
        (y == 0 || abs(y) >= sas_double_min)
    ) {
      return(as.numeric(as.integer(sign(x - y)) >= 0L))
    }
    return(as.numeric(sas_cmp(x, y, sub0 = TRUE) >= 0L))
  }
  as.numeric(cmp3(x, y, colon, "sas_ge", sub0 = TRUE) >= 0L)
}

#' SAS IN and BETWEEN-AND operators
#'
#' `sas_in(x, set)` is the SAS operator `x in (...)`: 1 where `x` equals one
#' of the values of `set`, 0 elsewhere. Values compare as [sas_eq()] compares
#' them (trailing blanks do not count, missing values of the same kind are
#' equal). `colon = TRUE` is `IN:`, which compares prefixes: `x in: ('A',
#' 'B')` is `(x =: 'A') or (x =: 'B')`.
#'
#' `sas_between(x, lo, hi)` is `x between lo and hi`: 1 where `x` lies in the
#' range from the smaller bound to the larger one, bounds included, so the
#' bounds may come in either order. Missing values sort lowest, as in
#' [sas_lt()].
#'
#' @param x A character or numeric vector.
#' @param set The values of the list: a vector or a list of values of the
#'   type of `x`.
#' @param colon `TRUE` for `IN:` (character values only).
#' @param lo,hi The bounds, of the type of `x`; recycled.
#' @return A numeric vector of 1 and 0.
#' @family SAS operators and values
#' @examples
#' sas_in(c("A  ", "C"), c("A", "B"))
#' # 1 0
#' # IN: compares prefixes
#' sas_in(c("AB1", "C"), c("AB", "X"), colon = TRUE)
#' # 1 0
#' # missing values sort lowest; the bounds may come in either order
#' sas_between(c(NA, 2, 5), 3, 1)
#' # 0 1 0
#' @export
sas_in <- function(x, set, colon = FALSE) {
  x <- val_arg(x, "x", "sas_in")
  colon <- colon_arg(colon, "sas_in")
  if (!is.atomic(set) && !is.list(set)) {
    rlang::abort(
      "`set` of `sas_in()` must be a vector or a list of values.",
      class = "sasonr_error"
    )
  }
  res <- rep(FALSE, length(x))
  for (v in set) {
    v <- val_arg(v, "set", "sas_in")
    res <- res | cmp3(x, v, colon, "sas_in") == 0L
  }
  as.numeric(res)
}

#' @rdname sas_in
#' @export
sas_between <- function(x, lo, hi) {
  x <- val_arg(x, "x", "sas_between")
  lo <- val_arg(lo, "lo", "sas_between")
  hi <- val_arg(hi, "hi", "sas_between")
  n <- if (length(x) == 0 || length(lo) == 0 || length(hi) == 0) {
    0L
  } else {
    max(length(x), length(lo), length(hi))
  }
  x <- rep_len(x, n)
  lo <- rep_len(lo, n)
  hi <- rep_len(hi, n)
  sw <- sas_cmp(lo, hi) > 0L
  l <- lo
  h <- hi
  l[sw] <- hi[sw]
  h[sw] <- lo[sw]
  as.numeric(sas_cmp(x, l) >= 0L & sas_cmp(x, h) <= 0L)
}

# Logic --------------------------------------------------------------------------

#' SAS logical operators and truth values
#'
#' `sas_true(x)` is the truth value of a SAS expression, as an IF statement
#' sees it: a missing value and 0 are false, every other number is true. It
#' returns `TRUE`/`FALSE`, for `filter()`, `if_else()` or `if`.
#'
#' `sas_and(x, y)`, `sas_or(x, y)` and `sas_not(x)` are the operators `AND`
#' (`&`), `OR` (`|`) and `NOT` (`^`). They take truth values as `sas_true()`
#' does and give the number 1 or 0, never missing: `. and 1` is 0, `not .`
#' is 1. Both operands are evaluated.
#' Like the comparisons, they give numbers: subset rows with
#' `sas_true(sas_and(x, y))`, not with the 1/0 result itself.
#'
#' A character value used as a condition fails (in a SAS program it is
#' converted to a number, with a NOTE).
#'
#' @param x,y Numeric vectors (a logical vector is taken as it is: `NA` is
#'   false); a value of length 1 is recycled.
#' @return `sas_true()`: a logical vector without `NA`. The operators: a
#'   numeric vector of 1 and 0.
#' @family SAS operators and values
#' @examples
#' # a missing value and 0 are false
#' sas_true(c(1, 0, NA, -2))
#' # TRUE FALSE FALSE TRUE
#' sas_and(c(1, NA), 1)
#' # 1 0
#' sas_or(NA, 0)
#' # 0
#' sas_not(c(0, NA, 3))
#' # 1 1 0
#' @export
sas_true <- function(x) {
  # one number without attributes, not missing, 0 or normal (row-wise code)
  if (is.double(x) && length(x) == 1L && is.null(attributes(x)) && !is.na(x)) {
    if (x == 0) {
      return(FALSE)
    }
    if (abs(x) >= sas_double_min) {
      return(TRUE)
    }
  }
  truth(x, substitute(x))
}

# Calls whose value is 0 or 1 (never missing, never a subnormal number): the
# comparisons and logic operators.  Their operands were checked inside them.
true01_calls <- c(
  "sas_eq",
  "sas_ne",
  "sas_lt",
  "sas_le",
  "sas_gt",
  "sas_ge",
  "sas_in",
  "sas_between",
  "sas_and",
  "sas_or",
  "sas_not",
  "sas_true",
  "sas_fn_missing",
  "sas_rt_chain"
)

# Whether the expression `e` (unevaluated) is a call of true01_calls, also
# the body of a function `function(.i) <call>` (the masked form).
is_true01_expr <- function(e) {
  if (is.function(e)) {
    e <- body(e)
  }
  is.call(e) && is.symbol(e[[1]]) && as.character(e[[1]]) %in% true01_calls
}

# The truth value of `x`, a vector; `e`: the expression that gave it (its
# subnormal scan is skipped for a value of 0 or 1 by construction).
truth <- function(x, e = NULL) {
  if (is.logical(x)) {
    # (without NA and attributes: the vector itself)
    if (!anyNA(x) && is.null(attributes(x))) {
      return(x)
    }
    return(!is.na(x) & x)
  }
  if (is.double(x) && !is.object(x) && is_true01_expr(e)) {
    return(!is.na(x) & x != 0)
  }
  if (is.character(x)) {
    abort_unsupported_construct("character value used as a condition")
  }
  if (!is.double(x) && !is.integer(x)) {
    rlang::abort("`x` of `sas_true()` must be a numeric or logical vector.", class = "sasonr_error")
  }
  if (has_subnormal(x)) {
    abort_subnormal("a condition")
  }
  !is.na(x) & x != 0
}

#' @rdname sas_true
#' @export
sas_not <- function(x) as.numeric(!truth1(x, substitute(x)))

#' @rdname sas_true
#' @param pre The values of the LAG / DIF calls of `y` when `y` is a function.
#' @export
sas_and <- function(x, y, pre = NULL) {
  if (is.function(y)) {
    return(sc_logic(truth1(x, substitute(x)), y, pre, decide = FALSE))
  }
  as.numeric(truth1(x, substitute(x)) & truth1(y, substitute(y)))
}

#' @rdname sas_true
#' @export
sas_or <- function(x, y, pre = NULL) {
  if (is.function(y)) {
    return(sc_logic(truth1(x, substitute(x)), y, pre, decide = TRUE))
  }
  as.numeric(truth1(x, substitute(x)) | truth1(y, substitute(y)))
}

# sas_true() of `x` given the expression `e` that gave it.
truth1 <- function(x, e) {
  if (is.double(x) && length(x) == 1L && is.null(attributes(x)) && !is.na(x)) {
    if (x == 0) {
      return(FALSE)
    }
    if (abs(x) >= sas_double_min) {
      return(TRUE)
    }
  }
  truth(x, e)
}

# Arithmetic ---------------------------------------------------------------------

# The kernels.  `.at`: c(line, column) of the operator (the place of its
# missing-value NOTE), NULL without a place; `.exact`: FALSE when vectorised
# code may over-count (the step is re-run row by row); `.gen_a`, `.gen_b`: the
# operand is the missing result of an earlier operation, whose place was
# already recorded.

# + - * (`op`): a missing operand gives a missing result (counted for the
# NOTE); special missing values and overflow give `.`.
# Length of the result of a vectorised binary operation: a zero-length operand
# gives zero rows (rep_len(x, 1) on a zero-length x would give NA).
recycled_n <- function(a, b) {
  if (length(a) == 0L || length(b) == 0L) 0L else max(length(a), length(b))
}

op_arith <- function(a, b, op, .at = NULL, .exact = TRUE, .gen_a = FALSE, .gen_b = FALSE) {
  r <- switch(op, "+" = a + b, "-" = a - b, "*" = a * b)
  # two numbers, neither missing, and a finite result that is 0 or normal
  # (row-wise code)
  if (
    is.double(r) &&
      length(r) == 1L &&
      !is.object(r) &&
      is.finite(r) &&
      (r == 0 || abs(r) >= sas_double_min) &&
      !is.na(a) &&
      !is.na(b) &&
      (a == 0 || abs(a) >= sas_double_min) &&
      (b == 0 || abs(b) >= sas_double_min)
  ) {
    return(r)
  }
  # one number each, one or both missing, the other 0, normal or missing
  # (row-wise code): a missing result, its place counted (mv_count1())
  if (
    length(r) == 1L &&
      is.double(a) &&
      is.double(b) &&
      length(a) == 1L &&
      length(b) == 1L &&
      !is.object(a) &&
      !is.object(b) &&
      (is.na(a) || is.na(b)) &&
      (is.na(a) || a == 0 || abs(a) >= sas_double_min) &&
      (is.na(b) || b == 0 || abs(b) >= sas_double_min) &&
      is.logical(.gen_a) &&
      length(.gen_a) == 1L &&
      is.logical(.gen_b) &&
      length(.gen_b) == 1L &&
      mv_at_ok(.at)
  ) {
    ma <- is.na(a)
    mb <- is.na(b)
    if (!(.gen_a && ma) && !(.gen_b && mb)) {
      .fn_sink$mv_count1(.at, .exact)
    }
    return(NA_real_)
  }
  if (anyNA(a) || anyNA(b)) {
    n <- recycled_n(a, b)
    ma <- rep_len(is.na(a), n)
    mb <- rep_len(is.na(b), n)
    # rows where a missing operand is the missing result of an earlier operation are not counted
    cnt <- (ma | mb) & !(.gen_a & ma) & !(.gen_b & mb)
    if (any(cnt)) .fn_sink$mv_count(.at, ifelse(cnt, NA_real_, 0), .exact = .exact)
  }
  r <- subnormal_arith(a, b, r, op, .at)
  sas_rt_num(r, .at)
}

# Operands and results of + - * / ** below the smallest normal number
# (has_subnormal(), runtime.R).  Supported: a positive subnormal number plus
# +0 is +0 (HEX16. input + 0), and a result of * or / below it from normal
# operands is a zero of its sign (CONSTANT('SMALL') * 0.25, / 4).  Any other
# subnormal operand or result fails loud.  `r` is the raw result.
subnormal_arith <- function(a, b, r, op, .at) {
  sa <- has_subnormal(a)
  sb <- has_subnormal(b)
  if (sa || sb) {
    n <- length(r)
    aa <- rep_len(as.numeric(a), n)
    bb <- rep_len(as.numeric(b), n)
    sub_a <- !is.na(aa) & aa != 0 & abs(aa) < sas_double_min
    sub_b <- !is.na(bb) & bb != 0 & abs(bb) < sas_double_min
    pzero <- function(v) !is.na(v) & v == 0 & 1 / v > 0
    plus0 <- op == "+" & ((sub_a & aa > 0 & pzero(bb)) | (sub_b & bb > 0 & pzero(aa)))
    if (any((sub_a | sub_b) & !plus0)) {
      abort_subnormal(paste("the operator", op), .at)
    }
    r[plus0] <- 0
  }
  if (has_subnormal(r)) {
    if (!op %in% c("*", "/")) {
      abort_subnormal(paste("a result of the operator", op), .at)
    }
    r <- flush_subnormal(r)
  }
  r
}

# /: division by 0 is a data error (NOTE, _ERROR_) with a missing result.
op_div <- function(a, b, .at = NULL, .exact = TRUE, .gen_a = FALSE, .gen_b = FALSE) {
  # two numbers, neither missing, operands 0 or normal, a divisor other than
  # 0 and a finite result that is 0 or normal (row-wise code): the quotient
  if (
    is.double(a) &&
      is.double(b) &&
      length(a) == 1L &&
      length(b) == 1L &&
      !is.na(a) &&
      is.finite(a) &&
      is.finite(b) &&
      b != 0 &&
      (a == 0 || abs(a) >= sas_double_min) &&
      abs(b) >= sas_double_min
  ) {
    r <- a / b
    if (!is.object(r) && is.finite(r) && (r == 0 || abs(r) >= sas_double_min)) {
      return(r)
    }
  }
  if (anyNA(a) || anyNA(b)) {
    n <- recycled_n(a, b)
    ma <- rep_len(is.na(a), n)
    mb <- rep_len(is.na(b), n)
    # rows where a missing operand is the missing result of an earlier operation
    # are not counted (the place of that operation was already recorded)
    cnt <- (ma | mb) & !(.gen_a & ma) & !(.gen_b & mb)
    if (any(cnt)) .fn_sink$mv_count(.at, ifelse(cnt, NA_real_, 0), .exact = .exact)
  }
  zero <- !is.na(b) & b == 0
  dz <- zero & !is.na(a)
  if (any(dz)) {
    .fn_sink$error(paste0("NOTE: Division by zero detected", at_text(.at), "."))
    # the place is also listed in the step's "Mathematical operations could
    # not be performed" NOTE
    if (length(.at) >= 2L && !anyNA(.at)) .fn_sink$place("math.failed", at = .at, n = sum(dz))
  }
  bb <- rep_len(b, recycled_n(a, b))
  bb[rep_len(zero, length(bb))] <- NA_real_
  sas_rt_num(subnormal_arith(a, bb, a / bb, "/", .at), .at)
}

# **: 0**0, 0**-n and a negative base with a non-integer exponent are invalid
# (NOTE, _ERROR_, a missing result).
op_pow <- function(a, b, .at = NULL, .exact = TRUE, .count = TRUE) {
  # ** records its place also when an operand is a generated missing value
  # ((a + b) ** 2); `.count = FALSE`: counted by the caller (sas_rt_zop())
  if (.count && (anyNA(a) || anyNA(b))) {
    .fn_sink$mv_count(.at, a, b, .exact = .exact)
  }
  # 0**0, 0**-n and a negative base with a non-integer exponent: an invalid
  # argument (NOTE, _ERROR_) and a mathematical operation that could not be
  # performed at the place of the operator
  bad <- !is.na(a) & !is.na(b) & ((a == 0 & b <= 0) | (a < 0 & b != trunc(b)))
  if (any(bad)) {
    .fn_sink$error(paste0(
      "NOTE: Invalid argument(s) to the exponential operator \"**\"",
      at_text(.at),
      "."
    ))
    note_math(.at, sum(bad))
  }
  x <- a^b
  x[rep_len(bad, length(x))] <- NA_real_
  out <- sas_rt_num(subnormal_arith(a, b, x, "**", .at), .at)
  out[is.na(a) | is.na(b)] <- NA_real_
  out
}

# Unary minus: SAS records the place at the operand's position, and only when
# the operand is missing but not the missing result of an earlier operation
# (-(a + b) records the "+", not the minus).
op_neg <- function(x, .at = NULL, .exact = TRUE, .gen_a = FALSE) {
  if (anyNA(x)) {
    cnt <- is.na(x) & !.gen_a
    if (any(cnt)) .fn_sink$mv_count(.at, ifelse(cnt, NA_real_, 0), .exact = .exact)
  }
  if (has_subnormal(x)) {
    abort_subnormal("the unary minus", .at)
  }
  sas_rt_num(-x, .at)
}

#' Arithmetic operators with their places (translated code)
#'
#' The kernels of [sas_add()], [sas_div()], [sas_pow()] and [sas_neg()] with
#' the execution arguments of translated code: the place of the operator for
#' the missing-value and math NOTEs of the step.
#' @param a,b,x The operands.
#' @param op `"+"`, `"-"` or `"*"`.
#' @param .at `c(line, column)` of the operator (of the operand for the
#'   unary minus).
#' @param .exact `FALSE` when vectorised code may over-count.
#' @param .gen_a,.gen_b The operand is the missing result of an earlier
#'   operation.
#' @return A numeric vector.
#' @keywords internal
sas_rt_arith <- op_arith

#' @rdname sas_rt_arith
sas_rt_div <- op_div

#' @rdname sas_rt_arith
sas_rt_pow <- op_pow

#' @rdname sas_rt_arith
sas_rt_neg <- function(x, .at = NULL, .exact = TRUE, .gen_a = FALSE) {
  # translated code: the place of a missing operand is the operand's position;
  # without one the NOTE cannot be written
  if (is.null(.at) && anyNA(x) && !all(.gen_a)) {
    abort_unsupported(
      "missing-value NOTE of a unary minus whose operand has no source position"
    )
  }
  op_neg(x, .at, .exact, .gen_a)
}

#' Long chains of operations (translated code)
#'
#' Translated code writes a chain of many operations of one family (`a + b +
#' c + ...`, or the nesting `a + (b + (c + ...))`) as one fold instead of
#' nested calls.  `sas_rt_lfold(.init, ...)` evaluates `.init`, then each
#' operation in `...` in turn with `.sas_acc` bound to the result so far.
#' `sas_rt_rfold(.ops, ...)` takes the evaluated operands of a right-nested
#' chain (the left operands from the outside in, then the innermost
#' operation) and applies the operations in `...` from the inside out, each
#' with `.sas_lhs` (its left operand) and `.sas_acc` (the result inside it).
#' The operations are evaluated in the frame of the call.
#' @param .init The innermost operand of a left-nested chain.
#' @param .ops The operands of a right-nested chain.
#' @param ... The operations, unevaluated (a long chain gives them in groups,
#'   `list()` calls of up to 128 operations).
#' @return The value of the chain.
#' @keywords internal
#' @export
sas_rt_lfold <- function(.init, ...) {
  steps <- fold_steps(eval(substitute(alist(...))))
  env <- new.env(parent = parent.frame())
  acc <- .init
  for (s in steps) {
    assign(".sas_acc", acc, envir = env)
    acc <- eval(s, env)
  }
  acc
}

#' @rdname sas_rt_lfold
#' @export
sas_rt_rfold <- function(.ops, ...) {
  steps <- fold_steps(eval(substitute(alist(...))))
  env <- new.env(parent = parent.frame())
  acc <- .ops[[length(.ops)]]
  for (k in rev(seq_along(steps))) {
    assign(".sas_lhs", .ops[[k]], envir = env)
    assign(".sas_acc", acc, envir = env)
    acc <- eval(steps[[k]], env)
  }
  acc
}

# The operations of a fold, with the groups (`list(...)` calls) of a long
# chain spliced in.
fold_steps <- function(steps) {
  grp <- vapply(steps, function(s) is.call(s) && identical(s[[1L]], quote(list)), NA)
  if (!any(grp)) {
    return(steps)
  }
  unlist(
    lapply(seq_along(steps), function(k) if (grp[k]) as.list(steps[[k]])[-1L] else steps[k]),
    recursive = FALSE
  )
}

#' SAS arithmetic operators
#'
#' `sas_add(x, y)`, `sas_sub()`, `sas_mul()`, `sas_div()` and `sas_pow()` are
#' the SAS operators `+`, `-`, `*`, `/` and `**`; `sas_neg(x)` is the prefix
#' minus `-x`. They differ from R's operators where sasonr values differ:
#'
#' * A missing operand gives a missing result. A special missing value
#'   (`.A`) gives the ordinary missing value `.`.
#' * Division by 0 gives a missing value and is a data error ("Division by
#'   zero detected").
#' * `0 ** 0`, `0` to a negative power and a negative number to a
#'   non-integer power give a missing value and are data errors.
#' * A result too large for a number (overflow) gives a missing value and
#'   is a data error ("A number has become too large").
#'
#' A data error is a warning of class `sasonr_data_error` that carries the
#' text of the NOTE; inside a submission or a DATA step function it is written to
#' the log of the step instead.
#'
#' @param x,y Numeric vectors; a value of length 1 is recycled. A logical
#'   vector counts as numeric (`NA` is the missing value).
#' @param .at,.exact,.gen_a,.gen_b Used by translated code: the place
#'   `c(line, column)` of the operator for the NOTEs of the step, `FALSE` when
#'   vectorised code may over-count, and whether an operand is the missing
#'   result of an earlier operation (not counted again). Leave them out in
#'   your own code.
#' @return A numeric vector.
#' @family SAS operators and values
#' @examples
#' sas_add(c(1, NA), 2)
#' # 3 NA
#' # a special missing value gives the ordinary missing value
#' sas_mul(sas_missing(".A"), 2)
#' # NA (.)
#' # division by 0: a missing value and a data error
#' tryCatch(sas_div(1, 0), sasonr_data_error = function(e) conditionMessage(e))
#' # "NOTE: Division by zero detected."
#' sas_pow(-8, 1 / 3) |> suppressWarnings()
#' # NA
#' sas_neg(c(2, NA))
#' # -2 NA
#' @export
sas_add <- function(x, y, .at = NULL, .exact = TRUE, .gen_a = FALSE, .gen_b = FALSE) {
  if (!is.double(x) || !is.double(y)) {
    x <- num_arg(x, "x", "sas_add")
    y <- num_arg(y, "y", "sas_add")
  }
  op_arith(x, y, "+", .at, .exact, .gen_a, .gen_b)
}

#' @rdname sas_add
#' @export
sas_sub <- function(x, y, .at = NULL, .exact = TRUE, .gen_a = FALSE, .gen_b = FALSE) {
  if (!is.double(x) || !is.double(y)) {
    x <- num_arg(x, "x", "sas_sub")
    y <- num_arg(y, "y", "sas_sub")
  }
  op_arith(x, y, "-", .at, .exact, .gen_a, .gen_b)
}

#' @rdname sas_add
#' @export
sas_mul <- function(x, y, .at = NULL, .exact = TRUE, .gen_a = FALSE, .gen_b = FALSE) {
  if (!is.double(x) || !is.double(y)) {
    x <- num_arg(x, "x", "sas_mul")
    y <- num_arg(y, "y", "sas_mul")
  }
  op_arith(x, y, "*", .at, .exact, .gen_a, .gen_b)
}

#' @rdname sas_add
#' @export
sas_div <- function(x, y, .at = NULL, .exact = TRUE, .gen_a = FALSE, .gen_b = FALSE) {
  if (!is.double(x) || !is.double(y)) {
    x <- num_arg(x, "x", "sas_div")
    y <- num_arg(y, "y", "sas_div")
  }
  op_div(x, y, .at, .exact, .gen_a, .gen_b)
}

#' @rdname sas_add
#' @export
sas_pow <- function(x, y, .at = NULL, .exact = TRUE) {
  if (!is.double(x) || !is.double(y)) {
    x <- num_arg(x, "x", "sas_pow")
    y <- num_arg(y, "y", "sas_pow")
  }
  op_pow(x, y, .at, .exact)
}

#' @rdname sas_add
#' @export
sas_neg <- function(x, .at = NULL, .exact = TRUE, .gen_a = FALSE) {
  op_neg(num_arg(x, "x", "sas_neg"), .at, .exact, .gen_a)
}

# Concatenation, MIN and MAX operators ----------------------------------------------

#' SAS concatenation, MIN and MAX operators
#'
#' `sas_concat(x, y)` is the SAS operator `x || y`: the values joined as they
#' are, trailing blanks included. A number is first written with the format
#' BEST12., right-aligned in 12 characters (the documented conversion). A
#' character `NA` is the blank value `" "`: `sas_concat(NA_character_, "a")`
#' is `" a"`.
#'
#' There is no infix form: sasonr's `||` binds more loosely than arithmetic
#' (`a || b + 1` is `a || (b + 1)`), while an R operator `%...%` binds more
#' tightly than `+`, which would silently change results.
#'
#' `sas_max_op(x, y)` and `sas_min_op(x, y)` are the operators `<>` (MAX) and
#' `><` (MIN). Unlike the functions MAX and MIN, they do not skip missing
#' values: a missing value is smaller than every number, so `. >< 1` is `.`
#' and `. <> 1` is 1. Character values compare as [sas_eq()] compares them.
#'
#' @param x,y Two character vectors or two numeric vectors (`sas_concat()`
#'   also takes numbers); a value of length 1 is recycled.
#' @return `sas_concat()`: a character vector. `sas_max_op()` and
#'   `sas_min_op()`: a vector of the type of `x`.
#' @family SAS operators and values
#' @examples
#' sas_concat("AB  ", "C")
#' # "AB  C"
#' sas_concat("n=", 5)
#' # "n=           5"
#' sas_min_op(c(NA, 3), 1)
#' # NA 1
#' sas_max_op(c(NA, 3), 1)
#' # 1 3
#' @export
sas_concat <- function(x, y) {
  x <- val_arg(x, "x", "sas_concat")
  y <- val_arg(y, "y", "sas_concat")
  if (!length(x) || !length(y)) {
    return(character())
  }
  paste0(as_concat_chr(x), as_concat_chr(y))
}

# An operand of ||: a number written with BEST12., a missing character value
# (NA from R) as the blank value (chr_blank_na()).
as_concat_chr <- function(x) {
  if (is.numeric(x)) {
    return(sas_fmt_best(x, 12L))
  }
  chr_blank_na(x)
}

#' @rdname sas_concat
#' @export
sas_max_op <- function(x, y) {
  ab <- recycle2(val_arg(x, "x", "sas_max_op"), val_arg(y, "y", "sas_max_op"))
  ifelse(sas_cmp(ab[[1]], ab[[2]]) >= 0L, ab[[1]], ab[[2]])
}

#' @rdname sas_concat
#' @export
sas_min_op <- function(x, y) {
  ab <- recycle2(val_arg(x, "x", "sas_min_op"), val_arg(y, "y", "sas_min_op"))
  ifelse(sas_cmp(ab[[1]], ab[[2]]) <= 0L, ab[[1]], ab[[2]])
}

# BY groups ------------------------------------------------------------------------

#' FIRST. and LAST. flags of BY groups
#'
#' `sas_first(a, b)` is the SAS variable `FIRST.b` of a step with
#' `BY a b;`: 1 on the first row of each BY group of `b`, 0 elsewhere.
#' `sas_last()` is `LAST.b`: 1 on the last row of each group. Pass the BY
#' variables up to the one whose flag you want, in BY order: a group of `b`
#' also starts where `a` changes.
#'
#' Values compare as [sas_eq()] compares them: trailing blanks do not count,
#' special missing values form groups of their own. The rows are taken in
#' the order given (BY groups are consecutive rows, as after PROC SORT or
#' with `BY NOTSORTED`).
#'
#' @param ... The BY variables, numeric or character vectors of one length.
#' @return A numeric vector of 1 and 0.
#' @family SAS operators and values
#' @examples
#' g <- c("a", "a ", "b")
#' sas_first(g)
#' # 1 0 1
#' sas_last(g)
#' # 0 1 1
#' # FIRST.v of BY g v
#' sas_first(c(1, 1, 2), c(5, 6, 6))
#' # 1 1 1
#' @export
sas_first <- function(...) as.numeric(by_keys_change(...))

#' @rdname sas_first
#' @export
sas_last <- function(...) {
  chg <- by_keys_change(...)
  as.numeric(c(chg[-1L], length(chg) > 0))[seq_along(chg)]
}

#' A RETAIN variable carried forward over the rows
#'
#' `sas_retain(values, .when, .init)` is a variable named on a RETAIN
#' statement (or a variable kept by a sum statement) whose assignments run
#' under conditions. On each row the variable takes the value of the last
#' assignment that runs on that row; on a row where none runs it keeps the
#' value of the row before (the first rows: `.init`, the initial value of
#' RETAIN).
#'
#' @param values The values of the assignments in program order: one
#'   vector, or a list of vectors (each as long as the data or of length 1).
#' @param .when The rows where each assignment runs: a logical vector, or a
#'   list of them parallel to `values` (only `TRUE` counts).
#' @param .init The initial value: `NA` (numeric missing) by default, a
#'   string for a character variable.
#' @return A vector as long as `.when`.
#' @family SAS operators and values
#' @examples
#' # retain last; if x > 0 then last = x;
#' x <- c(3, -1, 5, -2)
#' sas_retain(x, .when = x > 0)
#' # 3 3 5 5
#' # two assignments: the later one wins on rows where both apply
#' sas_retain(list(1, 2), .when = list(c(TRUE, FALSE, TRUE), c(FALSE, FALSE, TRUE)))
#' # 1 1 2
#' @export
sas_retain <- function(values, .when, .init = NA_real_) {
  if (!is.list(values)) {
    values <- list(values)
  }
  if (!is.list(.when)) {
    .when <- list(.when)
  }
  if (length(values) != length(.when) || !length(values)) {
    rlang::abort(
      "`values` and `.when` of `sas_retain()` must have the same, non-zero length.",
      class = "sasonr_error"
    )
  }
  retain_fill(values, .when, .init)
}

by_keys_change <- function(...) {
  keys <- list(...)
  if (!length(keys)) {
    rlang::abort("Give at least one BY variable.", class = "sasonr_error")
  }
  keys <- lapply(keys, val_arg, arg = "...", fn = "sas_first")
  if (length(unique(lengths(keys))) != 1L) {
    rlang::abort("The BY variables must have one length.", class = "sasonr_error")
  }
  rlang::exec(key_change, !!!unname(keys))
}

# LAG and DIF over a whole vector ------------------------------------------------------

#' LAG and DIF over a whole vector
#'
#' `sas_fn_lag(x, n)` is the SAS function LAGn called on every row: the value
#' of `x` from `n` rows earlier, missing (the blank value " " for character values) on the
#' first `n` rows. `sas_fn_dif(x, n)` is DIFn, `x` minus its LAGn: missing
#' where either is missing (a special missing value gives `.`). A difference
#' too large for a number gives a missing value and is a data error ("A
#' number has become too large").
#'
#' In a SAS program LAG keeps one queue per call, which moves only when the
#' call runs: `if c then y = lag(x);` is not `lag()` of the rows where `c` is
#' true. Without `.when` these functions are the unconditional calls, over
#' all rows. With `.when` they are a call that runs only on the rows where
#' `.when` is `TRUE`: the queue takes the values of those rows only, and the
#' result on such a row is the value of the `n`-th earlier row where the call
#' ran (or missing). On the other rows the result is `x` itself; use it only
#' on the rows where the call runs.
#'
#' A character `NA` in `x` counts as the blank value `" "` (sasonr has no
#' character missing value apart from blank). A logical `NA` fails loud for
#' `sas_fn_lag()` (it may be a number or a text) and is the numeric missing
#' value for `sas_fn_dif()`.
#'
#' @param x A numeric vector (`sas_fn_lag()` also takes character vectors).
#' @param n The lag: a whole number from 1 (LAG, LAG1) up.
#' @param length For character values: their length in bytes. The first
#'   `n` results are blanks of this length (one blank when `NULL`).
#' @param .when `NULL` (the call runs on every row) or a logical vector, one
#'   value per row: the rows where the call runs (only `TRUE` counts).
#' @template fn-at
#' @return A vector of the type of `x`, as long as `x` (or as `.when`).
#' @family SAS operators and values
#' @examples
#' sas_fn_lag(c(1, 2, 3))
#' # NA 1 2
#' sas_fn_lag(c("a", "b"))
#' # " " "a"
#' sas_fn_lag(c("abc", "de "), length = 3)
#' # "   " "abc"
#' sas_fn_dif(c(1, 4, 9, NA, 25))
#' # NA 3 5 NA NA
#' # if x > 1 then y = lag(x);  (y is used only where x > 1)
#' x <- c(1, 2, 0, 3)
#' sas_fn_lag(x, .when = x > 1)
#' # 1 NA 0 2
#' @export
sas_fn_lag <- function(x, n = 1L, length = NULL, .when = NULL, .at = NULL) {
  if (!is.null(.when)) {
    return(lag_on(x, lag_n_arg(n, "sas_fn_lag"), .when, length))
  }
  x <- val_arg(x, "x", "sas_fn_lag")
  n <- lag_n_arg(n, "sas_fn_lag")
  dplyr::lag(x, n, default = lag_start(x, length))
}

# The values a LAG queue starts with: missing, or blanks of the length of
# the character argument (one blank when it is not known).
lag_start <- function(x, length = NULL) {
  if (!is.character(x)) {
    return(NA_real_)
  }
  strrep(" ", if (is.null(length)) 1L else length)
}

#' @rdname sas_fn_lag
#' @export
sas_fn_dif <- function(x, n = 1L, .when = NULL, .at = NULL) {
  if (!is.null(.when)) {
    return(dif_on(x, lag_n_arg(n, "sas_fn_dif"), .when))
  }
  x <- num_arg(x, "x", "sas_fn_dif")
  n <- lag_n_arg(n, "sas_fn_dif")
  dif_value(x, dplyr::lag(x, n, default = NA_real_))
}

# LAG and DIF under a condition (`.when =` of sas_fn_lag()/sas_fn_dif()): the
# queue moves on the rows where `run` is TRUE; the other rows keep `x`.
lag_on <- function(x, n, run, length = NULL) {
  x <- val_arg(x, "x", "sas_fn_lag")
  x <- on_rows(x, run)
  on <- which(rep_len(run %in% TRUE, length(x)))
  if (length(on)) {
    x[on] <- dplyr::lag(x[on], n, default = lag_start(x, length))
  }
  x
}

dif_on <- function(x, n, run) {
  x <- num_arg(x, "x", "sas_fn_dif")
  x <- on_rows(x, run)
  on <- which(rep_len(run %in% TRUE, length(x)))
  if (length(on)) {
    v <- x[on]
    x[on] <- dif_value(v, dplyr::lag(v, n, default = NA_real_))
  }
  x
}

# A constant argument of a LAG/DIF call under IF: one value per row of `run`.
on_rows <- function(x, run) {
  if (length(x) == 1L && length(run) != 1L) rep(x, length(run)) else x
}

lag_n_arg <- function(n, fn) {
  if (!is.numeric(n) || length(n) != 1L || is.na(n) || n < 1 || n != trunc(n)) {
    rlang::abort(
      sprintf("`n` of `%s()` must be one whole number from 1.", fn),
      class = "sasonr_error"
    )
  }
  as.integer(n)
}

# DIF, the one kernel of sas_fn_dif() and of the queue of a DIF call in
# row-by-row code (sas_rt_dif()): the value minus its lagged value.
#   - missing where either is missing, always the ordinary missing value `.`
#     (also for a special missing value), without a missing-value NOTE;
#   - a difference too large for a number is a data error: per value the
#     NOTE "A number has become too large" (at the place `.at` of the call
#     when translated code gives it), the place in the step's
#     "Mathematical operations could not be performed" NOTE, `_ERROR_`, and
#     a missing result.
dif_value <- function(x, lagged, .at = NULL) {
  r <- x - lagged
  if (anyNA(r)) {
    r[is.na(r)] <- NA_real_
  }
  big <- is.infinite(r)
  if (any(big)) {
    note_too_large(.at, sum(big))
    r[big] <- NA_real_
  }
  r
}

# A result too large for a number (overflow of an operator or of DIF), `n`
# values at place `.at`: per value the NOTE "A number has become too large"
# (at most 1000 are kept, as by the sink), the place in the step's
# "Mathematical operations could not be performed" NOTE, and `_ERROR_`.
note_too_large <- function(.at, n) {
  note <- paste0(
    "NOTE: A number has become too large",
    at_text(.at),
    ". The number is >1.80E+308 or <-1.80E+308."
  )
  for (k in seq_len(min(n, 1000L))) {
    .fn_sink$error(note)
  }
  note_math(.at, n)
}

# Assignment to a character variable ---------------------------------------------------

#' The value of a character variable of a given length
#'
#' `sas_as_char(x, length)` is the value a character variable of length
#' `length` holds after the assignment `v = x;`:
#'
#' * A longer value is cut to `length` bytes; a shorter one is padded with
#'   blanks. Lengths count bytes, so a character outside ASCII takes more
#'   than one; a cut inside such a character is not supported and fails.
#' * A number is first written with the format BEST12., right-aligned in 12
#'   characters (the documented conversion).
#' * A missing number (`NA_real_`, or a logical `NA`) is written with BEST12.,
#'   as `.` right-aligned; a character `NA` is the blank value `" "`.
#'
#' @param x A character or numeric vector.
#' @param length The length of the variable in bytes: a whole number from
#'   0, or one per value (`x` and `length` are then recycled to the longer of
#'   the two).
#' @return A character vector.
#' @family SAS operators and values
#' @examples
#' sas_as_char("ABCDE", 3)
#' # "ABC"
#' sas_as_char("A", 3)
#' # "A  "
#' sas_as_char(3.5, 12)
#' # "         3.5"
#' @export
sas_as_char <- function(x, length) char_value(x, length)

# The kernel of sas_as_char().
char_value <- function(x, len) {
  # one plain ASCII value and one whole length (row-wise code): cut or pad it
  if (
    is.numeric(len) &&
      length(len) == 1L &&
      !is.na(len) &&
      len >= 0 &&
      len == trunc(len) &&
      chr_ascii1(x)
  ) {
    n <- nchar(x)
    if (n > len) {
      return(substr(x, 1L, len))
    }
    k <- len - n
    return(paste0(x, if (k <= 256) chr_blanks[k + 1] else strrep(" ", k)))
  }
  if (!is.numeric(len) || anyNA(len) || any(len < 0) || any(len != trunc(len))) {
    rlang::abort(
      "`length` of `sas_as_char()` must be whole numbers from 0.",
      class = "sasonr_error"
    )
  }
  if (is.logical(x) && all(is.na(x))) {
    x <- as.numeric(x)
  }
  if (length(len) != 1L) {
    # one length per value: both recycled to the longer one
    n <- if (!length(x) || !length(len)) 0L else max(length(x), length(len))
    x <- rep_len(x, n)
    len <- rep_len(len, n)
  }
  if (is.numeric(x)) {
    x <- sas_fmt_best(x, 12L)
  }
  if (!is.character(x)) {
    rlang::abort(
      "`x` of `sas_as_char()` must be a character or numeric vector.",
      class = "sasonr_error"
    )
  }
  x <- chr_blank_na(x)
  if (length(len) == 1L && !is.null(d <- chr_distinct(x))) {
    # ASCII values: each distinct value once; values already at their
    # length stay as they are
    p <- char_pad_ascii(d$u, len)
    if (is.null(p)) {
      return(x)
    }
    return(chr_distinct_map(d, p))
  }
  wide <- chr_wide(x)
  if (any(wide)) {
    return(sas_char_bytes(x, len, wide))
  }
  if (length(len) != 1L) {
    x <- substr(x, 1L, len)
    return(paste0(x, strrep(" ", pmax(0L, len - nchar(x)))))
  }
  char_pad_ascii(x, len) %||% paste0(x)
}

# ASCII values (no NA) cut or padded to one length; NULL when every value
# has that length already.
char_pad_ascii <- function(x, len) {
  # ASCII values: cut only when a value is longer than `len`
  n <- nchar(x)
  if (any(n > len)) {
    x <- substr(x, 1L, len)
    n <- pmin(n, len)
  } else if (all(n == len)) {
    return(NULL)
  }
  k <- pmax(0L, len - n)
  # short lengths: the blanks are looked up (strrep() per value is slower)
  if (len <= 256L) {
    return(paste0(x, strrep(" ", seq.int(0L, max(0L, len)))[k + 1L]))
  }
  paste0(x, strrep(" ", k))
}

# Sum statement ------------------------------------------------------------------------

#' Running total of a sum statement
#'
#' `sas_cumsum(x)` is the value of the accumulator of the SAS sum statement
#' `total + x;` after each row:
#'
#' * The accumulator starts at `init` (0, its documented initial value,
#'   unless a RETAIN statement gives another one) and keeps its value from
#'   row to row.
#' * A missing value of `x` adds 0, so the total is never missing.
#' * The additions are made one row after the other in double precision, as
#'   the sum statement makes them ([collapse::fcumsum()]); R's `cumsum()` adds in extended
#'   precision and can differ in the last bits.
#' * A total too large for a number (overflow) fails.
#'
#' For a total per BY group, as `if first.grp then total = 0;` before the
#' sum statement, call it inside `dplyr::mutate(.by = grp)`.
#'
#' @param x A numeric vector: the values added, in row order.
#' @param init The value of the accumulator before the first row (a number,
#'   not missing).
#' @return A numeric vector as long as `x`.
#' @family SAS operators and values
#' @examples
#' # a missing value adds 0
#' sas_cumsum(c(1, NA, 2))
#' # 1 1 3
#' # RETAIN total 10;
#' sas_cumsum(c(1, 2), init = 10)
#' # 11 13
#' # one addition per row in double precision
#' sas_cumsum(c(1e16, 1, -1e16))
#' # 1e16 1e16 0
#' @export
sas_cumsum <- function(x, init = 0) {
  if (!is.numeric(x) && !(is.logical(x) && all(is.na(x)))) {
    rlang::abort("`x` of `sas_cumsum()` must be numeric.", class = "sasonr_error")
  }
  if (!is.numeric(init) || length(init) != 1L || is.na(init)) {
    rlang::abort(
      "`init` of `sas_cumsum()` must be one number that is not missing.",
      class = "sasonr_error"
    )
  }
  # the running total of the sum statement of translated code
  sas_rt_cumsum(as.numeric(x), init, length(x))
}
