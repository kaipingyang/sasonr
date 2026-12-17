# The R form of a filter condition (spec 20 Phase 2, §0 "sas_true() only
# dropped in a plain filter() condition"; the comparison rules of sas_expr()).
#
# dplyr::filter() drops a row whose condition is FALSE or NA.  In a filter
# condition (the WHERE statement and WHERE=, a subsetting IF outside IF/DO
# blocks) a comparison of a numeric variable with a number constant is
# written as an R operator, with the missing-value rule of sas_cmp() written
# out, and AND / OR of such comparisons as `&` / `|`.  Each rule is equal to
# the helper (sas_true(sas_lt(x, c)) ...) on every value `x` can hold:
#
# * sas_cmp() sorts a missing value (NA, NaN, the special missing values,
#   which are NaN payloads) below every number.  R gives NA for them, which
#   filter() drops: `x > c`, `x >= c`, `x == c` are plain; `x < c`, `x <= c`,
#   `x != c` are true for a missing `x` and are written `x < c | is.na(x)`.
# * sas_cmp() (sub0 = TRUE) takes a number below the smallest normal number
#   as 0 when the other operand is not one.  Against a constant `c` that is
#   not 0 and not below the smallest normal number, such an `x` compares as
#   0 would, and as R compares it: the result is the same.  `c = 0` keeps the
#   helper (R would compare `x` itself with 0).
# * `x` is a numeric variable of the step (type from the analysis); `c` a
#   finite number (a literal, or the negative number of gen_lang()).
#   Infinite values of `x`: sign(x - c) and the R operator agree.
#
# Character comparisons keep the helpers (chr_cmp() compares without
# trailing blanks and orders by chr_order_key(), not by the R collation), as
# do comparisons of two variables (two missing values compare by kind), NOT
# (R `!NA` is NA, SAS NOT of a missing comparison is true) and everything
# else: a part without an R form stays sas_true(<helper>), a logical
# without NA.  A condition with no R-form comparison is left as it was.

# `cond`: the generated condition, sas_true(<expression>); `cx`: the
# generation context; `vinfo`: for WHERE, a function giving the type of a
# variable of the input data set (list(type =)) or NULL; NULL: the PDV
# variables of the step.  Returns the R form or `cond`.
cg_plain_cond <- function(cond, cx, vinfo = NULL, guard = FALSE) {
  if (!is.call(cond) || !identical(cond[[1]], as.name("sas_true")) || length(cond) != 2L) {
    return(cond)
  }
  st <- new.env(parent = emptyenv())
  st$hit <- FALSE
  st$guard <- guard
  out <- plain_walk(cond[[2]], cx, vinfo, st)
  if (!st$hit) {
    return(cond)
  }
  out
}

plain_ops <- c(
  sas_eq = "==",
  sas_ne = "!=",
  sas_lt = "<",
  sas_le = "<=",
  sas_gt = ">",
  sas_ge = ">="
)
# the operator with its operands swapped (`c < x` is `x > c`)
plain_flip <- c(
  sas_eq = "sas_eq",
  sas_ne = "sas_ne",
  sas_lt = "sas_gt",
  sas_le = "sas_ge",
  sas_gt = "sas_lt",
  sas_ge = "sas_le"
)

plain_walk <- function(e, cx, vinfo, st) {
  keep <- function() rlang::call2("sas_true", e)
  if (!is.call(e) || !is.symbol(e[[1]])) {
    return(keep())
  }
  h <- as.character(e[[1]])
  if (h %in% c("sas_and", "sas_or") && length(e) == 3L && is.null(names(e))) {
    a <- plain_walk(e[[2]], cx, vinfo, st)
    b <- plain_walk(e[[3]], cx, vinfo, st)
    if (st$guard) {
      # (each part of a guard in parentheses when it is itself a `&` or `|`)
      a <- plain_paren(a, guard = TRUE)
      b <- plain_paren(b, guard = TRUE)
      return(rlang::call2(if (h == "sas_and") "&" else "|", a, b))
    }
    if (h == "sas_and") {
      return(rlang::call2("&", plain_paren(a), plain_paren(b)))
    }
    return(rlang::call2("|", a, b))
  }
  if (h %in% names(plain_ops) && length(e) == 3L && is.null(names(e))) {
    r <- plain_compare(h, e[[2]], e[[3]], cx, vinfo, guard = st$guard)
    if (!is.null(r)) {
      st$hit <- TRUE
      return(r)
    }
  }
  keep()
}

# `|` as an operand of `&` in parentheses (the call tree says it; the
# parentheses make the printed code say it too)
plain_paren <- function(x, guard = FALSE) {
  ops <- if (guard) c("|", "&") else "|"
  if (is.call(x) && is.name(x[[1]]) && as.character(x[[1]]) %in% ops) rlang::call2("(", x) else x
}

plain_compare <- function(h, a, b, cx, vinfo, guard = FALSE) {
  if (!is.symbol(a) && is.symbol(b)) {
    tmp <- a
    a <- b
    b <- tmp
    h <- plain_flip[[h]]
  }
  b <- plain_const(b)
  if (!is.symbol(a) || !neg_const_ok(b) || b == 0) {
    return(NULL)
  }
  v <- as.character(a)
  inf <- if (is.null(vinfo)) cx$an$info[[v]] else vinfo(v)
  if (is.null(inf) || !identical(inf$type, "num") || !identical(cx$mode, "vec")) {
    return(NULL)
  }
  cmp <- rlang::call2(plain_ops[[h]], a, cg_num(b))
  if (h %in% c("sas_lt", "sas_le", "sas_ne")) {
    return(rlang::call2("|", cmp, rlang::call2("is.na", a)))
  }
  if (guard) {
    # a guard column is TRUE or FALSE on every row: R's NA of a missing `x`
    # is written out as FALSE
    return(rlang::call2("&", rlang::call2("!", rlang::call2("is.na", a)), cmp))
  }
  cmp
}

# The guard column of an IF / WHEN condition (`.g<k>`, codegen_tidy.R) in
# its R form: the rules above, each comparison TRUE or FALSE on every row
# (`x > c`, `x >= c`, `x == c` as `!is.na(x) & x > c`; `x < c | is.na(x)` has
# no NA).  `e`: generated guard code; its sas_true() parts, also as operands
# of `&`, `|`, `!` and `(` (a guard of an enclosing block, a WHEN list), are
# rewritten, everything else is left as it is.
cg_guard_cond <- function(e, cx) {
  if (!is.call(e) || !is.name(e[[1]])) {
    return(e)
  }
  f <- as.character(e[[1]])
  if (f == "sas_true") {
    return(cg_plain_cond(e, cx, guard = TRUE))
  }
  if (f %in% c("&", "|") && length(e) == 3L) {
    a <- plain_paren(cg_guard_cond(e[[2]], cx), guard = TRUE)
    b <- plain_paren(cg_guard_cond(e[[3]], cx), guard = TRUE)
    return(rlang::call2(f, a, b))
  }
  if (f %in% c("!", "(") && length(e) == 2L) {
    a <- cg_guard_cond(e[[2]], cx)
    if (f == "!") {
      a <- plain_paren(a, guard = TRUE)
    } else if (is.call(a) && identical(a[[1]], as.name("("))) {
      return(a)
    }
    return(rlang::call2(f, a))
  }
  e
}

# TRUE when `e` is the R form of one comparison as a guard writes it
# (cg_guard_cond()): `!is.na(x) & x > c` or `x < c | is.na(x)`, a logical
# without NA.
is_guard_compare <- function(e) {
  if (!is.call(e) || length(e) != 3L || !is.name(e[[1]])) {
    return(FALSE)
  }
  f <- as.character(e[[1]])
  is_na_of <- function(n, x) {
    is.call(n) && length(n) == 2L && identical(n[[1]], as.name("is.na")) && identical(n[[2]], x)
  }
  cmp_of <- function(c, ops) {
    is.call(c) &&
      length(c) == 3L &&
      is.name(c[[1]]) &&
      as.character(c[[1]]) %in% ops &&
      is.symbol(c[[2]]) &&
      neg_const_ok(plain_const(c[[3]]))
  }
  if (f == "&") {
    n <- e[[2]]
    c <- e[[3]]
    return(
      is.call(n) &&
        length(n) == 2L &&
        identical(n[[1]], as.name("!")) &&
        cmp_of(c, c(">", ">=", "==")) &&
        is_na_of(n[[2]], c[[2]])
    )
  }
  if (f == "|") {
    c <- e[[2]]
    return(cmp_of(c, c("<", "<=", "!=")) && is_na_of(e[[3]], c[[2]]))
  }
  FALSE
}

# The condition of WHERE (`e`, the analysed expression) as the argument of
# sas_rt_where_cond(), which takes its SAS truth: the R form, or the helper
# expression without sas_true().
gen_where_cond <- function(e, cx, vinfo) {
  cond <- cg_plain_cond(rlang::call2("sas_true", gen_lang(e, cx)), cx, vinfo)
  out <- if (is.call(cond) && identical(cond[[1]], as.name("sas_true"))) cond[[2]] else cond
  # (the emission rule counts the helpers of the code written:
  # sas_rt_where_cond() takes the SAS truth itself)
  if (sx_helper_depth(out) >= 2L && sx_pass_on()) {
    # (as sas_expr() sees them: the types of the input data set's columns)
    type_of <- function(v) {
      if (is.null(vinfo)) cx$an$info[[v]]$type else vinfo(v)$type
    }
    sx <- sx_cond_form(cond, type_of, filter = TRUE)
    if (!identical(sx, cond)) {
      return(sx)
    }
  }
  out
}

# A number constant of generated code (`-5` is the call -(5), cg_num()) as
# its value; anything else unchanged.
plain_const <- function(b) {
  if (is.call(b) && identical(b[[1]], as.name("-")) && length(b) == 2L && neg_const_ok(b[[2]])) {
    return(-b[[2]])
  }
  b
}
