# The compiled expression parser (src/parse_expr.cpp) and its adapter.
#
# parse_expr() first asks parse_expr_cpp() for the expression at the parser's
# position. The C++ parser covers the DATA step grammar outside WHERE and
# returns node-table rows in pre-order (spec 17): parent, slot, position,
# depth, subtree size, kind and token span. The adapter turns the rows into
# the list AST the passes read, with the same fields, spans and classes as
# the R parser builds. When the C++ parser declines (a form it does not cover,
# or a syntax error), or a constant is invalid, NULL is returned and the R
# parser parses the same expression from the same position, so every
# condition is raised by the R code as before.

cparse_types <- c(
  "name",
  "num",
  "str",
  "date",
  "time",
  "datetime",
  "missing",
  "dot",
  "semi",
  "lparen",
  "rparen",
  "comma",
  "lbrace",
  "rbrace",
  "op"
)
cparse_ops <- c(
  "=",
  "^=",
  "<",
  "<=",
  ">",
  ">=",
  "or",
  "and",
  "||",
  "+",
  "-",
  "*",
  "/",
  "**",
  "min",
  "max",
  "not"
)
cparse_kinds <- c(
  "num",
  "num",
  "str",
  "missing",
  "var",
  "unary",
  "binary",
  "compare",
  "chain",
  "in",
  "call",
  "array_ref",
  "omitted",
  "range"
)
cparse_slots <- c(NA, "arg", "lhs", "rhs", "args", "items", "index")

# The compiled parser is used unless options(sasonr.cparse = FALSE) (checks).
cparse_on <- function() !isFALSE(getOption("sasonr.cparse"))

# The token columns in the form the C++ parser reads, once per parser.
cparse_tokens <- function(p) {
  tk <- p$cparse_tk
  if (is.null(tk)) {
    tk <- list(
      type = match(p$type, cparse_types, 0L),
      line = as.integer(p$line),
      col = as.integer(p$col),
      # the spans of the nodes built in C++ are integer, as the R parser's
      # when the token positions are
      ok = is.integer(p$line) && is.integer(p$col)
    )
    p$cparse_tk <- tk
  }
  tk
}

# The rows of the expression at the parser's position (a list of columns), or
# NULL when the C++ parser declines.
cparse_rows <- function(p, min_bp = 1L) {
  tk <- cparse_tokens(p)
  if (!tk$ok) {
    return(NULL)
  }
  r <- parse_expr_cpp(
    tk$type,
    p$value,
    p$low,
    tk$line,
    tk$col,
    as.integer(p$pos),
    as.integer(min_bp),
    p$arrays %||% character()
  )
  if (!r$ok) NULL else r
}

# parse_expr() through the C++ parser: the list AST, or NULL (the R parser
# takes over; the parser state is untouched).
cparse_expr <- function(p, min_bp = 1L) {
  r <- cparse_rows(p, min_bp)
  if (is.null(r)) {
    return(NULL)
  }
  e <- cparse_list(p, r)
  if (is.null(e)) {
    return(NULL)
  }
  p$pos <- r$pos
  p$prefix_sign <- NULL
  p$operand_of <- NULL
  p$assign_value <- NULL
  if (length(r$minmax)) {
    p$minmax <- union(p$minmax, r$minmax)
  }
  if (r$n_paren > 0L) {
    p$paren_depth <- p$paren_depth %||% 0L
  }
  if (!is.null(p$seen)) {
    w <- which(r$kind == 4L)
    if (length(w)) {
      p$seen <- c(p$seen, cparse_var_names(p, r, w))
    }
  }
  e
}

cparse_var_names <- function(p, r, w) {
  tok <- r$tok[w]
  nm <- p$low[tok]
  fl <- r$flag[w] == 1L
  if (any(fl)) {
    nm[fl] <- paste0(nm[fl], ".", p$low[tok[fl] + 2L])
  }
  nm
}

# Numeric values of the num rows: as.numeric() and the checks of
# sas_num_literal() / sas_parse_dt_literal(). Attribute "bad": the rows whose
# check fails (the R parser raises the error); attribute "to": the upper bound
# of the range rows (the lower bound is in the value).
cparse_values <- function(p, r, n = length(r$kind)) {
  kind <- r$kind[seq_len(n)]
  value <- rep(NA_real_, n)
  to <- value
  bad <- integer()
  bad_num <- function(v) is.infinite(v) | (v != 0 & abs(v) < .Machine$double.xmin)
  w <- which(kind == 0L)
  if (length(w)) {
    v <- as.numeric(p$value[r$tok[w]])
    bad <- c(bad, w[bad_num(v)])
    neg <- r$sgn[w] < 0L
    v[neg] <- -1 * v[neg]
    value[w] <- v
  }
  w <- which(kind == 13L)
  if (length(w)) {
    v1 <- as.numeric(p$value[r$tok[w]])
    v2 <- as.numeric(p$value[r$tok2[w]])
    bad <- c(bad, w[bad_num(v1) | bad_num(v2)])
    neg <- r$sgn[w] < 0L
    v1[neg] <- -1 * v1[neg]
    neg <- r$sgn2[w] < 0L
    v2[neg] <- -1 * v2[neg]
    value[w] <- v1
    to[w] <- v2
  }
  w <- which(kind == 1L)
  for (i in w) {
    tok <- r$tok[i]
    v <- sas_parse_dt_literal(p$value[tok], p$type[tok])
    if (is.na(v) && r$flag[i] == 0L) {
      bad <- c(bad, i)
    }
    value[i] <- v
  }
  attr(value, "bad") <- bad
  attr(value, "to") <- to
  value
}

# The list AST of the expression rows (src/parse_build.cpp), or NULL when a
# constant is invalid.
cparse_list <- function(p, r) {
  value <- cparse_values(p, r)
  if (length(attr(value, "bad"))) {
    return(NULL)
  }
  cparse_build(p, r, value, length(r$kind))[[1L]]
}

# The nodes of rows 1..n (expression rows, and the statement and wrapper rows
# of parse_stmt_cpp(), R/parse_stmt_cpp.R), built in C++: a list of n nodes.
# `paylen`: the lengths of LENGTH specs, one per payload pair.
cparse_build <- function(p, r, value, n, paylen = NULL) {
  cparse_build_cpp(r, value, attr(value, "to"), paylen, n, p$type, p$value, p$low, p$line, p$col)
}
