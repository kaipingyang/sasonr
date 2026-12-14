# The compiled statement parser (src/parse_stmt.cpp) and its adapter.
#
# parse_data_step() first asks parse_stmt_cpp() for the statements at the
# parser's position. The C++ parser takes whole statements (nested DO, IF and
# SELECT groups included) until the end of the step or a statement it does
# not cover, and returns their node-table rows (spec 17) in pre-order, wrapper
# rows included. The adapter builds the list AST of those statements, with the
# same fields, spans and classes as parse_statement() builds, and hands the
# rows to the node table directly (no ast_stmt_rows()). A statement the C++
# parser does not cover, or one with an invalid constant, is parsed by
# parse_statement() from its first token, so every condition is raised by the
# R code as before.

# Kind names by code + 1 (expression kinds 0-13 as cparse_kinds).
cstmt_kind_names <- local({
  k <- rep(NA_character_, 43L)
  k[1:14] <- cparse_kinds
  k[21:37] <- c(
    "null",
    "assign",
    "sum",
    "if",
    "subset_if",
    "do",
    "select",
    "leave",
    "continue",
    "delete",
    "stop",
    "return",
    "output",
    "by",
    "keep",
    "drop",
    "length"
  )
  k[41:43] <- c("when", "while_until", "var")
  k
})

# Slot names by code + 1 (cparse_slots, then the statement slots).
cstmt_slot_names <- c(
  cparse_slots,
  "target",
  "value",
  "cond",
  "then",
  "else",
  "from",
  "to",
  "by",
  "values",
  "while_until",
  "body",
  "expr",
  "whens",
  "otherwise"
)

# The statements at the parser's position through the C++ parser: a list of
# `stmts` (the statements) and, under options(sasonr.ast_table = TRUE),
# `rows` (their node-table rows, one chunk for ast_table_finish()), or NULL
# when the C++ parser takes none. The parser state is left as
# parse_statement() leaves it.
cstmt_batch <- function(p, with_rows = FALSE) {
  tk <- cparse_tokens(p)
  if (!tk$ok) {
    return(NULL)
  }
  r <- parse_stmt_cpp(
    tk$type,
    p$value,
    p$low,
    tk$line,
    tk$col,
    as.integer(p$pos),
    p$arrays %||% character()
  )
  ns <- r$n_stmt
  if (ns == 0L) {
    return(NULL)
  }
  stn <- r$stmt
  n <- length(stn)
  value <- cparse_values(p, r)
  bad <- attr(value, "bad")
  paylen <- NULL
  if (any(r$kind == 36L)) {
    lc <- cstmt_lengths(p, r)
    paylen <- lc$len
    bad <- c(bad, lc$bad)
  }
  if (length(bad)) {
    # statements before the first one with an invalid constant
    ns <- stn[min(bad)] - 1L
    if (ns == 0L) {
      return(NULL)
    }
    n <- sum(stn <= ns)
  }
  built <- cparse_build(p, r, value, n, paylen)
  s1 <- seq_len(n)
  parent <- r$parent[s1]
  roots <- which(parent == 0L)
  rows <- if (with_rows) {
    kind <- r$kind[s1]
    list(
      node = built,
      parent = parent,
      slot = cstmt_slot_names[r$slot[s1] + 1L],
      pos = r$pos_in[s1],
      depth = r$depth[s1],
      kind = cstmt_kind_names[kind + 1L],
      is_stmt = kind >= 20L & kind < 40L,
      cols = cstmt_columns(p, r, s1, kind, value)
    )
  }
  p$pos <- r$st_end[ns]
  if (any(r$kind[s1] < 20L)) {
    p$prefix_sign <- NULL
    p$operand_of <- NULL
    p$assign_value <- NULL
  }
  if (r$st_minmax[ns] > 0L) {
    p$minmax <- union(p$minmax, r$minmax[seq_len(r$st_minmax[ns])])
  }
  if (r$st_paren[ns] > 0L) {
    p$paren_depth <- p$paren_depth %||% 0L
  }
  list(stmts = built[roots], rows = rows)
}

# The lengths of the LENGTH statements' specs (parse_length()), one per
# payload pair (NA for the variable items), and the LENGTH rows with a length
# out of range (the R parser raises the error).
cstmt_lengths <- function(p, r) {
  pay <- r$pay
  code <- pay[c(TRUE, FALSE)]
  tok <- pay[c(FALSE, TRUE)]
  prow <- rep.int(seq_along(r$npay), r$npay %/% 2L)
  len <- rep(NA_integer_, length(code))
  w <- which(r$kind[prow] == 36L & code >= 10L)
  v <- p$value[tok[w]]
  ch <- code[w] == 10L
  lc <- suppressWarnings(as.integer(v))
  raw <- suppressWarnings(as.numeric(v))
  bad_w <- ifelse(ch, is.na(lc) | lc < 1 | lc > 32767, is.na(raw) | raw < 3 | raw > 8)
  len[w] <- ifelse(ch, lc, suppressWarnings(as.integer(raw)))
  list(len = len, bad = unique(prow[w[bad_w]]))
}

# The node columns of rows `s1` (ast_node_columns() of their nodes): line and
# col from the node's field when it has one, else from its span; the token
# span; name; the value of num and str nodes.
cstmt_columns <- function(p, r, s1, kind, value) {
  sp <- r$sp1[s1]
  tok <- r$tok[s1]
  flag <- r$flag[s1]
  # nodes without a line field: range, while_until
  has_line <- kind != 13L & kind != 41L
  line <- r$line[s1]
  line[!has_line] <- p$line[sp[!has_line]]
  # nodes with a col field: constants with a column, variables and prefix
  # operators other than FIRST./LAST. and the unary of a signed constant,
  # binary operators, calls
  col <- r$col[s1]
  has_col <- (kind <= 3L & !is.na(col)) |
    ((kind == 4L | kind == 5L) & flag == 0L) |
    kind == 6L |
    kind == 10L
  col[!has_col] <- p$col[sp[!has_col]]
  name <- rep(NA_character_, length(s1))
  w <- which(kind == 4L | kind == 10L | kind == 11L | kind == 42L)
  name[w] <- p$low[tok[w]]
  w <- which(kind == 4L & flag == 1L)
  name[w] <- paste0(name[w], ".", p$low[tok[w] + 2L])
  num <- rep(NA_real_, length(s1))
  w <- which(kind <= 1L)
  num[w] <- value[w]
  str <- rep(NA_character_, length(s1))
  w <- which(kind == 2L)
  str[w] <- p$value[tok[w]]
  list(
    line = as.integer(line),
    col = as.integer(col),
    tok_first = sp,
    tok_last = r$sp2[s1],
    name = name,
    num = num,
    str = str
  )
}
