# Read sets of node-table rows (spec 17 section 12): the analyze-layer
# queries over the parse layer's node table (R/ast_table.R).

# The edges walk_expr() follows: the child slots of each expression kind
# (expr_children()).  A `call` does not visit its `of` arguments, and the
# arguments of a `method` are payload (no rows), so trees holding a method are
# read on the list.
ast_walk_slots <- list(
  unary = "arg",
  binary = c("lhs", "rhs"),
  compare = c("lhs", "rhs"),
  contains = c("lhs", "rhs"),
  like = c("lhs", "rhs"),
  chain = "args",
  "in" = "lhs",
  is_missing = "lhs",
  between = c("lhs", "lo", "hi"),
  call = "args",
  array_ref = "index"
)

# Rows that walk_expr() does not reach from their parent.
ast_table_blocked <- function(tb) {
  p <- tb$parent
  inner <- which(p > 0L)
  pk <- tb$kind[p[inner]]
  key <- paste(pk, tb$slot[inner], sep = "\r")
  ok_keys <- paste(
    rep(names(ast_walk_slots), lengths(ast_walk_slots)),
    unlist(ast_walk_slots, use.names = FALSE),
    sep = "\r"
  )
  ok <- key %in% ok_keys & !(pk %in% "call" & tb$kind[inner] %in% "of")
  out <- logical(length(p))
  out[inner[!ok]] <- TRUE
  out
}

# For every expression row in `rows`: the variables that
#   out <- expr_reads(e)
#   walk_expr(e, function(x) if (x$node == extra_kind) out <<- c(out, extra(x$name)))
#   unique(out)
# gives for its node e (extra_kind NULL: unique(expr_reads(e))), for all rows at
# once.  The subtrees of `rows` must not overlap.  A list with one character
# vector per row.
ast_table_reads <- function(tb, rows, extra_kind = NULL, extra = NULL) {
  nr <- length(rows)
  out <- vector("list", nr)
  if (!nr) {
    return(out)
  }
  size <- tb$size
  kind <- tb$kind
  # blocked ancestors-or-self of every row: a row of the subtree of r is
  # visited when it has no more of them than r
  bl <- ast_table_blocked(tb)
  n <- length(kind)
  mark <- integer(n + 1L)
  b <- which(bl)
  mark[b] <- 1L
  mark <- mark - tabulate(b + size[b], n + 1L)
  cnt <- cumsum(mark)[seq_len(n)]
  g <- rep(seq_len(nr), size[rows])
  j <- sequence(size[rows], from = rows)
  vis <- cnt[j] == cnt[rows][g]
  g <- g[vis]
  j <- j[vis]
  k <- kind[j]
  # trees with a method call: read on the list
  slow <- unique(g[k %in% "method"])
  keep <- !g %in% slow
  g <- g[keep]
  j <- j[keep]
  k <- k[keep]
  # variables, at their row
  v <- k %in% "var"
  key_g <- g[v]
  key_r <- j[v]
  key_s <- integer(sum(v))
  key_x <- integer(sum(v))
  nm <- tb$name[j[v]]
  # `of` lists, at their call (before the call's children)
  o <- which(k %in% "call")
  if (length(o)) {
    oc <- j[o]
    kids <- which(kind %in% "of" & tb$parent %in% oc)
    if (length(kids)) {
      ov <- lapply(lapply(tb$node[kids], .subset2, "vars"), function(x) {
        as.character(unlist(x, use.names = FALSE))
      })
      ol <- lengths(ov)
      pc <- tb$parent[kids]
      key_g <- c(key_g, rep(g[o][match(pc, oc)], ol))
      key_r <- c(key_r, rep(pc, ol))
      key_s <- c(key_s, sequence(ol))
      key_x <- c(key_x, integer(sum(ol)))
      nm <- c(nm, unlist(ov, use.names = FALSE))
    }
  }
  if (!is.null(extra_kind)) {
    a <- which(k %in% extra_kind)
    if (length(a)) {
      an <- tb$name[j[a]]
      un <- unique(an)
      ev <- lapply(un, extra)[match(an, un)]
      el <- lengths(ev)
      key_g <- c(key_g, rep(g[a], el))
      key_r <- c(key_r, rep(j[a], el))
      key_s <- c(key_s, sequence(el))
      key_x <- c(key_x, rep(1L, sum(el)))
      nm <- c(nm, as.character(unlist(ev, use.names = FALSE)))
    }
  }
  ord <- order(key_g, key_x, key_r, key_s, method = "radix")
  key_g <- key_g[ord]
  nm <- as.character(nm[ord])
  loc <- vctrs::vec_unique_loc(vctrs::data_frame(g = key_g, n = nm))
  res <- split(nm[loc], factor(key_g[loc], levels = seq_len(nr)))
  names(res) <- NULL
  out[] <- res
  for (i in slow) {
    e <- tb$node[[rows[i]]]
    r <- expr_reads(e)
    if (!is.null(extra_kind)) {
      walk_expr(e, function(x) if (x$node == extra_kind) r <<- c(r, extra(x$name)))
    }
    out[[i]] <- unique(as.character(r))
  }
  out
}

# For every row in `rows`: does walk_expr() from it reach a node of kind
# `kind`?
ast_table_reaches <- function(tb, rows, kind) {
  nr <- length(rows)
  if (!nr) {
    return(logical())
  }
  bl <- ast_table_blocked(tb)
  n <- length(tb$kind)
  size <- tb$size
  mark <- integer(n + 1L)
  b <- which(bl)
  mark[b] <- 1L
  mark <- mark - tabulate(b + size[b], n + 1L)
  cnt <- cumsum(mark)[seq_len(n)]
  g <- rep(seq_len(nr), size[rows])
  j <- sequence(size[rows], from = rows)
  hit <- cnt[j] == cnt[rows][g] & tb$kind[j] %in% kind
  out <- logical(nr)
  out[unique(g[hit])] <- TRUE
  # method arguments have no rows: look on the list
  m <- unique(g[tb$kind[j] %in% "method" & cnt[j] == cnt[rows][g]])
  for (i in m[!out[m]]) {
    walk_expr(tb$node[[rows[i]]], function(x) if (x$node == kind) out[i] <<- TRUE)
  }
  out
}
