# The order of rows of equal keys after a sort that does not keep their input
# order (PROC SQL's sort for ORDER BY, GROUP BY and the inputs of its merge
# joins; PROC SORT NOEQUALS).
#
# That sort is an in-place heapsort over the rows in their input order: the
# heap is built bottom-up (sift-down from the last parent to the root), then
# the root is swapped with the last element of the heap and sifted down, until
# one element is left.  A sift-down takes the left child unless the right one
# has a strictly greater key, and swaps with the child when the child's key is
# greater than or equal to the parent's (rows of equal keys are swapped).  The
# keys alone are compared, so the order of rows of equal keys follows from the
# positions of the rows.
#
# The exact heapsort kernel and its small-data limit live in sasonr.functions
# (sort_heap_exact(), sort_heap_perm_ranks(), sort_heap_small_max).

# The heapsort permutation of rows whose stable sort is `o` (a permutation of
# 1..n) and whose equality of keys is that of the rows of the key frame `kc`
# (equal rows: equal keys, sql_key_cols()).  Without rows of equal keys it is
# `o` itself.
sort_heap_perm <- function(o, kc) {
  n <- length(o)
  if (n < 2L) {
    return(o)
  }
  g <- vctrs::vec_group_id(kc)
  if (attr(g, "n") == n) {
    return(o)
  }
  gs <- g[o]
  brk <- c(TRUE, gs[-1L] != gs[-n])
  r <- integer(n)
  r[o] <- cumsum(brk)
  sort_heap_perm_ranks(r)
}

# Do rows of equal keys (key frame `kc`, sql_key_cols()) exist?
sort_has_ties <- function(kc) {
  vctrs::vec_unique_count(kc) < vctrs::vec_size(kc)
}

# The width in bytes of a row of the columns `cols` (a data frame or a list of
# vectors) with their lengths `lens` (NULL: 8 for a number, the longest value
# for a character column).
sort_row_width <- function(cols, lens = NULL) {
  w <- 0
  for (k in seq_along(cols)) {
    len <- lens[[k]]
    if (is.null(len) || is.na(len)) {
      x <- cols[[k]]
      len <- if (is.character(x)) max(c(1L, nchar(x, type = "bytes")), na.rm = TRUE) else 8
    }
    w <- w + as.double(len)
  }
  w
}
