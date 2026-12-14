# The node table: a flat, columnar view of the DATA step AST (spec 17).
#
# One row per node (statements and expressions in one table), rows in
# pre-order: a node before its children, children in source order, so that the
# subtree of row i is the row range [i, i + size[i]).  The columns:
#
#   parent     parent row, 0 for a root (a statement of the step)
#   root       the root the row belongs to (index into the step's statements)
#   depth      nesting level, 1 for a root
#   slot       the field of the parent that holds the node ("lhs", "args",
#              "body", ...); NA for a root
#   pos        position inside a list-valued slot (call arguments, DO body),
#              0 when the slot holds one node; the statement index for a root
#   size       number of rows in the subtree
#   is_stmt    TRUE for a statement row, FALSE for an expression row
#   kind       the statement's `stmt` or the expression's `node`
#   line, col  source position (macro-resolved; the node's own fields, else
#              its span)
#   tok_first, tok_last
#              the node's token span (NA when the node carries none)
#   name       the node's `name` when it is one string, else NA
#   num        the value of a `num` node, else NA
#   str        the value of a `str` node, else NA
#   node       the list node itself (shared with the list AST, not copied):
#              the payload that has no column (`of` variable lists, PUT items,
#              format specifications ...)
#
# A child is a field that holds a node, or an unnamed list of nodes; nodes
# nested deeper in a payload (SELECT WHEN groups, iterative DO specifications,
# method arguments) have no rows of their own yet.
#
# The list AST stays the parser's result; the table is built from it once per
# step (spec 17 section 12) and is immutable; facts computed by passes are
# vectors keyed by row.  Storage: a named list of equal-length vectors, class
# "sasonr_ast_table".
#
# ast_table_build() takes the tree a level at a time: all nodes of one depth
# with a fixed number of vectorised calls (lapply/vapply over primitives, no R
# closure per node), so its cost is linear in the nodes plus a small constant
# per level; no recursion.

ast_table_empty <- function() {
  structure(
    list(
      id = integer(),
      parent = integer(),
      root = integer(),
      depth = integer(),
      slot = character(),
      pos = integer(),
      size = integer(),
      is_stmt = logical(),
      kind = character(),
      line = integer(),
      col = integer(),
      tok_first = integer(),
      tok_last = integer(),
      name = character(),
      num = double(),
      str = character(),
      node = list()
    ),
    n_roots = 0L,
    class = "sasonr_ast_table"
  )
}

# Is each element of the list `v` a node (a list with a character `stmt` or
# `node` field)?
ast_are_nodes <- function(v) {
  out <- vapply(v, is.list, NA)
  if (any(out)) {
    w <- v[out]
    out[out] <- vapply(lapply(w, .subset2, "stmt"), is.character, NA) |
      vapply(lapply(w, .subset2, "node"), is.character, NA)
  }
  out
}

# One numeric field of every node: the value when it is a single number, else
# NA.
# With na_if_bad = FALSE: a list, NULL where the field is not a single number
# (so that the caller can fill those from elsewhere).
ast_num_field <- function(nodes, field, ok = TRUE, na_if_bad = TRUE) {
  v <- lapply(nodes, .subset2, field)
  ok <- ok & lengths(v) == 1L & vapply(v, is.numeric, NA)
  if (!na_if_bad) {
    v[!ok] <- list(NULL)
    return(v)
  }
  out <- rep(NA_real_, length(nodes))
  out[ok] <- unlist(v[ok], use.names = FALSE)
  out
}

ast_chr_field <- function(nodes, field, ok = TRUE) {
  v <- lapply(nodes, .subset2, field)
  ok <- ok & lengths(v) == 1L & vapply(v, is.character, NA)
  out <- rep(NA_character_, length(nodes))
  out[ok] <- unlist(v[ok], use.names = FALSE)
  out
}

ast_table_build <- function(roots) {
  n0 <- length(roots)
  if (!n0) {
    return(ast_table_empty())
  }
  roots <- unname(roots)
  # per level (breadth first); a level's rows are ordered by parent, then by
  # position among the parent's children
  lv <- list()
  nodes <- roots
  par <- integer(n0)
  slot <- rep(NA_character_, n0)
  pos <- seq_len(n0)
  off <- 0L
  L <- 0L
  repeat {
    k <- length(nodes)
    if (!k) {
      break
    }
    L <- L + 1L
    ids <- off + seq_len(k)
    st <- lapply(nodes, .subset2, "stmt")
    is_stmt <- vapply(st, is.character, NA)
    kd <- st
    kd[!is_stmt] <- lapply(nodes[!is_stmt], .subset2, "node")
    k1 <- lengths(kd) == 1L
    kind <- rep(NA_character_, k)
    kind[k1] <- as.character(unlist(kd[k1], use.names = FALSE))
    # the span: c(tok, tok_end, line, col, end_line, end_col)
    span <- lapply(nodes, .subset2, "span")
    sl <- lengths(span)
    tok_first <- tok_last <- sp_line <- sp_col <- rep(NA_real_, k)
    if (any(sl > 0L)) {
      hs <- which(sl > 0L)
      u <- unlist(span[hs])
      un <- names(u)
      g <- rep(hs, sl[hs])
      # `span[["line"]]` takes the first element of that name
      pick <- function(field) {
        w <- which(un == field)
        w <- w[!duplicated(g[w])]
        out <- rep(NA_real_, k)
        out[g[w]] <- u[w]
        out
      }
      tok_first <- pick("tok")
      tok_last <- pick("tok_end")
      sp_line <- pick("line")
      sp_col <- pick("col")
    }
    line <- ast_num_field(nodes, "line", na_if_bad = FALSE)
    col <- ast_num_field(nodes, "col", na_if_bad = FALSE)
    w <- vapply(line, is.null, NA)
    line[w] <- sp_line[w]
    w <- vapply(col, is.null, NA)
    col[w] <- sp_col[w]
    line <- unlist(line, use.names = FALSE)
    col <- unlist(col, use.names = FALSE)
    is_num <- kind %in% "num"
    is_str <- kind %in% "str"
    lv[[L]] <- list(
      nodes = nodes,
      parent = par,
      slot = slot,
      pos = pos,
      is_stmt = is_stmt,
      kind = kind,
      line = line,
      col = col,
      tok_first = tok_first,
      tok_last = tok_last,
      name = ast_chr_field(nodes, "name"),
      num = if (any(is_num)) ast_num_field(nodes, "value", is_num) else rep(NA_real_, k),
      str = if (any(is_str)) ast_chr_field(nodes, "value", is_str) else rep(NA_character_, k)
    )

    # children: every field of every node of the level at once
    un <- lapply(nodes, unclass)
    nf <- lengths(un)
    fv <- do.call(c, un)
    fn <- names(fv)
    if (is.null(fn)) {
      fn <- character(length(fv))
    }
    names(fv) <- NULL
    owner <- rep(ids, nf)
    cand <- which(vapply(fv, is.list, NA) & nzchar(fn))
    off <- off + k
    if (!length(cand)) {
      nodes <- list()
      next
    }
    isnode <- ast_are_nodes(fv[cand])
    one <- cand[isnode]
    lst <- cand[!isnode]
    if (length(lst)) {
      # unnamed, attribute-free, non-empty lists whose elements are all nodes
      lst <- lst[lengths(lapply(fv[lst], attributes)) == 0L]
    }
    if (length(lst)) {
      ll <- lengths(fv[lst])
      lst <- lst[ll > 0L]
      ll <- ll[ll > 0L]
    }
    if (length(lst)) {
      el <- do.call(c, fv[lst])
      g <- rep(seq_along(lst), ll)
      bad <- unique(g[!ast_are_nodes(el)])
      if (length(bad)) {
        keep <- !g %in% bad
        el <- el[keep]
        g <- g[keep]
        lst <- lst[-bad]
        ll <- ll[-bad]
      }
    } else {
      el <- list()
      ll <- integer()
    }
    # children in field order, list elements in order
    c_field <- c(one, rep(lst, ll))
    c_pos <- c(integer(length(one)), sequence(ll))
    o <- order(c_field, c_pos, method = "radix")
    nodes <- c(fv[one], el)[o]
    par <- owner[c_field][o]
    slot <- fn[c_field][o]
    pos <- c_pos[o]
  }

  n <- off
  col_of <- function(f) unlist(lapply(lv, .subset2, f), use.names = FALSE)
  parent <- col_of("parent")
  depth <- rep(seq_len(L), lengths(lapply(lv, .subset2, "parent")))
  # subtree sizes, deepest level first (a level's rows are ordered by parent)
  size <- rep(1L, n)
  lv_ids <- split(seq_len(n), depth)
  for (l in rev(seq_len(L))[-L]) {
    ids <- lv_ids[[l]]
    p <- parent[ids]
    cs <- cumsum(size[ids])
    last <- c(p[-1L] != p[-length(p)], TRUE)
    tot <- cs[last]
    size[p[last]] <- size[p[last]] + tot - c(0L, tot[-length(tot)])
  }
  # pre-order ranks, top level first
  pre <- integer(n)
  r <- lv_ids[[1L]]
  pre[r] <- cumsum(size[r]) - size[r] + 1L
  root <- integer(n)
  root[r] <- seq_len(n0)
  for (l in seq_len(L)[-1L]) {
    ids <- lv_ids[[l]]
    p <- parent[ids]
    sz <- size[ids]
    cs <- cumsum(sz)
    first <- c(TRUE, p[-1L] != p[-length(p)])
    base <- (cs - sz)[first]
    pre[ids] <- pre[p] + 1L + (cs - sz - base[cumsum(first)])
    root[ids] <- root[p]
  }
  ord <- integer(n)
  ord[pre] <- seq_len(n)
  parent <- parent[ord]
  parent[parent > 0L] <- pre[parent[parent > 0L]]
  structure(
    list(
      id = seq_len(n),
      parent = parent,
      root = root[ord],
      depth = depth[ord],
      slot = col_of("slot")[ord],
      pos = as.integer(col_of("pos"))[ord],
      size = size[ord],
      is_stmt = col_of("is_stmt")[ord],
      kind = col_of("kind")[ord],
      line = as.integer(col_of("line"))[ord],
      col = as.integer(col_of("col"))[ord],
      tok_first = as.integer(col_of("tok_first"))[ord],
      tok_last = as.integer(col_of("tok_last"))[ord],
      name = col_of("name")[ord],
      num = col_of("num")[ord],
      str = col_of("str")[ord],
      node = unlist(lapply(lv, .subset2, "nodes"), recursive = FALSE, use.names = FALSE)[ord]
    ),
    n_roots = n0,
    class = "sasonr_ast_table"
  )
}

# The parser's table (spec 17 section 11) ----------------------------------
#
# parse_data_step() hands every statement to ast_stmt_rows() once it is
# complete (after stmt_span(), so that the rewrites the parser makes while it
# builds a statement, node_span() and compare -> chain, are over); the rows of
# all statements become the step's table in ast_table_finish().  The child
# fields come from a per-kind registry instead of a scan of every field, and
# nodes nested in payloads get rows of their own through wrapper rows:
#
#   when        a SELECT WHEN group (children: values, body: its statement)
#   while_until the WHILE/UNTIL of a DO (child: cond)
#   arg         a method or DECLARE argument (child: value)
#   item        a PUT or INPUT item (child: v)
#   group       a RETAIN group (children: init)
#   dataset     a data set of SET/MERGE/... (child: where, from options$where)
#   of_item     an item of an OF list (no children)
#
# Wrapper rows have is_stmt FALSE and carry the wrapper list in `node`.
# Kinds missing from the registry (statements without expressions: KEEP, BY,
# OUTPUT ...) fall back to the field scan of ast_table_build(), so that a new
# statement form is never left without rows.

# One slot: the field (a path of two names for options$where), its shape
# ("one" node, "list" of nodes, "wrap1" one wrapper, "wrapn" a list of
# wrappers) and the wrapper kind.
ast_slot <- function(f, type = "one", w = NA_character_) {
  list(f = f, type = type, w = w)
}

ast_slot_reg <- local({
  one <- function(...) lapply(c(...), ast_slot)
  lhs_rhs <- one("lhs", "rhs")
  reg <- list(
    # expressions
    unary = one("arg"),
    binary = lhs_rhs,
    compare = lhs_rhs,
    contains = lhs_rhs,
    like = lhs_rhs,
    between = one("lhs", "lo", "hi"),
    "in" = list(ast_slot("lhs"), ast_slot("items", "list")),
    is_missing = one("lhs"),
    chain = list(ast_slot("args", "list")),
    call = list(ast_slot("args", "list")),
    array_ref = list(ast_slot("index", "list")),
    method = list(ast_slot("args", "wrapn", "arg")),
    of = list(ast_slot("items", "wrapn", "of_item")),
    var = list(),
    num = list(),
    str = list(),
    missing = list(),
    omitted = list(),
    range = list(),
    obj_attr = list(),
    # statements
    assign = one("target", "value"),
    sum = one("target", "value"),
    "if" = one("cond", "then", "else"),
    subset_if = one("cond"),
    where = one("cond"),
    substr_assign = one("pos", "len", "value"),
    do = list(
      ast_slot("from"),
      ast_slot("to"),
      ast_slot("by"),
      ast_slot("cond"),
      ast_slot("values", "list"),
      ast_slot("while_until", "wrap1", "while_until"),
      ast_slot("body", "list")
    ),
    select = list(
      ast_slot("expr"),
      ast_slot("whens", "wrapn", "when"),
      ast_slot("otherwise")
    ),
    array = list(ast_slot("init", "list")),
    declare = list(ast_slot("args", "wrapn", "arg")),
    input = list(ast_slot("items", "wrapn", "item")),
    put = list(ast_slot("items", "wrapn", "item")),
    retain = list(ast_slot("groups", "wrapn", "group")),
    set = list(ast_slot("datasets", "wrapn", "dataset")),
    # wrappers
    when = list(ast_slot("values", "list"), ast_slot("body", "list")),
    while_until = one("cond"),
    arg = one("value"),
    item = one("v"),
    group = list(ast_slot("init", "list")),
    dataset = list(ast_slot(c("options", "where"))),
    of_item = list()
  )
  # the "method" statement (`h.add();`) holds its call
  reg$method_stmt <- one("call")
  # with the first field names, to put the slots into the node's field order
  reg <- lapply(reg, function(ent) {
    list(ent = ent, f1 = vapply(ent, function(e) e$f[1L], ""))
  })
  list2env(reg, parent = emptyenv())
})

ast_is_node1 <- function(x) {
  is.list(x) && (is.character(.subset2(x, "stmt")) || is.character(.subset2(x, "node")))
}

# The rows of one statement, in pre-order: a list of column vectors with
# local parent indices (0 for the statement).  `deep = FALSE` leaves out the
# wrapper rows (the field scan's table, for checks).
ast_stmt_rows <- function(s, deep = TRUE) {
  reg <- ast_slot_reg
  cap <- 64L
  nodes <- vector("list", cap)
  par <- dep <- pos <- integer(cap)
  slot <- kind <- character(cap)
  isst <- logical(cap)
  # pending nodes (a stack; children pushed last to first)
  q_x <- list(s)
  q_p <- 0L
  q_s <- NA_character_
  q_o <- 0L
  q_d <- 1L
  q_w <- NA_character_
  top <- 1L
  n <- 0L
  while (top > 0L) {
    x <- q_x[[top]]
    w <- q_w[top]
    n <- n + 1L
    if (n > cap) {
      cap <- 2L * cap
      length(nodes) <- cap
      length(par) <- length(dep) <- length(pos) <- cap
      length(slot) <- length(kind) <- length(isst) <- cap
    }
    nodes[n] <- list(x)
    par[n] <- q_p[top]
    slot[n] <- q_s[top]
    pos[n] <- q_o[top]
    d <- q_d[top]
    dep[n] <- d
    top <- top - 1L
    if (is.na(w)) {
      k <- .subset2(x, "stmt")
      st <- is.character(k)
      if (!st) {
        k <- .subset2(x, "node")
      }
      k <- if (length(k) == 1L) as.character(k) else NA_character_
      isst[n] <- st
      rk <- if (st && identical(k, "method")) "method_stmt" else k
    } else {
      k <- rk <- w
      isst[n] <- FALSE
    }
    kind[n] <- k
    re <- if (!is.na(rk)) reg[[rk]]
    # children of this node: (value, slot, pos, wrapper kind)
    c_x <- list()
    c_s <- character()
    c_o <- integer()
    c_w <- character()
    if (is.null(re)) {
      # not in the registry: every named field holding a node or a list of
      # nodes (ast_table_build())
      fn <- names(x)
      for (i in seq_along(x)) {
        v <- .subset2(x, i)
        if (!is.list(v) || !nzchar(fn[i])) {
          next
        }
        if (ast_is_node1(v)) {
          c_x[[length(c_x) + 1L]] <- v
          c_s <- c(c_s, fn[i])
          c_o <- c(c_o, 0L)
          c_w <- c(c_w, NA_character_)
        } else if (length(v) && is.null(attributes(v)) && all(vapply(v, ast_is_node1, NA))) {
          c_x <- c(c_x, v)
          c_s <- c(c_s, rep(fn[i], length(v)))
          c_o <- c(c_o, seq_along(v))
          c_w <- c(c_w, rep(NA_character_, length(v)))
        }
      }
    } else if (length(re$f1)) {
      ent <- re$ent
      if (length(ent) > 1L) {
        ent <- ent[order(match(re$f1, names(x)), na.last = NA)]
      }
      for (e in ent) {
        f <- e$f
        if (length(f) == 2L) {
          if (!deep) {
            next
          }
          v <- .subset2(x, f[1L])
          v <- if (is.list(v)) .subset2(v, f[2L])
          f <- f[2L]
        } else {
          v <- .subset2(x, f)
        }
        if (!is.list(v) || !length(v)) {
          next
        }
        ty <- e$type
        if (ty == "list" && ast_is_node1(v)) {
          # a list slot holding one node (a WHEN group's statement)
          ty <- "one"
        }
        switch(
          ty,
          one = if (ast_is_node1(v)) {
            c_x[[length(c_x) + 1L]] <- v
            c_s <- c(c_s, f)
            c_o <- c(c_o, 0L)
            c_w <- c(c_w, NA_character_)
          },
          list = if (is.null(attributes(v)) && all(vapply(v, ast_is_node1, NA))) {
            c_x <- c(c_x, v)
            c_s <- c(c_s, rep(f, length(v)))
            c_o <- c(c_o, seq_along(v))
            c_w <- c(c_w, rep(NA_character_, length(v)))
          },
          wrap1 = if (deep) {
            c_x[[length(c_x) + 1L]] <- v
            c_s <- c(c_s, f)
            c_o <- c(c_o, 0L)
            c_w <- c(c_w, e$w)
          },
          wrapn = if (deep) {
            c_x <- c(c_x, v)
            c_s <- c(c_s, rep(f, length(v)))
            c_o <- c(c_o, seq_along(v))
            c_w <- c(c_w, rep(e$w, length(v)))
          }
        )
      }
    }
    nc <- length(c_x)
    if (nc) {
      r <- nc:1
      at <- top + seq_len(nc)
      q_x[at] <- c_x[r]
      q_p[at] <- n
      q_s[at] <- c_s[r]
      q_o[at] <- c_o[r]
      q_d[at] <- d + 1L
      q_w[at] <- c_w[r]
      top <- top + nc
    }
  }
  s1 <- seq_len(n)
  list(
    node = nodes[s1],
    parent = par[s1],
    slot = slot[s1],
    pos = pos[s1],
    depth = dep[s1],
    kind = kind[s1],
    is_stmt = isst[s1]
  )
}

# The node columns of `nodes` (ast_table_build()): line, col, token span,
# name, num, str.
ast_node_columns <- function(nodes, kind) {
  k <- length(nodes)
  span <- lapply(nodes, .subset2, "span")
  sl <- lengths(span)
  tok_first <- tok_last <- sp_line <- sp_col <- rep(NA_real_, k)
  if (any(sl > 0L)) {
    hs <- which(sl > 0L)
    u <- unlist(span[hs])
    un <- names(u)
    g <- rep(hs, sl[hs])
    pick <- function(field) {
      w <- which(un == field)
      w <- w[!duplicated(g[w])]
      out <- rep(NA_real_, k)
      out[g[w]] <- u[w]
      out
    }
    tok_first <- pick("tok")
    tok_last <- pick("tok_end")
    sp_line <- pick("line")
    sp_col <- pick("col")
  }
  line <- ast_num_field(nodes, "line", na_if_bad = FALSE)
  col <- ast_num_field(nodes, "col", na_if_bad = FALSE)
  w <- vapply(line, is.null, NA)
  line[w] <- sp_line[w]
  w <- vapply(col, is.null, NA)
  col[w] <- sp_col[w]
  is_num <- kind %in% "num"
  is_str <- kind %in% "str"
  list(
    line = as.integer(unlist(line, use.names = FALSE)),
    col = as.integer(unlist(col, use.names = FALSE)),
    tok_first = as.integer(tok_first),
    tok_last = as.integer(tok_last),
    name = ast_chr_field(nodes, "name"),
    num = if (any(is_num)) ast_num_field(nodes, "value", is_num) else rep(NA_real_, k),
    str = if (any(is_str)) ast_chr_field(nodes, "value", is_str) else rep(NA_character_, k)
  )
}

# The step's table from the rows of its statements (ast_stmt_rows(), or a
# batch of statements of the compiled parser: several roots, parent 0).
ast_table_finish <- function(chunks) {
  if (!length(chunks)) {
    return(ast_table_empty())
  }
  col_of <- function(f) unlist(lapply(chunks, .subset2, f), use.names = FALSE)
  len <- lengths(lapply(chunks, .subset2, "parent"))
  n <- sum(len)
  off <- rep(cumsum(len) - len, len)
  parent <- col_of("parent")
  inner <- parent > 0L
  parent[inner] <- parent[inner] + off[inner]
  n0 <- n - sum(inner)
  pos <- col_of("pos")
  pos[!inner] <- seq_len(n0)
  size <- rep(1L, n)
  for (i in rev(which(inner))) {
    size[parent[i]] <- size[parent[i]] + size[i]
  }
  nodes <- unlist(lapply(chunks, .subset2, "node"), recursive = FALSE, use.names = FALSE)
  kind <- col_of("kind")
  # the compiled parser's chunks carry their node columns; the others are
  # read from the nodes
  pre <- vapply(chunks, function(ch) !is.null(.subset2(ch, "cols")), NA)
  if (!any(pre)) {
    cols <- ast_node_columns(nodes, kind)
  } else {
    rr <- rep(pre, len)
    cols <- lapply(
      stats::setNames(nm = c("line", "col", "tok_first", "tok_last", "name", "num", "str")),
      function(f) {
        unlist(lapply(lapply(chunks[pre], .subset2, "cols"), .subset2, f), use.names = FALSE)
      }
    )
    if (!all(pre)) {
      other <- ast_node_columns(nodes[!rr], kind[!rr])
      for (f in names(cols)) {
        v <- vector(typeof(other[[f]]), n)
        v[rr] <- cols[[f]]
        v[!rr] <- other[[f]]
        cols[[f]] <- v
      }
    }
  }
  structure(
    list(
      id = seq_len(n),
      parent = parent,
      root = cumsum(!inner),
      depth = col_of("depth"),
      slot = col_of("slot"),
      pos = pos,
      size = size,
      is_stmt = col_of("is_stmt"),
      kind = kind,
      line = cols$line,
      col = cols$col,
      tok_first = cols$tok_first,
      tok_last = cols$tok_last,
      name = cols$name,
      num = cols$num,
      str = cols$str,
      node = nodes
    ),
    n_roots = n0,
    class = "sasonr_ast_table"
  )
}
