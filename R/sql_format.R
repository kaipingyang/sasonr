# The layout of the SQL text of a script (sas_proc_sql(r"(...)"), spec 20):
# the statements as the user wrote them, one clause per line.
# - Each token keeps the text it has in the program (keyword case,
#   identifiers, literals as quoted, comments after it); the blanks between
#   two tokens become one blank (none where the program has none).
# - A query puts each clause on a line of its own: SELECT, INTO, FROM, each
#   join (ON on the next line, indented 2), WHERE, GROUP BY, HAVING, ORDER BY,
#   and the set operators (UNION, EXCEPT, INTERSECT, OUTER UNION).
# - A clause wider than the line (width 80) breaks: a list (SELECT, GROUP BY,
#   ORDER BY) puts each item on a line of its own, indented 2; a condition
#   (WHERE, ON, HAVING) breaks before each AND / OR at its top level.
# - A query in parentheses that does not fit on its line is laid out on the
#   lines after `(`, indented 2, with `)` at the start of the line after it.
# The layout is the same program: the laid-out text lexes to the same tokens
# (checked on every call) and so parses to the same statements (positions
# aside; the tests compare the parse trees); text that does not lex or
# check keeps its own layout.

sql_layout_width <- 80L

#' The SQL text of a script laid out one clause per line
#' @param sql One string of SQL statements (each ending with `;`).
#' @return The laid-out text, or `sql` itself when it cannot be laid out.
#' @noRd
sql_layout <- function(sql) {
  out <- tryCatch(sql_layout_text(sql), error = function(e) NULL)
  if (is.null(out) || !sql_layout_same_tokens(sql, out)) sql else out
}

# The check on every call: the laid-out text lexes to the same tokens (only
# the blanks between them and their lines differ, so the parser reads the
# same statements). The unit tests compare the parse trees
# (sql_layout_same()).
sql_layout_same_tokens <- function(a, b) {
  ta <- tryCatch(sas_lex(a), error = function(e) NULL)
  tb <- tryCatch(sas_lex(b), error = function(e) NULL)
  !is.null(ta) && !is.null(tb) && identical(ta$type, tb$type) && identical(ta$value, tb$value)
}

# The statements of `a` and `b` are the same (their parse trees without the
# source positions).
sql_layout_same <- function(a, b) {
  pa <- tryCatch(sql_layout_tree(a), error = function(e) NULL)
  pb <- tryCatch(sql_layout_tree(b), error = function(e) NULL)
  !is.null(pa) && identical(pa, pb)
}

sql_layout_tree <- function(sql) {
  p <- new_parser(sas_lex(paste0("proc sql;\n", sql, "\nquit;")))
  p$resolved <- TRUE
  res <- parse_sql_block(p)
  sql_strip_pos(res$steps)
}

sql_pos_fields <- c("line", "col", "end_line", "end_col", "span", "lines", "at", "pos", "text_line")

sql_strip_pos <- function(x) {
  if (!is.list(x)) {
    return(x)
  }
  if (!is.null(names(x))) {
    x <- x[!names(x) %in% sql_pos_fields]
  }
  attrs <- attributes(x)
  out <- lapply(x, sql_strip_pos)
  attributes(out) <- attrs[setdiff(names(attrs), sql_pos_fields)]
  out
}

# ---- tokens ---------------------------------------------------------------

# The tokens of `sql` with the text each has in the program: `text` (the
# token, a quoted literal with its quotes), `com` (comments after it, one
# string) and `gap` (blanks before it in the program).
sql_layout_tokens <- function(sql) {
  tok <- sas_lex(sql)
  if (!nrow(tok)) {
    return(NULL)
  }
  lines <- strsplit(sql, "\n", fixed = TRUE)[[1]]
  start <- c(0L, cumsum(nchar(lines) + 1L))
  off <- start[tok$line] + tok$col
  n <- nrow(tok)
  end <- c(off[-1] - 1L, nchar(sql))
  lead <- if (off[1] > 1L) substr(sql, 1L, off[1] - 1L) else ""
  com_re <- "/\\*[\\s\\S]*?\\*/"
  lead_com <- regmatches(lead, gregexpr(com_re, lead, perl = TRUE))[[1]]
  if (nzchar(trimws(gsub(com_re, "", lead, perl = TRUE)))) {
    stop("text before the first token that is not a comment")
  }
  # each token's text up to the next token, cut into the token and what
  # follows it (blanks and comments), vectorised over the tokens
  span <- substring(sql, off, end)
  k <- regexpr("[[:space:]]|/\\*", span)
  k <- ifelse(k < 0L, nchar(span), k - 1L)
  quoted <- which(substr(span, 1L, 1L) %in% c("'", "\""))
  for (i in quoted) {
    k[i] <- sql_token_end(span[i])
  }
  text <- substr(span, 1L, k)
  rest <- substring(span, k + 1L)
  com <- character(n)
  hc <- grepl("/*", rest, fixed = TRUE)
  if (any(hc)) {
    com[hc] <- vapply(
      regmatches(rest[hc], gregexpr(com_re, rest[hc], perl = TRUE)),
      paste,
      "",
      collapse = " "
    )
  }
  resid <- rest
  resid[hc] <- gsub(com_re, "", rest[hc], perl = TRUE)
  if (any(nzchar(trimws(resid)))) {
    stop("text between tokens that is not a comment")
  }
  gap <- c(FALSE, grepl("[[:space:]]$", rest[-n]))
  out <- data.frame(
    type = tok$type,
    low = tolower(tok$value),
    text = text,
    com = com,
    gap = gap,
    stringsAsFactors = FALSE
  )
  # computed once: the token with its comments, the paren depth before it
  out$piece <- ifelse(nzchar(com), paste0(text, " ", com), text)
  out$depth <- cumsum(c(0L, (tok$type == "lparen") - (tok$type == "rparen")))[seq_len(n)]
  out$tight <- tok$type %in% c("comma", "rparen")
  attr(out, "lead") <- lead_com
  out
}

# The length of the token at the start of `span`: a quoted literal to its
# closing quote (doubled quotes inside) and its suffix letters, else up to
# the first blank or comment.
sql_token_end <- function(span) {
  q <- substr(span, 1L, 1L)
  if (q %in% c("'", "\"")) {
    ch <- strsplit(span, "", fixed = TRUE)[[1]]
    i <- 2L
    while (i <= length(ch)) {
      if (ch[i] == q) {
        if (i < length(ch) && ch[i + 1L] == q) {
          i <- i + 2L
          next
        }
        break
      }
      i <- i + 1L
    }
    while (i < length(ch) && grepl("[A-Za-z]", ch[i + 1L])) {
      i <- i + 1L
    }
    return(i)
  }
  m <- regexpr("[[:space:]]|/\\*", span)
  if (m < 0) nchar(span) else m - 1L
}

# ---- layout ---------------------------------------------------------------

sql_layout_text <- function(sql) {
  tk <- sql_layout_tokens(sql)
  if (is.null(tk)) {
    return(sql)
  }
  semi <- which(tk$type == "semi")
  if (!length(semi) || semi[length(semi)] != nrow(tk)) {
    stop("a statement without its semicolon")
  }
  from <- c(1L, semi[-length(semi)] + 1L)
  # comments before the first statement, each on a line of its own
  out <- attr(tk, "lead") %||% character()
  for (s in seq_along(semi)) {
    idx <- seq.int(from[s], semi[s] - 1L)
    lines <- if (length(idx)) sql_lay_query(tk, idx, 0L) else ""
    n <- length(lines)
    semi_txt <- paste0(";", if (nzchar(tk$com[semi[s]])) paste0(" ", tk$com[semi[s]]))
    lines[n] <- paste0(lines[n], semi_txt)
    out <- c(out, lines)
  }
  paste(out, collapse = "\n")
}

# The text of tokens `idx` on one line.
sql_flat <- function(tk, idx) {
  if (!length(idx)) {
    return("")
  }
  # (a blank after a comment, except before a comma or a closing parenthesis)
  nx <- idx[-1]
  sep <- c("", ifelse(tk$gap[nx] | (nzchar(tk$com[idx[-length(idx)]]) & !tk$tight[nx]), " ", ""))
  paste0(sep, tk$piece[idx], collapse = "")
}

# The paren depth of each token of `idx`, relative to the first (the depth
# before the token).
sql_depth <- function(tk, idx) {
  tk$depth[idx] - tk$depth[idx[1]]
}

sql_join_words <- c("inner", "left", "right", "full", "cross", "natural", "join")
sql_setops <- c("union", "except", "intersect", "outer")

# The positions (in `idx`) where a clause starts, at depth 0 of the query.
sql_clause_starts <- function(tk, idx) {
  d <- sql_depth(tk, idx)
  low <- tk$low[idx]
  nm <- tk$type[idx] == "name"
  nxt <- c(low[-1], "")
  prv <- c("", low[-length(low)])
  in_select <- FALSE
  starts <- integer()
  for (k in seq_along(idx)) {
    if (d[k] != 0L || !nm[k]) {
      next
    }
    w <- low[k]
    hit <- FALSE
    if (w == "select") {
      hit <- TRUE
      in_select <- TRUE
    } else if (w %in% c("from", "where", "having")) {
      hit <- in_select
    } else if (w == "into") {
      hit <- in_select
    } else if (w %in% c("group", "order") && nxt[k] == "by") {
      hit <- in_select
    } else if (w %in% sql_setops) {
      hit <- !(w == "outer" && nxt[k] != "union") && !(prv[k] %in% sql_setops)
      if (hit) in_select <- FALSE
    } else if (w %in% sql_join_words && in_select) {
      # the first word of a join (`left outer join`, `natural join`)
      hit <- !(prv[k] %in% c(sql_join_words, "outer")) && sql_is_join(low, k)
    } else if (w == "on" && in_select) {
      hit <- TRUE
    } else if (w %in% c("values", "set") && low[1] %in% c("insert", "update")) {
      hit <- TRUE
    }
    if (hit) starts <- c(starts, k)
  }
  starts
}

sql_is_join <- function(low, k) {
  j <- k
  while (j <= length(low) && low[j] %in% c(sql_join_words, "outer")) {
    if (low[j] == "join") {
      return(TRUE)
    }
    j <- j + 1L
  }
  FALSE
}

# The lines of the query (or statement) of tokens `idx`, at indentation
# `ind`.
sql_lay_query <- function(tk, idx, ind) {
  st <- sql_clause_starts(tk, idx)
  if (!length(st) || st[1] != 1L) {
    st <- c(1L, st)
  }
  ends <- c(st[-1] - 1L, length(idx))
  out <- character()
  for (c in seq_along(st)) {
    cl <- idx[st[c]:ends[c]]
    extra <- if (tk$low[cl[1]] == "on") 2L else 0L
    out <- c(out, sql_lay_clause(tk, cl, ind + extra))
  }
  out
}

# The keyword tokens that start a clause (`group by`, `left outer join`).
sql_head_len <- function(tk, cl) {
  w <- tk$low[cl]
  if (w[1] %in% c("group", "order")) {
    return(2L)
  }
  if (w[1] %in% c(sql_join_words, "outer")) {
    k <- 1L
    while (k < length(w) && w[k] != "join") {
      k <- k + 1L
    }
    return(k)
  }
  if (w[1] == "outer" || (w[1] %in% sql_setops && length(w) > 1L && w[2] %in% c("all", "corr"))) {
    k <- 1L
    while (k < length(w) && w[k + 1L] %in% c("union", "all", "corr")) {
      k <- k + 1L
    }
    return(k)
  }
  if (w[1] == "select" && length(w) > 1L && w[2] == "distinct") {
    return(2L)
  }
  1L
}

# The lines of one clause at indentation `ind`.
sql_lay_clause <- function(tk, cl, ind) {
  pad <- strrep(" ", ind)
  flat <- sql_flat(tk, cl)
  if (ind + nchar(flat) <= sql_layout_width && !grepl("\n", flat, fixed = TRUE)) {
    return(paste0(pad, flat))
  }
  h <- min(sql_head_len(tk, cl), length(cl))
  head <- cl[seq_len(h)]
  body <- cl[-seq_len(h)]
  if (!length(body)) {
    return(paste0(pad, flat))
  }
  d <- sql_depth(tk, body)
  kw <- tk$low[cl[1]]
  if (kw %in% c("select", "group", "order")) {
    cut <- which(tk$type[body] == "comma" & d == 0L)
    pieces <- split(body, cumsum(seq_along(body) %in% (cut + 1L)))
    lines <- paste0(pad, sql_flat(tk, head))
    for (p in pieces) {
      lines <- c(lines, sql_lay_piece(tk, p, ind + 2L))
    }
    return(lines)
  }
  if (kw %in% c("where", "on", "having")) {
    cut <- which(tk$low[body] %in% c("and", "or") & tk$type[body] == "name" & d == 0L)
    pieces <- split(body, cumsum(seq_along(body) %in% cut))
    first <- sql_lay_piece(tk, c(head, pieces[[1]]), ind)
    rest <- unlist(lapply(pieces[-1], sql_lay_piece, tk = tk, ind = ind + 2L))
    return(c(first, rest))
  }
  sql_lay_piece(tk, cl, ind)
}

# The lines of a piece of a clause (an item, a condition): one line when it
# fits, else a query in parentheses inside it laid out below its `(`.
sql_lay_piece <- function(tk, p, ind) {
  pad <- strrep(" ", ind)
  flat <- sql_flat(tk, p)
  if (ind + nchar(flat) <= sql_layout_width) {
    return(paste0(pad, flat))
  }
  d <- sql_depth(tk, p)
  open <- which(tk$type[p] == "lparen" & d == 0L & c(tk$low[p][-1], "") == "select")
  if (!length(open)) {
    if (any(tk$low[p] == "case" & tk$type[p] == "name")) {
      return(sql_lay_case(tk, p, ind))
    }
    return(sql_lay_list(tk, p, ind))
  }
  o <- open[1]
  # (the depth before the `)` that closes it is 1)
  close <- o + which(d[-seq_len(o)] == 1L & tk$type[p][-seq_len(o)] == "rparen")[1]
  if (is.na(close)) {
    return(paste0(pad, flat))
  }
  before <- p[seq_len(o)]
  inner <- p[seq.int(o + 1L, close - 1L)]
  after <- p[seq.int(close, length(p))]
  c(
    paste0(pad, sql_flat(tk, before)),
    sql_lay_query(tk, inner, ind + 2L),
    sql_lay_piece(tk, after, ind)
  )
}

# A piece too wide for its line with a CASE expression in it: WHEN and ELSE
# on lines of their own (indented 2), END at the start of the line after
# them, the rest of the piece after it.
sql_lay_case <- function(tk, p, ind) {
  pad <- strrep(" ", ind)
  flat <- sql_flat(tk, p)
  d <- sql_depth(tk, p)
  low <- tk$low[p]
  nm <- tk$type[p] == "name"
  k <- which(nm & low == "case")[1]
  if (is.na(k)) {
    return(paste0(pad, flat))
  }
  # the END of this CASE (nested CASE expressions counted)
  lev <- 0L
  e <- NA_integer_
  for (j in seq.int(k, length(p))) {
    if (!nm[j] || d[j] != d[k]) {
      next
    }
    if (low[j] == "case") {
      lev <- lev + 1L
    }
    if (low[j] == "end") {
      lev <- lev - 1L
      if (lev == 0L) {
        e <- j
        break
      }
    }
  }
  if (is.na(e)) {
    return(paste0(pad, flat))
  }
  inner <- seq.int(k + 1L, e - 1L)
  cut <- inner[nm[inner] & low[inner] %in% c("when", "else") & d[inner] == d[k]]
  # (only the WHEN and ELSE of this CASE, not of one nested in it)
  lev <- 0L
  keep <- logical(length(cut))
  for (j in inner) {
    if (nm[j] && d[j] == d[k] && low[j] == "case") {
      lev <- lev + 1L
    }
    if (nm[j] && d[j] == d[k] && low[j] == "end") {
      lev <- lev - 1L
    }
    if (j %in% cut) keep[match(j, cut)] <- lev == 0L
  }
  cut <- cut[keep]
  if (!length(cut)) {
    return(paste0(pad, flat))
  }
  bounds <- c(cut, e)
  lines <- paste0(pad, sql_flat(tk, p[seq_len(cut[1] - 1L)]))
  for (b in seq_along(cut)) {
    lines <- c(lines, sql_lay_piece(tk, p[seq.int(bounds[b], bounds[b + 1L] - 1L)], ind + 2L))
  }
  c(lines, sql_lay_piece(tk, p[seq.int(e, length(p))], ind))
}

# A piece too wide for its line with a list in parentheses (the columns of
# CREATE TABLE, the values of INSERT, the arguments of a function): the
# items of the first such list on lines of their own, indented 2, `)` at the
# start of the line after them.
sql_lay_list <- function(tk, p, ind) {
  pad <- strrep(" ", ind)
  d <- sql_depth(tk, p)
  ty <- tk$type[p]
  for (o in which(ty == "lparen" & d == 0L)) {
    close <- o + which(d[-seq_len(o)] == 1L & ty[-seq_len(o)] == "rparen")[1]
    if (is.na(close) || close == o + 1L) {
      next
    }
    inner <- seq.int(o + 1L, close - 1L)
    cut <- inner[ty[inner] == "comma" & d[inner] == 1L]
    if (!length(cut)) {
      next
    }
    items <- split(p[inner], cumsum(inner %in% (cut + 1L)))
    lines <- paste0(pad, sql_flat(tk, p[seq_len(o)]))
    for (it in items) {
      lines <- c(lines, sql_lay_piece(tk, it, ind + 2L))
    }
    return(c(lines, sql_lay_piece(tk, p[seq.int(close, length(p))], ind)))
  }
  paste0(pad, sql_flat(tk, p))
}
