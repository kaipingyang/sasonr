# PROC REPORT R1: the render model and the listing (spec 14 R1 section 2,
# steps 7-8).
#
# layout_report() turns the table "Report" (report_compute()) into one
# `sasonr_render_table`: the heading rows (the heading of each printed item,
# split at the SPLIT= character and broken at the column width; HEADLINE
# and HEADSKIP rows), then one row per report row.  Cells:
#   part "head"     the heading of a column, its lines at the bottom
#   part "body"     a value of a detail or consolidated row
#   part "summary"  a value of a BREAK / RBREAK summary row (element Total)
#   part "line"     a rule (OL UL DOL DUL, HEADLINE) or a blank line (SKIP,
#                   HEADSKIP); these rows are `listing_only`
# The columns carry the field width (`lst_width`) and the blanks to their
# left (`space`, SPACING=).  The listing renderer reads only the model.

# The heading lines of one column of width `w`: split at `split`, each piece
# that is wider than the column broken into its words, a word wider than the
# column into pieces of `w` characters.  Two words that would fit on one
# line together are not covered (fail loud).
report_heading_lines <- function(h, w, split, line) {
  parts <- strsplit(h, split, fixed = TRUE)[[1L]]
  if (!length(parts)) {
    parts <- ""
  }
  # a piece after a split character loses one leading blank ("A|  B" prints
  # " B" on its second line); the first piece keeps its blanks
  if (length(parts) > 1L) {
    parts[-1L] <- sub("^ ", "", parts[-1L])
  }
  out <- character()
  for (pc in parts) {
    if (nchar(pc) <= w) {
      out <- c(out, pc)
      next
    }
    words <- strsplit(pc, " +")[[1L]]
    words <- words[nzchar(words)]
    nw <- nchar(words)
    if (length(words) > 1L && any(nw[-1L] + nw[-length(nw)] + 1L <= w)) {
      abort_unsupported("a PROC REPORT heading whose words wrap several to a line", line)
    }
    for (wd in words) {
      k <- nchar(wd)
      st <- seq(1L, k, by = w)
      out <- c(out, substring(wd, st, pmin(st + w - 1L, k)))
    }
  }
  out
}

# `dest`: only "listing" in R1.
layout_report <- function(tb, dest = "listing") {
  if (!identical(dest, "listing")) {
    abort_unsupported("PROC REPORT output to a destination other than LISTING")
  }
  a <- attr(tb, "report", exact = TRUE)
  shown <- which(!vapply(a$items, function(it) it$noprint, NA))
  if (!length(shown)) {
    abort_unsupported("a PROC REPORT step whose items are all NOPRINT", a$line)
  }
  its <- a$items[shown]
  nc <- length(shown)
  width <- vapply(its, `[[`, 1L, "width")
  space <- vapply(its, `[[`, 1L, "spacing")
  just <- vapply(its, `[[`, "", "just")
  # the heading rows
  heads <- if (a$noheader) {
    NULL
  } else {
    lapply(its, function(it) report_heading_lines(it$heading, it$width, a$split, it$line))
  }
  hn <- if (is.null(heads)) 0L else max(lengths(heads))
  extra <- c(if (a$headline && hn) "headline", if (a$headskip && hn) "headskip")
  nhead <- hn + length(extra)
  kind <- a$kind
  nb <- length(kind)
  nr <- nhead + nb
  # value texts: one cell per shown column and row; rows of rules and blank
  # lines hold one cell per column too (blank where the rule is absent)
  txt <- a$text[shown]
  valued <- a$valued[, shown, drop = FALSE]
  for (j in seq_len(nc)) {
    t <- txt[[j]]
    if (any(nchar(t) > width[j])) {
      abort_unsupported("a PROC REPORT value wider than its column", its[[j]]$line)
    }
    rl <- !is.na(a$rule)
    t[rl] <- ifelse(valued[rl, j], strrep(a$rule[rl], width[j]), "")
    t[kind == "skip"] <- ""
    txt[[j]] <- t
  }
  bpart <- ifelse(kind == "data", "body", ifelse(kind == "summary", "summary", "line"))
  body <- render_cells(
    r0 = rep(nhead + seq_len(nb), times = nc),
    c0 = rep(seq_len(nc), each = nb),
    part = rep(bpart, times = nc),
    value_chr = unlist(txt, use.names = FALSE),
    type = rep(ifelse(vapply(its, `[[`, NA, "char"), "char", "num"), each = nb),
    just = rep(just, each = nb),
    element = ifelse(rep(bpart, times = nc) == "summary", "Total", "Data")
  )
  body_lines <- body$value_chr
  head_cells <- NULL
  head_lines <- character()
  if (hn) {
    head_cells <- render_cells(
      r0 = rep(1L, nc),
      r1 = rep(hn, nc),
      c0 = seq_len(nc),
      part = "head",
      nline = lengths(heads),
      value_chr = vapply(heads, paste, "", collapse = "\n"),
      just = just,
      valign = "b",
      element = "Header"
    )
    head_lines <- unlist(heads, use.names = FALSE)
    for (k in seq_along(extra)) {
      r <- hn + k
      head_cells <- vctrs::vec_rbind(
        head_cells,
        render_cells(
          r0 = rep(r, nc),
          c0 = seq_len(nc),
          part = "line",
          value_chr = if (extra[k] == "headline") strrep("-", width) else "",
          element = "Header"
        )
      )
      head_lines <- c(head_lines, if (extra[k] == "headline") strrep("-", width) else rep("", nc))
    }
  }
  cells <- vctrs::vec_rbind(head_cells, body)
  rows <- render_rows(
    nr,
    part = c(rep("head", nhead), bpart),
    header = c(rep(TRUE, nhead), rep(FALSE, nb)),
    listing_only = c(rep(FALSE, hn), rep(TRUE, length(extra)), bpart == "line")
  )
  new_sasonr_render_table(
    nhead = nhead,
    nrowhead = 0L,
    cells = cells,
    lines = c(head_lines, body_lines),
    rows = rows,
    cols = render_cols(nc, lst_width = width, space = space),
    split = "none",
    frame = "print"
  )
}

# The listing of a PROC REPORT render table: each row a line, each column
# its `space` blanks and its field.  A HEADLINE rule runs under the headings
# and the blanks between them.
report_listing_render <- function(m, ls, ps, line = NULL) {
  cl <- m$cells
  mc <- m$cols
  nc <- nrow(mc)
  nr <- nrow(m$rows)
  w <- mc$lst_width
  sp <- mc$space
  if (sum(w + sp) > ls) {
    abort_unsupported("a PROC REPORT report wider than the line size", line)
  }
  lines <- render_cell_lines(m)
  grid <- matrix("", nr, nc)
  # `j` is recycled to the length of `t`: a heading cell pads all its lines
  pad <- function(t, wd, j) {
    n <- nchar(t)
    left <- rep_len(j == "l", length(t))
    ifelse(left, paste0(t, strrep(" ", wd - n)), paste0(strrep(" ", wd - n), t))
  }
  nh <- m$grid$nhead
  hd <- which(cl$part == "head")
  for (i in hd) {
    l <- lines[[i]]
    h <- cl$r1[i] - cl$r0[i] + 1L
    l <- c(rep("", h - length(l)), l)
    grid[cl$r0[i]:cl$r1[i], cl$c0[i]] <- pad(l, w[cl$c0[i]], cl$just[i])
  }
  rest <- which(cl$part != "head")
  txt <- vapply(lines[rest], `[`, "", 1L)
  grid[cbind(cl$r0[rest], cl$c0[rest])] <- pad(txt, w[cl$c0[rest]], cl$just[rest])
  gaps <- matrix(strrep(" ", sp), nr, nc, byrow = TRUE)
  out <- do.call(paste0, lapply(seq_len(nc), function(j) paste0(gaps[, j], grid[, j])))
  # HEADLINE: the rule row among the heading rows
  hl <- which(m$rows$part == "head" & m$rows$listing_only)
  hl <- hl[vapply(hl, function(r) all(startsWith(grid[r, ], "-")), NA)]
  if (length(hl)) {
    out[hl] <- paste0(strrep(" ", sp[1L]), strrep("-", sum(w + sp) - sp[1L]))
  }
  out <- chr_rtrim(out)
  if (is.finite(ps) && length(out) + 6L > ps) {
    abort_unsupported("a PROC REPORT report longer than one page", line)
  }
  lst_unit(out)
}

listing_base_report <- function(tb, ls, ps = Inf) {
  a <- attr(tb, "report", exact = TRUE)
  report_listing_render(layout_report(tb, "listing"), ls, ps %||% Inf, a$line)
}

report_listing_tables <- function(tables, settings) {
  do.call(
    lst_c,
    lapply(tables, listing_base_report, ls = settings$linesize, ps = settings$pagesize)
  )
}
