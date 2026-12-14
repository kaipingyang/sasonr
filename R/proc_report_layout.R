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

# The lines of the character values `x` of a FLOW column of width `w`.  A
# value is cut at each SPLIT= character first; a piece longer than the column
# breaks at the last blank among its first `w` characters (the blank and the
# blanks before it are dropped, the rest keeps its blanks), or after `w`
# characters when there is no blank among them (a rest whose last blank in
# that window is its first character loses that blank).  A value that fits
# stays on one line.  Unmeasured corners fail loud: an empty piece around a
# split character, a blank right after it, a value whose first line would be
# blank.
report_flow_lines <- function(x, w, split, line) {
  x <- chr_rtrim(x)
  out <- as.list(x)
  long <- which(nchar(x) > w | (nzchar(split) & grepl(split, x, fixed = TRUE)))
  for (i in long) {
    segs <- if (nzchar(split)) strsplit(x[i], split, fixed = TRUE)[[1L]] else x[i]
    if (length(segs) > 1L && (any(!nzchar(chr_rtrim(segs))) || any(startsWith(segs[-1L], " ")))) {
      abort_unsupported(
        "a FLOW value with an empty piece or a blank after the split character",
        line
      )
    }
    lns <- vector("list", length(segs))
    for (k in seq_along(segs)) {
      s <- chr_rtrim(segs[k])
      acc <- character()
      while (nchar(s) > w) {
        b <- regexpr(" [^ ]*$", substr(s, 1L, w))
        if (b > 0L) {
          ln <- chr_rtrim(substr(s, 1L, b - 1L))
          if (!nzchar(ln) && !length(acc)) {
            abort_unsupported("a FLOW value that starts with blanks before a long word", line)
          }
          # after a cut, a rest that starts with its only blank drops it
          if (nzchar(ln)) {
            acc <- c(acc, ln)
          }
          s <- substring(s, b + 1L)
        } else {
          acc <- c(acc, substr(s, 1L, w))
          s <- substring(s, w + 1L)
        }
      }
      lns[[k]] <- if (nzchar(s)) c(acc, s) else acc
    }
    out[[i]] <- unlist(lns, use.names = FALSE)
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
  flow <- vapply(its, function(it) isTRUE(it$flow), NA)
  # FLOW values print left-justified whatever the DEFINE justification (the
  # heading keeps it)
  bjust <- just
  bjust[flow] <- "l"
  # `pieces[[j]]`: the lines of each value of column j
  pieces <- vector("list", nc)
  for (j in seq_len(nc)) {
    t <- txt[[j]]
    rl <- !is.na(a$rule)
    t[rl] <- ifelse(valued[rl, j], strrep(a$rule[rl], width[j]), "")
    t[kind == "skip"] <- ""
    if (flow[j]) {
      pieces[[j]] <- report_flow_lines(t, width[j], a$split, its[[j]]$line)
    } else {
      wide <- nchar(t) > width[j]
      if (any(wide)) {
        # a character value without FLOW is cut at the column width
        if (!its[[j]]$char || just[j] != "l") {
          abort_unsupported("a PROC REPORT value wider than its column", its[[j]]$line)
        }
        t[wide] <- substr(t[wide], 1L, width[j])
      }
      pieces[[j]] <- as.list(t)
    }
  }
  bpart <- ifelse(kind == "data", "body", ifelse(kind == "summary", "summary", "line"))
  nl <- unlist(lapply(pieces, lengths), use.names = FALSE)
  body_lines <- unlist(pieces, use.names = FALSE)
  body <- render_cells(
    r0 = rep(nhead + seq_len(nb), times = nc),
    c0 = rep(seq_len(nc), each = nb),
    part = rep(bpart, times = nc),
    nline = nl,
    value_chr = vapply(unlist(pieces, recursive = FALSE), paste, "", collapse = "\n"),
    type = rep(ifelse(vapply(its, `[[`, NA, "char"), "char", "num"), each = nb),
    just = rep(bjust, each = nb),
    element = ifelse(rep(bpart, times = nc) == "summary", "Total", "Data")
  )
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
  # `j` is recycled to the length of `t`: a heading cell pads all its lines;
  # CENTER puts the odd blank on the right
  pad <- function(t, wd, j) {
    n <- nchar(t)
    j <- rep_len(j, length(t))
    lft <- ifelse(j == "l", 0L, ifelse(j == "c", (wd - n) %/% 2L, wd - n))
    paste0(strrep(" ", lft), t, strrep(" ", wd - n - lft))
  }
  hd <- which(cl$part == "head")
  # a body row is as high as its tallest cell (FLOW); its other cells sit on
  # the first line
  rest <- which(cl$part != "head")
  ht <- rep(1L, nr)
  hb <- tapply(cl$nline[rest], cl$r0[rest], max)
  ht[as.integer(names(hb))] <- as.integer(hb)
  first <- cumsum(c(1L, ht))[seq_len(nr)]
  nout <- sum(ht)
  grid <- matrix("", nout, nc)
  for (i in hd) {
    l <- lines[[i]]
    h <- cl$r1[i] - cl$r0[i] + 1L
    l <- c(rep("", h - length(l)), l)
    grid[first[cl$r0[i]:cl$r1[i]], cl$c0[i]] <- pad(l, w[cl$c0[i]], cl$just[i])
  }
  rl <- rep(rest, cl$nline[rest])
  sub_i <- sequence(cl$nline[rest]) - 1L
  grid[cbind(first[cl$r0[rl]] + sub_i, cl$c0[rl])] <- pad(
    unlist(lines[rest], use.names = FALSE),
    w[cl$c0[rl]],
    cl$just[rl]
  )
  blank <- which(!nzchar(grid))
  grid[blank] <- strrep(" ", w[col(grid)[blank]])
  gaps <- matrix(strrep(" ", sp), nout, nc, byrow = TRUE)
  out <- do.call(paste0, lapply(seq_len(nc), function(j) paste0(gaps[, j], grid[, j])))
  # HEADLINE: the rule row among the heading rows
  hl <- first[which(m$rows$part == "head" & m$rows$listing_only)]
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
