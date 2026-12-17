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

# `dest`: "listing" or "rtf" (layout_report_rtf(), proc_report_rtf.R).
layout_report <- function(tb, dest = "listing") {
  if (identical(dest, "rtf")) {
    return(layout_report_rtf(tb))
  }
  if (!identical(dest, "listing")) {
    abort_unsupported("PROC REPORT output to a destination other than LISTING and RTF")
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
  # BREAK / PAGE rows: a page break before the next row (none at the end)
  kind <- a$kind
  pg <- kind == "page"
  page_before <- logical()
  if (any(pg)) {
    keep <- which(!pg)
    page_before <- c(FALSE, pg)[keep]
    a$kind <- kind[keep]
    a$rule <- a$rule[keep]
    a$text <- lapply(a$text, `[`, keep)
    a$full <- lapply(a$full, `[`, keep)
    a$ltext <- a$ltext[keep]
    a$lcol <- a$lcol[keep]
    a$valued <- a$valued[keep, , drop = FALSE]
    kind <- a$kind
  }
  nb <- length(kind)
  if (!length(page_before)) {
    page_before <- rep(FALSE, nb)
  }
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
  # the cells of the LINE rows are written below, one per row
  cell_rows <- which(kind != "text")
  nb_c <- length(cell_rows)
  # the lines of the values of each column (rows `cell_rows`), whole columns
  # at a time: `plines[[j]]` all lines in row order, `pnl[[j]]` the number of
  # lines of each value
  plines <- vector("list", nc)
  pnl <- vector("list", nc)
  rl <- !is.na(a$rule)
  for (j in seq_len(nc)) {
    t <- txt[[j]]
    t[rl] <- ifelse(valued[rl, j], strrep(a$rule[rl], width[j]), "")
    t[kind == "skip"] <- ""
    if (flow[j]) {
      fl <- report_flow_lines(t, width[j], a$split, its[[j]]$line)[cell_rows]
      plines[[j]] <- unlist(fl, use.names = FALSE) %||% character()
      pnl[[j]] <- lengths(fl)
    } else {
      wide <- nchar(t) > width[j]
      if (any(wide)) {
        # a character value without FLOW is cut at the column width
        if (!its[[j]]$char || just[j] != "l") {
          abort_unsupported("a PROC REPORT value wider than its column", its[[j]]$line)
        }
        t[wide] <- substr(t[wide], 1L, width[j])
      }
      plines[[j]] <- t[cell_rows]
      pnl[[j]] <- rep.int(1L, nb_c)
    }
  }
  bpart <- ifelse(
    kind == "data",
    "body",
    ifelse(kind == "summary", "summary", ifelse(kind == "text", "text", "line"))
  )
  # the value an ORDER / GROUP cell shows when its row starts a page
  page_chr <- vector("list", nc)
  for (j in seq_len(nc)) {
    f <- a$full[shown][[j]] %||% rep(NA_character_, nb)
    f[!(kind == "data" & !nzchar(txt[[j]]) & !is.na(f) & nzchar(f))] <- NA_character_
    # (a value that would not fit on one line: "\001", fail loud if needed)
    f[!is.na(f) & (nchar(f) > width[j] | flow[j])] <- "\001"
    page_chr[[j]] <- f
  }
  nl <- unlist(pnl, use.names = FALSE) %||% integer()
  body_lines <- unlist(plines, use.names = FALSE) %||% character()
  body <- render_cells(
    r0 = rep(nhead + cell_rows, times = nc),
    c0 = rep(seq_len(nc), each = nb_c),
    part = rep(bpart[cell_rows], times = nc),
    nline = nl,
    value_chr = render_join_lines(body_lines, nl),
    type = rep(ifelse(vapply(its, `[[`, NA, "char"), "char", "num"), each = nb_c),
    just = rep(bjust, each = nb_c),
    element = ifelse(rep(bpart[cell_rows], times = nc) == "summary", "Total", "Data")
  )
  body$page_chr <- unlist(lapply(page_chr, `[`, cell_rows), use.names = FALSE)
  body$lst_col <- NA_integer_
  # LINE rows: one cell over all columns, `lst_col` the page column of its
  # text (NA: centred in the report width)
  trow <- which(kind == "text")
  if (length(trow)) {
    tcells <- render_cells(
      r0 = nhead + trow,
      c0 = 1L,
      c1 = nc,
      part = "text",
      value_chr = a$ltext[trow],
      element = "LineContent"
    )
    tcells$page_chr <- NA_character_
    tcells$lst_col <- as.integer(a$lcol[trow])
    body <- vctrs::vec_rbind(body, tcells)
    body_lines <- c(body_lines, a$ltext[trow])
  }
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
  if (!is.null(head_cells)) {
    head_cells$page_chr <- NA_character_
    head_cells$lst_col <- NA_integer_
  }
  cells <- vctrs::vec_rbind(head_cells, body)
  rows <- render_rows(
    nr,
    part = c(rep("head", nhead), bpart),
    header = c(rep(TRUE, nhead), rep(FALSE, nb)),
    page_before = c(rep(FALSE, nhead), page_before),
    listing_only = c(rep(FALSE, hn), rep(TRUE, length(extra)), bpart == "line")
  )
  m <- new_sasonr_render_table(
    nhead = nhead,
    nrowhead = 0L,
    cells = cells,
    lines = c(head_lines, body_lines),
    rows = rows,
    cols = render_cols(nc, lst_width = width, space = space),
    split = "none",
    frame = "print"
  )
  # the LINE rows of COMPUTE BEFORE / AFTER _PAGE_: list(col, text) each
  m$page_lines <- a$page_lines %||% list()
  m
}

# The listing of a PROC REPORT render table: each row a line, each column
# its `space` blanks and its field.  A HEADLINE rule runs under the headings
# and the blanks between them.  A LINE row (part "text") is its text from
# page column `lst_col`, or centred in the report width (the columns and the
# blanks to their left) when `lst_col` is NA.  The lines are then cut into
# pages (report_pages()); `ntitle` and `nfoot` are the numbers of TITLE and
# FOOTNOTE lines of the pages (NA: unknown, a report of one page only).
report_listing_render <- function(m, ls, ps, line = NULL, ntitle = NA, nfoot = NA) {
  cl <- m$cells
  mc <- m$cols
  nc <- nrow(mc)
  nr <- nrow(m$rows)
  w <- mc$lst_width
  sp <- mc$space
  rw <- sum(w + sp)
  if (rw > ls) {
    abort_unsupported("a PROC REPORT report wider than the line size", line)
  }
  # the first line of each cell in m$lines, less one
  lstart <- cumsum(cl$nline) - cl$nline
  # `j` is recycled to the length of `t`: a heading cell pads all its lines;
  # CENTER puts the odd blank on the right
  pad <- function(t, wd, j) {
    n <- nchar(t)
    j <- rep_len(j, length(t))
    lft <- ifelse(j == "l", 0L, ifelse(j == "c", (wd - n) %/% 2L, wd - n))
    paste0(strrep(" ", lft), t, strrep(" ", wd - n - lft))
  }
  # a LINE text placed on the page
  place <- function(text, col) {
    n <- nchar(text)
    cent <- is.na(col)
    if (any(cent & n > rw)) {
      abort_unsupported("a LINE text without a pointer wider than the report", line)
    }
    col[cent] <- (rw - n[cent]) %/% 2L + 1L
    if (any(col - 1L + n > ls)) {
      abort_unsupported("a LINE text beyond the line size", line)
    }
    ifelse(nzchar(text), paste0(strrep(" ", col - 1L), text), "")
  }
  hd <- which(cl$part == "head")
  # a body row is as high as its tallest cell (FLOW); its other cells sit on
  # the first line
  rest <- which(cl$part != "head")
  ht <- rep(1L, nr)
  # (only the rows with a cell of several lines need the grouped maximum)
  nlr <- cl$nline[rest]
  tall <- if (all(nlr >= 1L)) which(nlr > 1L) else seq_along(rest)
  hb <- tapply(nlr[tall], cl$r0[rest][tall], max)
  ht[as.integer(names(hb))] <- as.integer(hb)
  first <- cumsum(c(1L, ht))[seq_len(nr)]
  nout <- sum(ht)
  grid <- matrix("", nout, nc)
  for (i in hd) {
    l <- m$lines[lstart[i] + seq_len(cl$nline[i])]
    h <- cl$r1[i] - cl$r0[i] + 1L
    l <- c(rep("", h - length(l)), l)
    grid[first[cl$r0[i]:cl$r1[i]], cl$c0[i]] <- pad(l, w[cl$c0[i]], cl$just[i])
  }
  txt <- which(cl$part == "text")
  rest <- setdiff(rest, txt)
  rl <- rep(rest, cl$nline[rest])
  sub_i <- sequence(cl$nline[rest]) - 1L
  grid[cbind(first[cl$r0[rl]] + sub_i, cl$c0[rl])] <- pad(
    m$lines[sequence(cl$nline[rest], lstart[rest] + 1L)],
    w[cl$c0[rl]],
    cl$just[rl]
  )
  # the ORDER / GROUP values a row shows when it starts a page
  alt <- which(!is.na(cl$page_chr))
  bad_alt <- cl$r0[alt[cl$page_chr[alt] == "\001"]]
  alt <- alt[cl$page_chr[alt] != "\001"]
  gaps <- strrep(" ", sp)
  join <- function(g) {
    if (!nrow(g)) {
      return(character())
    }
    blank <- which(!nzchar(g))
    g[blank] <- strrep(" ", w[col(g)[blank]])
    do.call(paste0, lapply(seq_len(nc), function(j) paste0(gaps[j], g[, j])))
  }
  out <- join(grid)
  # the first lines of the rows that show their values again on a new page
  # (only these lines of `out2` are read)
  arows <- integer()
  alt_lines <- character()
  if (length(alt)) {
    arows <- unique(first[cl$r0[alt]])
    grid2 <- grid[arows, , drop = FALSE]
    grid2[cbind(match(first[cl$r0[alt]], arows), cl$c0[alt])] <- pad(
      cl$page_chr[alt],
      w[cl$c0[alt]],
      cl$just[alt]
    )
    alt_lines <- join(grid2)
  }
  # HEADLINE: the rule row among the heading rows
  hl <- first[which(m$rows$part == "head" & m$rows$listing_only)]
  hl <- hl[vapply(hl, function(r) all(startsWith(grid[r, ], "-")), NA)]
  if (length(hl)) {
    out[hl] <- paste0(strrep(" ", sp[1L]), strrep("-", rw - sp[1L]))
  }
  if (length(txt)) {
    out[first[cl$r0[txt]]] <- place(
      m$lines[sequence(cl$nline[txt], lstart[txt] + 1L)],
      cl$lst_col[txt]
    )
  }
  out <- chr_rtrim(out)
  out2 <- out
  out2[arows] <- chr_rtrim(alt_lines)
  pl <- m$page_lines %||% list()
  ph <- if (!is.null(pl$before)) chr_rtrim(place(pl$before$text, pl$before$col)) else character()
  pf <- if (!is.null(pl$after)) chr_rtrim(place(pl$after$text, pl$after$col)) else character()
  report_pages(
    out = out,
    out2 = out2,
    first = first,
    ht = ht,
    rows = m$rows,
    nhead = m$grid$nhead,
    alt_rows = unique(cl$r0[alt]),
    bad_alt = unique(bad_alt),
    ph = ph,
    pf = pf,
    ps = ps,
    ntitle = ntitle,
    nfoot = nfoot,
    line = line
  )
}

# The pages of a report (SAS 9.4 Procedures Guide, REPORT procedure):
# a page holds the lines of COMPUTE BEFORE _PAGE_, the heading rows,
# as many report rows as fit, and at its bottom the lines of COMPUTE AFTER
# _PAGE_.  A page has PAGESIZE lines less the TITLE lines and the blank line
# after them, and less the FOOTNOTE lines and the blank line above them.  A
# row that does not fit starts the next page; so does the row after the lines
# of a BREAK with PAGE.  The first data row of a page shows the values of its
# ORDER and GROUP items again.  Blank lines at the end of a page stay
# (lst_keep_blank()).  A row of several lines (FLOW) that does not fit moves
# to the next page whole; a SKIP line that does not fit is left out.
# Other cases fail loud: a report longer than a page without FOOTNOTE
# or TITLE lines, a page that starts with a rule line, a page whose first
# data row would show values again after another row.
report_pages <- function(
  out,
  out2,
  first,
  ht,
  rows,
  nhead,
  alt_rows,
  bad_alt,
  ph,
  pf,
  ps,
  ntitle,
  nfoot,
  line
) {
  nr <- length(first)
  nhl <- if (nhead) sum(ht[seq_len(nhead)]) else 0L
  head_lines <- out[seq_len(nhl)]
  body <- if (nhead < nr) seq.int(nhead + 1L, nr) else integer()
  known <- !is.na(ntitle) && !is.na(nfoot)
  if (!is.finite(ps)) {
    if (length(ph) || length(pf)) {
      abort_unsupported("COMPUTE BEFORE or AFTER _PAGE_ under PAGESIZE=MAX", line)
    }
    cap <- Inf
  } else {
    if (length(pf) && !isTRUE(nfoot > 0L)) {
      abort_unsupported("COMPUTE AFTER _PAGE_ on pages without FOOTNOTE lines", line)
    }
    # (without FOOTNOTE lines: the margin of the other procedures' pages)
    frame <- if (known) {
      (if (ntitle > 0L) ntitle + 1L else 0L) + (if (nfoot > 0L) nfoot + 1L else 3L)
    } else {
      6L
    }
    cap <- ps - frame - length(ph) - length(pf) - nhl
  }
  # each page: the indices of its body rows.  One step per page: the rows
  # that fit are found on the running sum of the row heights
  nb <- length(body)
  hb <- ht[body]
  cs <- c(0L, cumsum(hb))
  pb <- which(rows$page_before[body])
  # for every row i at once (findInterval() checks and copies its table on
  # each call, so it is never called per page): the row before the next row
  # that starts a page (BREAK / RBREAK with PAGE) after i, and the last row
  # that fits on a page from i on
  ib <- seq_len(nb)
  stop_all <- pb[findInterval(ib, pb) + 1L] - 1L
  stop_all[is.na(stop_all)] <- nb
  fit_all <- findInterval(cs[ib] + cap, cs) - 1L
  pages <- vector("list", nb + 1L)
  np <- 0L
  i <- 1L
  forced <- FALSE
  while (i <= nb) {
    stop_at <- stop_all[i]
    e <- fit_all[i]
    if (forced && e < i) {
      # a row after a page break taller than the page stays on its page
      e <- i
    }
    if (e >= stop_at) {
      np <- np + 1L
      pages[[np]] <- body[seq.int(i, stop_at)]
      i <- stop_at + 1L
      forced <- TRUE
      next
    }
    if (!known || ntitle == 0L || nfoot == 0L) {
      abort_unsupported(
        "a PROC REPORT report longer than one page without TITLE and FOOTNOTE lines",
        line
      )
    }
    if (e < i || hb[e + 1L] > cap) {
      abort_unsupported("a PROC REPORT row taller than a page", line)
    }
    np <- np + 1L
    pages[[np]] <- body[seq.int(i, e)]
    r <- body[e + 1L]
    # a row of several lines (FLOW) moves to the next page whole; a SKIP
    # line that does not fit is left out
    i <- if (rows$part[r] == "line" && !nzchar(out[first[r]])) e + 2L else e + 1L
    forced <- FALSE
  }
  # the last page holds no rows when the report has none, or when the SKIP
  # line left out was its last row
  if (!nb || !forced) {
    np <- np + 1L
    pages[[np]] <- integer()
  }
  pages <- pages[seq_len(np)]
  is_alt <- logical(nr)
  is_alt[alt_rows] <- TRUE
  is_bad <- logical(nr)
  is_bad[bad_alt] <- TRUE
  parts <- vector("list", 2L * length(pages) - 1L)
  for (k in seq_along(pages)) {
    pr <- pages[[k]]
    bl <- character()
    if (length(pr)) {
      if (k > 1L && rows$part[pr[1L]] == "line") {
        abort_unsupported("a PROC REPORT page that starts with a rule or a blank line", line)
      }
      dr <- pr[rows$part[pr] == "body"]
      if (k > 1L && length(dr) && (is_alt[dr[1L]] || is_bad[dr[1L]])) {
        if (dr[1L] != pr[1L] || is_bad[dr[1L]]) {
          abort_unsupported(
            "ORDER values shown again on a row that is not the first of its page",
            line
          )
        }
      }
      idx <- sequence(ht[pr], first[pr])
      bl <- out[idx]
      if (k > 1L && length(dr) && is_alt[dr[1L]]) {
        bl[1L] <- out2[first[dr[1L]]]
      }
    }
    pg <- c(ph, head_lines, bl)
    if (length(pf)) {
      pg <- c(pg, rep("", cap - sum(ht[pr])), pf)
    }
    parts[[2L * k - 1L]] <- lst_unit(lst_keep_trailing_blanks(pg))
    if (k < length(pages)) {
      parts[[2L * k]] <- lst_page_break()
    }
  }
  do.call(lst_c, parts)
}

listing_base_report <- function(tb, ls, ps = Inf, ntitle = NA, nfoot = NA) {
  a <- attr(tb, "report", exact = TRUE)
  report_listing_render(layout_report(tb, "listing"), ls, ps %||% Inf, a$line, ntitle, nfoot)
}

report_listing_tables <- function(tables, settings) {
  titles <- settings$titles %||% character()
  foot <- settings$footnotes
  do.call(
    lst_c,
    lapply(
      tables,
      listing_base_report,
      ls = settings$linesize,
      ps = settings$pagesize,
      ntitle = length(titles),
      nfoot = if (is.null(foot)) NA_integer_ else length(foot)
    )
  )
}
