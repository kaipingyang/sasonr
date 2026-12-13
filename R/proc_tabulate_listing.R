# Listing template base.tabulate: the printed PROC TABULATE table.
#
# A table is drawn on a grid of logical rows (the column heading rows, then
# the body rows; a body row may be preceded by the heading row of the row
# class variables) and logical columns (the row-title columns, then one leaf
# column per data column).  Every cell of the table is a rectangle on that
# grid; tab_draw() writes the cells and their borders on a character canvas:
#   - outer frame: a line of `-` above and below, `|` at both ends of every
#     other line; the first heading row follows the top frame directly
#   - between two logical rows a rule line: `-` under every cell that ends
#     there, the text of a cell that continues
#   - a crossing on a rule line is `+` when rules meet from both sides and
#     the vertical border continues above and below, `-` when rules meet
#     from both sides and no border continues on one side, `|` when only one
#     side is a rule
# Layout:
#   - row-title area RTS = floor(LINESIZE / 4) including its two border
#     characters; k row-title columns share the inner width minus the k - 1
#     separators: floor(w / k) each, the last one the remainder
#   - a leaf column is as wide as its cell format; headings are centred (odd
#     remainder to the right) and wrapped at word boundaries, a word longer
#     than the column is cut after width - 1 characters followed by `-`
#   - the BOX= text fills the corner cell from the top, wrapped to the inner
#     RTS width; without column heading rows there is no corner and no BOX
#   - numbers right-aligned in the format width; an empty cell prints the
#     MISSTEXT, right-aligned when it fits, else cut to the column width
#   - leaves flow over panels of at most LINESIZE characters; each panel
#     repeats the row titles and the heading rows (cut to the panel's
#     leaves); a non-last panel is followed by a blank line and
#     `(Continued)`; each panel and each table starts a new page (a
#     page-break element, listing_pages.R)
# Shapes outside these rules fail loud.

# The listing of the tables of one step.  Returns the lines with attribute
# `pages` (the number of pages written).
tab_listing_tables <- function(tables, ls) {
  out <- character()
  pages <- 0L
  # BY groups: the BY line and a blank line above the first page of a group;
  # `groups` gives the line of each BY line, its values and the number of
  # pages of the group (tab_listing_titles() puts the titles above it)
  groups <- list()
  group <- NULL
  # centring units (listing_center.R): each page one unit (with its
  # "(Continued)" line), the BY line written between dashes
  units <- integer()
  byl <- logical()
  add <- function(lines, by_line = FALSE, own = FALSE) {
    out <<- c(out, lines)
    u <- if (own) {
      max(c(0L, units)) + seq_along(lines)
    } else {
      rep(max(c(0L, units)) + 1L, length(lines))
    }
    units <<- c(units, u)
    byl <<- c(byl, rep(by_line, length(lines)))
  }
  for (tb in tables) {
    by <- attr(tb, "by", exact = TRUE)
    panels <- tab_listing_render(layout_tabulate(tb, "listing"), ls)
    for (k in seq_along(panels)) {
      if (pages > 0L) {
        add(as.character(lst_page_break()), own = TRUE)
      }
      if (k == 1L && !is.null(by) && !identical(by$group, group)) {
        groups[[length(groups) + 1L]] <- list(
          at = length(out) + 1L,
          values = by$values,
          info = by$info,
          pages = 0L
        )
        add(by$text, by_line = TRUE)
        add("", own = TRUE)
        group <- by$group
      }
      if (length(groups)) {
        groups[[length(groups)]]$pages <- groups[[length(groups)]]$pages + 1L
      }
      add(c(panels[[k]], if (k < length(panels)) c("", "(Continued)")))
      pages <- pages + 1L
    }
  }
  structure(out, pages = pages, groups = if (length(groups)) groups, units = units, by = byl)
}

# #BYVAL(var) in a title: the formatted BY value of the group; other #BY
# references are not supported.
tab_byval_title <- function(titles, values, info) {
  vapply(
    titles,
    function(t) {
      for (v in names(values)) {
        pat <- paste0("#byval\\(", v, "\\)")
        t <- gsub(pat, proc_value_text(values[[v]], info[[v]] %||% list()), t, ignore.case = TRUE)
      }
      if (grepl("#by", t, ignore.case = TRUE)) {
        abort_unsupported("a #BY reference other than #BYVAL(variable) in a title")
      }
      t
    },
    "",
    USE.NAMES = FALSE
  )
}

# The listing of PROC TABULATE headed by the TITLE lines `titles` (those of
# the settings; registry `titles`, proc_listing_titles()): `r` holds the
# listing, its pages and its BY groups.  The titles head the pages (the
# paging of the listing writes them, lst_paginate()) of a step that prints
# one page, and each BY group (with #BYVAL); titles above a step or a BY
# group of several pages fail loud.
tab_listing_titles <- function(titles, r) {
  groups <- r$groups
  if (!is.null(groups)) {
    if (length(titles) == 0L) {
      return(r$listing)
    }

    if (any(vapply(groups, `[[`, 1L, "pages") > 1L)) {
      abort_unsupported("TITLE lines above a PROC TABULATE BY group of more than one page")
    }
    lst <- r$listing
    parts <- list()
    from <- 1L
    for (g in groups) {
      before <- seq_len(g$at - 1L)
      parts <- c(
        parts,
        list(
          lst_sub(lst, before[before >= from]),
          lst_title_mark(tab_byval_title(titles, g$values, g$info))
        )
      )
      from <- g$at
    }
    return(do.call(lst_c, c(parts, list(lst_sub(lst, from:length(lst))))))
  }
  if (length(titles) > 0L && isTRUE(r$pages > 1L)) {
    abort_unsupported("TITLE lines above a PROC TABULATE output of more than one page")
  }
  sas_rt_titles_once(titles, r$listing)
}

# The panels of one table, from its render model (layout_tabulate(tb,
# "listing")): a list of character vectors (one per panel).
tab_listing_render <- function(m, ls) {
  fail <- tab_layout_fail("listing")
  cells <- m$cells
  k <- m$grid$nrowhead
  nh <- m$grid$nhead
  widths <- m$cols$lst_width[m$cols$role == "stat"]
  text <- render_cell_lines(m)
  kind <- unname(c(head = "center", box = "box", rowhead = "left", body = "raw")[cells$part])
  bottom <- cells$valign == "b"

  # row titles
  has_rows <- k > 0L
  rts <- if (has_rows) ls %/% 4L else 0L
  rt_w <- integer()
  if (has_rows) {
    inner <- rts - 2L - (k - 1L)
    rt_w <- c(rep(inner %/% k, k - 1L), inner - (inner %/% k) * (k - 1L))
    if (any(rt_w < 1L)) fail("more row-title columns than fit in the row-title area")
  }

  # panels
  avail <- ls - (if (has_rows) rts else 1L)
  # the panel of each column (preallocated; columns split in one pass)
  used <- 0L
  pid <- integer(length(widths))
  p <- 1L
  for (j in seq_along(widths)) {
    if (widths[j] + 1L > avail) {
      fail("a column wider than the line")
    }
    if (used + widths[j] + 1L > avail) {
      p <- p + 1L
      used <- 0L
    }
    pid[j] <- p
    used <- used + widths[j] + 1L
  }
  panels <- if (length(widths)) unname(split(seq_along(widths), pid)) else list(integer())
  if (length(panels) > 1L) {
    if (!is.na(m$box)) fail("several panels with a BOX= text")
  }

  # a panel holds the row-title cells and the cells over its leaves lo..hi,
  # cut to them
  lc0 <- cells$c0 - k
  lc1 <- cells$c1 - k
  rt <- cells$c1 <= k
  lapply(panels, function(pj) {
    lo <- pj[1L]
    hi <- pj[length(pj)]
    keep <- rt | (lc1 >= lo & lc0 <= hi)
    # a panel in which some heading row starts no cell: SAS lays the heading
    # of that panel out again with fewer rows, which is not supported
    if (length(panels) > 1L && nh > 0L) {
      starts <- cells$r0[keep & cells$part == "head"]
      if (!all(seq_len(nh) %in% starts)) {
        fail("a panel whose heading would have fewer rows than the table")
      }
    }
    pc <- list(
      r0 = cells$r0[keep],
      r1 = cells$r1[keep],
      c0 = ifelse(rt, cells$c0, k + pmax(lc0, lo) - lo + 1L)[keep],
      c1 = ifelse(rt, cells$c1, k + pmin(lc1, hi) - lo + 1L)[keep],
      text = text[keep],
      kind = kind[keep],
      bottom = bottom[keep]
    )
    tab_draw(pc, nrow(m$rows), c(rt_w, widths[pj]), fail, if (length(m$caption)) m$caption)
  })
}

# Lines of the text of one cell, `w` characters wide.
tab_cell_lines <- function(text, align, w, fail) {
  text <- paste(text, collapse = " ")
  switch(
    align,
    raw = text,
    left = {
      if (nchar(text) > w) {
        fail("a row title longer than its column")
      }
      formatC(text, width = -w)
    },
    box = {
      if (!nzchar(text)) {
        return(strrep(" ", w))
      }
      formatC(tab_wrap(text, w, fail, cut = FALSE), width = -w)
    },
    center = {
      vapply(
        tab_wrap(text, w, fail, cut = TRUE),
        function(s) {
          left <- (w - nchar(s)) %/% 2L
          paste0(strrep(" ", left), s, strrep(" ", w - nchar(s) - left))
        },
        "",
        USE.NAMES = FALSE
      )
    }
  )
}

# Word wrap to `w` characters.  `cut`: a word longer than `w` is cut after
# w - 1 characters followed by `-` (column headings); otherwise it fails loud.
tab_wrap <- function(text, w, fail, cut) {
  if (!nzchar(text)) {
    return("")
  }
  if (grepl("  ", text, fixed = TRUE) || grepl("^ | $", text)) {
    if (nchar(text) > w) {
      fail("a wrapped text with leading, trailing or repeated blanks")
    }
    return(text)
  }
  words <- strsplit(text, " ", fixed = TRUE)[[1]]
  out <- character()
  cur <- ""
  for (wd in words) {
    while (nchar(wd) > w) {
      if (!cut || w < 2L) {
        fail("a word longer than its column")
      }
      if (nzchar(cur)) {
        out <- c(out, cur)
        cur <- ""
      }
      out <- c(out, paste0(substr(wd, 1L, w - 1L), "-"))
      wd <- substr(wd, w, nchar(wd))
    }
    if (!nzchar(cur)) {
      cur <- wd
    } else if (nchar(cur) + 1L + nchar(wd) <= w) {
      cur <- paste(cur, wd)
    } else {
      out <- c(out, cur)
      cur <- wd
    }
  }
  c(out, cur)
}

# Draw the cells (column vectors r0, r1, c0, c1, text, kind, bottom; logical
# rows 1..nrow, columns of widths `cw`; the cells cover the grid once) on a
# canvas.
tab_draw <- function(cells, nrow, cw, fail, page_line = NULL) {
  nc <- length(cw)
  n <- length(cells$r0)
  owner <- matrix(0L, nrow, nc)
  p <- render_cell_positions(cells, nrow)
  owner[p$pos] <- p$cell
  xs <- cumsum(c(2L, cw[-nc] + 1L))
  xe <- xs + cw - 1L
  lines <- lapply(seq_len(n), function(ci) {
    tab_cell_lines(
      cells$text[[ci]],
      cells$kind[ci],
      xe[cells$c1[ci]] - xs[cells$c0[ci]] + 1L,
      fail
    )
  })
  nl <- lengths(lines)
  # row heights: from the cells within one row; a cell over several rows
  # must fit the lines of its rows
  one <- cells$r0 == cells$r1
  rows <- factor(cells$r0, levels = seq_len(nrow))
  h <- vapply(split(nl[one], rows[one]), function(v) max(c(1L, v)), 1L, USE.NAMES = FALSE)
  same <- one & cells$kind != "box"
  if (any(vapply(split(nl[same], rows[same]), function(v) length(unique(v)) > 1L, TRUE))) {
    fail("a heading row whose headings wrap to different numbers of lines")
  }
  ys <- cumsum(c(2L, h[-nrow] + 1L))
  ye <- ys + h - 1L
  W <- xe[nc] + 1L
  H <- ye[nrow] + 1L
  cv <- matrix(" ", H, W)
  for (ci in seq_len(n)) {
    y0 <- ys[cells$r0[ci]]
    y1 <- ye[cells$r1[ci]]
    ln <- lines[[ci]]
    if (length(ln) > y1 - y0 + 1L) {
      fail("a cell text with more lines than its rows")
    }
    if (length(ln) > 1L && cells$r0[ci] != cells$r1[ci] && cells$kind[ci] != "box") {
      fail("a wrapped heading over several heading rows")
    }
    at <- if (cells$bottom[ci]) y1 - length(ln) + 1L else y0
    x <- xs[cells$c0[ci]]:xe[cells$c1[ci]]
    for (q in seq_along(ln)) {
      cv[at + q - 1L, x] <- strsplit(ln[q], "", fixed = TRUE)[[1]]
    }
  }
  cv[c(1L, H), ] <- "-"
  cv[2:(H - 1L), c(1L, W)] <- "|"
  for (r in seq_len(nrow)) {
    for (q in seq_len(nc - 1L)) {
      if (owner[r, q] != owner[r, q + 1L]) cv[ys[r]:ye[r], xe[q] + 1L] <- "|"
    }
    if (r == nrow) {
      next
    }
    y <- ye[r] + 1L
    rule <- owner[r, ] != owner[r + 1L, ]
    for (q in seq_len(nc)) {
      if (rule[q]) cv[y, xs[q]:xe[q]] <- "-"
    }
    for (q in seq_len(nc - 1L)) {
      up <- owner[r, q] != owner[r, q + 1L]
      down <- owner[r + 1L, q] != owner[r + 1L, q + 1L]
      x <- xe[q] + 1L
      if (rule[q] && rule[q + 1L]) {
        cv[y, x] <- if (up && down) "+" else "-"
      } else if (rule[q] || rule[q + 1L] || up) {
        cv[y, x] <- "|"
      }
    }
  }
  c(page_line, apply(cv, 1L, paste, collapse = ""))
}

# HTML template base.tabulate, from the render model (layout_tabulate(tb,
# "html")): one <th>/<td> per cell with `rowspan`/`colspan` over the grid
# rows and columns. The column heading rows (with the corner cell) form
# <thead>; the class-variable heading row and the body rows form <tbody>, a
# data cell of the first body row spanning the class-variable heading row
# too. The cell text is not wrapped; numbers are the formatted values
# without the padding, an empty cell is the MISSTEXT. Not supported (fail
# loud): a heading longer than its column, a MISSTEXT longer than its column
# (the text would be broken into lines), a BOX= text in the corner cell and
# a class-variable heading row below the first body row (the last three in
# the builder). Row titles always fit: the listing of the same table fails
# loud otherwise.
html_base_tabulate <- function(tb) {
  tab_html_render(layout_tabulate(tb, "html"))
}

tab_html_render <- function(m) {
  fail <- tab_layout_fail("html")
  cells <- m$cells
  k <- m$grid$nrowhead
  text <- vapply(render_cell_lines(m), paste, "", collapse = " ", USE.NAMES = FALSE)
  head <- which(cells$part == "head")
  if (length(head)) {
    cs <- c(0L, cumsum(m$cols$lst_width[m$cols$role == "stat"]))
    c0 <- cells$c0[head] - k
    c1 <- cells$c1[head] - k
    if (any(nchar(text[head]) > cs[c1 + 1L] - cs[c0] + c1 - c0)) {
      fail("a heading longer than its column")
    }
  }
  # column headings centred, the box centred in the middle, row headings on
  # the left at the top, values on the right at the bottom
  part <- cells$part
  kinds <- c(head = "header", box = "header", rowhead = "rowheader", body = "data")[part]
  aligns <- c(head = "c", box = "c m", rowhead = "l t", body = "r b")[part]
  c(
    if (length(m$caption)) {
      paste0('<div class="sas-pagetext">', html_escape(m$caption), "</div>")
    },
    render_html_grid(
      html_grid_cells(
        r0 = cells$r0,
        r1 = cells$r1,
        c0 = cells$c0,
        c1 = cells$c1,
        text = text,
        kind = unname(kinds),
        align = unname(aligns)
      ),
      nrow(m$rows),
      m$grid$nhead,
      m$label
    )
  )
}
