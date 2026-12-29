# The layout builder of PROC TABULATE (spec 14 M2): one table of the step
# (template base.tabulate) -> one sasonr_render_table (R/ods_render_model.R).
# The listing (proc_tabulate_listing.R), HTML and RTF renderers read only the
# model.
#
# The grid: the column heading rows (1..nhead), then the body rows; a body
# row may be preceded by the heading row of the row class variables. The
# row-title columns (1..nrowhead) come first, then one leaf column per data
# column. Cells:
#   part "head"    a column heading (centred, at the bottom)
#   part "box"     the corner over the row titles below the heading rows
#                  (only with heading rows and row titles); its text is the
#                  BOX= text in the listing, empty elsewhere
#   part "rowhead" a row title or a class-variable heading (left, top)
#   part "body"    a data cell (right, bottom); in a body row that follows a
#                  class-variable heading row it covers that row too
#
# The text of a data cell depends on the destination: the listing
# keeps the formatted value as wide as its format (and the MISSTEXT padded
# to it); HTML and RTF trim it and print N and NMISS without decimals
# (tab_html_format()). So the builder takes the destination; the checks of
# the table that are specific to one destination fail loud here, with that
# destination's message.
#
# Work is linear in the number of cells: the cells are built as column
# vectors, the body positions by findInterval().

tab_layout_fail <- function(dest) {
  what <- switch(
    dest,
    listing = "listing",
    html = "HTML output",
    rtf = "ODS RTF output"
  )
  function(x) abort_unsupported(paste0("the PROC TABULATE ", what, " of ", x))
}

# `dest`: "listing", "html" or "rtf".
layout_tabulate <- function(tb, dest) {
  fail <- tab_layout_fail(dest)
  g <- tab_grid_parts(tb, fail)
  box <- g$box
  misstext <- attr(tb, "misstext", exact = TRUE) %||% "."
  page <- attr(tb, "page", exact = TRUE)
  corner <- g$nh > 0L && g$has_rows
  if (dest == "listing") {
    rh <- attr(tb, "row_header", exact = TRUE)
    if (!is.null(box) && !identical(box$kind, "text")) {
      fail("BOX= with a variable")
    }
    if (chr_any_wide(c(misstext, unlist(g$header$text), unlist(rh$text), box$value, page$text))) {
      fail("text with characters outside ASCII")
    }
  } else if (dest == "html") {
    if (any(g$head_at != 1L)) {
      fail("a class-variable heading row inside the row dimension")
    }
    if (!is.null(box) && corner) {
      fail("a BOX= text")
    }
  } else {
    if (!is.null(attr(tb, "by", exact = TRUE))) {
      fail("BY groups")
    }
    if (!is.null(box) && corner) {
      fail("a BOX= text")
    }
  }
  np <- length(g$scols)
  widths <- if (dest == "rtf") rep(NA_integer_, np) else tab_leaf_widths(tb, fail)
  data <- tab_layout_data(tb, g, dest, widths, misstext, fail)

  k <- g$k
  nh <- g$nh
  nr <- g$nr
  # the grid row of body row i: after the heading rows and the class-variable
  # heading rows above it
  body <- function(i) nh + i + findInterval(i, g$head_at)
  # heading cells
  hd <- g$header
  hl_min <- vapply(g$hleaf, min, 1L)
  hl_max <- vapply(g$hleaf, max, 1L)
  head_text <- vapply(hd$text, paste, "", collapse = " ", USE.NAMES = FALSE)
  # class-variable heading cells and row titles
  heads <- g$heads
  levels <- g$levels
  heads_text <- vapply(heads$text, paste, "", collapse = " ", USE.NAMES = FALSE)
  levels_text <- vapply(levels$text, paste, "", collapse = " ", USE.NAMES = FALSE)
  # data cells, row by row
  di <- rep(seq_len(nr), each = np)
  dq <- rep(seq_len(np), times = nr)
  dtop <- body(di) - (di %in% g$head_at)
  nb <- if (corner) 1L else 0L

  n_h <- nrow(hd)
  n_c <- nrow(heads)
  n_l <- nrow(levels)
  n_d <- length(di)
  part <- rep(c("head", "box", "rowhead", "body"), c(n_h, nb, n_c + n_l, n_d))
  just <- c(head = "c", box = "c", rowhead = "l", body = "r")[part]
  valign <- c(head = "b", box = "m", rowhead = "t", body = "b")[part]
  element <- c(head = "Header", box = "BoxHeader", rowhead = "RowHeader", body = "Data")[part]
  # the raw values, row by row like the data cells
  values <- matrix(as.double(unlist(lapply(g$scols, function(nm) tb[[nm]]))), nr, np)
  cells <- render_cells(
    r0 = c(hd$level, rep(1L, nb), body(heads$row) - 1L, body(levels$row), dtop),
    r1 = c(
      hd$level + g$hspan - 1L,
      rep(nh, nb),
      body(heads$row) - 1L,
      body(levels$row + levels$nrow - 1L),
      body(di)
    ),
    c0 = c(k + hl_min, rep(1L, nb), heads$col, levels$col, k + dq),
    c1 = c(k + hl_max, rep(k, nb), heads$col, levels$col + levels$ncol - 1L, k + dq),
    part = unname(part),
    value_num = c(rep(NA_real_, n_h + nb + n_c + n_l), as.vector(t(values))),
    type = ifelse(part == "body", "num", "char"),
    just = unname(just),
    valign = unname(valign),
    element = unname(element)
  )
  box_text <- if (dest == "listing" && !is.null(box)) box$value else ""
  lines <- c(
    head_text,
    rep(box_text, nb),
    heads_text,
    levels_text,
    as.vector(t(data))
  )
  tab_layout_coverage(cells, g$nrow, k + np, fail)

  rpart <- rep("body", g$nrow)
  rpart[seq_len(nh)] <- "head"
  rpart[body(g$head_at) - 1L] <- "rowhead"
  m <- new_sasonr_render_table(
    nhead = nh,
    nrowhead = k,
    cells = cells,
    lines = lines,
    rows = render_rows(g$nrow, part = rpart, header = seq_len(g$nrow) <= nh),
    cols = render_cols(
      k + np,
      role = c(rep("rowtitle", k), rep("stat", np)),
      lst_width = c(rep(NA_integer_, k), widths)
    ),
    split = "tabulate",
    frame = "tabulate",
    caption = if (is.null(page)) character() else paste(page$text, collapse = " "),
    label = paste0(
      "Procedure ",
      attr(tb, "proc", exact = TRUE),
      ": ",
      attr(tb, "label", exact = TRUE)
    ),
    box = if (is.null(box)) NA_character_ else as.character(box$value %||% NA_character_)
  )
  validate_sasonr_render_table(m)
}

# The text of every data cell for the destination: a matrix (body rows x
# leaves). The cells are formatted in the order the destination wrote them
# before (listing: column by column; HTML/RTF: row by row), so the first
# cell that fails loud is the same.
tab_layout_data <- function(tb, g, dest, widths, misstext, fail) {
  nr <- g$nr
  np <- length(g$scols)
  fmts <- attr(tb, "formats", exact = TRUE)
  x <- lapply(g$scols, function(nm) tb[[nm]])
  out <- matrix("", nr, np)
  if (dest == "listing") {
    for (j in seq_len(np)) {
      w <- widths[j]
      xj <- x[[j]]
      fj <- fmts[[j]]
      out[, j] <- vapply(
        seq_len(nr),
        function(i) {
          if (is.na(xj[i])) {
            if (nchar(misstext) <= w) {
              return(formatC(misstext, width = w))
            }
            return(substr(misstext, 1L, w))
          }
          s <- sas_fmt_apply(xj[i], fj[[i]])
          if (nchar(s) != w) {
            fail("a cell value that is not as wide as its format")
          }
          s
        },
        ""
      )
    }
    return(out)
  }
  cstat <- attr(tb, "cell_stats", exact = TRUE)
  fsrc <- attr(tb, "format_source", exact = TRUE)
  for (i in seq_len(nr)) {
    out[i, ] <- vapply(
      seq_len(np),
      function(j) {
        v <- x[[j]][i]
        if (is.na(v)) {
          if (dest == "html" && nchar(misstext) > widths[j]) {
            fail("a MISSTEXT longer than its column")
          }
          return(misstext)
        }
        trimws(sas_fmt_apply(v, tab_html_format(fmts[[j]][[i]], cstat[[j]][i], fsrc[[j]][i], fail)))
      },
      ""
    )
  }
  out
}

# Every grid position is covered by exactly one cell; fails loud otherwise
# (before the validator, whose error is internal).
tab_layout_coverage <- function(cells, nrow, ncol, fail) {
  p <- render_cell_positions(cells, nrow)
  count <- tabulate(p$pos, nbins = nrow * ncol)
  if (any(count > 1L)) {
    fail("overlapping cells")
  }
  if (any(count == 0L)) {
    fail("a grid position without a cell")
  }
}

# The width of each leaf column: the width of its cell formats.
tab_leaf_widths <- function(tb, fail) {
  fmts <- attr(tb, "formats", exact = TRUE)
  cols <- attr(tb, "cols", exact = TRUE)
  scols <- cols$name[cols$role == "stat"]
  widths <- vapply(
    seq_along(scols),
    function(j) {
      w <- unique(vapply(fmts[[j]], function(f) as.integer(fmt_width(f, FALSE)), 1L))
      if (length(w) != 1L || is.na(w)) {
        fail("a column whose cell formats have different widths")
      }
      w
    },
    1L
  )
  if (any(widths < 1L)) {
    fail("a column of width 0")
  }
  widths
}

# The parts of the grid of one table: the leaf columns, the column heading
# cells (level, rowspan, leaves), the row-title columns, the class-variable
# heading rows and the row-title cells.
tab_grid_parts <- function(tb, fail) {
  cols <- attr(tb, "cols", exact = TRUE)
  header <- attr(tb, "header", exact = TRUE)
  rh <- attr(tb, "row_header", exact = TRUE)
  scols <- cols$name[cols$role == "stat"]
  nr <- nrow(tb)
  if (nr == 0L) {
    fail("a table without body rows")
  }
  has_rows <- nrow(rh) > 0L
  k <- if (has_rows) max(rh$col + rh$ncol - 1L) else 0L
  # body logical rows: a class-variable heading row goes before the body row
  # it heads (`head_at`, the body rows that have one)
  heads <- rh[rh$heading, ]
  levels <- rh[!rh$heading, ]
  head_at <- sort(unique(heads$row))
  for (r in head_at) {
    hc <- heads$col[heads$row == r]
    if (!setequal(hc, seq_len(k)) || anyDuplicated(hc)) {
      fail("a class-variable heading row that does not cover every row-title column")
    }
  }
  hlev <- header$level
  hspan <- header$rowspan %||% rep(1L, nrow(header))
  hleaf <- lapply(header$columns, function(cc) match(cc, scols))
  for (l in hleaf) {
    if (anyNA(l) || !identical(l, seq(min(l), max(l)))) {
      fail("a heading over columns that are not adjacent")
    }
  }
  nh <- if (nrow(header)) max(hlev + hspan - 1L) else 0L
  list(
    header = header,
    hlev = hlev,
    hspan = hspan,
    hleaf = hleaf,
    nh = nh,
    scols = scols,
    nr = nr,
    has_rows = has_rows,
    k = k,
    heads = heads,
    levels = levels,
    head_at = head_at,
    box = attr(tb, "box", exact = TRUE),
    nrow = nh + length(head_at) + nr
  )
}

# The HTML format of a cell.  N and NMISS under the default format or the
# PROC FORMAT= format print without decimals (12.2 -> 12., DOLLAR9.2 ->
# DOLLAR9.); the listing keeps the decimals.  F= on a count cell and other
# format names on a count cell are not supported.
tab_html_format <- function(f, stat, src, fail) {
  if (!stat %in% c("n", "nmiss")) {
    return(f)
  }
  if (identical(src, "f")) {
    fail("an N or NMISS cell with F=")
  }
  if (!f$name %in% c("", "dollar")) {
    fail(paste0("an N or NMISS cell with the format ", f$text))
  }
  f$d <- 0L
  f$text <- paste0(toupper(f$name), f$w, ".")
  f
}
