# PROC TABULATE listing titles and HTML rendering; destination layout and
# table listing rendering live in sasonr.ods (spec 26 section 10 R3).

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
  kinds <- ods_cell_style(m, ods_style("HTMLBlue"), "kind")$kind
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
        kind = kinds,
        align = unname(aligns)
      ),
      nrow(m$rows),
      m$grid$nhead,
      m$label
    )
  )
}
