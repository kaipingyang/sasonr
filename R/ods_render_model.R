# The render model of spec 14 (section A): the layout objects that the
# listing, HTML and RTF renderers read.
#
# - `sasonr_render_table`: one table laid out on a grid of cells, already
#   formatted. Built on demand from a `sasonr_ods_table` by a per-template
#   builder; never stored in a result object.
# - `sasonr_render_doc`: what one destination receives from one step: titles,
#   footnotes, BY lines and section breaks around a list of render tables.
#
# Both are S3 lists whose parts are data frames of columns: one vector per
# attribute, never one list object per cell. The constructors take vectors
# and do work proportional to their length; the validators are linear in the
# number of cells plus the grid size.
#
# Grid coordinates are 1-based and inclusive: a cell covers rows r0..r1 and
# columns c0..c1 (r1 > r0 is a row span, c1 > c0 a column span). The heading
# rows come first (1..nhead), then the body rows; the row-title columns come
# first (1..nrowhead).
#
# The text of a cell is one or more lines (SPLIT= or a stacked MEANS cell).
# All lines are kept in one character vector `lines`, in cell order; the
# column `nline` of `cells` gives the number of lines of each cell (at least
# 1; an empty cell is one line "").
#
# `caption` holds lines of text above the table (the TABULATE page
# dimension), `label` the label of the table (the HTML summary), `box` the
# BOX= text of a TABULATE table or NA (given even when the table has no
# corner cell to hold it).
#
# Per-cell style overrides (STYLE=, CALL DEFINE) are kept once in the list
# `styles`; the column `style` of `cells` holds an index into it (NA = no
# override).

render_parts <- c("head", "rowhead", "body", "summary", "box", "line", "text")
render_just <- c("l", "c", "r", "d")
render_valign <- c("t", "m", "b")
render_types <- c("num", "char")
render_col_roles <- c("obs", "id", "rowtitle", "var", "stat")
render_splits <- c("print", "tabulate", "none")
render_frames <- c("print", "tabulate")
render_run_kinds <- c("text", "field")
render_fields <- c("page", "numpages")
render_item_kinds <- c("table", "break")
render_breaks <- c("section", "paragraphs")
render_startpage <- c("yes", "no", "now", "bygroup", "never")
render_orientation <- c("portrait", "landscape")

render_frame <- function(cols) {
  n <- if (length(cols)) length(cols[[1L]]) else 0L
  tibble::new_tibble(cols, nrow = n)
}

# The cells of a render table, one row per cell. Scalar arguments are
# recycled to the number of cells.
render_cells <- function(
  r0,
  r1 = r0,
  c0,
  c1 = c0,
  part = "body",
  nline = 1L,
  value_num = NA_real_,
  value_chr = NA_character_,
  type = "char",
  just = "l",
  valign = "t",
  element = "Data",
  style = NA_integer_
) {
  n <- length(r0)
  rc <- function(x) vctrs::vec_recycle(x, n)
  render_frame(list(
    r0 = as.integer(r0),
    r1 = rc(as.integer(r1)),
    c0 = rc(as.integer(c0)),
    c1 = rc(as.integer(c1)),
    part = rc(as.character(part)),
    nline = rc(as.integer(nline)),
    value_num = rc(as.double(value_num)),
    value_chr = rc(as.character(value_chr)),
    type = rc(as.character(type)),
    just = rc(as.character(just)),
    valign = rc(as.character(valign)),
    element = rc(as.character(element)),
    style = rc(as.integer(style))
  ))
}

# One row per grid row. `listing_only`: a row that only the listing writes
# (a rule or blank line of PROC REPORT); RTF and HTML skip it.
render_rows <- function(
  n,
  part = "body",
  header = FALSE,
  keep_next = FALSE,
  page_before = FALSE,
  group = NA_integer_,
  listing_only = FALSE
) {
  rc <- function(x) vctrs::vec_recycle(x, n)
  render_frame(list(
    part = rc(as.character(part)),
    header = rc(as.logical(header)),
    keep_next = rc(as.logical(keep_next)),
    page_before = rc(as.logical(page_before)),
    group = rc(as.integer(group)),
    listing_only = rc(as.logical(listing_only))
  ))
}

# One row per grid column. `width` is a width requested by the program
# (e.g. STYLE= CELLWIDTH=, in twips), NA when the renderer computes it;
# `lst_width` is the listing field width in characters (from the format);
# `space` the number of blanks to the left of the column in the listing (NA:
# the renderer decides, as for PROC PRINT).
render_cols <- function(
  n,
  role = "var",
  repeated = FALSE,
  lst_width = NA_integer_,
  width = NA_real_,
  space = NA_integer_
) {
  rc <- function(x) vctrs::vec_recycle(x, n)
  render_frame(list(
    role = rc(as.character(role)),
    repeated = rc(as.logical(repeated)),
    lst_width = rc(as.integer(lst_width)),
    width = rc(as.double(width)),
    space = rc(as.integer(space))
  ))
}

new_sasonr_render_table <- function(
  nhead,
  nrowhead,
  cells,
  lines,
  rows,
  cols,
  styles = list(),
  split = "none",
  notes = character(),
  frame = "print",
  caption = character(),
  label = "",
  box = NA_character_
) {
  structure(
    list(
      grid = list(
        nhead = as.integer(nhead),
        nbody = nrow(rows) - as.integer(nhead),
        nrowhead = as.integer(nrowhead)
      ),
      cells = cells,
      lines = as.character(lines),
      rows = rows,
      cols = cols,
      styles = styles,
      split = split,
      notes = as.character(notes),
      frame = frame,
      caption = as.character(caption),
      label = label,
      box = box
    ),
    class = "sasonr_render_table"
  )
}

render_bad <- function(what, msg) {
  rlang::abort(paste0("Invalid ", what, ": ", msg), class = "sasonr_internal_error")
}

render_check_values <- function(what, x, name, allowed) {
  if (!is.character(x) || anyNA(x) || !all(x %in% allowed)) {
    render_bad(
      what,
      paste0("`", name, "` must be one of ", paste(allowed, collapse = ", "))
    )
  }
}

render_check_cols <- function(what, df, name, need) {
  if (!is.data.frame(df) || !all(need %in% names(df))) {
    render_bad(what, paste0("`", name, "` must have the columns ", paste(need, collapse = ", ")))
  }
}

# The grid position each cell covers, as one integer vector (column-major
# position in an nr x nc grid), and the cell it belongs to. Linear in the
# total area of the cells.
render_cell_positions <- function(cells, nr) {
  h <- cells$r1 - cells$r0 + 1L
  w <- cells$c1 - cells$c0 + 1L
  area <- h * w
  cell <- rep.int(seq_along(area), area)
  k <- sequence(area) - 1L
  ww <- w[cell]
  r <- cells$r0[cell] + k %/% ww
  c <- cells$c0[cell] + k %% ww
  list(pos = (c - 1L) * nr + r, cell = cell)
}

validate_sasonr_render_table <- function(x) {
  what <- "sasonr_render_table"
  if (!inherits(x, what) || !is.list(x)) {
    render_bad(what, "not a list of class sasonr_render_table")
  }
  g <- x$grid
  ok_int <- function(v) is.integer(v) && length(v) == 1L && !is.na(v) && v >= 0L
  if (!is.list(g) || !ok_int(g$nhead) || !ok_int(g$nbody) || !ok_int(g$nrowhead)) {
    render_bad(what, "`grid` must hold the counts nhead, nbody, nrowhead")
  }
  render_check_cols(what, x$rows, "rows", c("part", "header", "keep_next", "page_before", "group"))
  render_check_cols(what, x$cols, "cols", c("role", "repeated", "lst_width", "width"))
  nr <- nrow(x$rows)
  nc <- nrow(x$cols)
  if (g$nhead + g$nbody != nr) {
    render_bad(what, "`grid` nhead + nbody must equal the number of rows")
  }
  if (g$nrowhead > nc) {
    render_bad(what, "`grid$nrowhead` exceeds the number of columns")
  }
  render_check_values(what, x$rows$part, "rows$part", render_parts)
  render_check_values(what, x$cols$role, "cols$role", render_col_roles)

  cells <- x$cells
  render_check_cols(
    what,
    cells,
    "cells",
    c(
      "r0",
      "r1",
      "c0",
      "c1",
      "part",
      "nline",
      "value_num",
      "value_chr",
      "type",
      "just",
      "valign",
      "element",
      "style"
    )
  )
  for (v in c("r0", "r1", "c0", "c1", "nline", "style")) {
    if (!is.integer(cells[[v]])) render_bad(what, paste0("`cells$", v, "` must be integer"))
  }
  if (anyNA(cells$r0) || anyNA(cells$r1) || anyNA(cells$c0) || anyNA(cells$c1)) {
    render_bad(what, "cell coordinates must not be missing")
  }
  if (
    any(cells$r0 < 1L) ||
      any(cells$c0 < 1L) ||
      any(cells$r1 < cells$r0) ||
      any(cells$c1 < cells$c0) ||
      any(cells$r1 > nr) ||
      any(cells$c1 > nc)
  ) {
    render_bad(what, "a cell lies outside the grid or has r1 < r0 / c1 < c0")
  }
  render_check_values(what, cells$part, "cells$part", render_parts)
  render_check_values(what, cells$type, "cells$type", render_types)
  render_check_values(what, cells$just, "cells$just", render_just)
  render_check_values(what, cells$valign, "cells$valign", render_valign)
  if (!is.character(cells$element) || anyNA(cells$element) || any(!nzchar(cells$element))) {
    render_bad(what, "`cells$element` must name a style element")
  }
  if (!is.double(cells$value_num) || !is.character(cells$value_chr)) {
    render_bad(what, "`cells$value_num` must be double and `cells$value_chr` character")
  }
  st <- cells$style[!is.na(cells$style)]
  if (!is.list(x$styles) || any(st < 1L) || any(st > length(x$styles))) {
    render_bad(what, "`cells$style` must index `styles`")
  }
  if (anyNA(cells$nline) || any(cells$nline < 1L)) {
    render_bad(what, "every cell has at least one line")
  }
  if (!is.character(x$lines) || anyNA(x$lines) || length(x$lines) != sum(cells$nline)) {
    render_bad(what, "`lines` must hold sum(cells$nline) strings")
  }

  # Every grid position is covered exactly once: the areas add up to the grid
  # and no position is counted twice.
  area <- sum(as.double(cells$r1 - cells$r0 + 1L) * (cells$c1 - cells$c0 + 1L))
  if (area > as.double(nr) * nc) {
    render_bad(what, "overlapping cells")
  }
  p <- render_cell_positions(cells, nr)
  count <- tabulate(p$pos, nbins = nr * nc)
  if (any(count > 1L)) {
    pos <- which(count > 1L)[1L]
    ids <- p$cell[p$pos == pos]
    render_bad(
      what,
      paste0(
        "overlapping cells ",
        paste(ids, collapse = " and "),
        " at row ",
        (pos - 1L) %% nr + 1L,
        ", column ",
        (pos - 1L) %/% nr + 1L
      )
    )
  }
  if (any(count == 0L)) {
    pos <- which(count == 0L)[1L]
    render_bad(
      what,
      paste0(
        "a grid position without a cell (row ",
        (pos - 1L) %% nr + 1L,
        ", column ",
        (pos - 1L) %/% nr + 1L,
        ")"
      )
    )
  }

  render_check_values(what, x$split, "split", render_splits)
  if (length(x$split) != 1L) {
    render_bad(what, "`split` must be one string")
  }
  render_check_values(what, x$frame, "frame", render_frames)
  if (length(x$frame) != 1L) {
    render_bad(what, "`frame` must be one string")
  }
  if (!is.character(x$notes) || anyNA(x$notes)) {
    render_bad(what, "`notes` must be a character vector")
  }
  if (!is.character(x$caption) || anyNA(x$caption)) {
    render_bad(what, "`caption` must be a character vector")
  }
  if (!rlang::is_string(x$label)) {
    render_bad(what, "`label` must be one string")
  }
  if (!is.character(x$box) || length(x$box) != 1L) {
    render_bad(what, "`box` must be one string or NA")
  }
  invisible(x)
}

# Display helpers ---------------------------------------------------------------

# Display text of values (trimmed): formatted, else BEST12. / character value.
proc_value_text <- function(x, info) {
  if (is.character(x)) {
    s <- if (is.null(info$fmt)) x else sas_fmt_apply(x, info$fmt)
    return(trimws(chr_rtrim(s), which = "left") |> chr_rtrim())
  }
  trimws(sas_fmt_apply(x, info$fmt))
}

# Numeric values are right aligned unless a user-defined format turns them into
# labels.
proc_right_align <- function(info) {
  !info$char && (is.null(info$fmt) || is.null(user_fmt(info$fmt$name, FALSE)))
}

# The failure of a TABULATE table in one destination: the message names the
# destination; the layout builders and renderers use it.
tab_layout_fail <- function(dest) {
  what <- switch(
    dest,
    listing = "listing",
    html = "HTML output",
    rtf = "ODS RTF output"
  )
  function(x) abort_unsupported(paste0("the PROC TABULATE ", what, " of ", x))
}

# The lines of every cell, as a list (one element per cell). For renderers
# that need them cell by cell; built in one pass.
render_cell_lines <- function(x) {
  split(x$lines, rep.int(seq_along(x$cells$nline), x$cells$nline))
}

# The lines of each cell joined by `sep` (`nl` lines per cell, `lines` all
# lines in cell order), as paste(collapse = sep) of each cell gives them
# (the `value_chr` of cells); one vectorised pass per line position.
render_join_lines <- function(lines, nl, sep = "\n") {
  out <- rep("", length(nl))
  if (!length(nl)) {
    return(out)
  }
  start <- cumsum(nl) - nl
  for (k in seq_len(max(nl))) {
    i <- which(nl >= k)
    out[i] <- if (k == 1L) {
      paste0(lines[start[i] + 1L])
    } else {
      paste0(out[i], sep, lines[start[i] + k])
    }
  }
  out
}

# Title or footnote lines, one row per inline run. `line` is the TITLEn /
# FOOTNOTEn number (1-10); `seg` numbers the J= segments of a line; `kind`
# is "text" (literal text) or "field" (`text` names the field: page,
# numpages). A line number without runs between filled ones is an empty line.
render_runs <- function(line, seg = 1L, just = "c", kind = "text", text = "") {
  n <- length(line)
  rc <- function(x) vctrs::vec_recycle(x, n)
  render_frame(list(
    line = as.integer(line),
    seg = rc(as.integer(seg)),
    just = rc(as.character(just)),
    kind = rc(as.character(kind)),
    text = rc(as.character(text))
  ))
}

# The items of a document in output order: a table (index into `tables`, with
# its BY line or NA) or a break ("section" / "paragraphs").
render_items <- function(kind, table = NA_integer_, byline = NA_character_, brk = NA_character_) {
  n <- length(kind)
  rc <- function(x) vctrs::vec_recycle(x, n)
  render_frame(list(
    kind = as.character(kind),
    table = rc(as.integer(table)),
    byline = rc(as.character(byline)),
    brk = rc(as.character(brk))
  ))
}

render_doc_options <- function(
  bodytitle = FALSE,
  startpage = "yes",
  style = "RTF",
  orientation = "portrait",
  margins = c(top = NA_real_, bottom = NA_real_, left = NA_real_, right = NA_real_)
) {
  list(
    bodytitle = bodytitle,
    startpage = startpage,
    style = style,
    orientation = orientation,
    margins = margins
  )
}

new_sasonr_render_doc <- function(
  titles = render_runs(integer()),
  footnotes = render_runs(integer()),
  tables = list(),
  items = render_items(character()),
  options = render_doc_options()
) {
  structure(
    list(
      titles = titles,
      footnotes = footnotes,
      tables = tables,
      items = items,
      options = options
    ),
    class = "sasonr_render_doc"
  )
}

render_validate_runs <- function(what, runs, name) {
  render_check_cols(what, runs, name, c("line", "seg", "just", "kind", "text"))
  if (!is.integer(runs$line) || anyNA(runs$line) || any(runs$line < 1L | runs$line > 10L)) {
    render_bad(what, paste0("`", name, "$line` must be 1-10"))
  }
  if (!is.integer(runs$seg) || anyNA(runs$seg) || any(runs$seg < 1L)) {
    render_bad(what, paste0("`", name, "$seg` must be a positive integer"))
  }
  # runs are in order: by line, then by segment
  n <- length(runs$line)
  if (n > 1L) {
    dl <- diff(runs$line)
    ds <- diff(runs$seg)
    if (any(dl < 0L) || any(dl == 0L & ds < 0L)) {
      render_bad(what, paste0("`", name, "` must be ordered by line and segment"))
    }
  }
  render_check_values(what, runs$just, paste0(name, "$just"), c("l", "c", "r"))
  render_check_values(what, runs$kind, paste0(name, "$kind"), render_run_kinds)
  if (!is.character(runs$text) || anyNA(runs$text)) {
    render_bad(what, paste0("`", name, "$text` must be character"))
  }
  f <- runs$kind == "field"
  if (!all(runs$text[f] %in% render_fields)) {
    render_bad(
      what,
      paste0("`", name, "` fields must be one of ", paste(render_fields, collapse = ", "))
    )
  }
}

# `deep = TRUE` validates every render table of the document as well.
validate_sasonr_render_doc <- function(x, deep = TRUE) {
  what <- "sasonr_render_doc"
  if (!inherits(x, what) || !is.list(x)) {
    render_bad(what, "not a list of class sasonr_render_doc")
  }
  render_validate_runs(what, x$titles, "titles")
  render_validate_runs(what, x$footnotes, "footnotes")
  if (!is.list(x$tables) || !all(vapply(x$tables, inherits, logical(1), "sasonr_render_table"))) {
    render_bad(what, "`tables` must be a list of sasonr_render_table")
  }
  it <- x$items
  render_check_cols(what, it, "items", c("kind", "table", "byline", "brk"))
  render_check_values(what, it$kind, "items$kind", render_item_kinds)
  tb <- it$kind == "table"
  if (
    anyNA(it$table[tb]) ||
      any(it$table[tb] < 1L | it$table[tb] > length(x$tables)) ||
      !all(is.na(it$table[!tb]))
  ) {
    render_bad(what, "a table item must index `tables` (and only table items do)")
  }
  if (!all(is.na(it$byline[!tb]))) {
    render_bad(what, "only table items carry a BY line")
  }
  if (anyNA(it$brk[!tb]) || !all(it$brk[!tb] %in% render_breaks) || !all(is.na(it$brk[tb]))) {
    render_bad(what, "a break item must be one of section, paragraphs")
  }
  o <- x$options
  if (
    !is.list(o) ||
      !rlang::is_bool(o$bodytitle) ||
      !rlang::is_string(o$startpage) ||
      !rlang::is_string(o$style) ||
      !rlang::is_string(o$orientation) ||
      !is.double(o$margins)
  ) {
    render_bad(what, "`options` must hold bodytitle, startpage, style, orientation, margins")
  }
  render_check_values(what, o$startpage, "options$startpage", render_startpage)
  render_check_values(what, o$orientation, "options$orientation", render_orientation)
  if (deep) {
    for (t in x$tables) {
      validate_sasonr_render_table(t)
    }
  }
  invisible(x)
}
