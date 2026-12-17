# PROC REPORT in ODS RTF (spec 14, the REPORT table through the render
# model and the RTF frame of ods_rtf.R).
#
# layout_report_rtf() turns the table "Report" (report_compute()) into one
# `sasonr_render_table` for the RTF destination; rtf_report_table() writes
# its rows. What the destination does, after the SAS 9.4 Procedures Guide
# (REPORT procedure: options that affect only the traditional monospace
# output) and the default style Styles.RTF:
# - the rows of a table: the LINE rows of COMPUTE BEFORE _PAGE_ (one cell
#   over all columns, heading rows), one heading row (the SPLIT= pieces of
#   each heading on lines of their own, centred), then the report rows;
# - WIDTH=, FLOW, SPACING=, HEADLINE, HEADSKIP and the rules and blank lines
#   of BREAK / RBREAK (OL UL DOL DUL SKIP) are for the listing only: the
#   column width comes from the widest cell, as in PROC PRINT (a heading by
#   its widest word); a LINE row over k columns makes each of them at least
#   the padding plus floor(its width / k);
# - values and heading pieces lose their leading and trailing blanks;
#   character values are left-justified, numbers right-justified, a CENTER
#   item centred;
# - summary rows (BREAK / RBREAK SUMMARIZE) are in the style element
#   DataEmphasis; a LINE row is one cell over all columns in the element
#   LineContent, its blanks written as non-breaking spaces, left-justified
#   at @1 and centred without a pointer;
# - borders, \trkeep, \trhdr and \keepn as for PROC PRINT: the frame on the
#   outer edges, \keepn on the heading rows and the second-to-last row.
# Forms outside these fail loud: BREAK ... PAGE, COMPUTE AFTER _PAGE_, a LINE
# pointer other than @1, LEFT or RIGHT on a DEFINE, NOHEADER, an empty
# heading piece, CENTER, a summary value that would set the width of its
# column, and the wide tables rtf_report_narrow() does not place.

layout_report_rtf <- function(tb) {
  a <- attr(tb, "report", exact = TRUE)
  line <- a$line
  fail <- function(what) {
    abort_unsupported(paste0(what, " in ODS RTF output of PROC REPORT"), line)
  }
  shown <- which(!vapply(a$items, function(it) it$noprint, NA))
  if (!length(shown)) {
    abort_unsupported("a PROC REPORT step whose items are all NOPRINT", line)
  }
  its <- a$items[shown]
  nc <- length(shown)
  if (a$noheader) {
    fail("NOHEADER")
  }
  if (any(vapply(its, function(it) isTRUE(it$just_set) && it$just != "c", NA))) {
    fail("LEFT or RIGHT on a DEFINE statement")
  }
  pl <- a$page_lines %||% list()
  if (!is.null(pl$after)) {
    fail("COMPUTE AFTER _PAGE_")
  }
  kind <- a$kind
  if (any(kind == "page")) {
    fail("BREAK or RBREAK with PAGE")
  }
  # the rows the destination shows: values, summaries and LINE rows
  keep <- which(kind %in% c("data", "summary", "text"))
  kind <- kind[keep]
  nb <- length(kind)
  bp <- if (is.null(pl$before)) {
    list(col = integer(), text = character())
  } else {
    pl$before
  }
  nbp <- length(bp$text)
  lcol <- c(bp$col, as.integer(a$lcol[keep][kind == "text"]))
  if (any(!is.na(lcol) & lcol != 1L)) {
    fail("a LINE pointer other than @1")
  }
  nhead <- nbp + 1L
  nr <- nhead + nb
  # the LINE rows of COMPUTE BEFORE _PAGE_
  bcells <- if (nbp) {
    render_cells(
      r0 = seq_len(nbp),
      c0 = 1L,
      c1 = nc,
      part = "text",
      value_chr = bp$text,
      just = ifelse(is.na(bp$col), "c", "l"),
      valign = "b",
      element = "LineContent"
    )
  }
  # the heading row
  heads <- lapply(its, function(it) {
    p <- strsplit(it$heading, a$split, fixed = TRUE)[[1L]]
    p <- trimws(p, "both", "[ ]")
    if (!length(p) || any(!nzchar(p))) {
      fail("an empty heading or heading line")
    }
    # a heading between expansion characters (- = . _ * + or < >) is
    # expanded by REPORT; the RTF form is not placed
    h <- trimws(it$heading)
    f1 <- substr(h, 1L, 1L)
    f2 <- substr(h, nchar(h), nchar(h))
    if (
      nchar(h) > 1L &&
        ((f1 == f2 && f1 %in% c("-", "=", ".", "_", "*", "+")) || (f1 == "<" && f2 == ">"))
    ) {
      fail("a heading between expansion characters")
    }
    p
  })
  hcells <- render_cells(
    r0 = rep(nbp + 1L, nc),
    c0 = seq_len(nc),
    part = "head",
    nline = lengths(heads),
    value_chr = vapply(heads, paste, "", collapse = "\n"),
    just = "c",
    valign = "b",
    element = "Header"
  )
  # the value and summary cells
  vrows <- which(kind != "text")
  nv <- length(vrows)
  just <- vapply(
    its,
    function(it) {
      if (it$just == "c") {
        "c"
      } else if (it$char) {
        "l"
      } else {
        "r"
      }
    },
    ""
  )
  txt <- stringi::stri_trim_both(
    unlist(lapply(a$text[shown], function(t) t[keep][vrows]), use.names = FALSE),
    "[^\\u0020]"
  )
  summ <- rep(kind[vrows] == "summary", times = nc)
  vcells <- render_cells(
    r0 = rep(nhead + vrows, times = nc),
    c0 = rep(seq_len(nc), each = nv),
    part = ifelse(summ, "summary", "body"),
    value_chr = txt,
    type = rep(ifelse(vapply(its, `[[`, NA, "char"), "char", "num"), each = nv),
    just = rep(just, each = nv),
    element = ifelse(summ, "DataEmphasis", "Data")
  )
  # the LINE rows of COMPUTE blocks among the report rows
  trow <- which(kind == "text")
  tcells <- if (length(trow)) {
    lc <- a$lcol[keep][trow]
    render_cells(
      r0 = nhead + trow,
      c0 = 1L,
      c1 = nc,
      part = "text",
      value_chr = a$ltext[keep][trow],
      just = ifelse(is.na(lc), "c", "l"),
      element = "LineContent"
    )
  }
  cells <- vctrs::vec_rbind(bcells, hcells, vcells, tcells)
  cells <- vctrs::vec_slice(cells, order(cells$r0, cells$c0, method = "radix"))
  # the lines of the cells: only values with several lines are split
  v <- cells$value_chr
  v[!nzchar(v)] <- "\001"
  multi <- which(grepl("\n", v, fixed = TRUE))
  lines <- v
  if (length(multi)) {
    sp <- strsplit(v[multi], "\n", fixed = TRUE)
    nl <- rep.int(1L, length(v))
    nl[multi] <- lengths(sp)
    lines <- rep.int(v, nl)
    lines[sequence(nl[multi], (cumsum(nl) - nl)[multi] + 1L)] <- unlist(sp, use.names = FALSE)
  }
  lines[lines == "\001"] <- ""
  m <- new_sasonr_render_table(
    nhead = nhead,
    nrowhead = 0L,
    cells = cells,
    lines = lines,
    rows = render_rows(
      nr,
      part = c(rep("head", nhead), ifelse(kind == "summary", "summary", "body")),
      header = c(rep(TRUE, nhead), rep(FALSE, nb))
    ),
    cols = render_cols(nc),
    split = "none",
    frame = "print"
  )
  validate_sasonr_render_table(m)
}

# The rows of a PROC REPORT table from its render model
# (layout_report_rtf()), in style `style`.
rtf_report_table <- function(m, style = ods_style("RTF")) {
  cl <- m$cells
  nr <- nrow(m$rows)
  tbl <- rtf_table_attrs(style)
  widths <- rtf_col_widths(m, style, function(what) {
    abort_unsupported(paste0("an ODS RTF PROC REPORT table with ", what))
  })
  # a summary value as wide as the widest other value of its column: its
  # italic advances are not measured
  em <- which(cl$element == "DataEmphasis")
  if (length(em)) {
    one <- which(cl$c1 == cl$c0)
    a <- ods_cell_style(m, style, c("measure", "bold"))
    text <- render_join_lines(m$lines, cl$nline, " ")
    cw <- rtf_cell_text_widths(text, a$measure == "word", a$bold)
    other <- setdiff(one, em)
    # the widest other value of each column (0 without one)
    top <- numeric(nrow(m$cols))
    o <- other[order(cl$c0[other], -cw[other], method = "radix")]
    first <- o[!duplicated(cl$c0[o])]
    top[cl$c0[first]] <- pmax(0, cw[first])
    if (any(cw[em] >= top[cl$c0[em]] & nzchar(cl$value_chr[em]))) {
      abort_unsupported(
        "an ODS RTF PROC REPORT summary value as wide as the widest value of its column"
      )
    }
  }
  if (tbl$origin + sum(widths) > rtf_page_body) {
    widths <- rtf_report_narrow(m, style, widths)
  }
  xs <- tbl$origin + cumsum(widths)
  esc <- rtf_cell_texts(m)
  lc <- cl$element == "LineContent"
  esc[lc] <- gsub(" ", "\\~", esc[lc], fixed = TRUE)
  a <- ods_cell_style(m, style, c("bg", rtf_par_attrs))
  valign <- rtf_valign[cl$valign]
  # all rows at once: the cells in row order (stable, so ascending within a
  # row), the cell definitions and paragraphs vectorised over every cell, then
  # placed into one preallocated vector: per row a \trowd line, its n cell
  # definitions, its n paragraphs and the row end
  ord <- order(cl$r0, method = "radix")
  r0 <- cl$r0[ord]
  nper <- tabulate(r0, nbins = nr)
  start <- cumsum(c(0L, 2L + 2L * nper))
  pos <- seq_along(ord) - (cumsum(nper) - nper)[r0]
  header <- m$rows$header
  ar <- lapply(a, `[`, ord)
  defs <- rtf_cell_defs(
    xs[cl$c1[ord]],
    pos == 1L,
    pos == nper[r0],
    r0 == 1L,
    r0 == nr,
    valign[ord],
    ar$bg,
    tbl
  )
  pars <- rtf_cell_pars(
    esc[ord],
    header[r0] | r0 == nr - 1L,
    ar,
    cl$just[ord]
  )
  out <- character(start[nr + 1L])
  rows <- seq_len(nr)
  out[start[rows] + 1L] <- paste0("\\trowd\\trkeep", ifelse(header, "\\trhdr", ""), "\\trql")
  out[start[r0] + 1L + pos] <- defs
  out[start[r0] + 1L + nper[r0] + pos] <- pars
  out[start[rows] + 2L + 2L * nper] <- "{\\row}"
  out
}

# A REPORT table wider than the page (origin plus column widths above
# rtf_page_body) is narrowed, its text wrapping in the narrower cells:
# - the table loses R = round(1.01 * (its width - (rtf_page_body - 1)))
#   twips (round half to even);
# - a column keeps its width when that width is its least one: the widest
#   word of its cells (headings bold) or the share of a LINE over it, and
#   it is at most rtf_narrow_keep_max wide;
# - the one other column loses R (it may be any column, and a single word).
# Fails loud: no column to narrow; several columns to narrow (ODS does not
# share R in proportion to their widths alone); a LINE wider than the page;
# a column with blanks narrowed below its widest word.
rtf_narrow_keep_max <- 4596

rtf_report_narrow <- function(m, style, widths) {
  fail <- function(what) {
    abort_unsupported(paste0("an ODS RTF PROC REPORT table wider than the page ", what))
  }
  cells <- m$cells
  ncol <- length(widths)
  tbl <- ods_table_style(style, c("width_padding", "origin"))
  pad <- tbl$width_padding
  a <- ods_cell_style(m, style, "bold")
  text <- render_join_lines(m$lines, cells$nline, " ")
  word <- rtf_cell_text_widths(text, TRUE, a$bold)
  span <- cells$c1 > cells$c0
  # the least width of each column: its widest word, a LINE's share
  least <- rep(pad, ncol)
  one <- which(!span)
  for (j in seq_len(ncol)) {
    k <- one[cells$c0[one] == j]
    least[j] <- max(least[j], pad + word[k])
  }
  for (i in which(span)) {
    cols <- cells$c0[i]:cells$c1[i]
    full <- rtf_cell_text_widths(text[i], FALSE, a$bold[i])
    if (tbl$origin + pad + full > rtf_page_body) {
      fail("with a LINE wider than the page")
    }
    least[cols] <- pmax(least[cols], pad + floor(full / length(cols)))
  }
  keep <- widths <= least & widths <= rtf_narrow_keep_max
  slack <- widths > least
  move <- which(!keep)
  if (!length(move)) {
    fail("whose columns cannot be narrowed")
  }
  if (length(move) > 1L) {
    fail("with several columns to narrow")
  }
  r <- round(1.01 * (tbl$origin + sum(widths) - (rtf_page_body - 1)))
  out <- widths
  out[move] <- widths[move] - r
  if (out[move] < pad || (slack[move] && out[move] < least[move])) {
    fail("with a column narrowed below its widest word")
  }
  out
}
