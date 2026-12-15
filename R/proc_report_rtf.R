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
# heading piece, CENTER, a table wider than the page (ODS narrows its first
# column by a rule not implemented), a summary value that
# would set the width of its column.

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
  txt <- unlist(
    lapply(a$text[shown], function(t) trimws(t[keep][vrows], "both", "[ ]")),
    use.names = FALSE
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
  lines <- unlist(strsplit(
    ifelse(nzchar(cells$value_chr), cells$value_chr, "\001"),
    "\n",
    fixed = TRUE
  ))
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
    text <- vapply(render_cell_lines(m), paste, "", collapse = " ", USE.NAMES = FALSE)
    cw <- rtf_cell_text_widths(text, a$measure == "word", a$bold)
    other <- setdiff(one, em)
    top <- vapply(
      seq_len(nrow(m$cols)),
      function(j) max(c(0, cw[other[cl$c0[other] == j]])),
      0
    )
    if (any(cw[em] >= top[cl$c0[em]] & nzchar(cl$value_chr[em]))) {
      abort_unsupported(
        "an ODS RTF PROC REPORT summary value as wide as the widest value of its column"
      )
    }
  }
  if (tbl$origin + sum(widths) > rtf_page_body) {
    abort_unsupported("an ODS RTF PROC REPORT table wider than the page")
  }
  xs <- tbl$origin + cumsum(widths)
  esc <- rtf_cell_texts(m)
  lc <- cl$element == "LineContent"
  esc[lc] <- gsub(" ", "\\~", esc[lc], fixed = TRUE)
  a <- ods_cell_style(m, style, c("bg", rtf_par_attrs))
  valign <- rtf_valign[cl$valign]
  out <- vector("list", nr)
  for (r in seq_len(nr)) {
    ci <- which(cl$r0 == r)
    n <- length(ci)
    header <- m$rows$header[r]
    ar <- lapply(a, `[`, ci)
    out[[r]] <- c(
      paste0("\\trowd\\trkeep", if (header) "\\trhdr", "\\trql"),
      rtf_cell_defs(
        xs[cl$c1[ci]],
        seq_len(n) == 1L,
        seq_len(n) == n,
        r == 1L,
        r == nr,
        valign[ci],
        ar$bg,
        tbl
      ),
      rtf_cell_pars(esc[ci], header || r == nr - 1L, ar, cl$just[ci]),
      "{\\row}"
    )
  }
  unlist(out, use.names = FALSE)
}
