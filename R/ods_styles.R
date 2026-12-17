# The style layer of the render model (spec 14 section C.3) and the column
# widths of ODS RTF tables (section C.2).
#
# A cell of a render table names its style element (`cells$element`:
# Header, RowHeader, Data, Total, BoxHeader, LineContent). A style is
# resolved once (and kept for the session) into a table with one row per
# style element and one column per attribute; the renderers look up the
# attributes of each cell's element instead of writing fixed values. An
# attribute left empty is not known for the style: a renderer that needs it
# fails loud, as does an element the style does not list.
#
# Styles:
# - "RTF": Styles.RTF, the style of ODS RTF without STYLE= (the default style
#   of the RTF destination). The element table is inst/rtf/styles/rtf.csv
#   (sizes in half points, colours as indices into the colour table,
#   spacing and widths in twips), the font table rtf_fonts.csv and the
#   colour table rtf_colors.csv. The element "Table" holds the attributes of
#   the table: the width of the frame and of the rules between cells, the
#   border colour, the cell padding, and the width rule (the padding added
#   to the text width of a column, the offset of the first column).
#   `measure` says how a cell's text counts for its column width: "word"
#   (headings wrap at blanks, so their widest word counts) or "text".
# - "HTMLBlue": the HTML view of sas_ods_html(): each element as a kind of grid
#   cell (render_html_grid(): class sas-<kind>, <th> or <td>), drawn by
#   inst/css/sasonr.css.
# Any other style fails loud.

ods_style <- local({
  cache <- list()
  function(name = "RTF") {
    st <- cache[[name]]
    if (is.null(st)) {
      st <- switch(
        name,
        RTF = ods_style_rtf(),
        HTMLBlue = ods_style_htmlblue(),
        abort_unsupported(paste0("the ODS style ", name))
      )
      cache[[name]] <<- st
    }
    st
  }
})

ods_style_read <- function(file) {
  utils::read.csv(
    system.file("rtf", "styles", file, package = "sasonr"),
    stringsAsFactors = FALSE,
    na.strings = "",
    encoding = "UTF-8"
  )
}

ods_style_rtf <- function() {
  structure(
    list(
      name = "RTF",
      elements = ods_style_read("rtf.csv"),
      fonts = ods_style_read("rtf_fonts.csv"),
      colors = ods_style_read("rtf_colors.csv")
    ),
    class = "sasonr_ods_style"
  )
}

ods_style_htmlblue <- function() {
  structure(
    list(
      name = "HTMLBlue",
      elements = data.frame(
        element = c("Header", "RowHeader", "Data", "Total", "BoxHeader", "LineContent"),
        kind = c("header", "rowheader", "data", "header", "header", "linecontent"),
        stringsAsFactors = FALSE
      )
    ),
    class = "sasonr_ods_style"
  )
}

# The attributes `attrs` of the style elements `element` (a vector, one per
# cell): a list of vectors, one per attribute, in the order of `element`.
# An element the style does not list, or an attribute without a value for
# one of them, fails loud.
ods_style_attrs <- function(style, element, attrs) {
  el <- style$elements
  u <- unique(element)
  k <- match(u, el$element)
  if (anyNA(k)) {
    abort_unsupported(paste0(
      "the style element ",
      u[is.na(k)][1L],
      " in the ODS ",
      style$name,
      " style"
    ))
  }
  i <- k[match(element, u)]
  out <- lapply(attrs, function(a) {
    v <- el[[a]]
    if (is.null(v)) {
      v <- rep(NA, nrow(el))
    }
    miss <- is.na(v[k])
    if (any(miss)) {
      abort_unsupported(paste0(
        "the ",
        a,
        " attribute of the style element ",
        u[miss][1L],
        " in the ODS ",
        style$name,
        " style"
      ))
    }
    v[i]
  })
  names(out) <- attrs
  out
}

# The attributes of the cells of render table `m`; cells with style
# overrides (STYLE=, CALL DEFINE) are not supported yet (fail loud).
ods_cell_style <- function(m, style, attrs) {
  if (!all(is.na(m$cells$style))) {
    abort_unsupported(paste0("style overrides on cells in the ODS ", style$name, " style"))
  }
  ods_style_attrs(style, m$cells$element, attrs)
}

# The attributes of the element "Table" (a list of scalars).
ods_table_style <- function(style, attrs) {
  lapply(ods_style_attrs(style, "Table", attrs), `[[`, 1L)
}

# The character advances of the RTF style (1/2048 twips): regular 10 pt
# and bold 11 pt text.
rtf_char_widths <- local({
  tab <- NULL
  function() {
    if (is.null(tab)) {
      f <- system.file("rtf", "char_widths.csv", package = "sasonr")
      tab <<- utils::read.csv(f, stringsAsFactors = FALSE, na.strings = "", encoding = "UTF-8")
    }
    tab
  }
})

# The row of each ASCII character (codes 1 to 127) in the table of
# advances `tab` (NA when it has none).
rtf_ascii_index <- function(tab) {
  match(intToUtf8(1:127, multiple = TRUE), tab$char)
}

# The text widths of strings `s` (twips, without the cell padding): the sum
# of the character advances, rounded once; `bold` per string (recycled). Characters
# without a known advance fail loud.
rtf_text_widths <- function(s, bold) {
  n <- length(s)
  if (!n) {
    return(numeric())
  }
  bold <- rep_len(bold, n)
  tab <- rtf_char_widths()
  if (!anyNA(s) && all(stringi::stri_enc_isascii(s))) {
    # ASCII text: the bytes of all strings at once, looked up by code
    len <- nchar(s, type = "bytes")
    code <- as.integer(charToRaw(paste(s, collapse = "")))
    all <- NULL
    k <- rtf_ascii_index(tab)[code]
  } else {
    ch <- strsplit(s, "", fixed = TRUE)
    ch[!nzchar(s)] <- list(character())
    len <- lengths(ch)
    all <- unlist(ch, use.names = FALSE)
    k <- match(all, tab$char)
  }
  b <- rep.int(bold, len)
  v <- tab$regular_num[k]
  v[b] <- tab$bold_num[k[b]]
  if (anyNA(v)) {
    if (is.null(all)) {
      all <- intToUtf8(code, multiple = TRUE)
    }
    id <- rep.int(seq_len(n), len)
    f <- id[which(is.na(v))[1L]]
    bad <- unique(all[id == f & is.na(v)])
    abort_unsupported(paste0(
      "the ODS RTF width of the character",
      if (length(bad) > 1) "s",
      " '",
      paste(bad, collapse = "', '"),
      "' in ",
      if (bold[f]) "bold" else "regular",
      " text"
    ))
  }
  cs <- c(0, cumsum(as.double(v)))
  e <- cumsum(len)
  round((cs[e + 1L] - cs[e - len + 1L]) / 2048)
}

# The width a cell's text needs (twips, without padding): its widest word
# when `word` (a heading wraps at blanks), else its whole text.
rtf_cell_text_widths <- function(text, word, bold) {
  n <- length(text)
  word <- rep_len(word, n)
  bold <- rep_len(bold, n)
  out <- numeric(n)
  # whole texts: one width each
  plain <- which(!word)
  if (length(plain)) {
    out[plain] <- pmax(0, rtf_text_widths(text[plain], bold[plain]))
  }
  # texts that wrap at blanks: the widest of their words
  wi <- which(word)
  if (length(wi)) {
    pieces <- strsplit(text[wi], " +")
    len <- lengths(pieces)
    id <- rep.int(wi, len)
    w <- rtf_text_widths(unlist(pieces, use.names = FALSE), rep.int(bold[wi], len))
    if (length(w)) {
      # the largest width per cell (cells without pieces stay 0)
      o <- order(id, -w, method = "radix")
      first <- !duplicated(id[o])
      out[id[o][first]] <- pmax(0, w[o][first])
    }
  }
  out
}

# The column widths of an ODS RTF table from its render model (twips): each
# column is the padding plus the widest text of the cells that lie in it
# alone (rtf_cell_text_widths(), bold or regular by the cell's element).
# A heading or a line over k columns makes each of them at least the padding
# plus floor(its width / k); any other cell over several columns that is
# wider than them calls `fail`. The widths do not include the offset of the
# first column (`origin` of the element "Table"): the right edge of column j
# is origin + the sum of the widths up to j.
rtf_col_widths <- function(m, style, fail) {
  cells <- m$cells
  ncol <- nrow(m$cols)
  tbl <- ods_table_style(style, c("width_padding", "origin"))
  a <- ods_cell_style(m, style, c("measure", "bold"))
  text <- render_join_lines(m$lines, cells$nline, " ")
  cw <- rtf_cell_text_widths(text, a$measure == "word", a$bold)
  span <- cells$c1 > cells$c0
  one <- which(!span)
  w <- numeric(ncol)
  if (length(one)) {
    o <- one[order(cells$c0[one], -cw[one], method = "radix")]
    first <- o[!duplicated(cells$c0[o])]
    w[cells$c0[first]] <- pmax(0, cw[first])
  }
  widths <- tbl$width_padding + w
  for (i in which(span)) {
    cols <- cells$c0[i]:cells$c1[i]
    if (cells$part[i] %in% c("head", "line", "text")) {
      widths[cols] <- pmax(widths[cols], tbl$width_padding + floor(cw[i] / length(cols)))
    } else if (
      cw[i] + tbl$width_padding > sum(widths[cols]) + if (cols[1L] == 1L) tbl$origin else 0
    ) {
      fail("a row title over several columns that is wider than them")
    }
  }
  widths
}
