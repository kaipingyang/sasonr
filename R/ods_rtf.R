# ODS RTF: the RTF document of the tables written while the RTF destination
# is open (ODS RTF FILE= ... ODS RTF CLOSE), default style.
#
# The ODS RTF output of PROC PRINT:
# - one table per page of the procedure (BY group); the BY line is a bold
#   paragraph before its table; there are no page breaks (Word paginates
#   from \trhdr / \trkeep);
# - every row has \trkeep; the heading row has \trhdr; the paragraphs of the
#   heading row and of the second-to-last row have \keepn;
# - cell borders: top 15 on the heading row, bottom 5 (15 on the last row of
#   the table), left 15 on the first column and 5 on the others, right 15 on
#   the last column; heading cells bottom-aligned, others top-aligned;
#   background colour 17 for the heading row, the row-header column (Obs or
#   ID) and the sum rows, 8 otherwise;
# - text: heading, row-header column and sum rows bold 11 pt (\b\fs22), data
#   10 pt (\fs20); numbers and Obs right-aligned, character values left;
#   SPLIT= line breaks as {\line};
# - column width (twips): 125 plus the widest cell of the column, a cell's
#   text width being the sum of its character advances in 1/2048 twips
#   (regular 10 pt and bold 11 pt tables, rounded once); a heading wraps at
#   blanks, so its widest word counts; the first column adds 10.
# Characters without a known advance fail loud. The fonts, colours, sizes,
# borders, padding and the width rule above are the attributes of the style
# elements of Styles.RTF (ods_styles.R); the renderers read them from there.

# A PROC PRINT table wider than W = 11506 twips (the table width being 10
# plus the column widths) is split into column groups, each a table of its
# own after an empty paragraph.  The number of groups k is what filling each
# group up to W gives; each group then takes columns while its width stays
# within (W + table width / k) / 2, and when that would need more than k
# groups the groups filled up to W are kept.  A column is at most (W - 10) / 2
# = 5748 wide (its text wraps).  The Obs or ID column starts every group and
# counts once per group in the table width (the 10 once).  Each group ends
# with its own N line; each BY group is split
# on its own.  Groups with several ID variables or sum rows are not supported
# (fail loud).  The PROC TABULATE tables wider than 9322 twips are
# not supported either (fail loud).
rtf_one_group_max <- 9322
rtf_page_body <- 11506

# The column groups (lists of column numbers) of a PROC PRINT table whose
# columns are `widths` wide (without the 10 of the first column); the first
# `nhead` columns (Obs or ID) start every group.
rtf_print_groups <- function(widths, nhead = 0L) {
  head <- seq_len(nhead)
  start <- 10 + sum(widths[head])
  body <- setdiff(seq_along(widths), head)
  # the group of each column, filled in order up to `limit`
  fill <- function(limit) {
    if (!length(body)) {
      return(list(head))
    }
    gid <- integer(length(body))
    g <- 1L
    n <- 0L
    w <- start
    for (q in seq_along(body)) {
      wj <- widths[body[q]]
      if (n > 0L && w + wj > limit) {
        g <- g + 1L
        n <- 0L
        w <- start
      }
      gid[q] <- g
      n <- n + 1L
      w <- w + wj
    }
    unname(lapply(split(body, gid), function(b) c(head, b)))
  }
  greedy <- fill(rtf_page_body)
  k <- length(greedy)
  if (k == 1L) {
    return(greedy)
  }
  bal <- fill((rtf_page_body + (10 + k * sum(widths[head]) + sum(widths[body])) / k) / 2)
  if (length(bal) > k) greedy else bal
}

rtf_escape <- function(s) {
  s <- gsub("\\", "\\\\", s, fixed = TRUE)
  s <- gsub("{", "\\{", s, fixed = TRUE)
  s <- gsub("}", "\\}", s, fixed = TRUE)
  # characters outside ASCII as \uN; (UTF-16 code units, signed), all
  # strings at once
  na <- which(!stringi::stri_enc_isascii(s))
  if (!length(na)) {
    return(s)
  }
  cps <- lapply(enc2utf8(s[na]), utf8ToInt)
  u <- unlist(cps, use.names = FALSE)
  txt <- character(length(u))
  asc <- u < 128L
  txt[asc] <- intToUtf8(u[asc], multiple = TRUE)
  sgn <- function(x) x - ifelse(x > 32767L, 65536L, 0L)
  bmp <- !asc & u <= 0xFFFFL
  txt[bmp] <- paste0("\\u", sgn(u[bmp]), ";")
  sup <- which(u > 0xFFFFL)
  if (length(sup)) {
    v <- u[sup] - 0x10000L
    hi <- 0xD800L + bitwAnd(bitwShiftR(v, 10L), 0x3FFL)
    lo <- 0xDC00L + bitwAnd(v, 0x3FFL)
    txt[sup] <- paste0("\\u", sgn(hi), ";\\u", sgn(lo), ";")
  }
  s[na] <- render_join_lines(txt, lengths(cps), "")
  s
}

# The document prefix: the font and colour tables of `style`, page setup and
# the header and footer blocks (`frame`, rtf_frame(); empty by default).
rtf_prefix <- function(
  style = ods_style("RTF"),
  time = Sys.time(),
  frame = rtf_frame(NULL, style),
  empty = FALSE
) {
  lt <- as.POSIXlt(time)
  f <- style$fonts
  ct <- style$colors
  if (empty) {
    # a document without tables: the first font and the 16 colours of the
    # standard table only, no section, header or footer
    f <- f[f$slot == 1L, , drop = FALSE]
    ct <- ct[ct$index <= 16L, , drop = FALSE]
  }
  c(
    "{\\rtf1\\ansi\\ansicpg1252\\uc1\\deff0\\deflang1033\\deflangfe1033",
    "{\\fonttbl",
    paste0(
      "{\\f",
      f$slot,
      "\\f",
      f$family,
      "\\fprq",
      f$pitch,
      "\\fcharset",
      f$charset,
      " ",
      f$name,
      ";}"
    ),
    "}{\\colortbl;",
    sprintf("\\red%s\\green%s\\blue%s;", ct$red, ct$green, ct$blue),
    "}{\\stylesheet{\\widctlpar\\adjustright\\fs20\\cgrid\\snext0 Normal;}{\\*\\cs10\\additive Default Paragraph Font;}",
    sprintf(
      "}{\\info{\\title sasonr output}{\\author sasonr}{\\creatim\\yr%d\\mo%d\\dy%d\\hr%d\\min%d\\sec%d}}",
      lt$year + 1900L,
      lt$mon + 1L,
      lt$mday,
      lt$hour,
      lt$min,
      as.integer(lt$sec)
    ),
    paste0(
      "\\widowctrl\\ftnbj\\aenddoc\\formshade\\viewkind1\\viewscale100\\pgbrdrhead\\pgbrdrfoot\\fet0\\paperw12240\\paperh15840\\margl360\\margr360\\margt360\\margb360",
      if (empty) "}"
    ),
    if (!empty) {
      c(
        "\\sectd\\linex0\\endnhere\\headery720\\footery360\\marglsxn360\\margrsxn360\\margtsxn360\\margbsxn360",
        frame$header
      )
    }
  )
}

# A line that starts with `rtf_glue` continues the line before it (the
# document is written with these joins, rtf_doc_lines()).
rtf_glue <- "\001"

rtf_doc_lines <- function(x) {
  x <- paste(x, collapse = "\n")
  gsub(paste0("\n", rtf_glue), "", x, fixed = TRUE)
}

# The bookmark at the start of the k-th table (k from 0) of a document: the
# default anchor names of ODS are IDX, IDX1, IDX2, ...
rtf_bookmark <- function(k) {
  id <- if (k == 0L) "IDX" else paste0("IDX", k)
  paste0(
    rtf_glue,
    "{\\upr{\\*\\bkmkstart ",
    id,
    "}{\\*\\ud{\\*\\bkmkstart ",
    id,
    "}}}{\\*\\bkmkend ",
    id,
    "}"
  )
}

# The table attributes the cell definitions use.
rtf_table_attrs <- function(style) {
  ods_table_style(style, c("frame_width", "rule_width", "border_color", "cell_padding", "origin"))
}

# One border of a cell definition, `w` twips wide.
rtf_border <- function(side, w, tbl) {
  paste0("\\clbrdr", side, "\\brdrs\\brdrw", w, "\\brdrcf", tbl$border_color)
}

# The rows of the data frame of `args` (recycled to one length) and the
# distinct ones: `id` the row's distinct row, `u` the distinct rows in order
# of first appearance. The cell definitions and paragraph heads of a table take
# few distinct values, so their strings are built once per distinct row.
rtf_distinct_rows <- function(args) {
  n <- max(lengths(args))
  key <- vctrs::new_data_frame(lapply(args, rep_len, length.out = n), n = n)
  id <- vctrs::vec_group_id(key)
  list(id = as.integer(id), u = vctrs::vec_slice(key, !duplicated(id)))
}

# Cell definitions (vectorised): the frame on the outer edges (top only when
# `top`), rules between cells; `valign` t/c/b, `bg` the background colour.
rtf_cell_defs <- function(x, left, right, top, bottom, valign, bg, tbl, merge = "") {
  fw <- tbl$frame_width
  rw <- tbl$rule_width
  pad <- tbl$cell_padding
  d <- rtf_distinct_rows(list(
    x = x,
    left = left,
    right = right,
    top = top,
    bottom = bottom,
    valign = valign,
    bg = bg,
    merge = merge
  ))
  u <- d$u
  paste0(
    ifelse(u$top, rtf_border("t", fw, tbl), ""),
    rtf_border("b", ifelse(u$bottom, fw, rw), tbl),
    rtf_border("l", ifelse(u$left, fw, rw), tbl),
    ifelse(u$right, rtf_border("r", fw, tbl), ""),
    "\\cltxlrtb",
    u$merge,
    "\\clvertal",
    u$valign,
    "\\clcbpat",
    u$bg,
    "\\clpadt",
    pad,
    "\\clpadft3\\clpadr",
    pad,
    "\\clpadfr3\\cellx",
    u$x
  )[d$id]
}

# The style attributes of a cell paragraph.
rtf_par_attrs <- c("bold", "italic", "space_before", "space_after", "font", "size", "fg")

# Cell paragraphs (vectorised): `a` holds the rtf_par_attrs of each cell's
# element, `align` l/c/r.
rtf_cell_pars <- function(text, keepn, a, align) {
  d <- rtf_distinct_rows(c(list(keepn = keepn, align = align), a[rtf_par_attrs]))
  u <- d$u
  head <- paste0(
    "\\pard\\plain\\intbl",
    ifelse(u$keepn, "\\keepn", ""),
    ifelse(u$bold, "\\b", ""),
    ifelse(u$italic, "\\i", ""),
    "\\sb",
    u$space_before,
    "\\sa",
    u$space_after,
    "\\q",
    u$align,
    "\\f",
    u$font,
    "\\fs",
    u$size,
    "\\cf",
    u$fg,
    "{"
  )
  paste0(head[d$id], text, "\\cell}")
}

# The escaped text of every cell of a render table, its lines joined by
# {\line}.
rtf_cell_texts <- function(m) {
  render_join_lines(rtf_escape(m$lines), m$cells$nline, "{\\line}\n")
}

rtf_valign <- c(t = "t", m = "c", b = "b")

# The rows of one PROC PRINT page (a table of template base.print), from its
# render model (layout_print(tb, "rtf")), in style `style`. Each cell takes
# its background and text attributes from its style element. `keepn_rows` FALSE
# drops \keepn from every row (BODYTITLE); `rowq` is the row justification
# (`c` under CENTER).
rtf_print_table <- function(m, style = ods_style("RTF"), keepn_rows = TRUE, rowq = "l") {
  keepn_on <- keepn_rows
  cl <- m$cells
  mc <- m$cols
  nc <- nrow(mc)
  nrow <- nrow(m$rows)
  tbl <- rtf_table_attrs(style)
  a <- ods_cell_style(m, style, c("bg", rtf_par_attrs))
  # the row-header column: Obs or the ID variable
  role <- seq_len(nc) == 1L & mc$role[1L] %in% c("obs", "id")
  widths <- rtf_col_widths(m, style, function(what) {
    abort_unsupported(paste0("an ODS RTF PROC PRINT table with ", what))
  })
  widths <- pmin(widths, (rtf_page_body - tbl$origin) / 2)
  groups <- rtf_print_groups(widths, if (any(role)) 1L else 0L)
  if (length(groups) > 1L) {
    what <- if (m$id_n > 1L) {
      "several ID variables"
    } else if (any(m$rows$part == "summary")) {
      "sum rows"
    }
    if (!is.null(what)) {
      abort_unsupported(paste0("an ODS RTF PROC PRINT table split into column groups, with ", what))
    }
    if (!keepn_on || rowq != "l") {
      abort_unsupported(
        "an ODS RTF PROC PRINT table split into column groups under BODYTITLE or CENTER"
      )
    }
  }
  esc <- rtf_cell_texts(m)
  valign <- rtf_valign[cl$valign]
  # the cell of each grid position (the N line is the only cell over
  # several columns: it fills its row)
  li <- which(cl$part == "line")
  gi <- which(cl$part != "line")
  owner <- matrix(0L, nrow, nc)
  owner[cbind(cl$r0[gi], cl$c0[gi])] <- gi
  lrow <- if (length(li)) cl$r0[li[1L]] else NA_integer_
  header_r <- m$rows$header
  # one piece of output per group: all its rows at once
  out <- vector("list", 2L * length(groups))
  k <- 0L
  for (g in seq_along(groups)) {
    cols <- groups[[g]]
    gc <- length(cols)
    xs <- tbl$origin + cumsum(widths[cols])
    if (g > 1L) {
      k <- k + 1L
      out[[k]] <- "\\pard\\par"
    }
    # the cells of each row in order: the N line alone in its row, the
    # owners of the group's columns in the others
    nrc <- rep.int(gc, nrow)
    is_l <- seq_len(nrow) %in% lrow
    nrc[is_l] <- 1L
    rr <- rep.int(seq_len(nrow), nrc)
    j <- sequence(nrc)
    ci <- owner[cbind(rr, cols[j])]
    x <- xs[j]
    li_r <- is_l[rr]
    ci[li_r] <- li[1L]
    x[li_r] <- xs[gc]
    n_r <- nrc[rr]
    header <- header_r[rr]
    keepn <- keepn_on & (header | rr == nrow - 1L)
    ar <- lapply(a, `[`, ci)
    defs <- rtf_cell_defs(x, j == 1L, j == n_r, header, rr == nrow, valign[ci], ar$bg, tbl)
    pars <- rtf_cell_pars(esc[ci], keepn, ar, cl$just[ci])
    # each row: its \trowd line, its cell definitions, its cell paragraphs and
    # {\row}
    blk <- 2L + 2L * nrc
    start <- cumsum(blk) - blk
    rows_out <- character(sum(blk))
    rows_out[start + 1L] <- paste0(
      "\\trowd\\trkeep",
      ifelse(header_r, "\\trhdr", ""),
      "\\trq",
      rowq
    )
    rows_out[start[rr] + 1L + j] <- defs
    rows_out[start[rr] + 1L + n_r + j] <- pars
    rows_out[start + blk] <- "{\\row}"
    k <- k + 1L
    out[[k]] <- rows_out
  }
  unlist(out[seq_len(k)], use.names = FALSE)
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

# The BY line: a paragraph in the style element Byline before its table.
rtf_byline <- function(text, style) {
  a <- lapply(
    ods_style_attrs(style, "Byline", c("bg", rtf_par_attrs)),
    `[[`,
    1L
  )
  paste0(
    "\\plain\\pard\\keepn\\chcbpat",
    a$bg,
    if (a$italic) "\\i" else "\\i0",
    if (a$bold) "\\b" else "\\b0",
    "\\sb",
    a$space_before,
    "\\sa",
    a$space_after,
    "\\ql\\f",
    a$font,
    "\\fs",
    a$size,
    "\\cf",
    a$fg,
    "{",
    text,
    "}"
  )
}

#' Write the RTF document of the outputs collected while ODS RTF was open
#' @param outputs List of list(proc, titles, tables); each table holds its
#'   template, BY line, table identity and the render table built by the
#'   procedure before this writer is called.
#' @param file Path of the document.
#' @noRd
rtf_write_document <- function(outputs, file, bodytitle = FALSE) {
  # ODS RTF without STYLE=: Styles.RTF, resolved once for the document
  style <- ods_style("RTF")
  body <- character()
  k <- 0L
  last_tb <- NULL
  last_o <- 0L
  frame <- rtf_frame(NULL, style)
  for (o_id in seq_along(outputs)) {
    o <- outputs[[o_id]]
    center <- isTRUE(o$center)
    if (o_id == 1L) {
      doc <- rtf_render_doc(o, bodytitle)
      frame <- rtf_frame(doc, style, center)
      body <- frame$body
    }
    for (tb in o$tables) {
      tpl <- tb$template
      if (identical(tpl, "base.report")) {
        if (
          bodytitle ||
            center ||
            !isTRUE(o$nocenter) ||
            k > 0L ||
            !is.null(tb$by)
        ) {
          abort_unsupported(paste0(
            "ODS RTF output of PROC REPORT other than one table under NOCENTER ",
            "without BODYTITLE and BY groups"
          ))
        }
      } else if (!tpl %in% c("base.print", "base.tabulate")) {
        abort_unsupported(paste0("the ODS RTF output of PROC ", toupper(o$proc)))
      }
      by <- tb$by
      if ((bodytitle || center) && (k > 0L || !is.null(by) || !identical(tpl, "base.print"))) {
        abort_unsupported(paste0(
          "ODS RTF BODYTITLE or CENTER output other than one PROC PRINT table without BY groups"
        ))
      }
      if (k > 0L) {
        # PROC TABULATE pages: a new section; PROC PRINT BY groups: two
        # empty paragraphs; other sequences of tables are not supported
        prev <- last_tb
        if (
          identical(tpl, "base.tabulate") &&
            identical(prev$table, tb$table) &&
            identical(o_id, last_o)
        ) {
          if (frame$titled) {
            abort_unsupported(
              "TITLE or FOOTNOTE lines in an ODS RTF document of several PROC TABULATE pages"
            )
          }
          body <- c(
            body,
            "\\pard",
            "\\sect\\sectd\\linex0\\endnhere\\headery720\\footery360\\marglsxn360\\margrsxn360\\margtsxn360\\margbsxn360",
            "{\\header\\pard\\plain\\qc{",
            "}}",
            "{\\footer\\pard\\plain\\qc{",
            "}}"
          )
        } else if (
          identical(tpl, "base.print") &&
            identical(prev$template, "base.print") &&
            identical(o_id, last_o)
        ) {
          body <- c(body, "\\pard\\par\\par")
        } else {
          abort_unsupported(
            "an ODS RTF document with the tables of more than one step or TABLE statement"
          )
        }
      }
      # the bookmark of the first table follows the header and footer (and
      # comes before its BY line), that of a later one comes right before
      # its rows; the BY line and the rows continue the line before them
      if (k == 0L) {
        body <- c(body, rtf_bookmark(k))
      }
      if (!is.null(by)) {
        body <- c(
          body,
          paste0(rtf_glue, rtf_byline(rtf_escape(by$text), style)),
          "{\\par}",
          "\\par"
        )
      }
      if (k > 0L) {
        body <- c(body, rtf_bookmark(k))
      }
      rows <- if (identical(tpl, "base.report")) {
        rtf_report_table(tb$render, style)
      } else if (identical(tpl, "base.tabulate")) {
        rtf_tabulate_table(tb$render, rtf_widths_override(tb), style)
      } else {
        rtf_print_table(
          tb$render,
          style,
          keepn_rows = !bodytitle,
          rowq = if (center) "c" else "l"
        )
      }
      rows[1L] <- paste0(rtf_glue, rows[1L])
      body <- c(body, rows)
      k <- k + 1L
      last_tb <- tb
      last_o <- o_id
    }
  }
  # BODYTITLE: the document ends with an empty centred paragraph group
  if (k == 0L) {
    # no table: the document is the prefix alone
    if (bodytitle) {
      abort_unsupported("an ODS RTF BODYTITLE document without tables")
    }
    doc <- rtf_prefix(style, frame = frame, empty = TRUE)
  } else {
    end <- if (bodytitle) c("\\pard{\\par}{\\pard\\plain\\qc{", "}\\par}}") else "\\pard}"
    doc <- c(rtf_prefix(style, frame = frame), body, end)
  }
  if (!dir.exists(dirname(file))) {
    abort_runtime(paste0("Physical file does not exist, ", file))
  }
  con <- file(file, open = "wb")
  on.exit(close(con))
  writeLines(rtf_doc_lines(doc), con, useBytes = TRUE)
  invisible(file)
}

# The rows of one PROC TABULATE table, from its render model
# (layout_tabulate(tb, "rtf")), in style `style`: a cell over several grid
# columns is one RTF cell whose \cellx is the right edge of its last column;
# a cell over several grid rows is \clvmgf on its first row and \clvmrg on
# the others. Each cell takes its background and text attributes from its
# style element; the page text above the table is in the element
# BeforeCaption. Cells are justified and aligned as the model says (the
# corner cell vertically centred); a row has \keepn when it is a heading
# row, lies in a vertical merge that goes on in the next row, or is the
# second-to-last row. A table wider than one column group fails loud.
rtf_tabulate_table <- function(m, widths = NULL, style = ods_style("RTF")) {
  fail <- tab_layout_fail("rtf")
  cells <- m$cells
  nh <- m$grid$nhead
  ncol <- nrow(m$cols)
  nrow <- nrow(m$rows)
  tbl <- rtf_table_attrs(style)
  a <- ods_cell_style(m, style, c("bg", rtf_par_attrs))
  if (is.null(widths)) {
    widths <- rtf_col_widths(m, style, fail)
    widths[1L] <- widths[1L] + tbl$origin
  }
  if (sum(widths) > rtf_one_group_max) {
    fail("a table that may be split into column groups")
  }
  text <- vapply(render_cell_lines(m), paste, "", collapse = " ", USE.NAMES = FALSE)
  xs <- cumsum(widths)
  owner <- matrix(0L, nrow, ncol)
  p <- render_cell_positions(cells, nrow)
  owner[p$pos] <- p$cell
  rr <- seq_len(nrow)
  # a body row inside a vertical merge that goes on below it keeps with the
  # next row
  vm <- cells$r1 > cells$r0 & cells$r0 > nh
  in_merge <- logical(nrow)
  in_merge[sequence(cells$r1[vm] - cells$r0[vm], cells$r0[vm])] <- TRUE
  keepn_row <- rr <= nh | rr == nrow - 1L | in_merge
  page <- length(m$caption) > 0L
  out <- vector("list", nrow + 1L)
  # the page text: a heading row of one cell over the table, bottom border
  # only; the table below it has no top border
  if (page) {
    ac <- lapply(ods_style_attrs(style, "BeforeCaption", c("bg", rtf_par_attrs)), `[[`, 1L)
    out[[1L]] <- c(
      "\\trowd\\trkeep\\trhdr\\trql",
      paste0(
        rtf_border("b", tbl$frame_width, tbl),
        "\\cltxlrtb\\clvertalb\\clcbpat",
        ac$bg,
        "\\clpadt",
        tbl$cell_padding,
        "\\clpadft3\\clpadr",
        tbl$cell_padding,
        "\\clpadfr3\\cellx",
        xs[ncol]
      ),
      rtf_cell_pars(rtf_escape(m$caption), TRUE, ac, "l"),
      "{\\row}"
    )
  }
  for (r in rr) {
    header <- r <= nh
    # the cells of the row in column order (a cell over several columns once)
    ci <- owner[r, ]
    ci <- ci[c(TRUE, ci[-1L] != ci[-ncol])]
    r0 <- cells$r0[ci]
    r1 <- cells$r1[ci]
    start <- r0 == r
    merge <- ifelse(r1 > r0, ifelse(start, "\\clvmgf", "\\clvmrg"), "")
    defs <- rtf_cell_defs(
      xs[cells$c1[ci]],
      cells$c0[ci] == 1L,
      cells$c1[ci] == ncol,
      r0 == 1L & !page,
      r1 == nrow,
      rtf_valign[cells$valign[ci]],
      a$bg[ci],
      tbl,
      merge
    )
    s <- ci[start]
    pars <- character(length(ci))
    pars[!start] <- paste0("\\pard\\plain\\intbl", if (keepn_row[r]) "\\keepn", "{\\cell}")
    if (length(s)) {
      pars[start] <- rtf_cell_pars(
        vapply(text[s], rtf_escape, "", USE.NAMES = FALSE),
        keepn_row[r],
        lapply(a, `[`, s),
        cells$just[s]
      )
    }
    out[[r + 1L]] <- c(
      paste0("\\trowd\\trkeep", if (header) "\\trhdr", "\\trql"),
      defs,
      pars,
      "{\\row}"
    )
  }
  unlist(out, use.names = FALSE)
}

# Test hook: column widths given from outside (options(sasonr.rtf_widths =
# list(<widths>, ...)), one vector per table in order); NULL otherwise.
rtf_widths_override <- function(tb) {
  w <- getOption("sasonr.rtf_widths")
  if (is.null(w)) {
    return(NULL)
  }
  k <- getOption("sasonr.rtf_widths_k", 0L) + 1L
  options(sasonr.rtf_widths_k = k)
  w[[k]]
}
