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
# Characters without a known advance fail loud.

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

# The text width of a cell (twips, without the cell padding).
rtf_text_width <- function(s, bold) {
  if (!nzchar(s)) {
    return(0)
  }
  w <- rtf_char_widths()
  ch <- strsplit(s, "", fixed = TRUE)[[1]]
  v <- if (bold) w$bold_num[match(ch, w$char)] else w$regular_num[match(ch, w$char)]
  if (anyNA(v)) {
    bad <- unique(ch[is.na(v)])
    abort_unsupported(paste0(
      "the ODS RTF width of the character",
      if (length(bad) > 1) "s",
      " '",
      paste(bad, collapse = "', '"),
      "' in ",
      if (bold) "bold" else "regular",
      " text"
    ))
  }
  round(sum(v) / 2048)
}

rtf_heading_width <- function(lines) {
  words <- unlist(strsplit(lines, " +"))
  max(0, vapply(words, rtf_text_width, 0, bold = TRUE))
}

rtf_escape <- function(s) {
  s <- gsub("\\", "\\\\", s, fixed = TRUE)
  s <- gsub("{", "\\{", s, fixed = TRUE)
  s <- gsub("}", "\\}", s, fixed = TRUE)
  cp <- utf8ToInt(enc2utf8(s))
  if (all(cp < 128L)) {
    return(s)
  }
  paste(
    vapply(
      cp,
      function(u) {
        if (u < 128L) {
          return(intToUtf8(u))
        }
        if (u > 0xFFFFL) {
          u <- u - 0x10000L
          hi <- 0xD800L + bitwAnd(bitwShiftR(u, 10L), 0x3FFL)
          lo <- 0xDC00L + bitwAnd(u, 0x3FFL)
          return(paste0(
            "\\u",
            hi - if (hi > 32767L) 65536L else 0L,
            ";\\u",
            lo - if (lo > 32767L) 65536L else 0L,
            ";"
          ))
        }
        paste0("\\u", if (u > 32767L) u - 65536L else u, ";")
      },
      ""
    ),
    collapse = ""
  )
}

rtf_prefix <- function(time = Sys.time()) {
  lt <- as.POSIXlt(time)
  colors <- c(
    "0,0,0",
    "0,0,255",
    "0,255,255",
    "0,255,0",
    "255,0,255",
    "255,0,0",
    "255,255,0",
    "255,255,255",
    "0,0,128",
    "0,128,128",
    "0,128,0",
    "128,0,128",
    "128,0,0",
    "128,128,0",
    "128,128,128",
    "192,192,192",
    "187,187,187"
  )
  ct <- vapply(
    strsplit(colors, ","),
    function(x) sprintf("\\red%s\\green%s\\blue%s;", x[1], x[2], x[3]),
    ""
  )
  c(
    "{\\rtf1\\ansi\\ansicpg1252\\uc1\\deff0\\deflang1033\\deflangfe1033",
    "{\\fonttbl",
    "{\\f1\\froman\\fprq2\\fcharset0 Times New Roman;}",
    "{\\f2\\fmodern\\fprq1\\fcharset0 Courier;}",
    "}{\\colortbl;",
    ct,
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
    "\\widowctrl\\ftnbj\\aenddoc\\formshade\\viewkind1\\viewscale100\\pgbrdrhead\\pgbrdrfoot\\fet0\\paperw12240\\paperh15840\\margl360\\margr360\\margt360\\margb360",
    "\\sectd\\linex0\\endnhere\\headery720\\footery360\\marglsxn360\\margrsxn360\\margtsxn360\\margbsxn360",
    "{\\header\\pard\\plain\\qc{",
    "}}",
    "{\\footer\\pard\\plain\\qc{",
    "}}"
  )
}

# One cell definition and its paragraph.
rtf_cell_def <- function(x, first, last, top, bottom, valign, bg, merge = "") {
  paste0(
    if (top) "\\clbrdrt\\brdrs\\brdrw15\\brdrcf1",
    "\\clbrdrb\\brdrs\\brdrw",
    bottom,
    "\\brdrcf1",
    "\\clbrdrl\\brdrs\\brdrw",
    if (first) 15 else 5,
    "\\brdrcf1",
    if (last) "\\clbrdrr\\brdrs\\brdrw15\\brdrcf1",
    merge,
    "\\cltxlrtb\\clvertal",
    valign,
    "\\clcbpat",
    bg,
    "\\clpadt60\\clpadft3\\clpadr60\\clpadfr3\\cellx",
    x
  )
}

rtf_cell_par <- function(text, keepn, bold, align) {
  paste0(
    "\\pard\\plain\\intbl",
    if (keepn) "\\keepn",
    if (bold) "\\b",
    "\\sb60\\sa60\\q",
    align,
    "\\f1\\fs",
    if (bold) 22 else 20,
    "\\cf1{",
    text,
    "\\cell}"
  )
}

# The rows of one PROC PRINT page (a table of template base.print), from its
# render model (layout_print(tb, "rtf")).
rtf_print_table <- function(m) {
  cl <- m$cells
  mc <- m$cols
  nc <- nrow(mc)
  lines <- render_cell_lines(m)
  part <- cl$part
  # the row-header column: Obs or the ID variable
  role <- seq_len(nc) == 1L & mc$role[1L] %in% c("obs", "id")
  hi <- which(part == "head")
  heads <- lines[hi[order(cl$c0[hi])]]
  # the observations: a matrix of texts (rows x columns)
  bi <- which(part %in% c("body", "rowhead"))
  bi <- bi[order(cl$c0[bi], cl$r0[bi])]
  nr <- sum(m$rows$part == "body")
  vals <- matrix(unlist(lines[bi], use.names = FALSE), nr, nc)
  # the total rows, each a vector of texts
  sum_rows <- lapply(which(m$rows$part == "summary"), function(r) {
    i <- which(part == "summary" & cl$r0 == r)
    unlist(lines[i[order(cl$c0[i])]], use.names = FALSE)
  })
  widths <- vapply(
    seq_len(nc),
    function(j) {
      hw <- rtf_heading_width(heads[[j]])
      vw <- vapply(vals[, j], rtf_text_width, 0, bold = role[j])
      sw <- vapply(sum_rows, function(r) rtf_text_width(r[j], bold = TRUE), 0)
      w <- max(hw, vw, sw, 0)
      125 + w
    },
    0
  )
  li <- which(part == "line")
  n_row <- if (length(li)) lines[[li]]
  # the N line spans the columns like a heading over several columns: each
  # column is at least 125 + floor(N line width / number of columns), +10 on
  # the first
  if (!is.null(n_row)) {
    need <- 125 + floor(rtf_text_width(n_row, bold = FALSE) / nc)
    widths <- pmax(widths, need)
  }
  widths <- pmin(widths, (rtf_page_body - 10) / 2)
  groups <- rtf_print_groups(widths, if (any(role)) 1L else 0L)
  if (length(groups) > 1L) {
    what <- if (m$id_n > 1L) {
      "several ID variables"
    } else if (length(sum_rows)) {
      "sum rows"
    }
    if (!is.null(what)) {
      abort_unsupported(paste0("an ODS RTF PROC PRINT table split into column groups, with ", what))
    }
  }
  align <- ifelse(mc$char, "l", "r")
  total <- 1L + nr + length(sum_rows) + if (!is.null(n_row)) 1L else 0L
  # the texts of the rows (escaped): the heading row, the observations, the
  # total rows
  esc_heads <- vapply(
    heads,
    function(h) paste(vapply(h, rtf_escape, ""), collapse = "{\\line}\n"),
    ""
  )
  esc_vals <- matrix(vapply(vals, rtf_escape, "", USE.NAMES = FALSE), nr, nc)
  esc_sums <- lapply(sum_rows, function(r) vapply(r, rtf_escape, "", USE.NAMES = FALSE))
  # one piece of output per row of each group, combined once
  out <- vector("list", length(groups) * (total + 1L))
  k <- 0L
  for (g in seq_along(groups)) {
    cols <- groups[[g]]
    gc <- length(cols)
    xs <- 10 + cumsum(widths[cols])
    if (g > 1L) {
      k <- k + 1L
      out[[k]] <- "\\pard\\par"
    }
    emit_row <- function(row_k, texts, header = FALSE, bold_row = FALSE) {
      last <- row_k == total
      keepn <- header || row_k == total - 1L
      defs <- vapply(
        seq_len(gc),
        function(i) {
          rtf_cell_def(
            xs[i],
            i == 1L,
            i == gc,
            header,
            if (last) 15 else 5,
            if (header) "b" else "t",
            if (header || bold_row || role[cols[i]]) 17 else 8
          )
        },
        ""
      )
      pars <- vapply(
        cols,
        function(j) rtf_cell_par(texts[j], keepn, header || bold_row || role[j], align[j]),
        ""
      )
      c(paste0("\\trowd\\trkeep", if (header) "\\trhdr", "\\trql"), defs, pars, "{\\row}")
    }
    k <- k + 1L
    out[[k]] <- emit_row(1L, esc_heads, header = TRUE)
    for (i in seq_len(nr)) {
      k <- k + 1L
      out[[k]] <- emit_row(1L + i, esc_vals[i, ])
    }
    for (t in seq_along(esc_sums)) {
      k <- k + 1L
      out[[k]] <- emit_row(1L + nr + t, esc_sums[[t]], bold_row = TRUE)
    }
    if (!is.null(n_row)) {
      k <- k + 1L
      out[[k]] <- c(
        "\\trowd\\trkeep\\trql",
        rtf_cell_def(xs[gc], TRUE, TRUE, FALSE, 15, "t", 8),
        rtf_cell_par(rtf_escape(n_row), FALSE, FALSE, "l"),
        "{\\row}"
      )
    }
  }
  unlist(out[seq_len(k)], use.names = FALSE)
}

#' Write the RTF document of the outputs collected while ODS RTF was open
#' @param outputs List of list(proc, titles, tables).
#' @param file Path of the document.
#' @noRd
rtf_write_document <- function(outputs, file) {
  body <- character()
  k <- 0L
  last_tb <- NULL
  last_o <- 0L
  for (o_id in seq_along(outputs)) {
    o <- outputs[[o_id]]
    if (length(o$titles) || length(o$footnotes)) {
      abort_unsupported("TITLE or FOOTNOTE lines in an ODS RTF document")
    }
    for (tb in o$tables) {
      tpl <- attr(tb, "template", exact = TRUE)
      if (!tpl %in% c("base.print", "base.tabulate")) {
        abort_unsupported(paste0("the ODS RTF output of PROC ", toupper(o$proc)))
      }
      by <- attr(tb, "by", exact = TRUE)
      if (k > 0L) {
        # PROC TABULATE pages: a new section; PROC PRINT BY groups: two
        # empty paragraphs; other sequences of tables are not supported
        prev <- last_tb
        if (
          identical(tpl, "base.tabulate") &&
            identical(attr(prev, "table", exact = TRUE), attr(tb, "table", exact = TRUE)) &&
            identical(o_id, last_o)
        ) {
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
            identical(attr(prev, "template", exact = TRUE), "base.print") &&
            identical(o_id, last_o)
        ) {
          body <- c(body, "\\pard\\par\\par")
        } else {
          abort_unsupported(
            "an ODS RTF document with the tables of more than one step or TABLE statement"
          )
        }
      }
      if (!is.null(by)) {
        body <- c(
          body,
          paste0(
            "\\plain\\pard\\keepn\\chcbpat8\\i0\\b\\sb0\\sa0\\ql\\f1\\fs22\\cf1{",
            rtf_escape(by$text),
            "}"
          ),
          "{\\par}",
          "\\par"
        )
      }
      body <- c(
        body,
        if (identical(tpl, "base.tabulate")) {
          rtf_tabulate_table(layout_tabulate(tb, "rtf"), rtf_widths_override(tb))
        } else {
          rtf_print_table(layout_print(tb, "rtf"))
        }
      )
      k <- k + 1L
      last_tb <- tb
      last_o <- o_id
    }
  }
  doc <- c(rtf_prefix(), body, "\\pard}")
  if (!dir.exists(dirname(file))) {
    abort_runtime(paste0("Physical file does not exist, ", file))
  }
  con <- file(file, open = "wb")
  on.exit(close(con))
  writeLines(doc, con, useBytes = TRUE)
  invisible(file)
}

# The rows of one PROC TABULATE table, from its render model
# (layout_tabulate(tb, "rtf")): a cell over several grid columns is one RTF
# cell whose \cellx is the right edge of its last column; a cell over
# several grid rows is \clvmgf on its first row and \clvmrg on the others.
# Heading cells are centred (the corner cell vertically centred), row titles
# left and top, data right and bottom; a row has \keepn when it is a heading
# row, starts a vertical merge that goes on in the next row, or is the
# second-to-last row. A table wider than one column group fails loud.
rtf_tabulate_table <- function(m, widths = NULL) {
  fail <- tab_layout_fail("rtf")
  cells <- m$cells
  nh <- m$grid$nhead
  ncol <- nrow(m$cols)
  nrow <- nrow(m$rows)
  text <- vapply(render_cell_lines(m), paste, "", collapse = " ", USE.NAMES = FALSE)
  if (is.null(widths)) {
    widths <- rtf_tabulate_widths(cells, text, ncol, fail)
  }
  if (sum(widths) > rtf_one_group_max) {
    fail("a table that may be split into column groups")
  }
  xs <- cumsum(widths)
  owner <- matrix(0L, nrow, ncol)
  p <- render_cell_positions(cells, nrow)
  owner[p$pos] <- p$cell
  rr <- seq_len(nrow)
  keepn_row <- rr <= nh | rr == nrow - 1L | rr %in% cells$r0[cells$r1 > cells$r0 & cells$r0 > nh]
  page <- length(m$caption) > 0L
  out <- character()
  # the page text: a heading row of one cell over the table, bottom border
  # only; the table below it has no top border
  if (page) {
    out <- c(
      out,
      "\\trowd\\trkeep\\trhdr\\trql",
      paste0(
        "\\clbrdrb\\brdrs\\brdrw15\\brdrcf1\\cltxlrtb\\clvertalb\\clcbpat8\\clpadt60\\clpadft3\\clpadr60\\clpadfr3\\cellx",
        xs[ncol]
      ),
      rtf_cell_par(rtf_escape(m$caption), TRUE, TRUE, "l"),
      "{\\row}"
    )
  }
  valigns <- c(t = "t", m = "c", b = "b")
  for (r in rr) {
    header <- r <= nh
    defs <- character()
    pars <- character()
    c <- 1L
    while (c <= ncol) {
      ci <- owner[r, c]
      r0 <- cells$r0[ci]
      r1 <- cells$r1[ci]
      part <- cells$part[ci]
      start <- r0 == r
      merge <- if (r1 > r0) (if (start) "\\clvmgf" else "\\clvmrg") else ""
      defs <- c(
        defs,
        paste0(
          if (r0 == 1L && !page) "\\clbrdrt\\brdrs\\brdrw15\\brdrcf1",
          "\\clbrdrb\\brdrs\\brdrw",
          if (r1 == nrow) 15 else 5,
          "\\brdrcf1",
          "\\clbrdrl\\brdrs\\brdrw",
          if (cells$c0[ci] == 1L) 15 else 5,
          "\\brdrcf1",
          if (cells$c1[ci] == ncol) "\\clbrdrr\\brdrs\\brdrw15\\brdrcf1",
          merge,
          "\\cltxlrtb\\clvertal",
          valigns[[cells$valign[ci]]],
          "\\clcbpat",
          if (identical(part, "body")) 8 else 17,
          "\\clpadt60\\clpadft3\\clpadr60\\clpadfr3\\cellx",
          xs[cells$c1[ci]]
        )
      )
      if (!start) {
        pars <- c(pars, paste0("\\pard\\plain\\intbl", if (keepn_row[r]) "\\keepn", "{\\cell}"))
      } else {
        pars <- c(
          pars,
          rtf_cell_par(rtf_escape(text[ci]), keepn_row[r], !identical(part, "body"), cells$just[ci])
        )
      }
      c <- cells$c1[ci] + 1L
    }
    out <- c(out, paste0("\\trowd\\trkeep", if (header) "\\trhdr", "\\trql"), defs, pars, "{\\row}")
  }
  out
}

# Column widths of a TABULATE table: the same rule as PROC PRINT -- 125 +
# the widest cell of the column (data text regular, headings and row titles
# bold, a heading by its widest word), +10 on the first column. A cell over
# several columns that is wider than them is not supported (fails loud).
rtf_tabulate_widths <- function(cells, text, ncol, fail) {
  cell_w <- function(i) {
    switch(
      cells$part[i],
      body = rtf_text_width(text[i], bold = FALSE),
      head = ,
      box = rtf_heading_width(text[i]),
      rtf_text_width(text[i], bold = TRUE)
    )
  }
  w <- rep(0, ncol)
  wide <- integer()
  for (i in seq_along(text)) {
    c0 <- cells$c0[i]
    if (c0 == cells$c1[i]) w[c0] <- max(w[c0], cell_w(i)) else wide <- c(wide, i)
  }
  widths <- 125 + w + c(10, rep(0, ncol - 1L))
  # a column heading over k columns: each of them is at least
  # 125 + floor(heading width / k) (a longer label widens them all evenly)
  for (i in wide) {
    cols <- cells$c0[i]:cells$c1[i]
    if (identical(cells$part[i], "head")) {
      need <- 125 + floor(cell_w(i) / length(cols)) + ifelse(cols == 1L, 10, 0)
      widths[cols] <- pmax(widths[cols], need)
    } else if (cell_w(i) + 125 > sum(widths[cols])) {
      fail("a row title over several columns that is wider than them")
    }
  }
  widths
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
