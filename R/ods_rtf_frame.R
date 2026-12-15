# The frame of an ODS RTF document (spec 14 C.1, milestone M5): the TITLE
# and FOOTNOTE lines in the page header and footer, or at the start of the
# body under BODYTITLE, with the page number fields of ODS ESCAPECHAR.
#
# The step's TITLE and FOOTNOTE lines become the `titles` and `footnotes` runs
# of a sasonr_render_doc (rtf_render_doc()); rtf_frame() writes them:
# - TITLE: `{\header\pard\plain\qc{`, then per line a one-row table
#   (`\trowd\trkeep\trql`, one cell per J= segment with the SystemTitle
#   background, a paragraph `\pard\plain\intbl[\keepn]<attrs>\q<j>{text\cell}`,
#   `{\row}`), the block ends `\pard{\par}}}`. The second-to-last line
#   keeps with the next (up to three TITLE and four FOOTNOTE lines).
# - FOOTNOTE: `{\footer\pard\plain\qc{`, `{\par}`, the same table, the block
#   ends `\pard}}`.
# - BODYTITLE: the header keeps an empty group `{ }`; the title is a body
#   paragraph `\pard\plain<attrs>\q<j>{text}` with `{\par}`, then `\pard{\par}`.
# - J=: one cell per segment; one segment spans the page width (11520 twips),
#   a J=L segment followed by a J=R segment split it at 5730 / 11470.
# - ODS ESCAPECHAR c: `c{thispage}` and `c{lastpage}` are the PAGE and
#   NUMPAGES fields; without ESCAPECHAR the braces are text.
# - Leading and trailing blanks of a segment are dropped.
# - CENTER (set by the program): a title line without J= is centred, and its
#   row and the rows of the PROC PRINT table are centred (`\trqc`).
# - BODYTITLE: the rows of the PROC PRINT table have no \keepn and the
#   document ends with an empty centred paragraph group.
# Forms outside these (more title or footnote lines, empty lines between
# them, other J= combinations, J= or footnotes under CENTER, a default
# justification when the program set neither CENTER nor NOCENTER, other
# inline functions, characters outside ASCII, BODYTITLE with footnotes or
# more than one title line or segment, BODYTITLE under CENTER) fail loud.

rtf_title_width <- 11520L
rtf_title_cellx2 <- c(5730L, 11470L)

# The runs of the lines `segs` (a list of 10: NULL or list(just, text)) of
# TITLE (`what` "TITLE") or FOOTNOTE; `nocenter` says the program set
# NOCENTER (a segment without J= is left-justified then), `center` that it
# set CENTER (centred then), `esc` the ODS ESCAPECHAR character or NULL.
rtf_title_runs <- function(segs, what, nocenter, esc, center = FALSE) {
  filled <- !vapply(segs, is.null, logical(1))
  n <- if (any(filled)) max(which(filled)) else 0L
  if (n == 0L) {
    return(render_runs(integer()))
  }
  if (!all(filled[seq_len(n)])) {
    abort_unsupported(paste0("empty ", what, " lines between filled ones in ODS RTF output"))
  }
  if (n > if (what == "TITLE") 3L else 4L) {
    abort_unsupported(paste0(n, " ", what, " lines in ODS RTF output"))
  }
  pieces <- vector("list", n)
  for (i in seq_len(n)) {
    sg <- segs[[i]]
    just <- sg$just
    if (center && (what == "FOOTNOTE" || !all(is.na(just)))) {
      abort_unsupported(paste0(what, " lines with J= or footnotes in ODS RTF output under CENTER"))
    }
    if (anyNA(just)) {
      if (!nocenter && !center) {
        abort_unsupported(paste0(
          what,
          " lines without J= in ODS RTF output when the program sets neither CENTER nor NOCENTER"
        ))
      }
      just[is.na(just)] <- if (center) "c" else "l"
    }
    if (!(length(just) == 1L || (what == "TITLE" && identical(just, c("l", "r"))))) {
      abort_unsupported(paste0(
        "a ",
        what,
        " line with the J= segments ",
        paste(toupper(just), collapse = " "),
        " in ODS RTF output"
      ))
    }
    text <- gsub("^ +| +$", "", sg$text)
    if (any(utf8ToInt(enc2utf8(paste(text, collapse = ""))) > 127L)) {
      abort_unsupported(paste0(what, " text with characters outside ASCII in ODS RTF output"))
    }
    pieces[[i]] <- rtf_inline_runs(i, seq_along(text), just, text, esc, what)
  }
  vctrs::vec_rbind(!!!pieces)
}

# The runs of the segments `text` of line `line`: literal text and the page
# fields of `esc`{thispage} / `esc`{lastpage}.
rtf_inline_runs <- function(line, seg, just, text, esc, what) {
  out <- vector("list", length(text))
  for (k in seq_along(text)) {
    t <- text[k]
    kind <- "text"
    val <- t
    if (!is.null(esc)) {
      m <- gregexpr(paste0(rtf_regex_quote(esc), "\\{(thispage|lastpage)\\}"), t, perl = TRUE)[[1]]
      if (m[1L] > 0L) {
        len <- attr(m, "match.length")
        lit <- regmatches(t, list(m), invert = TRUE)[[1]]
        fld <- ifelse(substr(regmatches(t, list(m))[[1]], 3L, 3L) == "t", "page", "numpages")
        nf <- length(fld)
        kind <- c(rbind(rep("text", nf), rep("field", nf)), "text")
        val <- c(rbind(lit[seq_len(nf)], fld), lit[nf + 1L])
        keep <- kind == "field" | nzchar(val)
        kind <- kind[keep]
        val <- val[keep]
      }
      if (any(grepl(esc, val[kind == "text"], fixed = TRUE))) {
        abort_unsupported(paste0(
          "ODS ESCAPECHAR functions other than {thispage} and {lastpage} in ",
          what,
          " text"
        ))
      }
    }
    out[[k]] <- render_runs(rep(line, length(kind)), seg[k], just[k], kind, val)
  }
  vctrs::vec_rbind(!!!out)
}

rtf_regex_quote <- function(x) gsub("([][{}()^$.|*+?\\\\])", "\\\\\\1", x)

# The render document of the first output of an ODS RTF document: its title
# and footnote runs and the BODYTITLE option.
rtf_render_doc <- function(o, bodytitle = FALSE) {
  doc <- new_sasonr_render_doc(
    titles = rtf_title_runs(
      o$title_segs %||% list(),
      "TITLE",
      isTRUE(o$nocenter),
      o$escapechar,
      isTRUE(o$center)
    ),
    footnotes = rtf_title_runs(
      o$footnote_segs %||% list(),
      "FOOTNOTE",
      isTRUE(o$nocenter),
      o$escapechar,
      isTRUE(o$center)
    ),
    options = render_doc_options(bodytitle = isTRUE(bodytitle))
  )
  validate_sasonr_render_doc(doc, deep = FALSE)
}

# The RTF text of runs: escaped literal text and the page fields.
rtf_runs_text <- function(runs) {
  paste(
    ifelse(
      runs$kind == "field",
      paste0("{\\field{\\*\\fldinst { ", toupper(runs$text), " }}}"),
      vapply(runs$text, rtf_escape, "", USE.NAMES = FALSE)
    ),
    collapse = ""
  )
}

# The table of title or footnote lines `runs` in style element `element`:
# one row per line, one cell per segment; `rowq` the row justification.
rtf_title_rows <- function(runs, element, style, rowq = "l") {
  a <- lapply(ods_style_attrs(style, element, c("bg", rtf_par_attrs)), `[[`, 1L)
  lines <- unique(runs$line)
  out <- vector("list", length(lines))
  for (i in seq_along(lines)) {
    r <- runs[runs$line == lines[i], , drop = FALSE]
    segs <- unique(r$seg)
    x <- if (length(segs) == 1L) rtf_title_width else rtf_title_cellx2
    just <- r$just[match(segs, r$seg)]
    text <- vapply(segs, function(s) rtf_runs_text(r[r$seg == s, , drop = FALSE]), "")
    # the second-to-last line keeps with the last
    keepn <- i == length(lines) - 1L
    out[[i]] <- c(
      paste0("\\trowd\\trkeep\\trq", rowq),
      paste0(
        "\\cltxlrtb\\clvertalt\\clcbpat",
        a$bg,
        "\\clpadt10\\clpadft3\\clpadr10\\clpadfr3\\cellx",
        x
      ),
      paste0(
        "\\pard\\plain\\intbl",
        if (keepn) "\\keepn",
        rtf_title_attrs(a, just),
        "{",
        text,
        "\\cell}"
      ),
      "{\\row}"
    )
  }
  unlist(out, use.names = FALSE)
}

# The paragraph attributes of a title or footnote with justification `just`.
rtf_title_attrs <- function(a, just) {
  paste0(
    if (a$bold) "\\b",
    if (a$italic) "\\i",
    "\\sb",
    a$space_before,
    "\\sa",
    a$space_after,
    "\\q",
    just,
    "\\f",
    a$font,
    "\\fs",
    a$size,
    "\\cf",
    a$fg
  )
}

# The header and footer blocks (`header`, written after the section
# definition) and the start of the body (`body`, BODYTITLE) of the render
# document `doc` (NULL: no titles); `titled` says whether it has titles or
# footnotes; `center` that the program set CENTER.
rtf_frame <- function(doc, style, center = FALSE) {
  ti <- doc$titles %||% render_runs(integer())
  fo <- doc$footnotes %||% render_runs(integer())
  titled <- nrow(ti) > 0L || nrow(fo) > 0L
  empty_footer <- c("{\\footer\\pard\\plain\\qc{", "}}")
  if (isTRUE(doc$options$bodytitle) && titled) {
    if (center) {
      abort_unsupported("ODS RTF BODYTITLE under CENTER")
    }
    if (nrow(fo) > 0L || length(unique(ti$line)) > 1L || any(ti$seg > 1L)) {
      abort_unsupported(
        "ODS RTF BODYTITLE with footnotes or more than one title line or J= segment"
      )
    }
    a <- lapply(ods_style_attrs(style, "SystemTitle", rtf_par_attrs), `[[`, 1L)
    return(list(
      header = c("{\\header\\pard\\plain\\qc{", "{ }}}"),
      body = c(
        paste0("\\pard\\plain", rtf_title_attrs(a, ti$just[1L]), "{", rtf_runs_text(ti), "}"),
        "{\\par}",
        "\\pard{\\par}"
      ),
      titled = TRUE
    ))
  }
  if (isTRUE(doc$options$bodytitle)) {
    abort_unsupported("ODS RTF BODYTITLE without TITLE lines")
  }
  header <- if (nrow(ti)) {
    c(
      "{\\header\\pard\\plain\\qc{",
      rtf_title_rows(ti, "SystemTitle", style, if (center) "c" else "l"),
      "\\pard{\\par}}}"
    )
  } else {
    c("{\\header\\pard\\plain\\qc{", "}}")
  }
  footer <- if (nrow(fo)) {
    rows <- rtf_title_rows(fo, "SystemFooter", style)
    rows[1L] <- paste0("{\\par}", rows[1L])
    c("{\\footer\\pard\\plain\\qc{", rows, "\\pard}}")
  } else {
    empty_footer
  }
  list(header = c(header, footer), body = character(), titled = titled)
}
