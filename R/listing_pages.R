# Pages of the listing.
#
# Every procedure (and every DATA step that writes to the print file) starts
# a new page of the listing; some procedures also start new pages within
# their output.  A page holds the TITLE lines and a blank line (when there are
# titles), then the output of the page; the output neither starts nor ends
# with an empty line.  The TITLE lines are a page header: every page repeats
# them.
#
# The listing of a step (what a procedure gives the session) carries two kinds
# of mark elements, both starting with "\f\001", which no listing line can
# start with (a line that starts with a form feed fails loud, lst_paginate()):
#   - lst_title_mark(titles): the TITLE lines of the pages from here on (a
#     mark before the first line of a page heads that page);
#   - lst_page_break(): a new page (with the TITLE lines in force).
#
# lst_paginate() writes a step listing as pages of the session listing
# (`eng$listing`, `session$listing`), which marks the start of each page with
# one element that begins with a form feed:
#   - under FORMDLIM='' (the default) a lone "\f": the form feed is the first
#     character of the first line of the page; the first page of the listing
#     has none (and no mark);
#   - under a one-character FORMDLIM= "\f" followed by the delimiter line,
#     the FORMDLIM= character repeated over the LINESIZE; the listing file
#     holds a line with one blank, the delimiter line and a line with one
#     blank, also above the first page.
# lst_text() writes the lines of the listing file (`res$listing`);
# lst_console() the lines shown in the R console and given by sas_ods_listing(),
# where one blank line separates the pages.

lst_mark_prefix <- "\f\001"

lst_title_mark <- function(titles) {
  lst_lines(paste0(lst_mark_prefix, "t", paste(c("", titles), collapse = "\001")))
}

lst_page_break <- function() lst_lines(paste0(lst_mark_prefix, "p"))

# A blank line that stays at the end of a page (PROC REPORT keeps the blank
# lines its last rows write: SKIP, LINE ' '): lst_paginate() writes it as an
# empty line where it trims the other blank lines at the end of a page.
lst_keep_blank <- paste0(lst_mark_prefix, "b")

# The lines `x` with their blank lines at the end made lst_keep_blank.
lst_keep_trailing_blanks <- function(x) {
  nz <- which(nzchar(x))
  last <- if (length(nz)) max(nz) else 0L
  if (last < length(x)) {
    x[seq.int(last + 1L, length(x))] <- lst_keep_blank
  }
  x
}

# Lines `i` of a listing, with their centring units and BY and centring marks.
lst_sub <- function(lst, i) {
  out <- as.character(lst)[i]
  for (a in c("units", "by", "up")) {
    v <- attr(lst, a, exact = TRUE)
    if (!is.null(v)) attr(out, a) <- v[i]
  }
  out
}

# The step listing `lst` as pages of the session listing: `o` holds
# formdlim, linesize and center; `first` is TRUE when the listing it goes to
# is empty.  `line`: the SAS line for a failure.
lst_paginate <- function(lst, o, first, line = NULL) {
  x <- as.character(lst)
  if (!length(x)) {
    return(character())
  }
  keep <- x == lst_keep_blank
  mark <- startsWith(x, lst_mark_prefix) & !keep
  if (any(startsWith(x[!mark & !keep], "\f"))) {
    abort_unsupported("a listing line that starts with a form feed", line)
  }
  kind <- ifelse(mark, substr(x, 3L, 3L), "")
  titles <- character()
  # pages collected as pieces and combined once, the lines of the current page
  # in a buffer (a c() per line and per page took time n^2 in the lines)
  out <- list()
  n_out <- 0L
  page_text <- FALSE
  # the marks of the listing read once (lst_sub() per page copied the whole
  # listing each time)
  at <- list(
    units = attr(lst, "units", exact = TRUE),
    by = attr(lst, "by", exact = TRUE),
    up = attr(lst, "up", exact = TRUE)
  )
  page_lines <- function(i) {
    p <- x[i]
    for (a in names(at)) {
      if (!is.null(at[[a]])) attr(p, a) <- at[[a]][i]
    }
    p
  }
  flush <- function(pg) {
    nz <- pg[nzchar(x[pg])]
    if (!length(nz) || all(keep[nz])) {
      return()
    }
    body <- page_lines(pg[pg >= nz[1] & pg <= nz[length(nz)]])
    body[body == lst_keep_blank] <- ""
    p <- if (length(titles)) lst_c(lst_lines(c(titles, "")), body) else body
    if (isTRUE(o$center)) {
      p <- lst_center(p, o$linesize)
    }
    # a page that ends on a NOTE gets one more blank before the next page
    # (4 blanks where a page ending on a table rule has 3).  A WARNING does
    # not: a page ending on a WARNING line gets only the page mark's three
    # blanks, so the two are not interchangeable.
    last_txt <- as.character(p)[nzchar(trimws(as.character(p)))]
    note_end <- length(last_txt) > 0L &&
      grepl("^(NOTE|ERROR)( [0-9]+-[0-9]+)?:", last_txt[length(last_txt)])
    out[[n_out + 1L]] <<- lst_page_mark(o$formdlim, o$linesize, first && n_out == 0L)
    out[[n_out + 2L]] <<- if (note_end) c(as.character(p), "") else as.character(p)
    n_out <<- n_out + 2L
  }
  # one step per mark: the lines between two marks join the current page
  # the current page holds the lines after `start` that are not marks
  page_of <- function(start, end) {
    if (end <= start) {
      return(integer())
    }
    pg <- seq.int(start + 1L, end)
    pg[!mark[pg]]
  }
  start <- 0L
  prev <- 0L
  for (k in c(which(mark), length(x) + 1L)) {
    if (k - prev > 1L) {
      page_text <- page_text || any(nzchar(x[seq.int(prev + 1L, k - 1L)]))
    }
    prev <- k
    if (k > length(x)) {
      break
    }
    if (kind[k] == "p") {
      flush(page_of(start, k - 1L))
      start <- k
      page_text <- FALSE
    } else if (!page_text) {
      # TITLE lines before the first line of a page head it
      titles <- strsplit(substring(x[k], 4L), "\001", fixed = TRUE)[[1]][-1]
    } else {
      rlang::abort("TITLE lines after the first line of a page", class = "sasonr_internal_error")
    }
  }
  flush(page_of(start, length(x)))
  unlist(out, use.names = FALSE) %||% character()
}

# The page mark of a new page: `first` is TRUE for the first page of the
# listing (NULL: no mark).
lst_page_mark <- function(formdlim, linesize, first) {
  if (nzchar(formdlim)) {
    return(paste0("\f", strrep(formdlim, linesize)))
  }
  if (first) NULL else "\f"
}

# The lines of the listing file for the session listing `x` (its page marks
# written as the listing file holds them).
lst_text <- function(x) {
  x <- as.character(x)
  mark <- startsWith(x, "\f")
  if (!any(mark)) {
    return(x)
  }
  out <- vector("list", length(x))
  ff <- FALSE
  for (k in seq_along(x)) {
    if (mark[k]) {
      d <- substring(x[k], 2L)
      if (nzchar(d)) {
        out[[k]] <- c(" ", d, " ")
      } else {
        ff <- TRUE
      }
    } else {
      out[[k]] <- if (ff) paste0("\f", x[k]) else x[k]
      ff <- FALSE
    }
  }
  unlist(out, use.names = FALSE) %||% character()
}

# The lines shown in the R console for the session listing `x`: one blank
# line between two pages.
lst_console <- function(x) {
  x <- as.character(x)
  mark <- startsWith(x, "\f")
  x[mark] <- ""
  x[!mark | cumsum(!mark) > 0L]
}

#' Write the PUT output of a step to the print file (FILE PRINT)
#'
#' The lines of the step become pages of the listing: each page holds the
#' TITLE lines in force (no blank line after them) and then as many lines as
#' fit in PAGESIZE.  The value is the step's listing (page breaks marked); the
#' number of lines is kept for the NOTE "<n> lines were written to file
#' PRINT."  What is not modelled fails loud: a line longer than LINESIZE, a
#' page that would start or end with a blank line (FOOTNOTE lines:
#' engine_add_listing()).
#' @param sink Callback that records the number of written lines (the engine
#'   passes [sas_rt_print_n()]).
#' @export
#' @keywords internal
sas_rt_print_file <- function(lines, titles, settings, sink) {
  lines <- log_split_lines(lines %||% character(), put = rep(TRUE, length(lines)))$lines
  sink(length(lines))
  if (!length(lines)) {
    return(character())
  }
  if (any(nchar(lines) > settings$linesize)) {
    abort_unsupported(paste0("FILE PRINT line longer than LINESIZE=", settings$linesize))
  }
  titles <- as.character(titles %||% character())
  ps <- settings$pagesize
  size <- if (is.finite(ps)) as.integer(ps) - length(titles) else length(lines)
  if (size < 1L) {
    abort_unsupported(paste0(
      "FILE PRINT under PAGESIZE=",
      ps,
      " with ",
      length(titles),
      " TITLE lines"
    ))
  }
  page <- (seq_along(lines) - 1L) %/% size
  first <- !duplicated(page)
  last <- !duplicated(page, fromLast = TRUE)
  blank <- !nzchar(trimws(lines))
  # the listing pages drop blank lines at the top (without titles) and at the
  # bottom of a page, and add one after a page that ends on a NOTE line
  # (lst_paginate()), where FILE PRINT keeps them
  if (
    any(blank & last) ||
      (!length(titles) && any(blank & first)) ||
      (length(titles) && !nzchar(trimws(titles[1L]))) ||
      any(last & grepl("^(NOTE|ERROR)( [0-9]+-[0-9]+)?:", lines))
  ) {
    abort_unsupported("FILE PRINT output with a blank or NOTE line at the edge of a page")
  }
  out <- vector("list", 2L * max(page + 1L))
  for (k in unique(page)) {
    out[[2L * k + 1L]] <- if (k > 0L) lst_page_break()
    out[[2L * k + 2L]] <- c(titles, lines[page == k])
  }
  unlist(out, use.names = FALSE)
}
