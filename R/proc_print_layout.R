# The layout builder of PROC PRINT (spec 14 M3): one table of the step
# (template base.print, one per BY group) -> one sasonr_render_table
# (R/ods_render_model.R). The listing (listing_base_print(), proc_print.R),
# HTML (html_base_print(), proc_print_form.R) and RTF (rtf_print_table(),
# ods_rtf.R) renderers read only the model.
#
# The grid: one heading row, one row per observation, the subtotal row of a
# BY group and the grand-total row (SUM), and the N line (N option). The
# Obs or first ID column comes first; it is the row-heading column. Cells:
#   part "head"    the heading of a column (its lines: the label split at the
#                  SPLIT= character, or the heading lines of the destination)
#   part "rowhead" a value of the Obs or ID column
#   part "body"    a value of the other columns
#   part "summary" a cell of a total row; in the first column of the
#                  subtotal row the BY label; `value_chr` holds the total of
#                  a SUM column (also under the BY label), NA elsewhere
#   part "line"    the N line, one cell over all columns
#
# The text of a cell depends on the destination: the listing and RTF keep
# the text as formatted (the listing pads it to the field); HTML trims it.
# The heading lines depend on the destination as well. So the builder takes
# the destination; the checks of the table that are specific to one
# destination fail loud here.
#
# Besides the fields of the model, the columns carry what the listing lays
# out by: `name`, `head` (the heading text), `label` (a label heading),
# `char`, `label_fmt` (a number under a user-defined format), `label_fmt_w`
# (... with a width given), `fw` (format width of a formatted number),
# `has_fw`, `minw` (minimum field width), `sum` (a SUM column), `rounded`,
# `dec`, `sfw`, `hdec` (the layout of an unformatted number); `lst_width` is
# the field width of the listing. The rows carry `total` ("sub", "grand" or
# ""); the table carries `id_n`, the number of ID variables (the first of
# them is the row-heading column).
#
# Work is linear in the number of cells: the cells are built as column
# vectors, column by column.

# `dest`: "listing", "html" or "rtf".
layout_print <- function(tb, dest) {
  a <- attr(tb, "print", exact = TRUE)
  ac <- a$cols
  nc <- length(ac)
  nr <- length(a$text[[1L]]$values)
  sums <- a$sums
  role1 <- isTRUE(a$row_header)
  id_n <- a$id_n %||% 0L
  is_obs <- vapply(ac, function(c) isTRUE(c$obs), NA)
  char <- vapply(ac, function(c) isTRUE(c$char), NA)
  label_fmt <- vapply(ac, function(c) isTRUE(c$label_fmt), NA)
  fws <- if (dest == "rtf") rep(NA_integer_, nc) else as.integer(print_field_widths(a))
  heads <- print_layout_heads(a, dest, fws)
  if (dest == "html" && role1 && id_n > 0L && !char[1L]) {
    abort_unsupported("the HTML output of PROC PRINT with a numeric ID variable")
  }

  # the totals: the subtotal of a BY group, the grand total after the last
  totals <- character()
  if (length(sums) > 0L) {
    if (!is.null(a$sub_label)) {
      totals <- "sub"
    }
    if (isTRUE(a$last)) {
      totals <- c(totals, "grand")
    }
  }
  nt <- length(totals)
  has_n <- !is.null(a$n)
  nrow <- 1L + nr + nt + has_n
  is_sum <- vapply(ac, function(c) c$name %in% sums, NA)

  # body text, column by column
  vals <- vector("list", nc)
  for (j in seq_len(nc)) {
    v <- a$text[[j]]$values
    if (is.null(v)) {
      v <- character()
    }
    s <- if (dest == "html") trimws(v) else v
    s[is.na(v)] <- ""
    vals[[j]] <- s
  }
  # total rows: displayed text and the total of each SUM column
  tot_text <- vector("list", nt)
  tot_value <- vector("list", nt)
  for (k in seq_len(nt)) {
    what <- totals[k]
    raw <- vapply(
      seq_len(nc),
      function(j) {
        x <- if (is_sum[j]) a$text[[j]][[what]] else NULL
        if (length(x) && !is.na(x[1L])) x[1L] else NA_character_
      },
      ""
    )
    shown <- raw
    shown[is.na(shown)] <- ""
    if (dest == "html") {
      shown <- trimws(shown)
    }
    if (what == "sub") {
      shown[1L] <- a$sub_label
    }
    tot_text[[k]] <- shown
    tot_value[[k]] <- raw
  }

  nb <- nc * nr
  ncell <- nc + nb + nt * nc + has_n
  r0 <- c(
    rep(1L, nc),
    rep(seq_len(nr) + 1L, nc),
    rep(1L + nr + seq_len(nt), each = nc),
    if (has_n) nrow
  )
  c0 <- c(seq_len(nc), rep(seq_len(nc), each = nr), rep(seq_len(nc), nt), if (has_n) 1L)
  c1 <- c0
  if (has_n) {
    c1[ncell] <- nc
  }
  body_part <- rep(ifelse(seq_len(nc) == 1L & role1, "rowhead", "body"), each = nr)
  part <- c(rep("head", nc), body_part, rep("summary", nt * nc), if (has_n) "line")
  element <- c(
    head = "Header",
    rowhead = "RowHeader",
    body = "Data",
    summary = "Total",
    line = "LineContent"
  )[part]
  just_col <- ifelse(char, "l", "r")
  just <- c(just_col, rep(just_col, each = nr), rep(just_col, nt), if (has_n) "l")
  hl <- lengths(heads)
  cells <- render_cells(
    r0 = r0,
    c0 = c0,
    c1 = c1,
    part = unname(part),
    nline = c(hl, rep(1L, ncell - nc)),
    value_chr = c(
      rep(NA_character_, nc),
      unlist(lapply(a$text, function(t) t$values %||% character()), use.names = FALSE),
      unlist(tot_value, use.names = FALSE),
      if (has_n) NA_character_
    ),
    type = ifelse(c(char, rep(char, each = nr), rep(char, nt), if (has_n) TRUE), "char", "num"),
    just = just,
    valign = ifelse(part == "head", "b", "t"),
    element = unname(element)
  )
  lines <- c(
    unlist(heads, use.names = FALSE),
    unlist(vals, use.names = FALSE),
    unlist(tot_text, use.names = FALSE),
    if (has_n) paste0("N = ", a$n)
  )

  rpart <- c("head", rep("body", nr), rep("summary", nt), if (has_n) "line")
  grp <- attr(tb, "by", exact = TRUE)$group %||% NA_integer_
  rows <- render_rows(nrow, part = rpart, header = seq_len(nrow) == 1L, group = grp)
  rows$total <- c("", rep("", nr), totals, if (has_n) "")

  role <- rep("var", nc)
  if (role1) {
    role[1L] <- if (is_obs[1L]) "obs" else "id"
  }
  cols <- render_cols(nc, role = role, repeated = seq_len(nc) == 1L & role1, lst_width = fws)
  int_or_na <- function(x) if (is.null(x)) NA_integer_ else as.integer(x)
  cols$name <- vapply(ac, function(c) c$name, "")
  cols$head <- vapply(ac, function(c) c$head, "")
  cols$label <- vapply(ac, function(c) isTRUE(c$label), NA)
  cols$char <- char
  cols$label_fmt <- label_fmt
  cols$label_fmt_w <- vapply(ac, function(c) isTRUE(c$label_fmt_w), NA)
  cols$has_fw <- vapply(ac, function(c) !is.null(c$fw), NA)
  cols$fw <- vapply(ac, function(c) int_or_na(c$fw), 1L)
  cols$minw <- vapply(ac, function(c) int_or_na(c$minw), 1L)
  cols$sum <- is_sum
  cols$rounded <- vapply(a$text, function(t) as.logical(t$rounded %||% FALSE), NA)
  cols$dec <- vapply(a$text, function(t) as.integer(t$dec %||% 0L), 1L)
  cols$sfw <- vapply(a$text, function(t) !is.null(t$sfw), NA)
  cols$hdec <- vapply(a$text, function(t) isTRUE(t$hdec), NA)

  m <- new_sasonr_render_table(
    nhead = 1L,
    nrowhead = as.integer(role1),
    cells = cells,
    lines = lines,
    rows = rows,
    cols = cols,
    split = "print",
    frame = "print",
    label = paste0("Procedure Print: ", a$data_label %||% "Data Set")
  )
  m$id_n <- as.integer(id_n)
  validate_sasonr_render_table(m)
}

# The heading lines of each column for the destination.
#   listing: print_heading() (labels split at SPLIT= or at blanks, names
#            split by print_header_lines());
#   HTML:    the label with its SPLIT= parts on lines of their own (one
#            string, the parts separated by newlines), the name otherwise; a
#            name the listing writes on several lines is not covered;
#   RTF:     the label split at SPLIT=, the text otherwise.
print_layout_heads <- function(a, dest, fws) {
  ac <- a$cols
  nc <- length(ac)
  split <- a$split
  heads <- vector("list", nc)
  for (j in seq_len(nc)) {
    c <- ac[[j]]
    h <- switch(
      dest,
      listing = print_heading(c, fws[j], split),
      html = {
        if (identical(c$name, "Obs") && j == 1L && a$row_header && a$id_n == 0L) {
          c$head
        } else if (isTRUE(c$label)) {
          if (is.null(split)) c$head else gsub(split, "\n", c$head, fixed = TRUE)
        } else {
          if (length(print_heading(c, fws[j], split)) > 1L) {
            abort_unsupported(paste0(
              "the HTML heading of PROC PRINT column ",
              toupper(c$head),
              ", written on several lines in the listing"
            ))
          }
          c$head
        }
      },
      rtf = {
        if (!is.null(split) && isTRUE(c$label)) {
          strsplit(c$head, split, fixed = TRUE)[[1L]]
        } else {
          c$head
        }
      }
    )
    # an empty label split at SPLIT= is one empty line
    heads[[j]] <- if (length(h)) h else ""
  }
  heads
}

# The parts of a PROC PRINT render model that the renderers read, column by
# column: the heading lines, the values, the subtotal and grand-total cells
# (text and total; NULL when the row is absent), the N line (NULL without).
print_model_parts <- function(m) {
  cl <- m$cells
  nc <- nrow(m$cols)
  # the lines of cells `i`, all in one vector (no list of every cell)
  lstart <- cumsum(cl$nline) - cl$nline
  lines_of <- function(i) m$lines[sequence(cl$nline[i], lstart[i] + 1L)]
  head <- which(cl$part == "head")
  head <- head[order(cl$c0[head])]
  body <- which(cl$part %in% c("body", "rowhead"))
  body <- body[order(cl$c0[body], cl$r0[body])]
  values <- split(lines_of(body), factor(cl$c0[body], seq_len(nc)))
  names(values) <- NULL
  total <- function(what) {
    r <- which(m$rows$total == what)
    if (!length(r)) {
      return(NULL)
    }
    i <- which(cl$part == "summary" & cl$r0 == r)
    i <- i[order(cl$c0[i])]
    list(text = lines_of(i), value = cl$value_chr[i])
  }
  ln <- which(cl$part == "line")
  list(
    nr = sum(m$rows$part == "body"),
    heads = lapply(head, lines_of),
    values = values,
    sub = total("sub"),
    grand = total("grand"),
    n_line = if (length(ln)) lines_of(ln) else NULL
  )
}
