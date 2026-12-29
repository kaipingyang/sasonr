# PROC SQL query output in the HTML destination.
#
# Every query that PROC SQL prints (a SELECT without CREATE TABLE, without
# NOPRINT) is one procedure output of the HTML destination: the titles and
# footnotes in effect when the query runs, and one table "Query Results"
# (summary "Procedure SQL: Query Results"; no procedure title).  A query
# that selects no rows writes its titles and footnotes and no table.
#
# The table: one heading row (the column labels, else the names; numbers on
# the right, character values on the left; under NUMBER a "Row" column first),
# then one row per result row (the row number as the row heading under
# NUMBER).  A cell holds the value as the listing writes it, without its
# padding: a missing number as its missing-value text (".", "A" ...), a blank
# character value as an empty cell; a negative number does not wrap.

# The ODS table of query result `rel` (a sasonr_ods_table with template
# "base.sql"; the result in attribute "sql", drawn by html_base_sql() only
# when the HTML document is written).  `line`: the SAS line, for the shapes
# that fail loud.
sql_html_table <- function(rel, number = FALSE, line = NULL) {
  new_sasonr_ods_table(
    tibble::tibble(),
    name = "SQL_Results",
    label = "Query Results",
    path = "SQL.SQL_Results",
    proc = "SQL",
    template = "base.sql"
  ) |>
    structure(sql = list(cols = rel$cols, data = rel$data, number = number, line = line))
}

# The cells of a query result: its headings, whether each column is on the
# right (numbers) and the text of its values, column by column.  Headings
# and values the HTML view does not cover fail loud.
sql_html_cells <- function(a) {
  cols <- a$cols
  heads <- vapply(cols, function(c) c$label %||% c$disp %||% "", "")
  if (any(!nzchar(trimws(heads)))) {
    abort_unsupported("the HTML output of a PROC SQL column without a name or label", a$line)
  }
  text <- lapply(seq_along(cols), function(k) {
    c <- cols[[k]]
    v <- a$data[[c$id]]
    if (c$type == "char") {
      s <- chr_rtrim(if (is.null(c$format)) v else sas_fmt_apply(v, c$format))
      s[is.na(s)] <- ""
      if (any(grepl("^[ -]", s))) {
        abort_unsupported(
          paste0(
            "the HTML output of the PROC SQL character column ",
            heads[k],
            " with a value that starts with a blank or a minus sign"
          ),
          a$line
        )
      }
      return(s)
    }
    trimws(if (is.null(c$format)) sas_fmt_apply(v, 8L) else sas_fmt_apply(v, c$format))
  })
  list(
    heads = heads,
    right = vapply(cols, function(c) c$type == "num", NA),
    text = text,
    number = a$number
  )
}

# The HTML table of a query result (template base.sql).
html_base_sql <- function(tb) {
  a <- sql_html_cells(attr(tb, "sql", exact = TRUE))
  nc <- length(a$heads)
  nr <- if (nc) length(a$text[[1]]) else 0L
  rows <- seq_len(nr) + 1L
  al <- ifelse(a$right, "r", "l")
  pieces <- vector("list", nc + 2L)
  off <- if (isTRUE(a$number)) 1L else 0L
  pieces[[1L]] <- list(
    r0 = rep(1L, nc + off),
    c0 = seq_len(nc + off),
    text = c(if (off) "Row", a$heads),
    kind = "header",
    align = paste(c(if (off) "r", al), "b"),
    attrs = ""
  )
  if (off) {
    pieces[[2L]] <- list(
      r0 = rows,
      c0 = rep(1L, nr),
      text = as.character(seq_len(nr)),
      kind = "rowheader",
      align = "r",
      attrs = ""
    )
  }
  for (j in seq_len(nc)) {
    s <- a$text[[j]]
    pieces[[j + 2L]] <- list(
      r0 = rows,
      c0 = rep(j + off, nr),
      text = s,
      kind = "data",
      align = al[j],
      attrs = if (a$right[j]) ifelse(startsWith(s, "-"), " nowrap", "") else ""
    )
  }
  pieces <- pieces[lengths(pieces) > 0L]
  col <- function(f) {
    vctrs::list_unchop(
      lapply(pieces, function(p) rep_len(p[[f]], length(p$r0))),
      name_spec = rlang::zap()
    )
  }
  cells <- html_grid_cells(
    r0 = col("r0"),
    c0 = col("c0"),
    text = col("text"),
    kind = col("kind"),
    align = col("align"),
    attrs = col("attrs")
  )
  render_html_grid(cells, nr + 1L, 1L, "Procedure SQL: Query Results")
}

# Send the output of one printed query to the HTML destination (and to the
# file of ODS HTML FILE=, the results page): `res` its result, NULL for a
# query that selected no rows.
sql_html_output <- function(eng, res, line) {
  s <- eng$session
  if (!isTRUE(s$ods_html)) {
    return(invisible())
  }
  tables <- if (is.null(res)) {
    list()
  } else {
    list(sql_html_table(res, number = isTRUE(eng$sql_opts$number), line = line))
  }
  o <- list(
    proc = "SQL",
    line = line,
    titles = s$titles,
    footnotes = s$footnotes,
    tables = tables,
    center = html_center(s$options),
    styled = any(s$titles_styled) || any(s$footnotes_styled),
    proctitle = FALSE
  )
  o$proclabel <- eng$sql_proclabel
  eng$html <- c(eng$html, list(o))
  if (!is.null(s$ods_html_file)) {
    # (a table the HTML view does not cover fails loud here)
    lapply(tables, html_base_sql)
    s$ods_html_file$outputs <- c(s$ods_html_file$outputs, list(o))
  }
  session_emit("step_finished", s, list(o))
  invisible()
}
