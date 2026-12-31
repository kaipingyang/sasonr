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

# One printed SELECT result as an ODS table (G7): the raw result data frame,
# a cols row per column (the descriptor's type, length, display name, label,
# format and informat in `info`) and the heading text.  `options` carries the
# SQL report options: `number` and `linesize` (also the SAS line in `line`,
# for the shapes that fail loud).  The table identity is that of the current
# HTML table; titles and footnotes are applied by the destination.
sql_ods_table <- function(df, descriptor, options = list()) {
  if (!is.data.frame(df)) {
    rlang::abort("`df` must be a data frame.", class = "sasonr_error")
  }
  if (!descriptor_known(descriptor)) {
    rlang::abort("`descriptor` must be a sas_descriptor.", class = "sasonr_error")
  }
  if (length(descriptor@names) != ncol(df)) {
    rlang::abort(
      "`descriptor` must have one variable per column of `df`.",
      class = "sasonr_error"
    )
  }
  options <- options %||% list()
  if (!is.list(options)) {
    rlang::abort("`options` must be a list.", class = "sasonr_error")
  }
  number <- isTRUE(options$number %||% options$NUMBER)
  linesize <- options$linesize %||% options$LINESIZE %||% 132L
  if (!is.numeric(linesize) || length(linesize) != 1L || is.na(linesize)) {
    rlang::abort("`options$linesize` must be one number.", class = "sasonr_error")
  }
  linesize <- as.integer(linesize)
  line <- options$line %||% NULL
  n <- ncol(df)
  labels <- vapply(seq_len(n), function(j) descriptor@labels[[j]] %||% NA_character_, "")
  heads <- vapply(
    seq_len(n),
    function(j) {
      label <- descriptor@labels[[j]]
      if (!is.null(label)) {
        label
      } else {
        disp <- descriptor@disp[[j]]
        if (is.null(disp)) "" else disp
      }
    },
    ""
  )
  infos <- lapply(seq_len(n), function(j) {
    list(
      type = descriptor@types[[j]],
      char = identical(descriptor@types[[j]], "char"),
      len = as.integer(descriptor@lengths[[j]]),
      disp = descriptor@disp[[j]],
      label = descriptor@labels[[j]],
      fmt = descriptor@formats[[j]],
      informat = descriptor@informats[[j]]
    )
  })
  cols <- ods_cols(
    name = names(df),
    label = labels,
    format = descriptor@formats,
    hidden = FALSE,
    role = "var",
    var = NA_character_,
    stat = NA_character_,
    info = infos
  )
  header <- ods_header(
    level = rep(1L, n),
    text = as.list(heads),
    span = rep(1L, n),
    columns = as.list(names(df)),
    role = rep("var", n)
  )
  tb <- new_sasonr_ods_table(
    tibble::as_tibble(df),
    name = "SQL_Results",
    label = "Query Results",
    path = "SQL.SQL_Results",
    proc = "SQL",
    template = "base.sql",
    by = NULL,
    cols = cols,
    header = header
  )
  tb <- validate_sasonr_ods_table(tb)
  attr(tb, "sql") <- list(number = number, linesize = linesize, line = line)
  tb
}

# The query result a renderer reads from an ODS table: the legacy
# sql_html_table() carries the SQL result in attribute "sql"; a G7 table
# carries the data, the cols and header and the options in the same attribute.
sql_table_render_info <- function(tb) {
  a <- attr(tb, "sql", exact = TRUE)
  if (is.list(a) && !is.null(a$cols) && !is.null(a$data)) {
    return(a)
  }
  cols <- attr(tb, "cols", exact = TRUE)
  if (!is.data.frame(cols)) {
    rlang::abort("the ODS table has no `cols`.", class = "sasonr_internal_error")
  }
  n <- nrow(cols)
  rel_cols <- vector("list", n)
  for (j in seq_len(n)) {
    info <- cols$info[[j]] %||% list()
    label <- cols$label[j]
    if (is.na(label)) {
      label <- NULL
    }
    rel_cols[[j]] <- list(
      id = cols$name[j],
      type = info$type %||% if (isTRUE(info$char)) "char" else "num",
      len = info$len %||% NA_integer_,
      disp = info$disp %||% cols$name[j],
      label = label,
      format = cols$format[[j]],
      informat = info$informat
    )
  }
  list(
    cols = rel_cols,
    data = tb,
    number = isTRUE(a$number),
    line = a$line %||% NULL,
    linesize = as.integer(a$linesize %||% 132L)
  )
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
  a <- sql_html_cells(sql_table_render_info(tb))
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
    return(list())
  }
  tables <- if (is.null(res)) {
    list()
  } else if (inherits(res, "sasonr_ods_table")) {
    list(res)
  } else if (
    is.list(res) &&
      (length(res) == 0L ||
        all(vapply(res, inherits, logical(1), "sasonr_ods_table")))
  ) {
    res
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
  if (!is.null(s$ods_html_file)) {
    # (a table the HTML view does not cover fails loud here)
    lapply(tables, html_base_sql)
  }
  list(o)
}

# Commit the HTML outputs of one SQL segment after the WORK and metadata
# changes have been flushed (and after lib_flush()): the HTML destination,
# the ODS HTML FILE= page list and the step_finished hooks.
sql_html_commit <- function(eng, outs) {
  if (!length(outs)) {
    return(invisible())
  }
  s <- eng$session
  n0 <- length(eng$html)
  eng$html[n0 + seq_along(outs)] <- outs
  if (!is.null(s$ods_html_file)) {
    out0 <- s$ods_html_file$outputs
    k0 <- length(out0)
    out0[k0 + seq_along(outs)] <- outs
    s$ods_html_file$outputs <- out0
  }
  for (o in outs) {
    session_emit("step_finished", s, list(o))
  }
  invisible()
}
