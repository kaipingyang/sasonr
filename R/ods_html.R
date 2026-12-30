# HTML destination: the HTML view of ODS tables.
#
# render_html() turns one sasonr_ods_table into a <table class="sas-table">; the
# cell text comes from the display engine the listing uses (the `format` of
# each column, ods_cell_text()), so both destinations show the same text.
# sas_ods_html() assembles the procedure outputs a result sent to the HTML
# destination (`ODS HTML;` / `ODS HTML CLOSE;`, open by default) into one
# document styled by inst/css/sasonr.css.

# Providers of the ODS layer: the core registers its HTML table renderers and
# its PROC label lookup at load time; the ODS files only look them up.
.ods_providers <- new.env(parent = emptyenv())

#' Register an ODS provider
#'
#' The core package registers its table renderers and its PROC label lookup
#' when it is loaded. This is not a user interface.
#'
#' @param kind The provider kind (`html_template` or `proc_label`).
#' @param name The provider name.
#' @param fn The provider function.
#' @return Invisibly, `fn`.
#' @export
#' @keywords internal
ods_register <- function(kind, name, fn) {
  if (!rlang::is_string(kind) || !rlang::is_string(name) || !is.function(fn)) {
    abort_unsupported("an ODS provider needs a kind, a name and a function")
  }
  e <- .ods_providers[[kind]]
  if (is.null(e)) {
    e <- new.env(parent = emptyenv())
    .ods_providers[[kind]] <- e
  }
  e[[name]] <- fn
  invisible(fn)
}

# The registered provider `kind`/`name`; fails loud when none is registered.
ods_provider <- function(kind, name) {
  e <- .ods_providers[[kind]]
  fn <- if (is.null(e)) NULL else e[[name]]
  if (!is.function(fn)) {
    abort_unsupported(paste0("the ODS provider ", kind, "/", name, " is not registered"))
  }
  fn
}

html_escape <- function(x) {
  x <- log_html_escape(x)
  gsub("\"", "&quot;", x, fixed = TRUE)
}

# The display text of value `v` of column `col` (one row of the `cols` tibble):
# class values are formatted here; statistical columns carry their preformatted
# text (FREQ and MEANS put it into the render-table cells).
ods_cell_text <- function(v, col, i) {
  if (identical(col$role, "class")) {
    return(proc_value_text(v, col$info[[1]]))
  }
  f <- col$format[[1]]
  txt <- f$text
  if (is.null(txt)) {
    rlang::abort(paste0("No display text for column ", col$name), class = "sasonr_internal_error")
  }
  txt[[i]]
}

# The preformatted display text of row `i` of column `nm` of an ODS table.
ods_text_at <- function(tb, nm, i) {
  cols <- attr(tb, "cols", exact = TRUE)
  ods_cell_text(tb[[nm]][i], cols[match(nm, cols$name), , drop = FALSE], i)
}

# One <td>/<th>: `values` of length one is a plain cell, more values are
# stacked (one sas-stack block per value, top to bottom).
html_cell <- function(values, tag = "td", cls = character(), attrs = "") {
  # a line break inside a value ("\n") is a <br/>
  values <- ifelse(nzchar(values), gsub("\n", "<br/>", html_escape(values), fixed = TRUE), "&nbsp;")
  body <- if (length(values) == 1L) {
    values
  } else {
    paste0('<div class="sas-stack">', values, "</div>", collapse = "")
  }
  cls <- c(cls, if (length(values) > 1L) "sas-stacked")
  paste0(
    "<",
    tag,
    if (length(cls)) paste0(' class="', paste(cls, collapse = " "), '"'),
    attrs,
    ">",
    body,
    "</",
    tag,
    ">"
  )
}

# The classes of a cell: its style element (`role`: "header", "rowheader",
# "data", "linecontent", "footer") and its justification, written as the HTML destination
# writes them in the class attribute: "l", "c" or "r" (left, centre, right)
# and optionally "t", "m" or "b" (top, middle, bottom; cells without one are
# top-aligned).  html_align("header", "r b") is c("sas-header", "sas-r",
# "sas-b").
html_align <- function(role, align = character()) {
  tokens <- strsplit(paste(align, collapse = " "), " ", fixed = TRUE)[[1]]
  tokens <- tokens[nzchar(tokens)]
  if (!all(tokens %in% c("l", "c", "r", "t", "m", "b"))) {
    rlang::abort(
      paste0("Unknown cell alignment: ", paste(align, collapse = " ")),
      class = "sasonr_internal_error"
    )
  }
  c(paste0("sas-", role), if (length(tokens)) paste0("sas-", tokens))
}

# HTML templates owned by ODS: the template name of a table picks its
# renderer. The core's PRINT, TABULATE and SQL renderers are providers.
html_templates <- list(
  base.freq.oneway = function(tb) html_freq_oneway(tb),
  base.freq.crosstab = function(tb) html_freq_crosstab(tb),
  base.freq.list = function(tb) html_freq_list(tb),
  base.freq.chisq = function(tb) html_freq_chisq(tb),
  base.freq.fisher = function(tb) html_freq_fisher(tb),
  base.freq.cmh = function(tb) html_freq_cmh(tb),
  base.freq.commonrr = function(tb) html_freq_commonrr(tb),
  base.freq.breslow = function(tb) html_freq_breslow(tb),
  base.freq.relrisk = function(tb) html_freq_relrisk(tb),
  base.freq.relriskcl = function(tb) html_freq_relriskcl(tb),
  base.freq.riskdiff = function(tb) html_freq_riskdiff(tb),
  base.freq.riskdiffcl = function(tb) html_freq_riskdiffcl(tb),
  base.freq.binomial = function(tb) html_freq_binomial(tb),
  base.freq.onewaychisq = function(tb) html_freq_onewaychisq(tb),
  base.freq.nlevels = function(tb) html_freq_nlevels(tb)
)
# The templates whose renderer the core registers as an ODS provider.
html_provider_templates <- c(
  base.print = "print",
  base.tabulate = "tabulate",
  base.sql = "sql"
)
# the templates without an HTML view (sas_ods_html() fails loud on them)
html_undrawn <- c(
  "base.freq.lines",
  "base.univariate.lines",
  "compare.datasets",
  "compare.empty"
)

# PROC FREQ tables (one-way, LIST, chi-square): the first `nkey` columns are
# row headings, their headers on the left; the other headers and the values
# on the right; the headers at the bottom of their cells.
html_freq_table <- function(tb, head, body, nkey = 1L) {
  cells <- list()
  add <- function(r, c, text, kind, align) {
    cells[[length(cells) + 1L]] <<- list(
      r0 = r,
      r1 = r,
      c0 = c,
      c1 = c,
      text = text,
      kind = kind,
      align = align
    )
  }
  for (j in seq_along(head)) {
    add(1L, j, head[[j]], "header", if (j <= nkey) "l b" else "r b")
  }
  for (i in seq_along(body)) {
    for (j in seq_along(body[[i]])) {
      if (j <= nkey) {
        add(i + 1L, j, body[[i]][[j]], "rowheader", "l")
      } else {
        add(i + 1L, j, body[[i]][[j]], "data", "r")
      }
    }
  }
  render_html_grid(
    cells,
    length(body) + 1L,
    1L,
    paste0("Procedure Freq: ", attr(tb, "label", exact = TRUE))
  )
}

html_freq_oneway <- function(tb) {
  a <- attr(tb, "freq", exact = TRUE)
  if (!is.null(a$test)) {
    abort_unsupported(
      "the HTML output of a PROC FREQ one-way table with test frequencies or percentages"
    )
  }
  cols <- attr(tb, "cols", exact = TRUE)
  shown <- cols$name[!cols$hidden][-1]
  labs <- c(
    Frequency = "Frequency",
    Percent = "Percent",
    CumFrequency = "Cumulative Frequency",
    CumPercent = "Cumulative Percent"
  )
  body <- lapply(seq_len(nrow(tb)), function(i) {
    c(a$text[i], vapply(shown, function(nm) ods_text_at(tb, nm, i), ""))
  })
  html_freq_table(tb, c(a$disp, unname(labs[shown])), body)
}

html_freq_crosstab <- function(tb) {
  a <- attr(tb, "freq", exact = TRUE)
  cols <- attr(tb, "cols", exact = TRUE)
  stat_cols <- c(
    freq = "Frequency",
    expected = "Expected",
    deviation = "Deviation",
    cellchi2 = "CellChiSquare",
    pct = "Percent",
    row = "RowPercent",
    col = "ColPercent"
  )
  shown <- names(stat_cols)[!cols$hidden[match(stat_cols, cols$name)]]
  if (any(c("expected", "deviation", "cellchi2") %in% shown)) {
    abort_unsupported(
      "the HTML output of a PROC FREQ crosstabulation with EXPECTED, DEVIATION or CELLCHI2"
    )
  }
  nr <- a$nr
  nc <- a$nc
  at_txt <- function(s, r, cc) {
    i <- if (!is.na(r) && !is.na(cc)) {
      (r - 1L) * (nc + 1L) + cc
    } else if (!is.na(r)) {
      r * (nc + 1L)
    } else {
      nr * (nc + 1L) + (if (is.na(cc)) nc + 1L else cc)
    }
    ods_text_at(tb, stat_cols[[s]], i)
  }
  legend <- render_html_grid(
    list(list(
      r0 = 1L,
      r1 = 1L,
      c0 = 1L,
      c1 = 1L,
      text = unname(ods_provider("proc_label", "lookup")("freq_labels")[shown]),
      kind = "header",
      align = "l t"
    )),
    1L,
    0L,
    paste0("Procedure Freq: ", attr(tb, "label", exact = TRUE))
  )
  rh <- paste0(a$ri$disp, if (!is.null(a$ri$label)) paste0("(", a$ri$label, ")"))
  ch <- paste0(a$ci$disp, if (!is.null(a$ci$label)) paste0("(", a$ci$label, ")"))
  # the table heading keeps its words together (no-break spaces); a stratum
  # of a multiway request adds its "Controlling for" row
  nbsp <- function(x) gsub(" ", "\u00a0", x, fixed = TRUE)
  sr <- if (is.null(a$stratum)) 0L else 1L
  cells <- c(
    list(list(
      r0 = 1L,
      r1 = 1L,
      c0 = 1L,
      c1 = nc + 2L,
      text = nbsp(a$title %||% paste("Table of", a$ri$disp, "by", a$ci$disp)),
      kind = "header",
      align = "c"
    )),
    if (sr) {
      list(list(
        r0 = 2L,
        r1 = 2L,
        c0 = 1L,
        c1 = nc + 2L,
        text = nbsp(a$stratum),
        kind = "header",
        align = "c"
      ))
    },
    list(
      list(r0 = 2L + sr, r1 = 3L + sr, c0 = 1L, c1 = 1L, text = rh, kind = "header", align = "c b"),
      list(
        r0 = 2L + sr,
        r1 = 2L + sr,
        c0 = 2L,
        c1 = nc + 2L,
        text = ch,
        kind = "header",
        align = "c b"
      )
    )
  )
  add <- function(r, c, text, kind, align) {
    cells[[length(cells) + 1L]] <<- list(
      r0 = r,
      r1 = r,
      c0 = c,
      c1 = c,
      text = text,
      kind = kind,
      align = align
    )
  }
  # the column levels on the right, the row levels and the cells at the top
  for (cc in seq_len(nc)) {
    add(3L + sr, cc + 1L, a$ctext[cc], "header", "r")
  }
  add(3L + sr, nc + 2L, "Total", "header", "r")
  tot_stats <- intersect(shown, c("freq", "pct"))
  for (r in seq_len(nr)) {
    add(3L + sr + r, 1L, a$rtext[r], "rowheader", "l t")
    for (cc in seq_len(nc)) {
      add(
        3L + sr + r,
        cc + 1L,
        vapply(shown, function(s) at_txt(s, r, cc), ""),
        "data",
        "r t"
      )
    }
    add(
      3L + sr + r,
      nc + 2L,
      vapply(shown, function(s) if (s %in% tot_stats) at_txt(s, r, NA) else "", ""),
      "data",
      "r t"
    )
  }
  add(4L + sr + nr, 1L, "Total", "rowheader", "l t")
  for (cc in seq_len(nc)) {
    add(
      4L + sr + nr,
      cc + 1L,
      vapply(tot_stats, function(s) at_txt(s, NA, cc), ""),
      "data",
      "r t"
    )
  }
  add(
    4L + sr + nr,
    nc + 2L,
    vapply(tot_stats, function(s) at_txt(s, NA, NA), ""),
    "data",
    "r t"
  )
  # the legend stands to the left of the table (a layout table of two cells)
  c(
    '<table class="sas-layout"><tr><td>',
    legend,
    "</td><td>",
    render_html_grid(
      cells,
      4L + sr + nr,
      3L + sr,
      paste0("Procedure Freq: ", attr(tb, "label", exact = TRUE))
    ),
    "</td></tr></table>"
  )
}

html_freq_list <- function(tb) {
  a <- attr(tb, "freq", exact = TRUE)
  cols <- attr(tb, "cols", exact = TRUE)
  stats <- c(
    Frequency = "Frequency",
    Percent = "Percent",
    CumFrequency = "Cumulative Frequency",
    CumPercent = "Cumulative Percent"
  )
  shown <- names(stats)[!cols$hidden[match(names(stats), cols$name)]]
  body <- lapply(seq_len(nrow(tb)), function(i) {
    c(
      vapply(seq_len(a$k), function(j) a$text[[j]][i], ""),
      vapply(shown, function(nm) ods_text_at(tb, nm, i), "")
    )
  })
  html_freq_table(tb, c(a$disp, unname(stats[shown])), body, nkey = a$k)
}

# The title block before the statistics of a stratum of a multiway request.
html_freq_heading <- function(tb) {
  h <- attr(tb, "heading", exact = TRUE)
  if (is.null(h)) {
    return(character())
  }
  paste0('<div class="sas-proctitle">', paste(html_escape(h), collapse = "<br/>"), "</div>")
}

html_freq_chisq <- function(tb) {
  c(html_freq_heading(tb), html_freq_chisq_table(tb))
}
html_freq_chisq_table <- function(tb) {
  f4 <- function(v) if (is.na(v)) "" else display_fixed(v, 4L)
  pv <- function(v) if (is.na(v)) "" else trimws(fmt_pvalue(v, 6L, 4L))
  body <- lapply(seq_len(nrow(tb)), function(i) {
    c(
      tb$Statistic[i],
      if (is.na(tb$DF[i])) "" else sprintf("%.0f", tb$DF[i]),
      f4(tb$Value[i]),
      pv(tb$Prob[i])
    )
  })
  out <- html_freq_table(tb, c("Statistic", "DF", "Value", "Prob"), body)
  warn <- attr(tb, "freq", exact = TRUE)$warning
  if (length(warn)) {
    # the warning is the table's footer
    n <- length(out)
    out <- c(
      out[seq_len(n - 1L)],
      "<tfoot>",
      paste0(
        "<tr>",
        html_cell(warn, "th", html_align("footer", "c b"), ' colspan="4"'),
        "</tr>"
      ),
      "</tfoot>",
      out[n]
    )
  }
  out
}

# A FREQ statistics table as rows of cells: `head` and `body` are lists of
# rows, each a list of cells hc(text, cs = column span).  As the HTML
# destination writes these tables: a spanning header is centred, the header
# of the first column is on the left and the other headers on the right, all
# at the bottom of their cells (an empty header at the top); the first cell
# of a body row is a row header on the left, the values are on the right; a
# body row of one cell is the table's footer.  hc(align =, kind =) overrides
# a cell's justification and kind.
html_freq_rows <- function(summary, head, body) {
  cells <- list()
  put <- function(rows, r0, kind) {
    for (i in seq_along(rows)) {
      c0 <- 1L
      for (cl in rows[[i]]) {
        cs <- cl$cs %||% 1L
        if (kind == "header") {
          k <- "header"
          al <- if (cs > 1L) {
            "c b"
          } else if (c0 == 1L) {
            (if (nzchar(cl$text)) "l b" else "l")
          } else {
            "r b"
          }
        } else if (length(rows[[i]]) == 1L) {
          k <- "footer"
          al <- "c b"
        } else if (c0 == 1L) {
          k <- "rowheader"
          al <- "l"
        } else {
          k <- "data"
          al <- "r"
        }
        cells[[length(cells) + 1L]] <<- list(
          r0 = r0 + i - 1L,
          r1 = r0 + i - 1L,
          c0 = c0,
          c1 = c0 + cs - 1L,
          text = cl$text,
          kind = cl$kind %||% k,
          align = cl$align %||% al
        )
        c0 <- c0 + cs
      }
    }
  }
  put(head, 1L, "header")
  put(body, length(head) + 1L, "data")
  render_html_grid(
    cells,
    length(head) + length(body),
    length(head),
    paste0("Procedure Freq: ", summary)
  )
}
hc <- function(text, cs = 1L, align = NULL, kind = NULL) {
  list(text = text, cs = cs, align = align, kind = kind)
}
html_f4 <- function(v) if (is.na(v)) "" else display_fixed(v, 4L)
html_pv <- function(v) if (is.na(v)) "" else trimws(fmt_pvalue(v, 6L, 4L))

html_freq_fisher <- function(tb) {
  c(html_freq_heading(tb), html_freq_fisher_table(tb))
}
html_freq_fisher_table <- function(tb) {
  if (nrow(tb) != 5L) {
    abort_unsupported("the HTML output of Fisher's exact test for a table that is not 2x2")
  }
  val <- function(i) {
    if (identical(tb$Name[i], "FISHER_F")) ods_text_at(tb, "Value", i) else html_pv(tb$Value[i])
  }
  rows <- lapply(1:5, function(i) list(hc(tb$Label[i]), hc(val(i))))
  html_freq_rows(
    "Fisher's Exact Test",
    list(list(hc("Fisher's Exact Test", 2L))),
    c(rows[1:3], list(list(hc(""), hc(""))), rows[4:5])
  )
}

html_freq_riskdiff <- function(tb) {
  a <- attr(tb, "freq", exact = TRUE)
  if (a$exact) {
    abort_unsupported("the HTML output of RISKDIFF with exact confidence limits")
  }
  head <- list(
    list(hc(paste0("Column ", a$column, " Risk Estimates"), 7L)),
    list(
      hc(""),
      hc("Risk"),
      hc("ASE"),
      hc(paste(a$level, "Confidence Limits"), 2L),
      hc(paste("Exact", a$level, "Confidence Limits"), 2L)
    )
  )
  body <- lapply(1:4, function(i) {
    list(
      hc(tb$Row[i]),
      hc(html_f4(tb$Risk[i])),
      hc(html_f4(tb$ASE[i])),
      hc(html_f4(tb$LowerCL[i])),
      hc(html_f4(tb$UpperCL[i])),
      hc(html_f4(tb$ExactLowerCL[i])),
      hc(html_f4(tb$ExactUpperCL[i]))
    )
  })
  html_freq_rows(
    paste0("Column ", a$column, " Risk Estimates"),
    head,
    c(body, list(list(hc("Difference is (Row 1 - Row 2)", 7L))))
  )
}

html_freq_relrisk <- function(tb) {
  a <- attr(tb, "freq", exact = TRUE)
  if (nrow(tb) < 3L) {
    abort_unsupported("the HTML output of RELRISK with a zero cell")
  }
  # (no-break spaces in this heading, as in the HTML destination)
  head <- list(
    list(hc("Odds Ratio and Relative Risks", 4L)),
    list(
      hc("Statistic"),
      hc("Value"),
      hc(paste0(a$level, "\u00a0Confidence\u00a0Limits"), 2L, "r b")
    )
  )
  body <- lapply(seq_len(nrow(tb)), function(i) {
    list(
      hc(tb$Statistic[i]),
      hc(html_f4(tb$Value[i]), kind = "rowdata"),
      hc(html_f4(tb$LowerCL[i])),
      hc(html_f4(tb$UpperCL[i]))
    )
  })
  html_freq_rows("Relative Risk Estimates", head, body)
}

# RELRISK(CL=) and RISKDIFF(CL=) confidence-limit tables (the no-break
# spaces are where the HTML destination writes them).
html_freq_cl <- function(tb, summary, title, value) {
  a <- attr(tb, "freq", exact = TRUE)
  head <- list(
    list(hc(title, 3L)),
    list(hc(value, 3L)),
    list(hc("Type"), hc(paste0(a$level, "\u00a0Confidence\u00a0Limits"), 2L))
  )
  body <- lapply(seq_len(nrow(tb)), function(i) {
    list(hc(tb$Type[i]), hc(html_f4(tb$LowerCL[i])), hc(html_f4(tb$UpperCL[i])))
  })
  html_freq_rows(
    summary,
    head,
    c(body, list(list(hc(gsub(" ", "\u00a0", a$column, fixed = TRUE), 3L))))
  )
}
html_freq_relriskcl <- function(tb) {
  html_freq_cl(
    tb,
    "Relative Risk Confidence Limits",
    "Confidence Limits for the\nRelative Risk",
    paste("Relative Risk =", html_f4(attr(tb, "freq", exact = TRUE)$rr))
  )
}
html_freq_riskdiffcl <- function(tb) {
  html_freq_cl(
    tb,
    "Risk Difference Confidence Limits",
    "Confidence Limits for the Risk\nDifference",
    gsub(
      " ",
      "\u00a0",
      paste("Risk Difference =", html_f4(attr(tb, "freq", exact = TRUE)$diff)),
      fixed = TRUE
    )
  )
}

# BINOMIAL: three tables.  Without CL= the Wald and exact limits are rows of
# the Binomial table and BinomialCLs draws nothing; with CL= they are the
# BinomialCLs table.
html_freq_binomial <- function(tb) {
  a <- attr(tb, "freq", exact = TRUE)
  switch(
    attr(tb, "name", exact = TRUE),
    Binomial = {
      body <- list(
        list(hc("Proportion"), hc(html_f4(tb$Value[1]))),
        list(hc("ASE"), hc(html_f4(tb$Value[2])))
      )
      if (a$default_cl) {
        lim <- function(lab, v) list(hc(paste(a$level, lab)), hc(html_f4(v)))
        body <- c(
          body,
          list(
            lim("Lower Conf Limit", a$wald[1]),
            lim("Upper Conf Limit", a$wald[2]),
            list(hc(""), hc("")),
            list(hc("Exact Conf Limits"), hc("")),
            lim("Lower Conf Limit", a$exact[1]),
            lim("Upper Conf Limit", a$exact[2])
          )
        )
      }
      html_freq_rows(
        "Binomial Proportion",
        list(list(hc("Binomial Proportion", 2L)), list(hc(paste(a$var, "=", a$value), 2L))),
        body
      )
    },
    BinomialCLs = {
      if (a$default_cl) {
        return(character())
      }
      nm <- c(
        wald = "Wald",
        wilson = "Wilson",
        exact = "Clopper-Pearson (Exact)",
        agresticoull = "Agresti-Coull",
        jeffreys = "Jeffreys",
        wald_corrected = "Wald (Corrected)",
        wilson_corrected = "Wilson (Corrected)"
      )
      o <- order(nm[tb$Type])
      # the heading wraps to the width of the table: supported for Wilson
      # (wrapped) and Clopper-Pearson (one line) only
      title <- if (identical(tb$Type, "wilson")) {
        "Confidence Limits for the\nBinomial Proportion"
      } else if (identical(tb$Type, "exact")) {
        "Confidence Limits for the Binomial Proportion"
      } else {
        abort_unsupported("the HTML output of the binomial confidence limits of these types")
      }
      head <- list(
        list(hc(title, 3L)),
        list(hc(paste("Proportion =", html_f4(a$prop)), 3L)),
        list(hc("Type"), hc(paste0(a$level, "\u00a0Confidence\u00a0Limits"), 2L))
      )
      body <- lapply(o, function(i) {
        list(hc(unname(nm[tb$Type[i]])), hc(html_f4(tb$LowerCL[i])), hc(html_f4(tb$UpperCL[i])))
      })
      html_freq_rows("Binomial Confidence Limits", head, body)
    },
    BinomialTest = {
      if (a$exact) {
        abort_unsupported("the HTML output of the exact binomial test")
      }
      side <- if (tb$Value[2] > 0) ">" else "<"
      body <- list(
        list(hc("ASE under H0"), hc(html_f4(tb$Value[1]))),
        list(hc("Z"), hc(html_f4(tb$Value[2]))),
        list(hc(paste0("One-sided Pr ", side, " Z")), hc(html_pv(tb$Value[3]))),
        list(hc("Two-sided Pr > |Z|"), hc(html_pv(tb$Value[4])))
      )
      # the continuity-correction footnote
      if (a$corrected) {
        body <- c(
          body,
          list(list(hc(
            if (a$default_cl) {
              "The asymptotic confidence limits and test\ninclude a continuity correction."
            } else {
              "The asymptotic test includes a continuity\ncorrection."
            },
            2L
          )))
        )
      }
      html_freq_rows(
        "Binomial Proportion Test",
        list(list(hc(paste0("Test of H0: Proportion = ", a$p0_text), 2L))),
        body
      )
    }
  )
}

# The multiway CMH summary tables.
html_freq_cmh <- function(tb) {
  a <- attr(tb, "freq", exact = TRUE)
  head <- list(
    list(hc(
      gsub(
        " ",
        "\u00a0",
        paste0("Cochran-Mantel-Haenszel Statistics (Based on ", a$scores, ")"),
        fixed = TRUE
      ),
      5L
    )),
    list(
      hc("Statistic", align = "r b"),
      hc("Alternative Hypothesis", align = "l b"),
      hc("DF"),
      hc("Value"),
      hc("Prob")
    )
  )
  body <- lapply(seq_len(nrow(tb)), function(i) {
    list(
      hc(as.character(tb$Statistic[i]), align = "r"),
      hc(tb$AltHyp[i], align = "l", kind = "rowheader"),
      hc(sprintf("%.0f", tb$DF[i])),
      hc(html_f4(tb$Value[i])),
      hc(html_pv(tb$Prob[i]))
    )
  })
  html_freq_rows("Cochran-Mantel-Haenszel Statistics", head, body)
}

html_freq_commonrr <- function(tb) {
  a <- attr(tb, "freq", exact = TRUE)
  head <- list(
    list(hc("Common Odds Ratio and Relative Risks", 5L)),
    list(
      hc("Statistic"),
      hc("Method", align = "l b"),
      hc("Value"),
      hc(paste0(a$level, "\u00a0Confidence\u00a0Limits"), 2L, "r b")
    )
  )
  body <- lapply(seq_len(nrow(tb)), function(i) {
    list(
      hc(if (identical(tb$Method[i], "Logit")) "" else tb$Statistic[i]),
      hc(tb$Method[i], align = "l", kind = "rowdata"),
      hc(html_f4(tb$Value[i])),
      hc(html_f4(tb$LowerCL[i])),
      hc(html_f4(tb$UpperCL[i]))
    )
  })
  html_freq_rows("Common Relative Risk Estimates", head, body)
}

html_freq_breslow <- function(tb) {
  body <- list(
    list(hc("Chi-Square"), hc(html_f4(tb$Value[1]))),
    list(hc("DF"), hc(sprintf("%.0f", tb$Value[2]))),
    list(hc("Pr > ChiSq"), hc(html_pv(tb$Value[3])))
  )
  html_freq_rows(
    "Breslow-Day Test",
    list(list(hc("Breslow-Day Test for\nHomogeneity of Odds Ratios", 2L))),
    body
  )
}

html_freq_onewaychisq <- function(tb) {
  a <- attr(tb, "freq", exact = TRUE)
  if (a$small) {
    abort_unsupported("the HTML output of the one-way chi-square test with small expected counts")
  }
  body <- list(
    list(hc("Chi-Square"), hc(html_f4(tb$Value[1]))),
    list(hc("DF"), hc(sprintf("%.0f", tb$Value[2]))),
    list(hc("Pr > ChiSq"), hc(html_pv(tb$Value[3])))
  )
  html_freq_rows(
    "One-Way Chi-Square Test",
    list(list(hc(paste0("Chi-Square Test\n", a$test), 2L))),
    body
  )
}

html_freq_nlevels <- function(tb) {
  body <- lapply(seq_len(nrow(tb)), function(i) {
    list(hc(tb$TableVar[i]), hc(sprintf("%.0f", tb$NLevels[i])))
  })
  html_freq_rows(
    "NLevels",
    list(list(hc("Number of Variable\nLevels", 2L)), list(hc("Variable"), hc("Levels"))),
    body
  )
}

# A table laid out on a grid: `cells` is a list of rectangles list(r0, r1,
# c0, c1, text, kind, align) over logical rows 1..nrow.  `kind` is "header"
# (in <thead>, rows 1..nhead; in the body a row of totals, PROC PRINT SUM),
# "rowheader", "rowdata" (a row heading in the data style, as the class
# columns of PROC MEANS), "data", "linecontent" (a line of text across the
# table, the N line of PROC PRINT) or "footer" (a row of footers goes to
# <tfoot>); optional `attrs`: more attributes of the cell (" nowrap");
# `align` is the justification (html_align();
# defaults: headers on the left, a spanning header centred, data on the
# right, footers centred at the bottom).  Each cell is written in the row
# where it starts, in column order, with rowspan/colspan.
render_html_grid <- function(cells, nrow, nhead, summary) {
  g <- if (inherits(cells, "html_grid_cells")) cells else html_grid_cells_from_list(cells)
  n <- length(g$r0)
  r0 <- g$r0
  kinds <- g$kind
  rs <- g$r1 - g$r0 + 1L
  cs <- g$c1 - g$c0 + 1L
  head <- kinds == "header"
  scope <- ifelse(head, ifelse(cs > 1L, "colgroup", "col"), ifelse(rs > 1L, "rowgroup", "row"))
  attrs <- paste0(
    ifelse(kinds %in% c("header", "rowheader"), paste0(' scope="', scope, '"'), ""),
    ifelse(rs > 1L, paste0(' rowspan="', rs, '"'), ""),
    ifelse(cs > 1L, paste0(' colspan="', cs, '"'), ""),
    g$attrs
  )
  # the classes of a cell: one html_align() per distinct kind, alignment and
  # span (a few per table)
  dflt <- ifelse(
    kinds == "header",
    ifelse(cs > 1L, "c", "l"),
    ifelse(kinds == "footer", "c b", ifelse(kinds == "data", "r", "l"))
  )
  al <- if (is.list(g$align)) {
    vapply(g$align, function(a) if (is.null(a)) NA_character_ else paste(a, collapse = "\001"), "")
  } else {
    g$align
  }
  al_null <- is.na(al)
  al[al_null] <- dflt[al_null]
  role <- c(
    header = "header",
    rowheader = "rowheader",
    rowdata = "data",
    data = "data",
    linecontent = "linecontent",
    footer = "footer"
  )[kinds]
  if (anyNA(role)) {
    rlang::abort("Unknown grid cell kind", class = "sasonr_internal_error")
  }
  ckey <- paste(role, al, sep = "\002")
  uk <- unique(ckey)
  ucls <- vapply(
    uk,
    function(k) {
      parts <- strsplit(k, "\002", fixed = TRUE)[[1]]
      a <- strsplit(parts[2], "\001", fixed = TRUE)[[1]]
      paste(html_align(parts[1], a), collapse = " ")
    },
    "",
    USE.NAMES = FALSE
  )
  cls <- ucls[match(ckey, uk)]
  tag <- ifelse(kinds %in% c("data", "linecontent"), "td", "th")
  text <- g$text
  tds <- character(n)
  one <- if (is.list(text)) lengths(text) == 1L else rep(TRUE, n)
  if (any(one)) {
    t1 <- if (is.list(text)) vapply(text[one], `[[`, "", 1L) else text[one]
    body <- ifelse(nzchar(t1), gsub("\n", "<br/>", html_escape(t1), fixed = TRUE), "&nbsp;")
    tds[one] <- paste0(
      "<",
      tag[one],
      ' class="',
      cls[one],
      '"',
      attrs[one],
      ">",
      body,
      "</",
      tag[one],
      ">"
    )
  }
  for (i in which(!one)) {
    tds[i] <- html_cell(text[[i]], tag[i], strsplit(cls[i], " ", fixed = TRUE)[[1]], attrs[i])
  }
  # each cell in the row where it starts, in column order
  ord <- order(r0, g$c0, method = "radix")
  by_row <- split(tds[ord], factor(r0[ord], levels = seq_len(nrow)))
  rows <- paste0("<tr>", vapply(by_row, paste, "", collapse = "", USE.NAMES = FALSE), "</tr>")
  # rows of footers only go to <tfoot>, after the body
  nf <- tabulate(r0[kinds != "footer"], nrow)
  anyc <- tabulate(r0, nrow)
  foot <- anyc > 0L & nf == 0L
  body <- setdiff(seq_len(nrow), c(seq_len(nhead), which(foot)))
  c(
    paste0('<table class="sas-table" summary="', html_escape(summary), '">'),
    "<thead>",
    rows[seq_len(nhead)],
    "</thead>",
    "<tbody>",
    rows[body],
    "</tbody>",
    if (any(foot)) c("<tfoot>", rows[foot], "</tfoot>"),
    "</table>"
  )
}

#' @noRd
render_html <- function(table) {
  validate_sasonr_ods_table(table)
  template <- attr(table, "template", exact = TRUE) %||% ""
  tpl <- html_templates[[template]]
  if (!is.null(tpl)) {
    return(tpl(table))
  }
  if (template %in% names(html_provider_templates)) {
    return(ods_provider("html_template", html_provider_templates[[template]])(table))
  }
  cols <- attr(table, "cols", exact = TRUE)
  header <- attr(table, "header", exact = TRUE)
  col_of <- function(nm) cols[match(nm, cols$name), ]
  leaf_level <- max(header$level)
  leaves <- header[header$level == leaf_level, ]
  scols <- cols[cols$role == "stat" & !is.na(cols$var), ]
  vars <- unique(scols$var)
  vinfo <- scols$info[match(vars, scols$var)]
  is_num <- function(h) {
    if (h$role == "stat") {
      return(TRUE)
    }
    if (h$role == "class") {
      return(proc_right_align(col_of(h$columns[[1]])$info[[1]]))
    }
    FALSE
  }
  head_rows <- vapply(
    sort(unique(header$level)),
    function(lv) {
      h <- header[header$level == lv, ]
      cells <- vapply(
        seq_len(nrow(h)),
        function(i) {
          hi <- h[i, ]
          sp <- hi$span
          # a spanning header centred, the leaf headers of numbers on the
          # right, all at the bottom of their cells
          align <- if (sp > 1L || lv != leaf_level) {
            "c b"
          } else if (is_num(hi)) {
            "r b"
          } else {
            "l b"
          }
          html_cell(
            paste(hi$text[[1]], collapse = " "),
            "th",
            html_align("header", align),
            paste0(
              ' scope="',
              if (sp > 1L) "colgroup" else "col",
              '"',
              if (sp > 1L) paste0(' colspan="', sp, '"')
            )
          )
        },
        ""
      )
      paste0("<tr>", paste(cells, collapse = ""), "</tr>")
    },
    ""
  )
  prev <- NULL
  body_rows <- vapply(
    seq_len(nrow(table)),
    function(r) {
      ctext <- vapply(
        leaves$columns[leaves$role == "class"],
        function(nm) ods_cell_text(table[[nm]][r], col_of(nm), r),
        ""
      )
      same <- if (is.null(prev)) rep(FALSE, length(ctext)) else cumprod(ctext == prev) == 1
      prev <<- ctext
      k <- 0L
      cells <- vapply(
        seq_len(nrow(leaves)),
        function(i) {
          h <- leaves[i, ]
          switch(
            h$role,
            # the row headings (class levels, N Obs, the variables and their
            # labels) are written in the data style
            class = {
              k <<- k + 1L
              html_cell(
                if (same[k]) "" else ctext[k],
                "th",
                html_align("data", if (is_num(h)) "r t" else "l t")
              )
            },
            var = html_cell(vapply(vinfo, `[[`, "", "disp"), "th", html_align("data", "l")),
            label = html_cell(
              vapply(vinfo, function(i) i$label %||% "", ""),
              "th",
              html_align("data", "l")
            ),
            {
              text <- vapply(
                h$columns[[1]],
                function(nm) ods_cell_text(table[[nm]][r], col_of(nm), r),
                ""
              )
              if (identical(h$columns[[1]], "NObs")) {
                html_cell(text, "th", html_align("data", "r t"))
              } else {
                html_cell(text, "td", html_align("data", if (is_num(h)) "r" else "l"))
              }
            }
          )
        },
        ""
      )
      paste0("<tr>", paste(cells, collapse = ""), "</tr>")
    },
    ""
  )
  notes <- attr(table, "notes", exact = TRUE)
  c(
    paste0(
      '<table class="sas-table" summary="Procedure ',
      html_escape(attr(table, "proc", exact = TRUE)),
      ": ",
      html_escape(attr(table, "label", exact = TRUE)),
      '">'
    ),
    "<thead>",
    head_rows,
    "</thead>",
    "<tbody>",
    body_rows,
    "</tbody>",
    "</table>",
    if (length(notes)) paste0('<p class="sas-note-text">', html_escape(notes), "</p>")
  )
}

# Whether a procedure writes its title line ("The MEANS Procedure"): not
# when its PROC registry entry says so (PROC TABULATE).
html_proctitle <- function(proc) {
  ods_provider("proc_label", "lookup")("proctitle", proc)
}

# One procedure output: the titles and the procedure title once, per BY group
# its byline and tables, then the footnotes.  Under OPTIONS CENTER the titles
# and the tables are centred, under NOCENTER on the left (as the ODS HTML
# destination writes align="center" / align="left").  `anchors`: NULL, or an
# id per table, written as an empty anchor before it (the results page).
render_html_output <- function(o, anchors = NULL) {
  # the ODS format options of TITLE / FOOTNOTE (J=, H=, BOLD ...) are not drawn
  if (isTRUE(o$styled)) {
    abort_unsupported(
      paste0("the HTML output of PROC ", toupper(o$proc), " under TITLE or FOOTNOTE options"),
      o$line
    )
  }
  out <- c(
    paste0('<div class="sas-proc ', if (isFALSE(o$center)) "sas-left" else "sas-center", '">'),
    if (length(o$titles)) paste0('<div class="sas-title">', html_escape(o$titles), "</div>"),
    if (!isFALSE(o$proctitle) && html_proctitle(o$proc)) {
      paste0('<div class="sas-proctitle">The ', html_escape(toupper(o$proc)), " Procedure</div>")
    }
  )
  group <- NULL
  for (j in seq_along(o$tables)) {
    tb <- o$tables[[j]]
    by <- attr(tb, "by", exact = TRUE)
    if (!is.null(by) && !identical(by$group, group)) {
      out <- c(out, paste0('<div class="sas-byline">', html_escape(by$text), "</div>"))
      group <- by$group
    }
    if (!is.null(anchors)) {
      out <- c(out, paste0('<a id="', anchors[[j]], '"></a>'))
    }
    out <- c(out, render_html(tb))
  }
  c(
    out,
    if (length(o$footnotes)) {
      paste0('<div class="sas-footnote">', html_escape(o$footnotes), "</div>")
    },
    "</div>"
  )
}

#' The output of the HTML destination
#'
#' On a result, `sas_ods_html()` gives the procedure output of the result as
#' an HTML document: one table per ODS table, under the titles, the procedure
#' title and the BY lines.  Tables go to the HTML destination while it is
#' open: it is open when a program starts, `ODS HTML CLOSE;` closes it and
#' `ODS HTML;` opens it again.
#'
#' On a session it gives what the HTML destination opened by
#' `sas_ods_open(s, "html", file = )` (`ODS HTML FILE=`) received so far,
#' before `sas_ods_close()` writes its file; with no such destination open it
#' is an error.
#'
#' The style sheet is `system.file("css", "sasonr.css", package = "sasonr")`;
#' the document embeds it.
#' @param x A result of [sas_run()], of a procedure ([sas_proc_means()]),
#'   an ODS table of a program result (`res$ods`), or a session
#'   ([sas_session()]).
#' @param file `NULL`, or a path: the document is written there.
#' @return The document as one string (invisibly when `file` is given).
#' @examples
#' res <- sas_run(
#'   "
#' data a;
#'   input grp $ x;
#'   datalines;
#' a 1
#' a 2
#' b 4
#' ;
#' run;
#' proc means data=a;
#'   class grp;
#'   var x;
#' run;
#' "
#' )
#' doc <- sas_ods_html(res)
#' substr(doc, 1, 60)
#' @export
sas_ods_html <- function(x, file = NULL) UseMethod("sas_ods_html")

#' @export
sas_ods_html.SasSession <- function(x, file = NULL) {
  f <- x$ods_html_file
  if (is.null(f)) {
    rlang::abort(
      c(
        "The session has no open HTML destination.",
        i = "Open one with `sas_ods_open(s, \"html\", file = )`; a result gives its HTML with `sas_ods_html(res)`."
      ),
      class = "sasonr_error"
    )
  }
  html_document(unlist(lapply(f$outputs, render_html_output)), NULL, file)
}

#' @export
sas_ods_html.default <- function(x, file = NULL) {
  rlang::abort(
    "`x` must be a session, a result of sas_run() or of a procedure (sas_proc_means()), or an ODS table of a program result.",
    class = "sasonr_error"
  )
}

#' @export
sas_ods_html.sasonr_result <- function(x, file = NULL) {
  outs <- attr(x, "html_output", exact = TRUE) %||% list()
  # a table the HTML destination received but that has no HTML view
  for (o in outs) {
    tpl <- vapply(o$tables, function(tb) attr(tb, "template", exact = TRUE) %||% "", "")
    if (any(tpl %in% html_undrawn)) {
      abort_unsupported(paste0("the HTML output of PROC ", toupper(o$proc)), o$line)
    }
  }
  body <- unlist(lapply(outs, render_html_output))
  html_document(body, NULL, file)
}

#' @export
sas_ods_html.sasonr_ods_table <- function(x, file = NULL) {
  sas_ods_html(
    structure(list(x), class = "sasonr_ods_list", sasonr_log = attr(x, "sasonr_log", exact = TRUE)),
    file
  )
}

#' @export
sas_ods_html.sasonr_ods_list <- function(x, file = NULL) {
  tables <- unclass(x)
  attributes(tables) <- NULL
  proc <- if (length(tables)) attr(tables[[1]], "proc", exact = TRUE) else ""
  # the same gate as for a whole result: tables without an HTML view fail loud
  tpl <- vapply(tables, function(tb) attr(tb, "template", exact = TRUE) %||% "", "")
  if (any(tpl %in% html_undrawn)) {
    abort_unsupported(paste0("the HTML output of PROC ", toupper(proc %||% "")))
  }
  body <- render_html_output(list(
    proc = proc,
    titles = character(),
    footnotes = character(),
    tables = tables
  ))
  html_document(body, NULL, file)
}

html_document <- function(body, log_html, file) {
  if (!is.null(file) && !(is.character(file) && length(file) == 1L && !is.na(file))) {
    rlang::abort("`file` must be NULL or one path.")
  }
  css <- readLines(system.file("css", "sasonr.css", package = "sasonr"), warn = FALSE)
  doc <- paste(
    c(
      "<!DOCTYPE html>",
      "<html>",
      "<head>",
      '<meta charset="utf-8">',
      "<title>sasonr output</title>",
      "<style>",
      css,
      "</style>",
      "</head>",
      '<body class="sasonr-page">',
      '<div class="sasonr-output">',
      body,
      "</div>",
      log_html,
      "</body>",
      "</html>"
    ),
    collapse = "\n"
  )
  if (is.null(file)) {
    return(doc)
  }
  writeLines(doc, file, useBytes = TRUE)
  invisible(doc)
}

# The cells of a grid as column vectors (one element per cell): what
# render_html_grid() reads.  `text` is a character vector or a list (a cell
# of several values is stacked); `align` a character vector (NA: the default
# of the kind) or a list (NULL: the default).
html_grid_cells <- function(
  r0,
  c0,
  text,
  kind,
  align = NA_character_,
  r1 = r0,
  c1 = c0,
  attrs = ""
) {
  n <- length(r0)
  structure(
    list(
      r0 = as.integer(r0),
      r1 = rep_len(as.integer(r1), n),
      c0 = rep_len(as.integer(c0), n),
      c1 = rep_len(as.integer(c1), n),
      text = text,
      kind = rep_len(kind, n),
      align = if (is.list(align)) align else rep_len(align, n),
      attrs = rep_len(attrs, n)
    ),
    class = "html_grid_cells"
  )
}

# A list of cells, each list(r0, r1, c0, c1, text, kind, align, attrs), as
# html_grid_cells().
html_grid_cells_from_list <- function(cells) {
  # (a cell without r1 / c1 ends where it starts)
  int <- function(f, f0 = f) vapply(cells, function(cl) as.integer(cl[[f]] %||% cl[[f0]]), 1L)
  html_grid_cells(
    r0 = int("r0"),
    r1 = int("r1", "r0"),
    c0 = int("c0"),
    c1 = int("c1", "c0"),
    text = lapply(cells, `[[`, "text"),
    kind = vapply(cells, `[[`, "", "kind"),
    align = lapply(cells, `[[`, "align"),
    attrs = vapply(cells, function(cl) cl$attrs %||% "", "")
  )
}
