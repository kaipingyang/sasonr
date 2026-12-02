# PROC PRINT: the procedure form (spec 12) and the HTML view of its table.
#
# Two forms: the procedure form sas_proc_print() on a data frame, and the
# step sas_proc_step(s, sas_proc_print(data = "a", ...)) in a session; a
# step of a program translates through translate_proc_form() (registry
# `form`: print_step_spec(), print_form_outputs(), proc_print.R).

# The options of the PROC PRINT statement (proc_option_types, proc_form.R):
# the formal arguments of sas_print_options().  "text": a quoted string.
proc_option_types$print <- c(
  noobs = "flag",
  label = "flag",
  split = "text",
  obs = "text",
  n = "flag",
  uniform = "flag",
  contents = "text"
)

#' Options of the PROC PRINT statement
#'
#' Builds the `options` argument of [sas_proc_print()]: one argument per
#' option of the PROC PRINT statement that sasonr implements, with the
#' default of the statement. An option that is not an argument here is not
#' implemented (WIDTH=, DOUBLE, HEADING= and the others fail). A plain list
#' (`options = list(noobs = TRUE)`) is accepted too and checked by the same
#' rules. The input data set (`data`) is an argument of the procedure, not an
#' option.
#'
#' @param noobs No Obs column.
#' @param label The variable labels as column headings (the names without
#'   them).
#' @param split The character that splits a label into heading lines
#'   (SPLIT=); it implies `label = TRUE`.
#' @param obs The heading of the Obs column (OBS=; `"Obs"` by default).
#' @param n The number of observations under the table (of each BY group).
#' @param uniform The same column widths on every page (not with a BY
#'   statement).
#' @param contents The text of the table in a table of contents (CONTENTS=);
#'   it does not change the listing or the HTML table.
#' @return A `sasonr_proc_options` object: the options given, in the order
#'   given (switches that are `FALSE` and values that are `NULL` left out).
#' @examples
#' sas_print_options(noobs = TRUE, split = "*")
#' adsl <- data.frame(usubjid = c("S01", "S02"), age = c(34, 51))
#' adsl |> sas_proc_print(options = sas_print_options(noobs = TRUE))
#' @export
sas_print_options <- function(
  noobs = FALSE,
  label = FALSE,
  split = NULL,
  obs = NULL,
  n = FALSE,
  uniform = FALSE,
  contents = NULL
) {
  nms <- proc_options_names(sys.call(), names(formals(sys.function())))
  proc_options_new("print", mget(nms, envir = environment()))
}

#' PROC PRINT
#'
#' The procedure form of PROC PRINT: one step on a data frame, without a
#' session. The result is a value (a `sasonr_proc_result`) that holds the
#' printed table (the ODS table Print, one per BY group), the listing and
#' the messages of the step; nothing is printed until the result is printed.
#'
#' In a session the same call runs as a step inside [sas_proc_step()]: there
#' `data` names a data set of the session (`data = "adsl"`, or with data set
#' options `data = sas_dataset("adsl", obs = 10)`), and the step writes the
#' log and the listing of the session. Inside `sas_proc_step()` the call is
#' not run as written: the step gives it the data set of the session and the
#' settings of the session.
#'
#' The options of the PROC statement are one argument, `options`
#' ([sas_print_options()] or a plain list); `data` is an argument of its
#' own. Each statement is an argument named after it, in the order of the
#' step:
#'
#' | SAS statement | argument |
#' |---|---|
#' | `VAR` | `var = c(usubjid, age)` or `var = "x1-x5"` |
#' | `ID` | `id = usubjid` |
#' | `BY` | `by = c(arm, visit)` |
#' | `SUM`, `SUMBY` | `sum = c(dose, n)`, `sumby = arm` |
#' | `WHERE` | `where = sas_expr("age > 30")` |
#' | `FORMAT` | `format = c(dose = "8.2")` |
#'
#' A value held in a variable is injected with `!!`.
#'
#' The variables of the data frame take their label, format, informat and
#' length from the column attributes, as for [sas_proc_means()]. The Obs
#' column numbers the rows of the data frame (before `where`).
#'
#' @param data A data frame (the input data set).
#' @param ... The statements, as arguments named after them.
#' @param options The options of the PROC statement: [sas_print_options()],
#'   or a list of them.
#' @param .settings The settings the procedure reads (LINESIZE, the user
#'   formats, the TITLE lines that head the listing, ...): [sas_settings()].
#' @return A `sasonr_proc_result`, printed as the result of
#'   [sas_proc_means()]: [sas_listing()] gives the listing and [sas_html()]
#'   the HTML tables. PROC PRINT has no output tables, so [sas_tables()],
#'   `as_tibble()` and `tidy()` of the result stop with an "unsupported"
#'   error.
#' @examples
#' adsl <- data.frame(
#'   arm = c("A", "A", "B"),
#'   usubjid = c("S01", "S02", "S03"),
#'   dose = c(10, 7.5, 20)
#' )
#' res <- adsl |> sas_proc_print(var = c(usubjid, dose))
#' res
#' # one table per BY group, with the sums
#' adsl |> sas_proc_print(by = arm, var = c(usubjid, dose), sum = dose)
#' @export
sas_proc_print <- function(data, ..., options = NULL, .settings = sas_settings()) {
  proc_form_call(
    "print",
    list(data = data),
    list(data = substitute(data)),
    rlang::enexprs(...),
    options,
    NULL,
    .settings,
    match.call()
  )
}

# HTML view -----------------------------------------------------------------------

# The text of a cell: the listing text without its padding ("" for none).
print_cell_text <- function(s) {
  if (!length(s) || is.na(s[1])) "" else trimws(s[1])
}

# The HTML table of one PROC PRINT table (template base.print; one table per
# BY group, its BY line above it, render_html_output()).  The cells hold the
# text of the listing without its padding: the heading row, then one row per
# observation (the Obs or ID column as the row heading), the rows of the
# subtotal and the grand total of the SUM variables in the header style, and
# the N line as one cell across the table.  Numbers and the Obs column are on
# the right, character values on the left; a negative number does not wrap.
html_base_print <- function(tb) {
  a <- attr(tb, "print", exact = TRUE)
  nc <- length(a$cols)
  fws <- print_field_widths(a)
  right <- vapply(a$cols, function(c) !isTRUE(c$char), NA)
  align <- ifelse(right, "r", "l")
  head <- vapply(
    seq_len(nc),
    function(j) {
      c <- a$cols[[j]]
      if (identical(c$name, "Obs") && j == 1L && a$row_header && a$id_n == 0L) {
        return(c$head)
      }
      if (isTRUE(c$label)) {
        # a label: its SPLIT= parts on lines of their own, else the whole label
        return(if (is.null(a$split)) c$head else gsub(a$split, "\n", c$head, fixed = TRUE))
      }
      # (a variable name the listing writes on several lines is not covered)
      if (length(print_heading(c, fws[j], a$split)) > 1L) {
        abort_unsupported(paste0(
          "the HTML heading of PROC PRINT column ",
          toupper(c$head),
          ", written on several lines in the listing"
        ))
      }
      c$head
    },
    ""
  )
  if (a$row_header && a$id_n > 0L && right[1]) {
    abort_unsupported("the HTML output of PROC PRINT with a numeric ID variable")
  }
  cells <- list()
  add <- function(r, c, text, kind, align, c1 = c, attrs = "") {
    cells[[length(cells) + 1L]] <<- list(
      r0 = r,
      r1 = r,
      c0 = c,
      c1 = c1,
      text = text,
      kind = kind,
      align = align,
      attrs = attrs
    )
  }
  for (j in seq_len(nc)) {
    add(1L, j, head[j], "header", align[j])
  }
  # a data cell that starts with a minus sign is not wrapped: a number (not
  # under a user-defined format), or a character value of a minus sign and
  # digits; a character value of a minus sign and letters is wrapped; other
  # text that starts with a minus sign is not covered
  nowrap <- function(s, char) {
    if (!startsWith(s, "-")) {
      return("")
    }
    if (!char || grepl("^-[0-9]+$", s)) {
      return(" nowrap")
    }
    if (grepl("^-[A-Za-z]+$", s)) {
      return("")
    }
    abort_unsupported(paste0(
      "the HTML output of PROC PRINT with the value '",
      s,
      "' (it starts with a minus sign)"
    ))
  }
  nr <- length(a$text[[1]]$values)
  for (i in seq_len(nr)) {
    for (j in seq_len(nc)) {
      s <- print_cell_text(a$text[[j]]$values[i])
      if (j == 1L && a$row_header) {
        if (startsWith(s, "-")) {
          abort_unsupported(
            "the HTML output of PROC PRINT with an ID value that starts with a minus sign"
          )
        }
        add(i + 1L, j, s, "rowheader", align[j])
      } else {
        add(
          i + 1L,
          j,
          s,
          "data",
          align[j],
          attrs = nowrap(s, isTRUE(a$cols[[j]]$char) || isTRUE(a$cols[[j]]$label_fmt))
        )
      }
    }
  }
  r <- nr + 1L
  # the subtotal of a BY group (its first cell names the BY variable) and,
  # after the last group, the grand total (cells that are not data cells: a
  # negative sum is wrapped)
  total_row <- function(what, lab) {
    r <<- r + 1L
    for (j in seq_len(nc)) {
      s <- if (j == 1L && !is.null(lab)) {
        lab
      } else if (a$cols[[j]]$name %in% a$sums) {
        print_cell_text(a$text[[j]][[what]])
      } else {
        ""
      }
      add(r, j, s, "header", align[j])
    }
  }
  if (length(a$sums) > 0) {
    if (!is.null(a$sub_label)) {
      total_row("sub", a$sub_label)
    }
    if (isTRUE(a$last)) total_row("grand", NULL)
  }
  if (!is.null(a$n)) {
    r <- r + 1L
    add(r, 1L, paste0("N = ", a$n), "linecontent", "l", c1 = nc)
  }
  render_html_grid(
    cells,
    r,
    1L,
    paste0("Procedure Print: ", a$data_label %||% "Data Set")
  )
}
