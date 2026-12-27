#' Printing a result
#'
#' Typing the name of a result at the console prints it: a result of
#' [sas_run()] or of a procedure function such as [sas_proc_means()].
#' Nothing is printed when the result is made, only when it is printed.
#'
#' By default a result shows everything at once:
#'
#' * the log: the counts of ERRORs and WARNINGs and the log lines (for a
#'   procedure result, the WARNINGs and NOTEs of the computation);
#' * the listing;
#' * the data sets the step wrote (`WORK data sets` of a program, `Output data
#'   sets` of a procedure), one line each with the numbers of observations and
#'   variables;
#' * the HTML document in the viewer, when R runs interactively and has a
#'   viewer (RStudio, Positron, VS Code with the R extension).
#'
#' A result of `sas_run(session = s)` whose output the results page of the
#' session shows ([sas_results()]) prints the same console parts, and the
#' viewer shows the results page at that output.
#'
#' The parts are also there to take one by one: `x$log` or [sas_log()],
#' `x$listing` or [sas_ods_listing()], and `x$html` or [sas_ods_html()] (the HTML
#' document is built when it is asked for).
#'
#' `options(sasonr.print = )` chooses the parts:
#'
#' * `"all"` (the default, also when the option is not set): the log, the
#'   listing and the data sets in the console, and the HTML document in the
#'   viewer.
#' * `"html"`: the HTML document in the viewer only; the listing when there is
#'   no viewer.
#' * `"listing"`: the listing only.
#' * `"both"`: the listing in the console and the HTML document in the viewer.
#'
#' The HTML document is never shown in a session that is not interactive
#' (`Rscript`, knitr, tests). Output that has no HTML view yet (PROC COMPARE,
#' for example) prints a one-line note under the listing instead;
#' [sas_ods_html()] fails on it. In a knitr document a procedure result shows
#' its HTML document, or its listing with `"listing"`.
#'
#' @param x A result of [sas_run()] or of a procedure function.
#' @param ... Not used.
#' @return `x`, invisibly.
#' @examples
#' res <- sas_run("data a;\n  x = 1;\nrun;\nproc means data=a n mean;\n  var x;\nrun;")
#' res
#' adlb <- data.frame(arm = c("A", "A", "B"), aval = c(10.2, 11.8, 10.9))
#' m <- adlb |> sas_proc_means(stats = c(n, mean), class = arm, var = aval)
#' m
#' old <- options(sasonr.print = "listing")
#' m
#' options(old)
#' @name sasonr_print
NULL

# The value of options(sasonr.print = ): "all" when it is not set.
print_mode <- function() {
  o <- getOption("sasonr.print")
  if (is.null(o)) {
    return("all")
  }
  if (!rlang::is_string(o) || !o %in% c("all", "html", "listing", "both")) {
    rlang::abort(
      "`options(sasonr.print = )` must be \"all\", \"html\", \"listing\" or \"both\".",
      class = "sasonr_error"
    )
  }
  o
}

# Whether R runs interactively (a function, so that tests can mock it).
print_interactive <- function() interactive()

# The viewer a printed result shows its HTML document in: the viewer function
# of the IDE when R runs interactively, else NULL.
print_viewer <- function() {
  viewer <- getOption("viewer")
  if (print_interactive() && is.function(viewer)) viewer else NULL
}

# A heading in the style of cli_h2() ("── Log ──" between blank lines), on
# standard output (print() output).
result_print_heading <- function(text) {
  rule <- strrep(cli::symbol$line, 2L)
  cat("", as.character(cli::style_bold(paste(rule, text, rule))), "", sep = "\n")
}

# Lines without the blank lines at their end: a heading brings its own blank
# line, so a section that ends blank would leave two.
result_trim_end <- function(lines) {
  n <- length(lines)
  while (n > 0L && !nzchar(trimws(lines[n]))) {
    n <- n - 1L
  }
  lines[seq_len(n)]
}

# Lines of inline cli text, on standard output.
result_print_text <- function(...) {
  cat(cli::cli_fmt(cli::cli_text(..., .envir = parent.frame())), sep = "\n")
}

# The note printed under the listing when the HTML document cannot be shown.
result_print_html_note <- function(procs) {
  result_print_text(
    "HTML view not available for {paste('PROC', unique(procs), collapse = ', ')}"
  )
}

# Write the HTML document of a result to a temporary file and show it.
result_print_html <- function(x, viewer) {
  f <- tempfile("sasonr", fileext = ".html")
  sas_ods_html(x, file = f)
  viewer(f)
  invisible(f)
}

# One line per data set: its name, observations and variables.
result_print_data <- function(data, prefix = "") {
  for (nm in names(data)) {
    df <- data[[nm]]
    result_print_text("{.strong {prefix}{toupper(nm)}}: {nrow(df)} obs, {ncol(df)} vars")
  }
}

# Result of sas_run() -------------------------------------------------------------

# The procedures of a result whose output has no HTML view.
result_html_undrawn <- function(x) {
  outs <- attr(x, "html_output", exact = TRUE) %||% list()
  procs <- vapply(
    outs,
    function(o) {
      tpl <- vapply(o$tables, function(tb) attr(tb, "template", exact = TRUE) %||% "", "")
      if (any(tpl %in% html_undrawn)) toupper(o$proc %||% "") else NA_character_
    },
    ""
  )
  procs[!is.na(procs)]
}

#' @rdname sasonr_print
#' @export
print.sasonr_result <- function(x, ...) {
  mode <- print_mode()
  viewer <- if (mode != "listing") print_viewer()
  has_html <- length(attr(x, "html_output", exact = TRUE)) > 0L
  undrawn <- if (!is.null(viewer) && has_html) result_html_undrawn(x) else character()
  show_html <- !is.null(viewer) && has_html && !length(undrawn)
  # the results page of the session shows this document (its subscriber
  # answers "result_print", ide_hooks.R): the subscriber shows the page in the
  # viewer at that output, and the document is not shown on its own
  on_page <- show_html && session_emit("result_print", x, viewer)
  if (mode == "all") {
    result_print_heading("Log")
    # the coloured log with the source echo in a terminal with colours
    # (sas_log(format = "ansi")); options(sasonr.log_style = "plain") turns it off
    # the subscribers of "log_print" (ide_hooks.R) may make the ERROR and
    # WARNING lines links to the program; the text stays the same
    if (
      !identical(getOption("sasonr.log_style"), "plain") &&
        cli::num_ansi_colors() > 1 &&
        !is.null(x$log_events)
    ) {
      lines <- as.character(result_trim_end(sas_log(x, "ansi")))
      cat(session_filter("log_print", lines, x), sep = "\n")
    } else if (length(x$log) > 0) {
      cat(session_filter("log_print", result_trim_end(x$log), x), sep = "\n")
    } else {
      cat("(empty)\n")
    }
  }
  # "html" without an HTML document to show prints the listing
  if (mode %in% c("all", "listing", "both") || !show_html) {
    # the pages of the listing separated by a blank line
    lst <- lst_console(attr(x, "listing_pages", exact = TRUE) %||% x$listing)
    if (mode == "all") {
      if (length(lst) > 0) {
        result_print_heading("Listing")
        cat(result_trim_end(lst), sep = "\n")
      }
    } else if (length(lst) > 0) {
      cat(lst, sep = "\n")
    } else {
      cat("(no listing)\n")
    }
    if (length(undrawn)) result_print_html_note(undrawn)
  }
  if (mode == "all") {
    result_print_heading("WORK data sets")
    if (length(x$work) == 0) {
      cat("(none)\n")
    }
    result_print_data(x$work, "WORK.")
    tr <- result_translation_lines(x$translation$steps)
    if (length(tr)) {
      result_print_heading("Translation")
      cat(tr, sep = "\n")
    }
  }
  if (show_html && !on_page) {
    result_print_html(x, viewer)
  }
  invisible(x)
}

# Result of a procedure function -------------------------------------------------

# The name of the procedure of a result ("MEANS").
proc_result_name <- function(x) {
  p <- if (length(x$tables)) attr(x$tables[[1]], "proc", exact = TRUE)
  if (is.null(p) && is.call(x$call)) {
    p <- sub("^sas_proc_", "", rlang::as_string(rlang::call_name(x$call) %||% ""))
  }
  toupper(p %||% "")
}

# The log of a procedure result: the counts line and its messages, coloured as
# the log of a program in a terminal with colours.
proc_result_log_lines <- function(x) {
  msg <- as.character(x$messages)
  counts <- c(error = sum(startsWith(msg, "ERROR")), warning = sum(startsWith(msg, "WARNING")))
  ansi <- !identical(getOption("sasonr.log_style"), "plain") && cli::num_ansi_colors() > 1
  if (!ansi) {
    return(c(log_summary_text(counts, function(k, x) x), msg))
  }
  kind <- ifelse(
    startsWith(msg, "ERROR"),
    "error",
    ifelse(startsWith(msg, "WARNING"), "warning", ifelse(startsWith(msg, "NOTE"), "note", ""))
  )
  head <- cli::style_bold(log_summary_text(counts, log_ansi_style))
  body <- vapply(seq_along(msg), function(i) as.character(log_ansi_style(kind[i], msg[i])), "")
  c(as.character(head), body)
}

#' @rdname sasonr_print
#' @export
print.sasonr_proc_result <- function(x, ...) {
  mode <- print_mode()
  printed <- length(x$tables) > 0L || length(x$listing) > 0L
  if (!printed && mode != "all") {
    cat(proc_result_line(x), sep = "\n")
    return(invisible(x))
  }
  viewer <- if (mode != "listing" && length(x$tables)) print_viewer()
  html_ok <- !is.null(viewer) && proc_result_html_ok(x)
  show_html <- html_ok
  if (mode == "all") {
    result_print_heading("Log")
    cat(result_trim_end(proc_result_log_lines(x)), sep = "\n")
  }
  # "html" without an HTML document to show prints the listing
  if (mode %in% c("all", "listing", "both") || !show_html) {
    if (printed) {
      if (mode == "all") {
        result_print_heading("Listing")
      }
      lst <- format(x)
      cat(if (mode == "all") result_trim_end(lst) else lst, sep = "\n")
    }
    if (!is.null(viewer) && !html_ok) result_print_html_note(proc_result_name(x))
  }
  if (mode == "all" && length(x$out)) {
    result_print_heading("Output data sets")
    result_print_data(lapply(x$out, `[[`, "data"))
  }
  if (show_html) {
    result_print_html(x, viewer)
  }
  invisible(x)
}

# `x$html`: the HTML document of a result, built when it is asked for (it is
# not stored: building it costs time, and output without an HTML view makes
# sas_ods_html() stop); every other element as for a list.

#' @export
`$.sasonr_result` <- function(x, name) {
  if (identical(name, "html")) {
    return(sas_ods_html(x))
  }
  if (identical(name, "translation")) {
    return(result_translation(x))
  }
  NextMethod()
}

#' @export
`[[.sasonr_result` <- function(x, i, ...) {
  if (identical(i, "translation")) {
    return(result_translation(x))
  }
  NextMethod()
}

# `x$translation`: the translation of the run with its steps laid out
# (translation_lay_out()), once: engine_result() stores the steps as the
# engine left them (a run does not pay for the display of its code) and an
# environment where the first read keeps the laid-out translation.
result_translation <- function(x) {
  tr <- .subset2(x, "translation")
  # the run's NOTE places tell a script which macro-generated steps it cannot
  # place (script_shape_check()); a translation from sas_translate() has none
  tr$log_events <- .subset2(x, "log_events")
  cache <- attr(x, "translation_cache", exact = TRUE)
  if (!is.environment(cache)) {
    return(translation_lay_out(tr))
  }
  if (is.null(cache$out) || !identical(cache$src, tr)) {
    cache$src <- tr
    cache$out <- translation_lay_out(tr)
  }
  cache$out
}

#' @export
`$.sasonr_proc_result` <- function(x, name) {
  if (identical(name, "html")) {
    return(sas_ods_html(x))
  }
  # the listing, rendered when first read (proc_result_listing())
  if (name %in% proc_result_listing_fields) {
    return(proc_result_listing(x)[[name]])
  }
  NextMethod()
}

#' @export
`[[.sasonr_proc_result` <- function(x, i, ...) {
  if (rlang::is_string(i) && i %in% proc_result_listing_fields) {
    return(proc_result_listing(x)[[i]])
  }
  NextMethod()
}

# The fields of a procedure result that hold its listing (proc_render_listing()).
proc_result_listing_fields <- c("listing", "lst", "pages", "groups")

# One line per step: how the step runs.  DATA steps: the translation level
# (L1 vectorised, L2 vectorised with cross-row logic such as BY groups
# and sums, L3 one row at a time); other steps: the procedure.
result_translation_lines <- function(steps) {
  desc <- c(
    L1 = "L1 vectorised",
    L2 = "L2 vectorised, with cross-row logic",
    L3 = "L3 row by row"
  )
  vapply(
    steps,
    function(s) {
      at <- if (length(s$line) == 1L && !is.na(s$line)) paste0(" (line ", s$line, ")") else ""
      if (s$level %in% names(desc)) {
        paste0("DATA step", at, ": ", desc[[s$level]])
      } else {
        paste0(s$reasons[1] %||% s$level, at)
      }
    },
    ""
  )
}
