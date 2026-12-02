#' The results page of a session
#'
#' One HTML page that shows the procedure output of every submission to a
#' session, newest at the bottom, with a contents panel on the left: each
#' submission, its procedure steps and their tables, each a link to its place
#' on the page. It is the page a SAS client shows in its results window.
#'
#' In an interactive R session in an IDE with a viewer (RStudio, Positron,
#' VS Code with the R extension) the page opens in the viewer by itself and
#' is refreshed after each step that writes procedure output, for every
#' session made with [sas_session()]. `options(sasonr.results_page = FALSE)`
#' turns that off (see [sasonr_ide]); `sas_results()` still opens the page.
#' A run of [sas_run()] without `session` has no results page: printing its
#' result shows its output in the viewer.
#'
#' The page is written to a file in the temporary directory of the R
#' session. Outside an IDE, in a session that is not interactive and while
#' knitr renders a document, `sas_results()` writes the file and does not
#' open it. The page only shows the output: the session and its results are
#' not changed.
#'
#' Output that has no HTML view yet (PROC COMPARE, for example) gets a
#' one-line note on the page; [sas_listing()] gives its listing.
#'
#' @param session A session from [sas_session()].
#' @return The path of the page, invisibly.
#' @examples
#' s <- sas_session()
#' sas_run(
#'   "
#' data a;
#'   input grp $ x;
#'   datalines;
#' a 1
#' b 4
#' ;
#' run;
#' proc means data=a n mean;
#'   var x;
#' run;
#' ",
#'   session = s
#' )
#' page <- sas_results(s)
#' basename(page)
#' sas_session_close(s)
#' @seealso [sas_html()] for the HTML document of one result, [sasonr_ide]
#'   for the options.
#' @export
sas_results <- function(session) {
  check_session(session)
  caps <- ide_caps()
  file <- ide_results_write(session)
  if (ide_results_can_open(caps)) {
    ide_call(getOption("viewer"), file, .feature = "results_page", .caps = caps)
  }
  invisible(file)
}

# The results page (spec 13 section 8): a model of the session's procedure
# outputs, the page built from it with the HTML renderer of sas_html()
# (render_html_output()), and the viewer adapter.  The page only reads the
# session (`session$results`, kept by step_finish_destinations()).

# The model: one entry per procedure output, in the order of the session:
# its anchor id, submission, procedure, program line, whether it has an HTML
# view, and its tables (label, anchor id).
ide_results_model <- function(session) {
  res <- session$results %||% list()
  lapply(seq_along(res), function(k) {
    o <- res[[k]]$output
    id <- paste0("step-", k)
    tpl <- vapply(o$tables, function(tb) attr(tb, "template", exact = TRUE) %||% "", "")
    labels <- vapply(o$tables, ide_results_table_label, "")
    list(
      id = id,
      submission = as.integer(res[[k]]$submission),
      proc = toupper(o$proc %||% ""),
      line = o$line %||% NA_integer_,
      drawn = !any(tpl %in% html_undrawn),
      output = o,
      tables = data.frame(
        label = labels,
        id = paste0(id, "-", seq_along(labels)),
        stringsAsFactors = FALSE
      )
    )
  })
}

# The label of an ODS table in the contents: its label (or name), with the
# BY line of its BY group.
ide_results_table_label <- function(tb) {
  first <- function(x) if (length(x) && nzchar(x[[1]])) x[[1]] else NULL
  label <- first(attr(tb, "label", exact = TRUE)) %||%
    first(attr(tb, "name", exact = TRUE)) %||%
    "Table"
  by <- attr(tb, "by", exact = TRUE)
  if (!is.null(by) && length(by$text) && nzchar(by$text[[1]])) {
    label <- paste0(label, " (", by$text[[1]], ")")
  }
  label
}

# The page: the contents panel and one section per procedure output.
ide_results_html <- function(model) {
  css <- readLines(system.file("css", "sasonr.css", package = "sasonr"), warn = FALSE)
  paste(
    c(
      "<!DOCTYPE html>",
      "<html>",
      "<head>",
      '<meta charset="utf-8">',
      '<meta name="viewport" content="width=device-width, initial-scale=1">',
      "<title>sasonr results</title>",
      "<style>",
      css,
      ide_results_css,
      "</style>",
      "</head>",
      '<body class="sasonr-page sasonr-results">',
      ide_results_contents(model),
      '<main class="sasonr-results-main">',
      if (!length(model)) {
        '<p class="sasonr-results-empty">No procedure output in this session yet.</p>'
      },
      unlist(lapply(model, ide_results_section)),
      "</main>",
      # the newest output in view (unless the address names a place); the
      # page scrolls its own window only, never a page that holds it
      "<script>",
      "if (!location.hash) {",
      "  var s = document.querySelectorAll('section.sasonr-results-step');",
      "  if (s.length) window.scrollTo(0, s[s.length - 1].offsetTop);",
      "}",
      "</script>",
      "</body>",
      "</html>"
    ),
    collapse = "\n"
  )
}

# The contents panel: per submission, its steps and their tables.
ide_results_contents <- function(model) {
  subs <- unique(vapply(model, `[[`, 1L, "submission"))
  items <- unlist(lapply(subs, function(k) {
    steps <- Filter(function(st) st$submission == k, model)
    c(
      paste0('<div class="sasonr-results-sub">Submission ', k, "</div>"),
      "<ul>",
      unlist(lapply(steps, function(st) {
        c(
          paste0(
            '<li><a href="#',
            st$id,
            '">PROC ',
            html_escape(st$proc),
            "</a>"
          ),
          "<ul>",
          paste0(
            '<li><a href="#',
            st$tables$id,
            '">',
            html_escape(st$tables$label),
            "</a></li>"
          ),
          "</ul>",
          "</li>"
        )
      })),
      "</ul>"
    )
  }))
  c(
    '<nav class="sasonr-results-contents">',
    '<div class="sasonr-results-title">Results</div>',
    items,
    "</nav>"
  )
}

# One procedure output: a heading line and its tables (or a note when it has
# no HTML view).
ide_results_section <- function(st) {
  where <- paste0(
    "Submission ",
    st$submission,
    if (!is.na(st$line)) paste0(", line ", st$line),
    ": PROC ",
    html_escape(st$proc)
  )
  body <- if (st$drawn) {
    render_html_output(st$output, anchors = st$tables$id)
  } else {
    c(
      paste0('<div class="sas-proc sas-left">', paste0('<a id="', st$tables$id, '"></a>')),
      paste0(
        '<p class="sas-note-text">This output of PROC ',
        html_escape(st$proc),
        " has no HTML view; sas_listing() gives its listing.</p>"
      ),
      "</div>"
    )
  }
  c(
    paste0('<section id="', st$id, '" class="sasonr-results-step">'),
    paste0('<div class="sasonr-results-where">', where, "</div>"),
    '<div class="sasonr-output">',
    body,
    "</div>",
    "</section>"
  )
}

# The layout of the page: the contents on the left (above the output in a
# narrow pane), the output beside it.
ide_results_css <- c(
  "body.sasonr-results { display: flex; align-items: flex-start; margin: 0; }",
  ".sasonr-results-contents { position: sticky; top: 0; flex: 0 0 14em; max-height: 100vh; overflow: auto; box-sizing: border-box; padding: 8px; border-right: 1px solid #c1c1c1; background-color: #edf2f9; font-family: Arial, Helvetica, sans-serif; font-size: small; }",
  ".sasonr-results-contents ul { list-style: none; margin: 0 0 0.25em 0; padding-left: 0.75em; }",
  ".sasonr-results-contents a { color: #112277; text-decoration: none; }",
  ".sasonr-results-contents a:hover { text-decoration: underline; }",
  ".sasonr-results-title { font-weight: bold; margin-bottom: 0.5em; }",
  ".sasonr-results-sub { font-weight: bold; color: #555555; margin-top: 0.5em; }",
  ".sasonr-results-main { flex: 1 1 auto; min-width: 0; padding: 0 8px; }",
  ".sasonr-results-step { border-bottom: 1px solid #c1c1c1; }",
  ".sasonr-results-where { font-family: Arial, Helvetica, sans-serif; font-size: x-small; color: #555555; padding: 7px 7px 0 7px; }",
  ".sasonr-results-empty { font-family: Arial, Helvetica, sans-serif; font-size: small; }",
  "@media (max-width: 40em) {",
  "  body.sasonr-results { display: block; }",
  "  .sasonr-results-contents { position: static; max-height: none; border-right: 0; border-bottom: 1px solid #c1c1c1; }",
  "}"
)

# The file of the page: <tempdir>/sasonr/<session>/results.html (a viewer
# shows files of the temporary directory).
ide_results_file <- function(session) {
  dir <- file.path(tempdir(), "sasonr", session$id)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  file.path(dir, "results.html")
}

# Write the page of `session` and note the outputs of its last submission
# (ide_results_on_print()).
ide_results_write <- function(session) {
  file <- ide_results_file(session)
  writeLines(ide_results_html(ide_results_model(session)), file, useBytes = TRUE)
  res <- session$results %||% list()
  last <- Filter(function(r) r$submission == session$submissions, res)
  ide_env$pages[[session$id]] <- lapply(last, `[[`, "output")
  file
}

# Whether sas_results() opens the page: an interactive session with a
# viewer, not in knitr, and the IDE features not turned off.
ide_results_can_open <- function(caps) {
  !isFALSE(ide_setting("sasonr.ide", "SASONR_IDE")) &&
    isTRUE(caps$interactive) &&
    !isTRUE(caps$knitr) &&
    isTRUE(caps$viewer)
}

# Subscriber of "step_finished" and "program_finished": refresh the page of a
# session of the user when it has new output and the feature is on.  A
# failure gives one warning (ide_warn_once()) and the run goes on.
ide_results_on_event <- function(session) {
  if (!isTRUE(session$user) || !ide_interactive()) {
    return(FALSE)
  }
  # each output is looked at once (also when the feature is off or fails
  # loud: the end of the submission does not fail again)
  n <- length(session$results)
  if (n <= (ide_env$seen[[session$id]] %||% 0L)) {
    return(FALSE)
  }
  ide_env$seen[[session$id]] <- n
  caps <- ide_caps()
  if (!ide_feature_on("results_page", caps)) {
    return(FALSE)
  }
  file <- tryCatch(ide_results_write(session), error = function(e) {
    ide_warn_once("results_page", conditionMessage(e))
    NULL
  })
  if (!is.null(file)) {
    ide_call(getOption("viewer"), file, .feature = "results_page", .caps = caps)
  }
  FALSE
}

# Subscriber of "result_print": TRUE when a results page shows the output of
# the printed result already (the last submission of its session), so that
# printing leaves the viewer to the page.  The outputs are compared as
# objects (their addresses), not by value: a run of the same program without
# a session gives equal outputs that the page does not show.
ide_results_on_print <- function(x) {
  outs <- attr(x, "html_output", exact = TRUE)
  if (!length(outs) || !length(ide_env$pages)) {
    return(FALSE)
  }
  on <- tryCatch(ide_feature_on("results_page"), error = function(e) FALSE)
  if (!on) {
    return(FALSE)
  }
  addr <- vapply(outs, rlang::obj_address, "")
  any(vapply(ide_env$pages, function(p) identical(vapply(p, rlang::obj_address, ""), addr), TRUE))
}
