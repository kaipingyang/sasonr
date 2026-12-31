#' The results page of a session
#'
#' One HTML page that shows the procedure output of every submission to a
#' session, newest at the bottom, with a contents panel on the left: each
#' submission, its procedure steps and their tables, each a link to its place
#' on the page. It is the page a SAS client shows in its results window.
#'
#' In an interactive R session in an IDE with a viewer (RStudio, Positron,
#' VS Code with the R extension) the page opens in the viewer by itself and
#' is refreshed after each submission that writes procedure output, for every
#' session made with [sas_session()]. `options(sasonr.results_page = FALSE)`
#' turns that off (see [sasonr_ide]); `sas_results()` still opens the page.
#' `options(sasonr.results_page = TRUE)` in an R session without a viewer
#' stops each submission with an error before it runs.
#' `options(sasonr.ide = FALSE)` turns off every IDE feature: the session
#' keeps no output for the page, and `sas_results()` does not open it.
#' Without `session`, [sas_run()] has no results page: printing its
#' result shows its output in the viewer.
#'
#' A session keeps its procedure output for the page in an interactive R
#' session and while knitr renders a document. In a session that is not
#' interactive (`Rscript`, tests) it keeps none, and the page has no output.
#'
#' The page is written to a file in the temporary directory of the R
#' session. Outside an IDE, in a session that is not interactive and while
#' knitr renders a document, `sas_results()` writes the file and does not
#' open it. The page only shows the output: the session and its results are
#' not changed.
#'
#' Output that has no HTML view yet (PROC COMPARE, for example) gets a
#' one-line note on the page; [sas_ods_listing()] gives its listing.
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
#' @seealso [sas_ods_html()] for the HTML document of one result, [sasonr_ide]
#'   for the options.
#' @export
sas_results <- function(session) {
  check_session(session)
  caps <- ide_caps()
  file <- ide_results_write(session)
  if (ide_results_can_open(caps) && ide_results_view(file)) {
    st <- ide_env$pages[[session$id]]
    if (!is.null(st)) {
      st$shown <- TRUE
    }
  }
  invisible(file)
}

# The results page (spec 13 section 8): the procedure outputs of a session
# (kept by the IDE layer from the "step_finished" events), a model of them,
# the page built from it with the HTML renderer of sas_ods_html()
# (render_html_output()), and the viewer adapter.  The page only reads the
# outputs: the session is not changed.

# The state of the page of a session (ide_env$pages, by session id): an
# environment with the outputs (`items`: "1", "2", ... -> list(submission,
# output), `n` of them), whether the current submission keeps its outputs
# (`collect`) and opens the page at its end (`show`), the number of outputs
# on the page file (`rendered`), the file and its text (`file`, `page`), and
# whether the viewer shows the page (`shown`, set after a viewer call that
# did not fail).
ide_results_state <- function(session, create = FALSE) {
  st <- ide_env$pages[[session$id]]
  if (is.null(st) && create) {
    st <- new.env(parent = emptyenv())
    st$items <- new.env(parent = emptyenv())
    st$n <- 0L
    st$collect <- FALSE
    st$show <- FALSE
    st$rendered <- 0L
    st$file <- NULL
    st$page <- NULL
    st$shown <- FALSE
    assign(session$id, st, envir = ide_env$pages)
  }
  st
}

# The first `n` outputs of a page state.
ide_results_items <- function(st, n = st$n) {
  if (is.null(st) || n < 1L) {
    return(list())
  }
  unname(mget(as.character(seq_len(n)), envir = st$items))
}

# The model: one entry per procedure output, in the order of the session:
# its anchor id, submission, procedure, program line, whether it has an HTML
# view, and its tables (label, anchor id).
ide_results_model <- function(session) {
  res <- ide_results_items(ide_results_state(session))
  lapply(seq_along(res), function(k) {
    o <- res[[k]]$output
    id <- paste0("step-", k)
    tpl <- vapply(o$tables, function(tb) attr(tb, "template", exact = TRUE) %||% "", "")
    labels <- vapply(o$tables, ide_results_table_label, "")
    list(
      id = id,
      submission = as.integer(res[[k]]$submission),
      proc = toupper(o$proc %||% ""),
      # the entry in the contents: PROC <name>, or the ODS PROCLABEL text
      label = o$proclabel %||% paste("PROC", toupper(o$proc %||% "")),
      line = o$line %||% NA_integer_,
      drawn = !any(tpl %in% html_undrawn),
      output = o,
      tables = data.frame(
        label = labels,
        id = sprintf("%s-%d", id, seq_along(labels)),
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

# The page: the contents panel and one section per procedure output.  The
# page opens at the output `target` (an id of the model), by default at the
# newest one (unless the address names a place).
ide_results_html <- function(model, target = NULL) {
  css <- readLines(system.file("css", "sasonr.css", package = "sasonr.ods"), warn = FALSE)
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
      # the target in view; the page scrolls its own window only, never a
      # page that holds it
      "<script>",
      "if (!location.hash) {",
      ide_results_target_line(target),
      "  var s = document.querySelectorAll('section.sasonr-results-step');",
      "  var el = target ? document.getElementById(target) : s[s.length - 1];",
      "  if (el) window.scrollTo(0, el.offsetTop);",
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
            '">',
            html_escape(st$label),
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
        " has no HTML view; sas_ods_listing() gives its listing.</p>"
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

# The line of the page script that names the output to open the page at.
ide_results_target_line <- function(target = NULL) {
  paste0('  var target = "', target %||% "", '";')
}

# The file of the page: <tempdir>/sasonr/<session>/results.html (a viewer
# shows files of the temporary directory).
ide_results_file <- function(session) {
  dir <- file.path(tempdir(), "sasonr", session$id)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  file.path(dir, "results.html")
}

# Write the page of `session` with the outputs it keeps.
ide_results_write <- function(session) {
  file <- ide_results_file(session)
  page <- ide_results_html(ide_results_model(session))
  writeLines(page, file, useBytes = TRUE)
  st <- ide_results_state(session)
  if (!is.null(st)) {
    st$rendered <- st$n
    st$file <- file
    st$page <- page
  }
  file
}

# Show `file` in `viewer`: TRUE when the call did not fail; a failure gives
# one warning (ide_warn_once()).
ide_results_view <- function(file, viewer = getOption("viewer")) {
  tryCatch(
    {
      viewer(file)
      TRUE
    },
    error = function(e) {
      ide_warn_once("results_page", conditionMessage(e))
      FALSE
    }
  )
}

# Whether sas_results() opens the page: an interactive session with a
# viewer, not in knitr, and the IDE features not turned off.
ide_results_can_open <- function(caps) {
  !isFALSE(ide_setting("sasonr.ide", "SASONR_IDE")) &&
    isTRUE(caps$interactive) &&
    !isTRUE(caps$knitr) &&
    isTRUE(caps$viewer)
}

# The subscribers (ide_hooks.R).  A failure in one gives one warning
# (ide_hooks_guard()) and the run goes on unchanged.

# "program_started": whether the submission keeps its procedure outputs (a
# session of the user, IDE features not turned off, an interactive session
# or knitr) and opens the page at its end (the results_page feature).  An
# explicit TRUE without a viewer stops the submission here, before it runs.
ide_results_on_start <- function(session) {
  if (!isTRUE(session$user)) {
    return(FALSE)
  }
  st <- ide_results_state(session)
  if (!is.null(st)) {
    st$collect <- FALSE
    st$show <- FALSE
  }
  if (isFALSE(ide_setting("sasonr.ide", "SASONR_IDE"))) {
    return(FALSE)
  }
  # a batch run (neither interactive nor knitr) needs no other probe
  if (!ide_probe(ide_interactive()) && !isTRUE(ide_probe(getOption("knitr.in.progress")))) {
    return(FALSE)
  }
  caps <- ide_caps()
  if (!isTRUE(caps$interactive) && !isTRUE(caps$knitr)) {
    return(FALSE)
  }
  show <- tryCatch(
    ide_feature_on("results_page", caps),
    sasonr_ide_unavailable = function(e) {
      class(e) <- c("sasonr_hook_stop", class(e))
      stop(e)
    }
  )
  st <- ide_results_state(session, create = TRUE)
  st$collect <- TRUE
  st$show <- show
  FALSE
}

# "step_finished": keep the procedure outputs of the step.
ide_results_on_step <- function(session, outputs) {
  st <- ide_results_state(session)
  if (is.null(st) || !isTRUE(st$collect) || !length(outputs)) {
    return(FALSE)
  }
  for (o in outputs) {
    st$n <- st$n + 1L
    assign(
      as.character(st$n),
      list(submission = session$submissions, output = o),
      envir = st$items
    )
  }
  FALSE
}

# "program_finished": write the page and show it, once per submission with
# new output.
ide_results_on_finish <- function(session) {
  st <- ide_results_state(session)
  if (is.null(st) || !isTRUE(st$collect)) {
    return(FALSE)
  }
  st$collect <- FALSE
  if (!isTRUE(st$show) || st$n <= st$rendered) {
    return(FALSE)
  }
  st$shown <- FALSE
  file <- ide_results_write(session)
  st$shown <- ide_results_view(file)
  FALSE
}

# "result_print": when the viewer shows the results page of a session with
# the output of the printed result, show the page again at that output (the
# viewer may show something else since) and answer TRUE, so that printing
# does not show the document on its own.  The outputs are compared as
# objects (their addresses), not by value: a run of the same program without
# a session gives equal outputs that the page does not show.
ide_results_on_print <- function(x, viewer) {
  outs <- attr(x, "html_output", exact = TRUE)
  ids <- ls(ide_env$pages)
  if (!length(outs) || !length(ids)) {
    return(FALSE)
  }
  on <- tryCatch(ide_feature_on("results_page"), error = function(e) FALSE)
  if (!on) {
    return(FALSE)
  }
  addr <- vapply(outs, rlang::obj_address, "")
  for (id in ids) {
    st <- ide_env$pages[[id]]
    if (!isTRUE(st$shown) || is.null(st$page)) {
      next
    }
    have <- vapply(
      ide_results_items(st, st$rendered),
      function(it) rlang::obj_address(it$output),
      ""
    )
    k <- match(addr, have)
    if (anyNA(k)) {
      next
    }
    page <- sub(
      ide_results_target_line(),
      ide_results_target_line(paste0("step-", k[[1]])),
      st$page,
      fixed = TRUE
    )
    writeLines(page, st$file, useBytes = TRUE)
    st$shown <- ide_results_view(st$file, viewer)
    return(st$shown)
  }
  FALSE
}

# "session_closed": drop the state of the page.
ide_results_on_close <- function(session) {
  if (exists(session$id, envir = ide_env$pages, inherits = FALSE)) {
    rm(list = session$id, envir = ide_env$pages)
  }
  FALSE
}
