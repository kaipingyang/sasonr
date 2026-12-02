#' The ERROR and WARNING lines of a program in the Markers pane
#'
#' `sas_markers()` lists the ERROR and WARNING messages of the log of a
#' result or a session, each with the program file and the line it belongs
#' to, and shows them in the Markers pane of RStudio. A click on a marker
#' opens the program at that line, as a click on an ERROR in the log window
#' of a SAS client does.
#'
#' A program given to [sas_run()] as a string has no file. sasonr writes a
#' copy of it to the temporary directory of the R session
#' (`<tempdir>/sasonr/<session>-<n>.sas` for submission `n` of a session)
#' and the markers point to that copy, so the line numbers are those of the
#' log.
#'
#' In an interactive R session in RStudio the markers are also shown by
#' themselves at the end of each submission that has ERRORs or WARNINGs, and
#' cleared after a later submission that has none.
#' `options(sasonr.markers = FALSE)` turns that off (see [sasonr_ide]);
#' `sas_markers()` still shows them.
#'
#' Where the IDE has no Markers pane (Positron, VS Code, a terminal), the
#' ERROR and WARNING lines of a printed result are links to the program line
#' instead, when the console shows links (`cli::ansi_has_hyperlink_support()`).
#' A link opens the program file at the line. The printed text is the same;
#' only the link is added. `options(sasonr.hyperlinks = FALSE)` turns the
#' links off; `TRUE` adds them in RStudio as well.
#'
#' The markers and links are for display only: the log, the result and the
#' session are not changed. In a session that is not interactive (`Rscript`,
#' tests) and while knitr renders a document, `sas_markers()` returns the
#' table and shows nothing.
#'
#' @param x A result of [sas_run()] or a session from [sas_session()].
#' @return A data frame with one row per ERROR or WARNING message, invisibly:
#'   `file` (the program file), `line` and `column` (the place in the
#'   program; `column` is `NA` when the message gives none), `type`
#'   (`"ERROR"` or `"WARNING"`) and `message` (the text of the message, its
#'   lines joined).
#' @examples
#' res <- sas_run(
#'   "
#' data a;
#'   x = 1 +;
#' run;
#' "
#' )
#' m <- sas_markers(res)
#' m[, c("line", "type", "message")]
#' basename(m$file)
#' @seealso [sas_log()] for the log, [sasonr_ide] for the options.
#' @export
sas_markers <- function(x) {
  diag <- ide_diagnostics(x)
  caps <- ide_caps()
  if (
    !isFALSE(ide_setting("sasonr.ide", "SASONR_IDE")) &&
      isTRUE(caps$interactive) &&
      !isTRUE(caps$knitr) &&
      isTRUE(caps$markers)
  ) {
    ide_markers_show(diag, caps)
  }
  invisible(diag)
}

# Error navigation (spec 13 section 8): the model turns the log events of a
# result or session into a diagnostics table (file, line, column, type,
# message) and writes the temporary copies of the programs it points to; two
# adapters show it, the Markers pane (rstudioapi::sourceMarkers()) and links
# in the printed log (cli file links).  The IDE layer only reads the events:
# the result and the session are not changed.

# The diagnostics of an events table (the `log_events` of a result, or
# log_events_table()) without the files: one row per ERROR or WARNING
# message, in the order of the log.  The line is the place of the message
# (`at`, else its first place), else the program line read when it was
# written; the column is that of the place, else NA.
ide_diag_model <- function(ev) {
  keep <- ev$kind %in% c("error", "warning")
  ev <- ev[keep, , drop = FALSE]
  place <- function(i, k) {
    at <- ev$at[[i]]
    if (length(at) >= k && !is.na(at[[k]])) {
      return(vctrs::vec_cast(at[[k]], integer()))
    }
    p <- ev$places[[i]]
    nm <- c("line", "col")[[k]]
    if (is.data.frame(p) && nrow(p) && !is.null(p[[nm]]) && !is.na(p[[nm]][[1]])) {
      return(vctrs::vec_cast(p[[nm]][[1]], integer()))
    }
    NA_integer_
  }
  n <- nrow(ev)
  line <- vapply(seq_len(n), place, integer(1), k = 1L)
  src <- ev$source_line
  line[is.na(line)] <- pmax(src[is.na(line)], 1L)
  data.frame(
    submission = ev$submission,
    line = line,
    column = vapply(seq_len(n), place, integer(1), k = 2L),
    type = toupper(ev$kind),
    message = vapply(
      ev$text,
      function(l) paste(trimws(l[nzchar(trimws(l))]), collapse = " "),
      ""
    ),
    stringsAsFactors = FALSE
  )
}

# The diagnostics table of a result or a session: the model with the program
# file of each submission (ide_program_file()).
ide_diagnostics <- function(x) {
  if (inherits(x, "SasSession")) {
    ev <- log_session_events(x)
    id <- x$id
  } else if (inherits(x, "sasonr_result") && !is.null(x$log_events)) {
    ev <- x$log_events
    id <- NULL
  } else {
    rlang::abort(
      "`x` must be a result of `sas_run()` or a session from `sas_session()`.",
      class = "sasonr_error"
    )
  }
  ide_diag_files(ev, id)
}

# The model of `ev` with its files (`id`: the session, or NULL for a result).
ide_diag_files <- function(ev, id) {
  d <- ide_diag_model(ev)
  progs <- attr(ev, "programs") %||% list()
  subs <- unique(d$submission)
  files <- vapply(
    subs,
    function(k) {
      lines <- progs[[as.character(k)]]$lines %||% character()
      ide_program_file(lines, id, k)
    },
    ""
  )
  d$file <- unname(files[match(d$submission, subs)])
  d[, c("file", "line", "column", "type", "message")]
}

# The temporary copy of a program (its lines as numbered in the log):
# <tempdir>/sasonr/<session>-<n>.sas for submission `n` of session `id`.  A
# program is written once and found again by its text, so that a result
# (which does not know its session) points to the copy written at the end of
# its submission; without one it gets <tempdir>/sasonr/program-<hash>.sas.
ide_program_file <- function(lines, id = NULL, n = 1L) {
  key <- rlang::hash(lines)
  path <- ide_env$programs[[key]]
  if (!is.null(path) && file.exists(path)) {
    return(path)
  }
  dir <- file.path(tempdir(), "sasonr")
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  name <- if (is.null(id)) paste0("program-", substr(key, 1L, 12L)) else paste0(id, "-", n)
  path <- file.path(dir, paste0(name, ".sas"))
  writeLines(lines, path, useBytes = TRUE)
  ide_env$programs[[key]] <- path
  path
}

# Adapter 1: the Markers pane ------------------------------------------------

# The markers of a diagnostics table, as rstudioapi::sourceMarkers() takes
# them.
ide_markers_list <- function(diag) {
  lapply(seq_len(nrow(diag)), function(i) {
    list(
      type = tolower(diag$type[[i]]),
      file = diag$file[[i]],
      line = diag$line[[i]],
      column = if (is.na(diag$column[[i]])) 1L else diag$column[[i]],
      message = diag$message[[i]]
    )
  })
}

# The call of the IDE (a function of its own, so that tests can mock it).
ide_markers_api <- function(markers) {
  rstudioapi::sourceMarkers("sasonr", markers, autoSelect = "none")
}

# Show the diagnostics in the Markers pane; no diagnostics clear the markers
# shown before (and call nothing when none are shown).
ide_markers_show <- function(diag, caps = ide_caps()) {
  if (!nrow(diag) && !isTRUE(ide_env$markers_shown)) {
    return(invisible(FALSE))
  }
  ide_env$markers_shown <- FALSE
  ok <- ide_call(
    function(m) {
      ide_markers_api(m)
      TRUE
    },
    ide_markers_list(diag),
    .feature = "markers",
    .caps = caps
  )
  ide_env$markers_shown <- isTRUE(ok) && nrow(diag) > 0L
  invisible(isTRUE(ok))
}

# Adapter 2: links in the printed log ------------------------------------------

# Whether the printed log gets links: the hyperlinks feature, and only where
# the Markers pane is not used, unless the links are asked for with TRUE.
ide_links_on <- function(caps = ide_caps()) {
  if (!ide_feature_on("hyperlinks", caps)) {
    return(FALSE)
  }
  isTRUE(ide_setting("sasonr.hyperlinks", "SASONR_HYPERLINKS")) ||
    !ide_feature_on("markers", caps)
}

# The link of a program place, as cli writes it for `{.file path:line:col}`
# (cli's own settings for file links apply): the opening and closing
# sequences around a text, or NULL when cli writes no link.
ide_link_ends <- function(file, line, column) {
  target <- paste0(file, ":", line, if (!is.na(column)) paste0(":", column))
  out <- cli::format_inline("{.file {target}}")
  open <- regmatches(out, regexpr("\033\\]8;[^\a\033]*;[^\a\033]*(\a|\033\\\\)", out))
  if (!length(open)) {
    return(NULL)
  }
  st <- if (endsWith(open, "\a")) "\a" else "\033\\"
  c(open, paste0("\033]8;;", st))
}

# The printed log lines of a result (`lines`: the plain or coloured log as
# print() writes it, the trailing blank lines removed) with the first line of
# each ERROR and WARNING message as a link to its program line.  The lines
# are matched with the items of the log (log_items()); when they do not
# match, the lines are returned as they are.
ide_links_add <- function(lines, x) {
  ev <- x$log_events
  if (is.null(ev) || !length(lines)) {
    return(lines)
  }
  items <- log_items(ev, log_echo_default)
  types <- vapply(items, `[[`, "", "type")
  if (!any(types %in% c("error", "warning"))) {
    return(lines)
  }
  plain <- unlist(lapply(items, `[[`, "lines")) %||% character()
  n <- length(plain)
  while (n > 0L && !nzchar(trimws(plain[n]))) {
    n <- n - 1L
  }
  off <- length(lines) - n
  if (
    !off %in% c(0L, 1L) || !identical(cli::ansi_strip(lines[off + seq_len(n)]), plain[seq_len(n)])
  ) {
    return(lines)
  }
  diag <- ide_diag_files(ev, NULL)
  start <- cumsum(c(1L, lengths(lapply(items, `[[`, "lines"))))[seq_along(items)]
  hit <- which(types %in% c("error", "warning"))
  if (length(hit) != nrow(diag)) {
    return(lines)
  }
  out <- as.character(lines)
  for (k in seq_along(hit)) {
    pos <- off + start[[hit[[k]]]]
    if (pos > length(out)) {
      next
    }
    ends <- ide_link_ends(diag$file[[k]], diag$line[[k]], diag$column[[k]])
    if (is.null(ends)) {
      return(lines)
    }
    out[[pos]] <- paste0(ends[[1]], out[[pos]], ends[[2]])
  }
  out
}

# The subscribers (ide_hooks.R) ------------------------------------------------

# "program_started": an explicit TRUE for the markers or the links in an R
# session that does not offer them stops the submission before it runs.
ide_diag_on_start <- function(session) {
  caps <- ide_caps()
  tryCatch(
    {
      ide_feature_on("markers", caps)
      ide_feature_on("hyperlinks", caps)
    },
    sasonr_ide_unavailable = function(e) {
      class(e) <- c("sasonr_hook_stop", class(e))
      stop(e)
    }
  )
  FALSE
}

# "program_finished": the diagnostics of the submission; their program copy
# is written when the markers or the links use it, and the Markers pane shows
# them (or is cleared).
ide_diag_on_finish <- function(session) {
  caps <- ide_caps()
  markers <- ide_feature_on("markers", caps)
  links <- ide_links_on(caps)
  if (!markers && !links) {
    return(FALSE)
  }
  n <- length(session$log_programs)
  if (n < 1L) {
    return(FALSE)
  }
  evs <- Filter(function(e) identical(e$sub, n), session$events)
  ev <- log_events_table(evs, stats::setNames(session$log_programs[n], n), n)
  has <- any(ev$kind %in% c("error", "warning"))
  diag <- if (has) ide_diag_files(ev, session$id) else ide_diag_model(ev)
  if (markers) {
    ide_markers_show(diag, caps)
  }
  FALSE
}

# "log_print": the printed log of a result with links (ide_links_add()).
ide_diag_on_print <- function(lines, x) {
  if (!ide_links_on()) {
    return(lines)
  }
  ide_links_add(lines, x)
}
