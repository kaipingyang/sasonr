#' The ERROR and WARNING lines of a program in the Markers pane
#'
#' `sas_markers()` lists the ERROR and WARNING messages of the log of a
#' result or a session, each with the program file and the line it belongs
#' to, and shows them in the Markers pane of RStudio. A click on a marker
#' opens the program at that line, like a click on an ERROR in the log
#' window of a SAS client.
#'
#' A program given to [sas_run()] as a string has no file. sasonr writes a
#' copy of it to the temporary directory of the R session
#' (`<tempdir>/sasonr/<session>-<n>.sas` for submission `n` of a session)
#' and the markers point to that copy, so the line numbers are those of the
#' log. `sas_markers()` writes the copy also in a session that is not
#' interactive, so that the `file` column names a file that exists. Closing
#' a session with [sas_session_close()] deletes the copies of its programs;
#' the copies of a program run without a session stay until R ends.
#'
#' The lines of a file read with `%INCLUDE` are part of the program in the
#' log, so a message on such a line points into the temporary copy of the
#' whole program, not into the included file.
#'
#' A message written for a step as a whole, without a place of its own (a
#' data set option that names a variable the step never made, a data set
#' left incomplete), points to the first line of the step.
#'
#' A message on a line with a macro reference or call has the line of the
#' reference, and no column: its column would be one of the text the macro
#' generated. A message whose place in the program is not known has no line
#' (`NA`); it is listed, but not shown in the Markers pane and not linked.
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
#'   program; `NA` when the message gives none), `type` (`"ERROR"` or
#'   `"WARNING"`) and `message` (the text of the message, its lines joined).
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
  # an invalid setting stops here, before anything is written
  off <- isFALSE(ide_setting("sasonr.ide", "SASONR_IDE"))
  diag <- ide_diagnostics(x)
  caps <- ide_caps()
  if (!off && isTRUE(caps$interactive) && !isTRUE(caps$knitr) && isTRUE(caps$markers)) {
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
# message, in the order of the events, with its submission and the first
# line of its text (`first`, to find its line in the printed log).  The line
# is the place of the message (`at`, else its first place), else for a
# message written for a step as a whole the first line of the step, else the
# program line read when it was written, else NA; the column is that of the place,
# NA on a line that the macro processor changed (it counts generated text).
ide_diag_model <- function(ev) {
  progs <- attr(ev, "programs") %||% list()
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
  column <- vapply(seq_len(n), place, integer(1), k = 2L)
  # a message written for a step as a whole (at its end: a data set option
  # naming a variable the step never made, a data set left incomplete) is at
  # the first line of the step
  step_line <- vapply(
    seq_len(n),
    function(i) {
      p <- progs[[as.character(ev$submission[[i]])]]
      st <- p$steps
      if (!ev$seq[[i]] %in% p$step_end_seq || !is.data.frame(st)) {
        return(NA_integer_)
      }
      hit <- st$line[st$step == ev$step[[i]]]
      if (length(hit) && !is.na(hit[[1]])) vctrs::vec_cast(hit[[1]], integer()) else NA_integer_
    },
    integer(1)
  )
  from_step <- is.na(line) & !is.na(step_line)
  line[from_step] <- step_line[from_step]
  # else the program line read when it was written
  src <- ev$source_line
  from_src <- is.na(line) & !is.na(src) & src > 0L
  line[from_src] <- src[from_src]
  column[is.na(line)] <- NA_integer_
  macro <- vapply(
    seq_len(n),
    function(i) {
      ml <- progs[[as.character(ev$submission[[i]])]]$macro_lines
      !is.na(line[[i]]) && line[[i]] %in% ml
    },
    logical(1)
  )
  column[macro] <- NA_integer_
  data.frame(
    submission = ev$submission,
    line = line,
    column = column,
    type = toupper(ev$kind),
    message = vapply(
      ev$text,
      function(l) paste(trimws(l[nzchar(trimws(l))]), collapse = " "),
      ""
    ),
    first = vapply(ev$text, function(l) if (length(l)) l[[1]] else "", ""),
    stringsAsFactors = FALSE
  )
}

# The diagnostics table of a result or a session: the model with the program
# file of each submission (ide_program_file()).
ide_diagnostics <- function(x) {
  if (inherits(x, "SasSession")) {
    ev <- log_session_events(x)
  } else if (inherits(x, "sasonr_result")) {
    ev <- x$log_events %||%
      rlang::abort(
        "`x` has no log events, so its ERROR and WARNING lines are not known (a result of an older version of sasonr).",
        class = "sasonr_error"
      )
  } else {
    rlang::abort(
      "`x` must be a result of `sas_run()` or a session from `sas_session()`.",
      class = "sasonr_error"
    )
  }
  ide_diag_files(ev)[, c("file", "line", "column", "type", "message")]
}

# The model of `ev` with the file of each row (all columns).
ide_diag_files <- function(ev) {
  d <- ide_diag_model(ev)
  progs <- attr(ev, "programs") %||% list()
  subs <- unique(d$submission)
  files <- vapply(subs, function(k) ide_program_file(progs[[as.character(k)]], k), "")
  d$file <- unname(files[match(d$submission, subs)])
  d
}

# The temporary copy of the program of submission `n` (its record,
# log_program_record(): its lines as numbered in the log), written once:
# <tempdir>/sasonr/<session>-<n>.sas.  A record without its session (a
# result of an older version) gets <tempdir>/sasonr/program-<hash>.sas.  The
# copies are listed by session in ide_env$programs (deleted when the session
# is closed, ide_diag_on_close()).
ide_program_file <- function(p, n) {
  lines <- p$lines %||% character()
  id <- p$session
  name <- if (is.null(id)) {
    paste0("program-", substr(rlang::hash(lines), 1L, 12L))
  } else {
    paste0(id, "-", p$submission %||% n)
  }
  dir <- file.path(tempdir(), "sasonr")
  path <- file.path(dir, paste0(name, ".sas"))
  if (!file.exists(path)) {
    dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    writeLines(lines, path, useBytes = TRUE)
  }
  key <- id %||% ""
  ide_env$programs[[key]] <- union(ide_env$programs[[key]], path)
  path
}

# Adapter 1: the Markers pane ------------------------------------------------

# The markers of a diagnostics table, as rstudioapi::sourceMarkers() takes
# them; a message without a line is left out.
ide_markers_list <- function(diag) {
  diag <- diag[!is.na(diag$line), , drop = FALSE]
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

# Show the diagnostics in the Markers pane; no markers clear the markers
# shown before (and call nothing when none are shown).
ide_markers_show <- function(diag, caps = ide_caps()) {
  markers <- ide_markers_list(diag)
  if (!length(markers) && !isTRUE(ide_env$markers_shown)) {
    return(invisible(FALSE))
  }
  ide_env$markers_shown <- FALSE
  ok <- ide_call(
    function(m) {
      ide_markers_api(m)
      TRUE
    },
    markers,
    .feature = "markers",
    .caps = caps
  )
  ide_env$markers_shown <- isTRUE(ok) && length(markers) > 0L
  invisible(isTRUE(ok))
}

# Adapter 2: links in the printed log ------------------------------------------

# Whether the printed log gets links: the hyperlinks feature, and only where
# the Markers pane is not used, unless the links are asked for with TRUE.
ide_links_on <- function(caps = ide_caps()) {
  # outside an interactive session no probe is needed: the settings are
  # still checked, as with the probed capabilities
  if (missing(caps) && !ide_probe(ide_interactive())) {
    return(ide_feature_on("hyperlinks", list(interactive = FALSE)))
  }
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

# The diagnostic of each ERROR and WARNING item of the log (`items`,
# log_items(); `diag`, ide_diag_files()): the items need not come in the
# order of the events (numbered ERRORs move to the end of their step,
# log_step_end_at()), so each item is matched by its submission, type and
# first line.  NULL when an item has no diagnostic, when the diagnostics with
# its text have different places (which one it is would be a guess), or when
# a diagnostic is left over.
ide_links_match <- function(items, diag) {
  used <- rep(FALSE, nrow(diag))
  out <- integer()
  for (it in items) {
    if (!it$type %in% c("error", "warning")) {
      next
    }
    cand <- which(
      !used &
        diag$submission == it$sub &
        diag$type == toupper(it$type) &
        diag$first == (it$lines[1] %||% "")
    )
    if (!length(cand)) {
      return(NULL)
    }
    places <- unique(paste(diag$file[cand], diag$line[cand], diag$column[cand]))
    if (length(places) != 1L) {
      return(NULL)
    }
    used[cand[[1]]] <- TRUE
    out <- c(out, cand[[1]])
  }
  if (!all(used)) {
    return(NULL)
  }
  out
}

# The printed log lines of a result (`lines`: the plain or coloured log as
# print() writes it, the trailing blank lines removed) with the first line of
# each ERROR and WARNING message that has a line as a link to its program
# line.  The lines are matched with the items of the log (log_items()) and
# the items with the diagnostics (ide_links_match()); when anything does not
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
  diag <- ide_diag_files(ev)
  which_diag <- ide_links_match(items, diag)
  if (is.null(which_diag)) {
    return(lines)
  }
  start <- cumsum(c(1L, lengths(lapply(items, `[[`, "lines"))))[seq_along(items)]
  hit <- which(types %in% c("error", "warning"))
  out <- as.character(lines)
  for (k in seq_along(hit)) {
    d <- which_diag[[k]]
    pos <- off + start[[hit[[k]]]]
    if (is.na(diag$line[[d]]) || pos > length(out)) {
      next
    }
    ends <- ide_link_ends(diag$file[[d]], diag$line[[d]], diag$column[[d]])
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
  # outside an interactive session both features are off without a probe
  # (ide_feature_on() still validates the settings)
  if (!ide_probe(ide_interactive())) {
    ide_feature_on("markers")
    ide_feature_on("hyperlinks")
    return(FALSE)
  }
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
  # outside an interactive session both are off without a probe
  if (!ide_probe(ide_interactive())) {
    ide_feature_on("markers")
    ide_links_on()
    return(FALSE)
  }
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
  evs <- log_submission_events(session, n)
  ev <- log_events_table(evs, stats::setNames(session$log_programs[n], n), n)
  has <- any(ev$kind %in% c("error", "warning"))
  diag <- if (has) ide_diag_files(ev) else ide_diag_model(ev)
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

# "session_closed": delete the program copies of the session.
ide_diag_on_close <- function(session) {
  files <- ide_env$programs[[session$id]]
  if (length(files)) {
    unlink(files)
    ide_env$programs[[session$id]] <- NULL
  }
  FALSE
}
