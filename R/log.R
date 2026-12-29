# The log of a submission, kept as events.
#
# Code that writes to the log reports an event (log_emit()); the plain text
# of the log is rendered from the events (log_text()).  The events of a
# submission are kept by its engine (`eng$events`, run.R) and appended to the
# session's events when the submission ends (log_flush()).
#
# Only the R/log*.R files assign the log stores: the engine's events, step
# index (`step_no`), program (`program`, `src_line`), the session's events and
# programs (`log_programs`), the approximate features of a submission
# (`rt$approx`) and the step buffer `.log` of the evaluation environment of a
# step (generated code appends PUT lines and the PDV dump to it; the engine
# moves it into the events when the step ends).  tests/testthat/test-architecture.R
# checks that rule.
#
# One event is a list:
#   seq     arrival order within the submission
#   step    index of the step (0: open code: global statements and macro
#           statements outside a step)
#   phase   global, compile, run, step_end, step_close or submission
#   kind    note, warning, error, put (PUT / %PUT output) or echo
#   id      catalogue id (log_catalog.R); "raw" for text written as it is
#   args    named values of the template
#   at      c(line, column) of a single place, or NULL
#   places  places of a merged message (data frame line, col, count), or NULL
#   text    the plain lines, rendered when the event is emitted (LINESIZE and
#           NOTES are those in effect then)
#   src     the last program line read when the event was written (the source
#           echo of the rich views, log_items())
#
# The engine also keeps what the source echo needs (log_program()): the
# program lines, the steps (index, label, first line) and the lines at which
# OPTIONS SOURCE / NOSOURCE take effect.

log_kinds <- c("note", "warning", "error", "put", "echo")
log_phases <- c("global", "compile", "run", "step_end", "step_close", "submission")

# A new engine has no events; `step_count` counts its steps, `step_no` is the
# step being run (0: open code).
log_engine_init <- function(eng) {
  eng$events <- list()
  eng$step_count <- 0L
  eng$step_no <- 0L
  eng$src_line <- 0L
  eng$program <- list(lines = character(), skip = integer())
  log_rows_init(eng)
  invisible(eng)
}

# The tables of the program that grow while it runs (its steps, the lines at
# which OPTIONS SOURCE / NOSOURCE and LINESIZE= take effect) and the events
# written for a step as a whole (`step_end_seq`): kept as rows appended in
# place and made into data frames once when read (log_rows_frame()), not
# bound to a data frame per step.
log_row_ptypes <- list(
  steps = data.frame(
    step = integer(),
    label = character(),
    line = integer(),
    tail_from = integer(),
    tail_to = integer()
  ),
  source = data.frame(line = integer(), on = logical()),
  ls = data.frame(line = integer(), ls = integer())
)

log_rows_init <- function(eng) {
  r <- new.env(parent = emptyenv())
  r$steps <- list()
  r$source <- list()
  r$ls <- list()
  r$step_end_seq <- NULL
  r$frames <- list()
  eng$log_rows <- r
  invisible()
}

# Append one row (a named list) to table `table`.
log_rows_add <- function(eng, table, row) {
  r <- eng$log_rows
  env_append(r, table, row)
  r$frames[[table]] <- NULL
  invisible()
}

# Table `table` as a data frame (built once after each change).
log_rows_frame <- function(eng, table) {
  r <- eng$log_rows
  hit <- r$frames[[table]]
  if (!is.null(hit)) {
    return(hit)
  }
  ptype <- log_row_ptypes[[table]]
  rows <- r[[table]]
  cols <- lapply(names(ptype), function(nm) {
    vctrs::vec_c(!!!lapply(rows, `[[`, nm), .ptype = ptype[[nm]])
  })
  out <- vctrs::new_data_frame(stats::setNames(cols, names(ptype)), n = length(rows))
  r$frames[[table]] <- out
  out
}

# The lines at which OPTIONS SOURCE / NOSOURCE take effect: a data frame
# (line, on) for log_source_on_all().
log_source_table <- function(eng) log_rows_frame(eng, "source")

# The program of a submission (its lines as written, numbered from 1) and
# the LINESIZE and SOURCE / NOSOURCE in effect when it starts.
log_program <- function(eng, text) {
  o <- eng$session$options
  eng$program$lines <- strsplit(text, "\n", fixed = TRUE)[[1]] %||% character()
  r <- eng$log_rows
  r$ls <- list(list(line = 0L, ls = vctrs::vec_cast(o$linesize %||% 132L, integer())))
  r$source <- list(list(line = 0L, on = !isFALSE(o$source)))
  r$frames <- list()
  eng$program$echo_omit <- NULL
  # the lines whose echo splits after a column (datasets_modify_split())
  eng$program$split <- integer()
  invisible()
}

# A submission whose text is not the user's program (a DATA step of the
# procedure form written without `.sas_src`, data_step_form.R): no program
# lines to echo, and the merged messages are written without places (the
# SAS text of the message only, log_emit_places()).  `echo = TRUE`: the
# program lines stay (a function written by hand with `.sas_src`: its SAS
# text is the echo, the messages of the function have no places).
log_program_placeless <- function(eng, echo = FALSE) {
  if (!echo) {
    eng$program$lines <- character()
  }
  eng$program$placeless <- TRUE
  invisible()
}

# Internal check: SOURCE / LINESIZE settings are recorded in line order (text
# that a macro generates takes effect at the line of the invocation, the
# macro processor's sink counts no lines in it).
log_setting_order_check <- function(lines, line) {
  if (length(lines) && !is.na(line) && line < max(lines)) {
    rlang::abort(
      paste0("a SOURCE / LINESIZE setting at line ", line, " after one at line ", max(lines), "."),
      .internal = TRUE
    )
  }
  invisible()
}

# The line of the last setting recorded in table `table` ("ls", "source"):
# the settings are kept in line order, so it is the largest one.
log_setting_last <- function(eng, table) {
  rows <- eng$log_rows[[table]]
  if (length(rows)) rows[[length(rows)]]$line
}

# Whether program line `line` is macro-affected: the macro processor
# resolved, called or removed something on it (a macro variable reference,
# a macro call or statement, a macro comment, also with an empty result;
# mp_consumed()), in the submission being run (rt$macro_lines).
log_macro_line <- function(line, rt = rt_diag()) {
  length(line) == 1L && !is.na(line) && line %in% rt$macro_lines
}

# The macro-affected program lines of the submission (macro.R mp_consumed(),
# mp_trigger()): one logical per program line (`ses$ml_flag`), so a mark costs
# the lines it marks, not the lines marked so far; `ses$ml_undo` keeps the
# lines each mark set, so that a call passed on unchanged undoes its marks;
# macro_lines_get() lists them (sorted), computed once after a change.
macro_lines_mark <- function(ses, from, to) {
  n <- length(ses$ml_flag)
  if (to > n) {
    ses$ml_flag <- c(ses$ml_flag %||% logical(), logical(max(to - n, n)))
  }
  new <- seq.int(from, to)
  new <- new[!ses$ml_flag[new]]
  if (length(new)) {
    ses$ml_flag[new] <- TRUE
    env_append(ses, "ml_undo", new)
    ses$ml_cache <- NULL
  }
  invisible()
}

macro_lines_undo <- function(ses, keep) {
  u <- ses$ml_undo
  if (length(u) > keep) {
    ses$ml_flag[unlist(u[seq.int(keep + 1L, length(u))])] <- FALSE
    ses$ml_undo <- u[seq_len(keep)]
    ses$ml_cache <- NULL
  }
  invisible()
}

macro_lines_get <- function(ses) {
  if (is.null(ses$ml_cache)) {
    ses$ml_cache <- which(ses$ml_flag %||% logical())
  }
  ses$ml_cache
}

# Whether the NOTE places on program line `line` are counted by the macro
# rules of log_place_check(): a macro-affected line, or a line a script step
# gives the program columns of (sas_src() `places`, rt$place_lines).
log_place_line <- function(line, rt = rt_diag()) {
  log_macro_line(line, rt) || (length(line) == 1L && !is.na(line) && line %in% rt$place_lines)
}

# A NOTE place (`at`: c(line, column)) written in the log: the column in
# the program line (also on the first line of a step that starts after
# other text on that line).  On a macro-affected line the place is returned
# or fails loud.  Rule (open code, every kind of place): the token of the
# place is program text on a line where the macro processor resolved only
# macro variable references or ran an open-code %IF-%THEN-%DO; its column
# is the token's column in the program line, whatever the resolved values
# (log_place_open_code()).  Every other place (text a macro call generated,
# a macro variable's value, a line with a macro call, another macro
# statement or a comment) fails loud.  The failure depends on the values
# (abort_unsupported(), not a construct): vectorised code registers the
# places of every IF branch on every row, so the engine re-runs the step row
# by row, where only a branch that runs (and writes its NOTE) registers its
# place.
log_place_check <- function(at) {
  if (length(at) >= 1L && isTRUE(rt_diag()$ce_running)) {
    abort_unsupported_construct(
      "a NOTE place in code generated by CALL EXECUTE (its line and column)",
      NULL
    )
  }
  if (length(at) >= 1L && !is.na(at[1]) && log_place_line(vctrs::vec_cast(at[1], integer()))) {
    col <- if (length(at) >= 2L) log_place_open_code(at[[1L]], at[[2L]])
    if (is.null(col)) {
      # macro-generated text: the place of the character in the definition
      # text and its piece
      m <- if (length(at) >= 2L) log_place_macro(at[[1L]], at[[2L]])
      if (is.null(m)) {
        abort_unsupported(
          "a NOTE place on a line with macro references (its line and column)",
          vctrs::vec_cast(at[1], integer())
        )
      }
      at[[2L]] <- m$col
      attr(at, "ord") <- m$ord
      return(at)
    }
    at[[2L]] <- col
  } else if (length(at) >= 2L && !is.na(at[[1L]]) && !is.na(at[[2L]])) {
    # a step that starts after other text on its first program line: the
    # parser counts the columns of that line from the start of the chunk,
    # SAS from the start of the program line (also without macros)
    ps <- rt_diag()$place_src
    c1 <- if (!is.null(ps) && at[[1L]] == ps$line && length(ps$col)) ps$col[[1L]]
    if (length(c1) && !is.na(c1) && c1 > 1L) {
      at[[2L]] <- at[[2L]] + c1 - 1L
    }
  }
  at
}

# The program column of the token at program line `line`, column `col` of
# the current chunk (rt$place_src, set by the macro executor, run.R) when
# the token is open-code program text, its line has no macro call, macro
# statement (an open-code %IF-%THEN-%DO is allowed) or comment, and the
# token's name characters are contiguous program text; NULL otherwise.  The line starts of the chunk are found once per chunk.
log_place_open_code <- function(line, col, rt = rt_diag()) {
  ps <- rt$place_src
  if (is.null(ps) || is.null(ps$col) || is.na(col)) {
    return(NULL)
  }
  line <- as.integer(line)
  col <- as.integer(col)
  if (is.null(rt$place_nl)) {
    rt$place_cp <- utf8ToInt(ps$text)
    rt$place_nl <- c(0L, which(rt$place_cp == 10L), length(rt$place_cp) + 1L)
    rt$place_pct <- unlist(ps$pct, use.names = FALSE) %||% integer()
  }
  nl <- rt$place_nl
  k <- line - ps$line + 1L
  if (k < 1L || k >= length(nl) || col < 1L) {
    return(NULL)
  }
  i <- nl[[k]] + col
  if (i >= nl[[k + 1L]] || i > length(ps$col)) {
    return(NULL)
  }
  # the token's name characters (a variable or function name, a number)
  cp <- rt$place_cp
  name_cp <- function(c) {
    c == 95L || (c >= 48L && c <= 57L) || (c >= 65L && c <= 90L) || (c >= 97L && c <= 122L)
  }
  j <- i
  while (j < nl[[k + 1L]] - 1L && j < length(ps$col) && name_cp(cp[[i]]) && name_cp(cp[[j + 1L]])) {
    j <- j + 1L
  }
  pc <- ps$col[i:j]
  if (anyNA(pc) || any(pc != pc[[1L]] + seq_along(pc) - 1L)) {
    return(NULL)
  }
  pc[[1L]]
}

# The source echo of the current submission is left out (`reason`): the
# plain log keeps the messages and the PUT output (log_items()).
# The place of a character of macro-generated text: the recorded (line,
# column) is its position in the chunk; the provenance of the character (the
# macro frame's reported column, piece and offset in the definition text)
# gives the place: list(col, ord), ord = piece * 2^20 + offset (the order of
# the places in a NOTE).  NULL when the character is
# not macro-generated text.
log_place_macro <- function(line, col, rt = rt_diag()) {
  ps <- rt$place_src
  if (is.null(ps) || is.null(ps$mcol) || is.na(col)) {
    return(NULL)
  }
  line <- vctrs::vec_cast(line, integer())
  col <- vctrs::vec_cast(col, integer())
  if (is.null(rt$place_nl)) {
    rt$place_cp <- utf8ToInt(ps$text)
    rt$place_nl <- c(0L, which(rt$place_cp == 10L), length(rt$place_cp) + 1L)
    rt$place_pct <- unlist(ps$pct, use.names = FALSE) %||% integer()
  }
  nl <- rt$place_nl
  k <- line - ps$line + 1L
  if (k < 1L || k >= length(nl) || col < 1L) {
    return(NULL)
  }
  i <- nl[[k]] + col
  if (i >= nl[[k + 1L]] || i > length(ps$mcol)) {
    return(NULL)
  }
  mc <- ps$mcol[[i]]
  if (is.na(mc)) {
    return(NULL)
  }
  list(
    col = as.integer(mc),
    ord = as.integer(as.numeric(ps$mpiece[[i]]) * 1048576 + as.numeric(ps$moff[[i]]))
  )
}

log_echo_omit <- function(eng, reason) {
  if (is.null(eng$program$echo_omit)) {
    eng$program$echo_omit <- reason
  }
  invisible()
}

# The echo of program line `line` breaks after column `col`
# (datasets_modify_split(), log_echo_lines()).
log_echo_split <- function(eng, line, col) {
  eng$program$split[as.character(line)] <- vctrs::vec_cast(col, integer())
  invisible()
}

# The echo of program line `line` split at `col` stops after column `end`
# (log_echo_lines()): the statement on the `!` line ends there (err_emit_error()).
log_echo_end <- function(eng, line, end) {
  # (the field is added to the program record only when a line needs it: the
  # record is part of the log events a stored result compares)
  if (is.null(eng$program$split_end)) {
    eng$program$split_end <- integer()
  }
  eng$program$split_end[as.character(line)] <- vctrs::vec_cast(end, integer())
  invisible()
}

# OPTIONS SOURCE / NOSOURCE followed by more text on its line: in the program
# (`options nosource; data a;`) the echo splits the line; generated by a macro
# or a macro variable (it takes effect after the line of the invocation) with
# more text on that line (`%m data a; x = 1; run;`) the blank line before what
# the steps on that line write differs.  Neither is implemented: the echo of the
# submission is left out.  A comment after the statement is no text here.
log_setting_line_check <- function(eng, line) {
  l <- eng$program$lines[line]
  if (length(l) != 1L || is.na(l)) {
    return(invisible())
  }
  low <- tolower(l)
  at <- gregexpr("(^|[^a-z0-9_])options?[^a-z0-9_]", low)[[1]]
  more <- if (at[1] < 0L && log_macro_line(line, eng$session$rt)) {
    !grepl("^\\s*([%&][a-z_][a-z0-9_]*\\.?(\\(.*\\))?\\s*;?)\\s*$", low)
  } else {
    rest <- if (at[1] < 0L) low else substr(low, at[length(at)], nchar(low))
    semi <- regexpr(";", rest, fixed = TRUE)
    after <- gsub("/\\*.*?\\*/", "", substr(rest, semi + 1L, nchar(rest)), perl = TRUE)
    semi > 0L && nzchar(trimws(after))
  }
  if (more) {
    log_echo_omit(eng, "OPTIONS SOURCE or NOSOURCE followed by more text on its line")
  }
  invisible()
}

# OPTIONS LINESIZE= in the statement that ends at `line` (the echo of later
# lines wraps at it).
log_source_ls <- function(eng, line, ls) {
  log_setting_order_check(log_setting_last(eng, "ls"), line)
  log_rows_add(eng, "ls", list(line = as.integer(line), ls = as.integer(ls)))
  invisible()
}

# Program lines that are not echoed (the data lines after DATALINES / CARDS).
log_source_skip <- function(eng, lines) {
  eng$program$skip <- union(eng$program$skip, vctrs::vec_cast(lines, integer()))
  invisible()
}

# The end of the program lines of a DATA or PROC step: the source echo writes
# a blank line before what the step writes when it runs (log_step_close());
# once per step and chunk of program text until more program lines are read.
log_boundary <- function(eng) {
  key <- c(eng$step_no %||% 0L, eng$src_line %||% 0L, eng$chunk_no %||% 0L)
  if (identical(eng$boundary_at, key)) {
    return(invisible())
  }
  eng$boundary_at <- key
  log_emit(eng, "echo", text = "", phase = "step_end")
}

# A step starts: its index and label, and the program has been read up to
# `last`.  `tail`: the lines of the step echoed after what it writes when it
# runs (the `;` and RUN; lines after the data lines of a DATALINES step: they
# stay in the step's group of the HTML view), c(from, to) or NULL.
log_step_start <- function(eng, label, line, last, tail = NULL) {
  eng$step_count <- eng$step_count + 1L
  eng$step_no <- eng$step_count
  tail <- vctrs::vec_cast(tail %||% c(NA, NA), integer())
  log_rows_add(
    eng,
    "steps",
    list(
      step = eng$step_no,
      label = label,
      line = as.integer(line),
      tail_from = tail[1],
      tail_to = tail[2]
    )
  )
  log_source_read(eng, last)
}

# The pages a procedure step (or a DATA step writing FILE PRINT, `proc`
# "data") printed in the listing (engine_add_listing()):
# the first and last page numbers of the session listing, kept until the
# step ends.  A step that writes several outputs (PROC SQL queries, PROC
# DATASETS CONTENTS statements) adds to one range.
log_printed_add <- function(eng, proc, from, to) {
  ses <- eng$session
  if (is.null(ses$printed_pages)) {
    ses$printed_pages <- list(
      proc = proc,
      from = from,
      to = to,
      eng = eng,
      step = eng$step_no %||% 0L
    )
  } else {
    ses$printed_pages$to <- to
  }
  invisible()
}

# The end of a procedure step that printed pages: the NOTE "The PROCEDURE
# <p> printed page <n>." or "... printed pages <from>-<to>." after the step's
# other NOTEs (left out under NONOTES).  It is written once per step, at the
# end of the step: the RUN of most procedures, the QUIT of PROC SQL and PROC
# DATASETS, or the start of the next step (a PROC SQL step without QUIT; also
# the end of the program).  Its line is a line of the log for the page
# headers (log_page_listing_shown()).
log_printed_note <- function(eng) {
  ses <- eng$session
  pp <- ses$printed_pages
  if (is.null(pp)) {
    return(invisible())
  }
  ses$printed_pages <- NULL
  if (!isTRUE(ses$options$notes) || !isTRUE(eng$step_notes)) {
    return(invisible())
  }
  # the NOTE belongs to the step that printed the pages (also when it is
  # written at the start of the next step); a step that began in an earlier
  # submission (a script's PROC SQL pieces): the step of this one
  now <- eng$step_no
  if (identical(pp$eng, eng)) {
    eng$step_no <- pp$step
  }
  on.exit(eng$step_no <- now, add = TRUE)
  log_page_listing_shown(eng)
  proc <- toupper(pp$proc)
  # a DATA step (FILE PRINT): "The DATA step printed page <n>."
  pre <- if (proc == "DATA") "data" else "proc"
  if (pp$from == pp$to) {
    log_emit(eng, id = paste0(pre, ".printed_page"), proc = proc, n = pp$from)
  } else {
    log_emit(eng, id = paste0(pre, ".printed_pages"), proc = proc, from = pp$from, to = pp$to)
  }
  invisible()
}

# A chunk of program text without a step up to line `last`: when it is only
# RUN; or `;` (the RUN; that ends a DATALINES step; comments allowed) and
# nothing else was read after the step's lines, its lines stay in that step
# (log_step_start(), `tail`).  TRUE when they do.
log_step_tail_extend <- function(eng, last, text) {
  bare <- gsub("(?s)/\\*.*?\\*/", " ", text, perl = TRUE)
  if (!grepl("^(\\s*(run\\s*)?;)+\\s*$", bare, ignore.case = TRUE, perl = TRUE)) {
    return(FALSE)
  }
  r <- eng$log_rows
  k <- length(r$steps)
  st <- if (k) r$steps[[k]]
  if (
    !k ||
      is.na(st$tail_from) ||
      st$step != eng$step_count ||
      length(last) != 1L ||
      is.na(last) ||
      eng$src_line > st$tail_to
  ) {
    return(FALSE)
  }
  # the program lines between the step's lines and this chunk (a macro
  # statement such as %PUT does not move src_line) hold only blanks and comments
  # (line feeds counted in bytes: gregexpr() is quadratic on a long chunk)
  first <- vctrs::vec_cast(last, integer()) - sum(charToRaw(text) == as.raw(10L))
  if (first - 1L > st$tail_to) {
    gap <- paste(eng$program$lines[(st$tail_to + 1L):(first - 1L)], collapse = "\n")
    if (grepl("\\S", gsub("(?s)/\\*.*?\\*/", " ", gap, perl = TRUE), perl = TRUE)) return(FALSE)
  }
  # the last row changed in place (taken out of the environment first)
  rows <- r$steps
  r$steps <- NULL
  rows[[k]]$tail_to <- max(st$tail_to, vctrs::vec_cast(last, integer()))
  r$steps <- rows
  r$frames$steps <- NULL
  TRUE
}

# PROC FORMAT: "Format X has been output." (VALUE, PICTURE) or "Informat X
# has been output." (INVALUE) for each definition, under the line of its
# semicolon.
log_format_output <- function(eng, defs) {
  if (!isTRUE(eng$session$options$notes)) {
    return(invisible())
  }
  for (d in defs) {
    log_emit(
      eng,
      id = "proc.format_output",
      what = if (identical(d$stmt, "invalue")) "Informat" else "Format",
      name = paste0(if (isTRUE(d$char)) "$", toupper(d$name)),
      src = d$end_line
    )
  }
  invisible()
}

# The program has been read up to line `last`.
log_source_read <- function(eng, last) {
  if (length(last) == 1L && !is.na(last)) {
    eng$src_line <- max(eng$src_line, vctrs::vec_cast(last, integer()))
  }
  invisible()
}

# The open code between steps (global statements, macro statements).
log_open_code <- function(eng) {
  eng$step_no <- 0L
  invisible()
}

# OPTIONS SOURCE / NOSOURCE in the statement that ends at `line`: the lines
# after it are echoed or not (the setting is kept in the session options).
log_source_option <- function(eng, line, on) {
  log_setting_line_check(eng, line)
  log_setting_order_check(log_setting_last(eng, "source"), line)
  log_rows_add(eng, "source", list(line = as.integer(line), on = on))
  eng$session$options$source <- on
  invisible()
}

# A new session: no events.  `event_ends`: the number of events after each
# submission (the events of submission k are a run of `events`,
# log_submission_events()).
log_session_init <- function(s) {
  s$events <- list()
  s$event_ends <- integer()
  s$log_programs <- list()
  invisible(s)
}

# The phase of an event emitted while the engine is in `eng$phase`.
log_phase_of <- function(eng) {
  switch(
    eng$phase %||% "global",
    compile = "compile",
    sql = ,
    execute = ,
    execute_data = "run",
    "global"
  )
}

# The number of events recorded so far (a mark), and dropping the events
# recorded after a mark: for a computation that is done again another way
# when its first attempt wrote to the log (PROC SQL, sql_from_where()). The
# events of a submission go to the session only when it ends.
log_mark <- function(eng) length(eng$events)

log_rewind <- function(eng, mark) {
  eng$events <- eng$events[seq_len(mark)]
  invisible()
}

# Record one event.  `text`: the plain lines (an element may hold several
# lines separated by "\n"; `split = FALSE`: the lines as given, blank ones
# included); a catalogued message (`id`, log_catalog.R) is rendered from its
# template and the arguments in `...` when no text is given.  An event
# without text is not recorded.
log_emit <- function(
  eng,
  kind = NULL,
  id = "raw",
  ...,
  text = NULL,
  at = NULL,
  places = NULL,
  phase = NULL,
  src = NULL,
  split = TRUE
) {
  if (!identical(id, "raw")) {
    m <- log_entry(id)
    kind <- kind %||% m$kind
    if (is.null(text)) text <- log_render(id, list(...))
  }
  # a catalogued message with a wrap rule, rendered by log_render(), is
  # already broken at the LINESIZE it was rendered for (that of its statement)
  rendered <- isTRUE(attr(text, "rendered"))
  if (is.null(kind) || !kind %in% log_kinds) {
    rlang::abort(paste0("log_emit(): unknown kind `", kind %||% "NULL", "`."), .internal = TRUE)
  }
  # (an empty element of a message is dropped, as in the text log; an "echo"
  # event is the blank line of the source echo)
  lines <- if (identical(kind, "echo")) {
    ""
  } else if (!split) {
    as.character(text)
  } else if (length(text)) {
    log_split_lines(text, put = rep(identical(kind, "put"), length(text)))$lines
  }
  if (!length(lines)) {
    return(invisible())
  }
  if (!rendered && kind %in% c("note", "warning", "error")) {
    lines <- log_wrap_long(lines, eng$session$options$linesize %||% 132L)
  }
  phase <- phase %||% log_phase_of(eng)
  if (!phase %in% log_phases) {
    rlang::abort(paste0("log_emit(): unknown phase `", phase, "`."), .internal = TRUE)
  }
  ev <- list(
    seq = length(eng$events) + 1L,
    step = eng$step_no %||% 0L,
    phase = phase,
    kind = kind,
    id = id,
    args = list(...),
    at = at,
    places = places,
    text = lines,
    src = vctrs::vec_cast(src %||% eng$src_line %||% 0L, integer())
  )
  env_append(eng, "events", ev)
  if (identical(kind, "error") && isTRUE(eng$session$ide_hint)) {
    log_work_hint(eng, lines)
  }
  invisible()
}

# In the session of the addins (ide_addins.R): after "ERROR: File
# WORK.X.DATA does not exist." a sasonr NOTE with the call that adds a data
# frame (a NOTE of sasonr only, not one of the documented messages).
log_work_hint <- function(eng, lines) {
  m <- regmatches(
    lines,
    regexec("^ERROR: File WORK[.]([A-Z_][A-Z0-9_]*)[.]DATA does not exist[.]$", lines)
  )
  mem <- unique(vapply(Filter(length, m), `[[`, "", 2L))
  for (x in mem) {
    log_emit(
      eng,
      "note",
      text = paste0(
        "NOTE: sasonr can add a data frame as WORK.",
        x,
        ": sas_work_add(sasonr_session, list(",
        tolower(x),
        " = <data frame>))."
      )
    )
  }
}

# The width of the prefix of a message line ("NOTE: ", "WARNING: ",
# "ERROR: "): its continuation lines are indented by it.
log_msg_indent <- function(line) {
  m <- regmatches(line, regexpr("^(NOTE|WARNING|ERROR): ", line))
  if (length(m)) nchar(m) else 6L
}

# The lines of a message with each line that starts a NOTE, WARNING or ERROR
# and is longer than LINESIZE `ls` wrapped as SAS wraps it (log_wrap(): at
# blanks, continued under the text after the prefix).  A line with two blanks
# in a row or a word too long for a line is left as it is (the log paging
# then fails loud on it, log_page_reason()); so are numbered ERRORs and
# WARNINGs, whose lists break otherwise.
log_wrap_long <- function(lines, ls) {
  long <- nchar(lines) > ls & grepl("^(NOTE|WARNING|ERROR): ", lines)
  if (!any(long)) {
    return(lines)
  }
  out <- as.list(lines)
  for (i in which(long)) {
    ind <- log_msg_indent(lines[i])
    words <- strsplit(lines[i], " ", fixed = TRUE)[[1]]
    if (grepl("  ", lines[i], fixed = TRUE) || any(nchar(words) > ls - ind)) {
      next
    }
    out[[i]] <- log_wrap(lines[i], indent = ind, ls = ls)
  }
  unlist(out)
}

# The kind of a log line written as text: a message line starts a NOTE,
# WARNING or ERROR; a line indented by 6 that follows a message line
# continues it; any other line is PUT output (PUT lines, the PDV dump).
# `put`: lines known to be PUT output whatever they start with.
log_line_kinds <- function(lines, put = rep(FALSE, length(lines))) {
  kinds <- rep("put", length(lines))
  kinds[!put & startsWith(lines, "NOTE")] <- "note"
  kinds[!put & startsWith(lines, "WARNING")] <- "warning"
  kinds[!put & startsWith(lines, "ERROR")] <- "error"
  # an indented line continues the kind of the last line that is not one
  # (PUT output when that is PUT output or there is none)
  cont <- !put & kinds == "put" & startsWith(lines, "      ")
  if (any(cont)) {
    last <- cummax(ifelse(cont, 0L, seq_along(lines)))
    kinds[cont] <- c("put", kinds)[last[cont] + 1L]
  }
  kinds
}

# Lines as the text log shows them: each element split at "\n".  An element
# of PUT output (`put`) is always written: an empty element is an empty line
# and a trailing "\n" ends with an empty line (a PUT line whose values are
# blank).  An empty element of a message is no line (an empty line inside an
# element is kept).  No element is NA (an internal error).
log_split_lines <- function(x, put = rep(FALSE, length(x))) {
  x <- as.character(x)
  if (anyNA(x)) {
    rlang::abort("log_split_lines(): an NA log line.", .internal = TRUE)
  }
  x[put] <- paste0(x[put], "\n")
  parts <- strsplit(x, "\n", fixed = TRUE)
  list(lines = unlist(parts) %||% character(), put = rep(put, lengths(parts)))
}

# Record lines of mixed kinds (the step buffer `.log`, the NOTEs of a PROC
# DATASETS step): one event per message and one per run of PUT lines that
# follow each other, in order (a message between PUT lines ends the run; the
# lines are grouped once, not searched per event).  `put`: the
# elements known to be PUT output whatever they start with (only the step
# buffer knows them, log_emit_buffer()); the kind of the other lines comes
# from their text (log_line_kinds()).  `notes = FALSE` (NONOTES): only the
# WARNING and ERROR messages are written, in their order (NONOTES does not
# suppress error and warning messages).
log_emit_lines <- function(
  eng,
  lines,
  phase = NULL,
  put = rep(FALSE, length(lines)),
  notes = TRUE
) {
  if (!length(lines)) {
    return(invisible())
  }
  sp <- log_split_lines(lines, put)
  lines <- sp$lines
  if (!length(lines)) {
    return(invisible())
  }
  kinds <- log_line_kinds(lines, sp$put)
  n <- length(lines)
  # a new event where the kind changes, and at each message line that is not
  # indented (a NOTE after a NOTE); PUT lines in a row stay together
  start <- c(
    TRUE,
    kinds[-1] != kinds[-n] | (kinds[-1] != "put" & !startsWith(lines[-1], "      "))
  )
  grp <- cumsum(start)
  first <- kinds[start]
  keep <- if (notes) rep(TRUE, length(first)) else first %in% c("warning", "error")
  parts <- split(lines, grp)
  for (g in which(keep)) {
    log_emit(eng, first[g], text = parts[[g]], phase = phase, split = FALSE)
  }
  invisible()
}

# The plain text of a list of events (messages and PUT output, without the
# source echo): one element per log line.
log_text <- function(events) {
  unlist(lapply(events, function(ev) if (!identical(ev$kind, "echo")) ev$text)) %||% character()
}

# Whether the log views (`$log` of a result, sas_log()) show the source echo
# unless told otherwise.
log_echo_default <- TRUE

# The program of submission `sub` of an engine as the log views and the IDE
# layer read it: the program (log_program()), the session and submission it
# belongs to, and the program lines the macro processor changed in it (the
# columns of messages on those lines refer to generated text); the events
# written for a step as a whole (`step_end_seq`) come from log_step_close().
log_program_record <- function(eng, sub) {
  p <- eng$program
  p$steps <- log_rows_frame(eng, "steps")
  p$source <- log_rows_frame(eng, "source")
  p$ls <- log_rows_frame(eng, "ls")
  p$step_end_seq <- eng$log_rows$step_end_seq
  # only a session of the user (sas_session()) owns the program copies of its
  # submissions; the session of a sas_run() without `session` is collected
  # and closed while its result is still in use
  p$session <- if (isTRUE(eng$session$user)) eng$session$id
  p$submission <- sub
  p$macro_lines <- macro_lines_get(eng$session$macro)
  # the submission before this one in the session ended with a PROC step
  # stopped by an ERROR: the two blank lines before the next step's echo come
  # before this submission's first step (log_stopped_gaps())
  p$gap_first <- isTRUE(eng$session$stopped_tail)
  p
}

# End of a submission: its events go to the session (also after an R error),
# appended in place (not a copy of the session's events per submission).
log_flush <- function(eng) {
  s <- eng$session
  sub <- length(s$log_programs) + 1L
  env_append_vec(s, "events", lapply(eng$events, function(ev) c(ev, list(sub = sub))))
  env_append_vec(s, "event_ends", length(s$events))
  rec <- log_program_record(eng, sub)
  env_append(s, "log_programs", rec)
  # (a submission without a step keeps the state for the next one)
  st <- rec$steps
  if (is.data.frame(st) && nrow(st)) {
    s$stopped_tail <- log_ends_stopped(eng, st)
  }
  invisible()
}

# Whether the last step of the submission of `eng` (its steps `st`) is a PROC
# step that an ERROR stopped (log_stopped_procs()).
log_ends_stopped <- function(eng, st) {
  last <- st[nrow(st), ]
  if (!startsWith(last$label, "PROC ")) {
    return(FALSE)
  }
  for (ev in eng$events) {
    if (
      identical(ev$step, last$step) &&
        identical(ev$kind, "note") &&
        length(ev$text) &&
        grepl(log_stopped_note, ev$text[1L])
    ) {
      return(TRUE)
    }
  }
  FALSE
}

# The events of submission `n` of session `s` (a list, as `s$events`).
log_submission_events <- function(s, n) {
  ends <- s$event_ends
  if (n < 1L || n > length(ends)) {
    return(list())
  }
  from <- if (n > 1L) ends[n - 1L] + 1L else 1L
  if (ends[n] < from) list() else s$events[from:ends[n]]
}

# The log callbacks of a submission: macro-time WARNINGs (only with
# sasonr.step_notes), ERRORs, NOTEs and %PUT lines.
# Macro-time events follow the line the macro processor has reached.
log_bind_callbacks <- function(eng, rt, ses) {
  src <- function() max(ses$line %||% 0L, eng$src_line %||% 0L)
  rt$on_warn <- if (eng$step_notes) {
    function(msg, before_line = FALSE) {
      # the program lines with a macro-time WARNING (a step on them is kept as
      # SAS text in the trace, script_inner_macro(), so it writes it again)
      env_append_vec(eng, "macro_warn_lines", ses$line %||% NA_integer_)
      log_emit(
        eng,
        "warning",
        text = paste("WARNING:", msg),
        src = if (before_line) eng$src_line %||% 0L else src()
      )
    }
  }
  rt$on_error <- function(msg) {
    log_emit(eng, "error", text = paste("ERROR:", msg), src = src())
    # a macro-time ERROR while the sink is in the middle of a step: the step is
    # not run (the macro error stops it); the chunk carries macro_error
    # (macro_sink.R) and the engine fails loud
    ses <- eng$session$macro
    if (isTRUE(ses$in_step)) {
      ses$macro_error <- TRUE
    } else if (isTRUE(ses$no_sc_after_error)) {
      # the %VERIFY autocall ERROR (WP-3) writes its ERROR but does not put
      # the following steps into syntax-check mode
      ses$no_sc_after_error <- FALSE
    } else {
      # a macro-time ERROR between steps: the steps that follow run in
      # syntax-check mode (the NOTE after their lines, OBS=0), as after a
      # DATA step ERROR
      eng$sc_pending <- TRUE
      eng$sc_pending_what <- "macro_error"
    }
  }
  rt$on_note <- function(msg) log_emit(eng, "note", text = msg, src = src())
  # a macro-time ERROR that stops a DATA step and the macro (data lines the
  # macro generated): the ERROR and the run's status; the
  # syntax-check mode starts after the stopped step (on_macro_step_syntax_check)
  rt$on_macro_step_error <- function(msg) {
    eng$status <- "error"
    env_append_vec(eng, "errors", msg)
    if (is.null(eng$error_line)) {
      eng$error_line <- eng$src_line %||% NA_integer_
    }
    log_emit(eng, "error", text = paste("ERROR:", msg), src = src())
  }
  rt$on_macro_step_syntax_check <- function() {
    eng$sc_pending <- TRUE
    eng$sc_pending_what <- "macro_error"
  }
  # on_error of this run: macro-time ERRORs are written and the program goes on
  # in "sas" mode; in "abort" mode (and in a translation / a check, where the
  # engine has no on_error) the condition is raised
  rt$on_error_mode <- eng$on_error
  ses$on_put <- function(line) {
    # a %PUT line longer than LINESIZE is broken by SAS (log_put_wrap())
    line <- log_put_wrap(line, rt_linesize())
    log_emit(eng, "put", text = line, src = src())
    script_record_put(eng, ses, line, src())
  }
  ses$on_mprint <- function(text, macro, line) {
    lines <- log_mprint(eng, text, macro, line)
    # the script of the run: the lines wait for the step, as %PUT lines do
    if (length(lines)) script_record_put(eng, ses, lines, line)
  }
  # OPTIONS MLOGIC (mac_mlogic(), macro_stmt.R): wrapped at LINESIZE, the
  # continuation lines indented by 6
  ses$on_mlogic <- function(text) {
    lines <- log_trace_wrap(text, rt_linesize())
    log_emit(eng, "put", text = lines, src = src(), split = FALSE)
    # the script of the run (script.R): inside a macro the lines wait for the
    # step the invocation generates, as %PUT lines do; in open code (SYMBOLGEN)
    # a step that holds its lines alone runs through the macro processor again,
    # which writes them again (otherwise it has no script, script_inner_macro())
    if (length(ses$frames)) {
      script_record_put(eng, ses, lines, src())
    } else {
      env_append_vec(eng, "macro_trace_lines", ses$line %||% NA_integer_)
    }
  }
  invisible()
}

# A %PUT line longer than LINESIZE `ls` is broken: the
# line ends after the last blank within its first `ls` columns (the blank
# stays at the end of the line), or at column `ls` when it holds no blank; the
# next line starts in column 1 (the %PUT _LOCAL_
# listing and a 100-character word at LINESIZE=80).
log_put_wrap <- function(text, ls = 132L) {
  if (!length(text) || !is.numeric(ls) || length(ls) != 1L || is.na(ls) || ls < 1L) {
    return(text)
  }
  # the pieces of each line are collected in a preallocated list and joined
  # once (not a growing vector in the loop; Advanced R 24.6)
  out <- vector("list", length(text))
  for (i in seq_along(text)) {
    cp <- utf8ToInt(text[[i]])
    ncp <- length(cp)
    if (ncp <= ls) {
      out[[i]] <- text[[i]]
      next
    }
    pieces <- vector("list", ncp + 1L)
    n <- 0L
    # `at` is the first position of the piece being cut: no copying of the
    # rest of the line (cp[-seq_len(k)] was quadratic on a long line)
    at <- 1L
    while (ncp - at + 1L > ls) {
      seg <- cp[at:(at + ls - 1L)]
      w <- which(seg == 32L)
      k <- if (length(w)) max(w) else ls
      n <- n + 1L
      pieces[[n]] <- intToUtf8(seg[seq_len(k)])
      at <- at + k
    }
    n <- n + 1L
    pieces[[n]] <- intToUtf8(cp[at:ncp])
    out[[i]] <- unlist(pieces[seq_len(n)], use.names = FALSE)
  }
  unlist(out, use.names = FALSE)
}

# A macro trace line (MLOGIC, SYMBOLGEN) broken at blanks into lines of at
# most `ls` columns, the continuation lines indented by 6.
log_trace_wrap <- function(text, ls) {
  words <- strsplit(text, " ", fixed = TRUE)[[1]]
  lines <- character()
  cur <- ""
  for (w in words) {
    cand <- if (nzchar(cur)) paste(cur, w) else w
    if (nchar(cand) > ls && nzchar(cur)) {
      lines <- c(lines, cur)
      cur <- paste0(strrep(" ", 6L), w)
    } else {
      cur <- cand
    }
  }
  c(lines, cur)
}

# OPTIONS MPRINT: the text a macro call generates, up to each semicolon and
# after the last one, as `MPRINT(NAME):   text` (NAME: the macro whose body
# wrote it; a nested call writes its own lines), its blanks and line breaks
# collapsed to one blank and wrapped at LINESIZE at a blank; a word longer than
# the line is cut at LINESIZE; the lines after the first start in column 1.
log_mprint <- function(eng, text, macro, line) {
  if (!isTRUE(eng$session$options$mprint)) {
    return(invisible())
  }
  # (blanks inside a quoted string: not supported)
  quoted <- unlist(regmatches(text, gregexpr("'[^']*'|\"[^\"]*\"", text)))
  if (any(grepl("[[:space:]]{2,}|[\t\n]", quoted))) {
    abort_unsupported(
      "MPRINT of macro text with several blanks or a line break inside a quoted string",
      line
    )
  }
  words <- strsplit(gsub("[[:space:]]+", " ", trimws(text)), " ", fixed = TRUE)[[1]]
  ls <- rt_linesize()
  lines <- character()
  cur <- paste0("MPRINT(", toupper(macro), "):  ")
  for (w in words) {
    if (nchar(cur) + 1L + nchar(w) <= ls) {
      cur <- paste0(cur, " ", w)
      next
    }
    if (any(grepl(" ", quoted, fixed = TRUE))) {
      abort_unsupported(
        "MPRINT of a line wrapped where the macro text holds a quoted string with blanks",
        line
      )
    }
    lines <- c(lines, cur)
    while (nchar(w) > ls) {
      lines <- c(lines, substr(w, 1L, ls))
      w <- substr(w, ls + 1L, nchar(w))
    }
    cur <- w
  }
  log_emit(eng, "put", text = c(lines, cur), src = line, split = FALSE)
  invisible(c(lines, cur))
}

# The approximate features used in a submission (strict_gate(), registry.R):
# reset when it starts; log_approx_add() is TRUE for a feature not yet used.
log_approx_reset <- function(rt) {
  rt$approx <- character()
  invisible()
}

log_approx_add <- function(rt, feature) {
  if (feature %in% rt$approx) {
    return(FALSE)
  }
  rt$approx <- c(rt$approx, feature)
  TRUE
}

# End of a submission run with sasonr.strict = FALSE: one NOTE listing the
# approximate features used (strict_gate(), registry.R).  Written once, also
# when an R error stops the submission (sas_run() calls it on exit).
log_approx_close <- function(eng) {
  if (isTRUE(eng$approx_closed)) {
    return(invisible())
  }
  eng$approx_closed <- TRUE
  feats <- eng$session$rt$approx
  if (!length(feats)) {
    return(invisible())
  }
  # the LINESIZE of the submission (sas_run() may have unbound the session)
  text <- log_render(
    "sasonr.approximate",
    list(features = paste(feats, collapse = ", ")),
    ls = eng$session$options$linesize %||% 132L
  )
  log_emit(
    eng,
    id = "sasonr.approximate",
    features = paste(feats, collapse = ", "),
    text = text,
    phase = "submission"
  )
  invisible()
}

# A %PUT line in the log (mp_put_stmt() fails loud on an empty text).
log_macro_put <- function(ses, line) {
  if (!length(line) || !all(nzchar(line))) {
    rlang::abort("log_macro_put(): an empty %PUT line.", .internal = TRUE)
  }
  if (is.function(ses$on_put)) {
    ses$on_put(line)
  }
  invisible()
}

# The step buffer `.log` of the evaluation environment of a step.
log_buffer_init <- function(env) {
  env$.log <- character()
  invisible(env)
}

# Messages (NOTEs, data errors) added by the engine are named "msg"; the
# lines generated code appends (PUT output, the PDV dump) are unnamed.
log_buffer_add <- function(env, lines) {
  if (length(lines)) {
    env$.log <- c(env$.log, stats::setNames(as.character(lines), rep("msg", length(lines))))
  }
  invisible()
}

# Lines generated code writes (the PDV dump of a row-by-row step,
# sas_rt_iter_end()): appended as they are, with their names (a dump's
# WARNING is named "msg", its other lines are not).
log_buffer_lines <- function(env, lines) {
  if (length(lines)) {
    env$.log <- c(env$.log, lines)
  }
  invisible()
}

# The step buffer as events: its lines not named "msg" are PUT output (a
# buffer without names holds PUT output only).
log_emit_buffer <- function(eng, buf, phase = "run") {
  if (!length(buf)) {
    return(invisible())
  }
  nm <- names(buf)
  put <- if (is.null(nm)) rep(TRUE, length(buf)) else is.na(nm) | nm != "msg"
  # a PUT line longer than LINESIZE is split by SAS; that is not implemented
  ls <- eng$session$options$linesize %||% 132L
  long <- vapply(
    strsplit(unname(buf), "\n", fixed = TRUE),
    function(x) any(nchar(x) > ls),
    logical(1)
  )
  if (any(put & long)) {
    abort_unsupported("a PUT line in the log longer than LINESIZE (not supported)")
  }
  log_emit_lines(eng, unname(buf), phase = phase, put = put)
}

# Catalogued messages ----------------------------------------------------------

# The catalogue entry of `id`.
log_entry <- function(id) {
  m <- log_catalog[[id]]
  if (is.null(m)) {
    rlang::abort(paste0("log message `", id, "` is not in the catalogue."), .internal = TRUE)
  }
  m
}

# The template lines of a message with `<name>` replaced by `args$name`.  A
# two-level name (a member of a permanent library) replaces "WORK.<name>".
log_fill <- function(lines, args, id) {
  if (length(args$name) == 1L && grepl(".", args$name, fixed = TRUE)) {
    lines <- gsub("WORK.<name>", "<name>", lines, fixed = TRUE)
  }
  m <- gregexpr("<[a-z_]+>", lines)
  regmatches(lines, m) <- lapply(regmatches(lines, m), function(keys) {
    vapply(
      keys,
      function(k) {
        v <- args[[substr(k, 2L, nchar(k) - 1L)]]
        if (length(v) != 1L) {
          rlang::abort(
            paste0("log message `", id, "`: argument ", k, " must be one value."),
            .internal = TRUE
          )
        }
        if (is.numeric(v)) sprintf("%d", as.integer(v)) else as.character(v)
      },
      "",
      USE.NAMES = FALSE
    )
  })
  lines
}

# The plain lines of message `id` (without its places) at LINESIZE `ls`.
log_render <- function(id, args = list(), ls = rt_linesize()) {
  m <- log_entry(id)
  lines <- log_fill(m$template, args, id)
  if (identical(id, "ds.read_where") && nchar(lines[2]) > ls) {
    lines <- c(lines[1], log_wrap_where(lines[2], ls))
  }
  out <- switch(
    m$wrap,
    none = lines,
    fixed = if (nchar(lines[1]) <= ls) lines else c(m$wrapped, lines[-1]),
    linesize = log_wrap(paste(lines, collapse = " "), indent = log_msg_indent(lines[1]), ls = ls),
    join = {
      one <- paste(trimws(lines, "left"), collapse = " ")
      # the fit is judged on the documented text, which names the system
      # with a word three characters shorter than "sasonr"
      w <- nchar(one)
      if (isTRUE(m$neutral)) {
        w <- w - 3L * lengths(regmatches(one, gregexpr("\\bsasonr\\b", one)))
      }
      if (w <= ls) one else lines
    },
    rlang::abort(
      paste0("log message `", id, "`: unknown wrap rule `", m$wrap, "`."),
      .internal = TRUE
    )
  )
  # (a message whose catalogue entry breaks it at LINESIZE: broken already)
  if (!identical(m$wrap, "none")) {
    attr(out, "rendered") <- TRUE
  }
  out
}

# The WHERE line of a NOTE longer than LINESIZE: lines indented by 6 that
# break at the blank before the word that does not fit, each line but the
# last at most LINESIZE - 1 columns; a word too long for a line of its own
# starts a new line and is cut every LINESIZE - 6 characters.  A last line
# of exactly LINESIZE columns is not supported.
log_wrap_where <- function(line, ls) {
  ind <- strrep(" ", 6L)
  words <- strsplit(sub("^ {6}", "", line), " ", fixed = TRUE)[[1]]
  if (!length(words) || any(!nzchar(words))) {
    abort_unsupported(
      "a WHERE clause with more than one blank in a row in a NOTE line longer than LINESIZE (not supported)"
    )
  }
  out <- character()
  cur <- ""
  for (w in words) {
    if (nchar(w) > ls - 7L) {
      if (nzchar(cur)) {
        out <- c(out, paste0(ind, cur))
      }
      while (nchar(w) > ls - 6L) {
        out <- c(out, paste0(ind, substr(w, 1L, ls - 6L)))
        w <- substr(w, ls - 5L, nchar(w))
      }
      cur <- w
    } else if (!nzchar(cur)) {
      cur <- w
    } else if (6L + nchar(cur) + 1L + nchar(w) <= ls - 1L) {
      cur <- paste(cur, w)
    } else {
      out <- c(out, paste0(ind, cur))
      cur <- w
    }
  }
  out <- c(out, paste0(ind, cur))
  if (nchar(out[length(out)]) >= ls) {
    abort_unsupported(
      "a WHERE clause whose NOTE ends in a line of LINESIZE columns (not supported)"
    )
  }
  out
}

# Places of merged messages ------------------------------------------------------

# The diagnostic state that keeps the places of `m` for the current step.
log_place_state <- function(m) if (identical(m$store, "compile")) ct_diag() else rt_diag()

# The key of a place: "line:col"; a place of macro-generated text adds "@ord"
# (its order inside the NOTE, piece * 2^20 + offset: two places can share a
# line and a column).
place_key <- function(at) {
  k <- at_key(at)
  ord <- attr(at, "ord", exact = TRUE)
  if (is.null(ord)) k else paste0(k, "@", as.integer(ord))
}

# Add a place to the merged message `id` of the current step: a conversion
# place, a missing value generated (`n` times), a mathematical operation that
# could not be performed.  `at`: c(line, column).
log_place <- function(id, line = NULL, col = NULL, n = 1L, at = c(line, col)) {
  m <- log_entry(id)
  # (the order of the places in a message listed by column text, as on lines
  # of macro-generated text, is not known for program text there)
  if (
    identical(m$order, "line_coltext") &&
      length(at) &&
      !is.na(at[1]) &&
      log_place_line(as.integer(at[1]))
  ) {
    abort_unsupported(
      "a conversion NOTE place on a line with macro references",
      as.integer(at[1])
    )
  }
  at0 <- at
  at <- log_place_check(at)
  if (!identical(at, at0)) {
    col <- at[[2L]]
  }
  if (identical(m$places, "none")) {
    rlang::abort(paste0("log message `", id, "` has no places."), .internal = TRUE)
  }
  st <- log_place_state(m)
  key <- if (identical(m$key, "line_col")) {
    sprintf("%d:%d", as.integer(line), as.integer(col %||% 0L))
  } else {
    place_key(at)
  }
  v <- st$places[[id]]
  if (identical(m$places, "counted")) {
    v[key] <- (if (key %in% names(v)) v[[key]] else 0L) + vctrs::vec_cast(n, integer())
  } else {
    v <- c(v, key)
  }
  st$places[[id]] <- v
  invisible()
}

# The places of `id` kept in the state `st` (NULL: none), the pending counts
# of the row loop (mv_count1()) included.
log_places_get <- function(st, id) {
  mv_pend_flush(st)
  st$places[[id]]
}

# Save, restore and reset the places of a state (an evaluation whose records
# are dropped: a WHERE condition, %SYSFUNC, a PROC SQL expression).
log_places_save <- function(st) {
  mv_pend_flush(st)
  st$places
}
log_places_restore <- function(st, saved) {
  mv_pend_drop(st)
  st$places <- saved
  invisible()
}
log_places_reset <- function(st, init = list()) {
  mv_pend_drop(st)
  st$places <- init
  invisible()
}

# The places in their written order.
log_order_places <- function(keys, rule) {
  switch(
    rule,
    line_col = sorted_places(keys),
    # by line, then column; on a line of macro-generated text the column
    # compared as text (143 195 25 79), elsewhere as a number (9 16)
    line_coltext = {
      ln <- as.integer(sub(":.*$", "", keys))
      cl <- sub("^.*:", "", keys)
      gen <- ln %in% (rt_diag()$macro_lines %||% integer())
      keys[order(
        ln,
        ifelse(gen, cl, formatC(as.integer(cl), width = 9, flag = "0")),
        method = "radix"
      )]
    },
    rlang::abort(paste0("unknown place order `", rule, "`."), .internal = TRUE)
  )
}

# The lines of message `id` with its places: `keys` "line:col" (list) or the
# counts named by "line:col" (counted).
log_place_lines <- function(id, keys) {
  m <- log_entry(id)
  # (a place of macro-generated text is written as its line:column; "@ord"
  # is the order inside the NOTE only)
  disp <- function(x) sub("@.*$", "", x)
  entries <- if (identical(m$places, "counted")) {
    k <- log_order_places(names(keys), m$order)
    sprintf("%d at %s", as.integer(keys[k]), disp(k))
  } else {
    k <- disp(log_order_places(unique(keys), m$order))
    if (m$pad > 0L) sprintf(paste0("%-", m$pad, "s"), k) else k
  }
  c(log_render(id), place_lines(entries))
}

# The places as a data frame (line, col, count).
log_places_frame <- function(id, keys) {
  counted <- identical(log_entry(id)$places, "counted")
  k <- if (counted) names(keys) else unique(keys)
  p <- strsplit(sub("@.*$", "", k), ":", fixed = TRUE)
  part <- function(i) suppressWarnings(as.integer(vapply(p, function(x) x[i], "")))
  data.frame(
    line = part(1L),
    col = part(2L),
    count = if (counted) as.integer(keys) else rep(1L, length(k))
  )
}

# One event for the merged message `id` with the places `keys`.  In a
# submission without places (log_program_placeless()) the event is the
# message without its place list (`<id>.placeless` of the catalogue).
log_emit_places <- function(eng, id, keys, phase = NULL) {
  if (!length(keys)) {
    return(invisible())
  }
  if (isTRUE(eng$program$placeless)) {
    return(log_emit(eng, id = paste0(id, ".placeless"), phase = phase))
  }
  log_emit(
    eng,
    id = id,
    text = log_place_lines(id, keys),
    places = log_places_frame(id, keys),
    phase = phase
  )
}

# End of a step ------------------------------------------------------------------

# The log of the end of a step of kind `kind` (log_close_order): the
# compile-time NOTEs of the translation `tr`, what the step wrote while it
# ran (`env$.log`), the NOTEs from the run-time counters, the observations
# read, the procedure's NOTEs and the output data sets (`stopped`: the step
# was stopped, "may be incomplete").  `notes`: NOTES in effect.
log_step_close <- function(eng, kind, tr = NULL, env = NULL, stopped = FALSE, notes = TRUE) {
  ord <- log_close_order[[kind]]
  if (is.null(ord)) {
    rlang::abort(paste0("log_step_close(): unknown kind of step `", kind, "`."), .internal = TRUE)
  }
  rt <- rt_diag()
  for (k in seq_len(nrow(ord))) {
    if (ord$notes[k] && !notes) {
      next
    }
    part <- ord$part[k]
    n0 <- length(eng$events)
    switch(
      part,
      compile = log_emit_lines(eng, tr$compile_notes, phase = "compile", notes = notes),
      run = {
        log_boundary(eng)
        # the data sets hash objects loaded: their NOTEs come when
        # DEFINEDONE loads them, before what the step writes later
        if (notes) {
          log_emit_reads(eng, tr, hash = TRUE)
        }
        log_emit_buffer(eng, env$.log)
      },
      # the lines of FILE PRINT ("1 lines" too); the NOTE on the pages comes
      # after the data set NOTEs (log_printed_note())
      file.print = if (!is.null(rt$print_n)) {
        log_emit(eng, id = "file.print_lines", n = rt$print_n, phase = "step_end")
      },
      input.new_line = if (isTRUE(rt$flow_note)) {
        log_emit(eng, id = "input.new_line", phase = "step_end")
      },
      mv.generated = ,
      math.failed = log_emit_places(eng, part, log_places_get(rt, part), phase = "step_end"),
      trace = if (length(rt$trace_lines)) log_emit_lines(eng, rt$trace_lines, phase = "step_end"),
      ods = for (o in rt$ods_notes) {
        log_emit(
          eng,
          id = "ds.created",
          name = o$name,
          nobs = o$nobs,
          nvar = o$nvar,
          phase = "step_end"
        )
      },
      ods.warn = for (nm in rt$ods_missing) {
        log_emit_lines(eng, ods_not_created_lines(nm), phase = "step_end")
      },
      looping = if (isTRUE(rt$looping)) log_emit(eng, id = "ds.looping", phase = "step_end"),
      reads = log_emit_reads(eng, tr),
      proc = log_emit_lines(eng, rt$proc_notes, phase = "step_end", notes = notes),
      datasets = log_emit_datasets(eng, tr$outputs, stopped, notes = notes),
      rlang::abort(paste0("log_step_close(): unknown part `", part, "`."), .internal = TRUE)
    )
    # the messages written for the step as a whole, not while it ran (the IDE
    # layer places those without a place of their own at the step's first line)
    if (part != "run") {
      log_step_end_mark(eng, n0)
    }
  }
  invisible()
}

# The events written since there were `n0` are messages for the step as a
# whole (`step_end_seq`, see ide_diag_model()).
log_step_end_mark <- function(eng, n0) {
  n <- length(eng$events)
  if (n > n0) {
    env_append_vec(eng$log_rows, "step_end_seq", seq(n0 + 1L, n))
  }
  invisible()
}

# The observations read from each input data set.  PROC SORT reports no
# observations read from an empty data set; PROC PRINT reports an empty one
# as "No observations".  A MERGE with repeats of BY values in more than one
# data set says so first.  `hash = TRUE`: only the data sets hash objects
# loaded (written where the step's own output starts), else only the others.
log_emit_reads <- function(eng, tr, hash = FALSE) {
  rt <- rt_diag()
  is_hash <- vapply(rt$reads, function(r) isTRUE(r$hash), NA)
  if (hash) {
    for (r in rt$reads[is_hash]) {
      if (!isTRUE(r$skip)) log_emit_read(eng, r, FALSE)
    }
    return(invisible())
  }
  if (isTRUE(rt$merge_repeats)) {
    # a STOP statement before or inside the repeated BY group leaves the NOTE
    # out; a STOP after it is not known, so any STOP fails loud
    if (isTRUE(rt$stop_stmt)) {
      abort_unsupported("MERGE with repeats of BY values in a step that ran a STOP statement")
    }
    log_emit(eng, id = "ds.merge_repeats", phase = "step_end")
  }
  if (identical(tr$reasons, "PROC SORT")) {
    rt$reads <- Filter(function(r) r$n > 0, rt$reads)
  }
  # PROC UNIVARIATE writes no NOTE about the observations it read
  if (identical(tr$reasons, "PROC UNIVARIATE")) {
    rt$reads <- list()
  }
  print <- identical(tr$reasons, "PROC PRINT") || isTRUE(rt$no_obs_note)
  for (r in rt$reads) {
    if (!isTRUE(r$skip) && !isTRUE(r$hash)) log_emit_read(eng, r, print)
  }
  invisible()
}

# The NOTE of one read entry `r` (`print`: PROC PRINT's wording).
log_emit_read <- function(eng, r, print) {
  nm <- toupper(r$name)
  if (print && r$n == 0) {
    log_emit(eng, id = "ds.no_obs", name = nm, phase = "step_end")
  } else if (print && identical(r$nvar, 0L)) {
    log_emit(eng, id = "ds.no_vars", name = nm, phase = "step_end")
  } else if (grepl(".", nm, fixed = TRUE)) {
    # a member of a library: its two-level name
    if (is.null(r$where)) {
      log_emit(eng, id = "ds.read_lib", nobs = r$n, name = nm, phase = "step_end")
    } else {
      log_emit(
        eng,
        id = "ds.read_where_lib",
        nobs = r$n,
        name = nm,
        where = r$where,
        phase = "step_end"
      )
    }
  } else if (is.null(r$where)) {
    log_emit(eng, id = "ds.read", nobs = r$n, name = nm, phase = "step_end")
  } else {
    log_emit(
      eng,
      id = "ds.read_where",
      nobs = r$n,
      name = nm,
      where = r$where,
      phase = "step_end"
    )
  }
  invisible()
}

# The size of each output data set ("may be incomplete" when the step was
# stopped, a WARNING that NONOTES (`notes = FALSE`) keeps).
log_emit_datasets <- function(eng, outputs, stopped = FALSE, notes = TRUE) {
  for (nm in outputs) {
    d <- get0(nm, envir = eng$session$work, inherits = FALSE)
    if (is.null(d) || (!notes && !stopped)) {
      next
    }
    log_emit(
      eng,
      id = if (stopped) "ds.incomplete" else "ds.created",
      name = toupper(nm),
      nobs = nrow(d),
      nvar = ncol(d),
      phase = "step_close"
    )
    # a data set that existed before the stopped step (step_finish_outputs())
    if (stopped && nm %in% eng$stop_kept) {
      log_emit(eng, id = "ds.not_replaced_stopped", name = toupper(nm), phase = "step_close")
    }
  }
  invisible()
}

# Reserve the place of events written later (a PROC SQL statement waiting for
# its DuckDB run, sql_duck_defer.R): an event with `text`, as log_emit()
# records it without its rendering; its number (filled by log_places_fill()).
log_place_reserve <- function(eng, text) {
  ev <- list(
    seq = length(eng$events) + 1L,
    step = eng$step_no %||% 0L,
    phase = log_phase_of(eng),
    kind = "note",
    id = "raw",
    args = list(),
    at = NULL,
    places = NULL,
    text = text,
    src = vctrs::vec_cast(eng$src_line %||% 0L, integer())
  )
  # (made before env_append() takes the events)
  env_append(eng, "events", ev)
  length(eng$events)
}

# The events `f()` writes, kept apart from the log: list(events, error), the
# error being what `f()` returns.
log_capture <- function(eng, f) {
  saved <- eng$events
  eng$events <- list()
  on.exit(eng$events <- saved)
  err <- f()
  list(events = eng$events, error = err)
}

# Whether event `text` is still in the log (a reserved place not filled).
log_place_open <- function(eng, text) {
  for (ev in eng$events) {
    if (identical(ev$text, text)) {
      return(TRUE)
    }
  }
  FALSE
}

# Put the events `out[[i]]` in the place of event `slots[i]` of the log
# (log_place_reserve(); `text`: its text, `own_phase`: ids of events that keep
# the phase they were written in): the
# events from the first slot on are rebuilt once (their numbers, and the
# numbers of the messages for the step as a whole, follow).
log_places_fill <- function(eng, slots, out, text, own_phase = character()) {
  ev <- eng$events
  # (one reference to the events, so that they are changed in place)
  eng$events <- NULL
  on.exit(eng$events <- ev)
  for (k in seq_along(slots)) {
    if (!identical(ev[[slots[k]]]$text, text)) {
      rlang::abort("internal error: a reserved place of the log moved")
    }
  }
  if (all(lengths(out) == 1L)) {
    # one event in each place (the common case): no event moves
    for (k in seq_along(slots)) {
      old <- ev[[slots[k]]]
      e <- out[[k]][[1]]
      keep <- if (e$id %in% own_phase) {
        c("seq", "step", "src")
      } else {
        c("seq", "step", "phase", "src")
      }
      e[keep] <- old[keep]
      ev[[slots[k]]] <- e
    }
    return(invisible())
  }
  # (an ERROR: the events from the first place on are numbered again)
  first <- slots[1]
  n <- length(ev)
  tail <- ev[first:n]
  ev <- ev[seq_len(first - 1L)]
  is_slot <- (first:n) %in% slots
  pieces <- vector("list", length(tail))
  k <- 0L
  for (j in seq_along(tail)) {
    if (is_slot[j]) {
      k <- k + 1L
      old <- tail[[j]]
      if (!identical(old$text, text)) {
        rlang::abort("internal error: a reserved place of the log moved")
      }
      pieces[[j]] <- lapply(out[[k]], function(e) {
        # (written where the statement was read)
        keep <- if (e$id %in% own_phase) {
          c("step", "src")
        } else {
          c("step", "phase", "src")
        }
        e[keep] <- old[keep]
        e
      })
    } else {
      pieces[[j]] <- list(tail[[j]])
    }
  }
  len <- lengths(pieces)
  # the new number of each old event from the first slot on
  newpos <- first - 1L + cumsum(len)
  new <- unlist(pieces, recursive = FALSE)
  for (j in seq_along(new)) {
    new[[j]]$seq <- first - 1L + j
  }
  ses <- eng$program$step_end_seq
  if (length(ses)) {
    m <- ses >= first
    if (any(m)) {
      if (any(is_slot[ses[m] - first + 1L])) {
        rlang::abort("internal error: a reserved place of the log is a message for its step")
      }
      ses[m] <- newpos[ses[m] - first + 1L]
      eng$program$step_end_seq <- ses
    }
  }
  ev <- c(ev, new)
  invisible()
}

# Break a log message into lines of at most LINESIZE columns at blanks (SAS
# continues on lines indented by `indent`, the width of the message prefix).
# Each word but the last is written with the blank after it, so a line that
# goes on holds at most LINESIZE - 1 columns of text; the last word may end
# in column LINESIZE.
log_wrap <- function(text, indent = 6L, ls = rt_linesize()) {
  words <- strsplit(text, " ", fixed = TRUE)[[1]]
  n <- length(words)
  lines <- character(n)
  n_out <- 0L
  cur <- ""
  for (k in seq_len(n)) {
    w <- words[k]
    cand <- if (nzchar(cur)) paste(cur, w) else w
    if (nchar(cand) + (k < n) > ls && nzchar(cur)) {
      n_out <- n_out + 1L
      lines[n_out] <- cur
      cur <- paste0(strrep(" ", indent), w)
    } else {
      cur <- cand
    }
  }
  lines[n_out + 1L] <- cur
  lines[seq_len(n_out + 1L)]
}
