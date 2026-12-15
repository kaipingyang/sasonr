# Per-step timing of a run (options(sasonr.timing = TRUE)).
#
# When the option is on, sas_run() gives the engine a timer (eng$timing, an
# environment); when it is off eng$timing is NULL and the engine only tests
# for NULL at a few places in each step.  A timer keeps the time of the last
# mark and the open row (the step being timed); each mark adds the time since
# the last mark to one phase of the open row, so the rows add up to the
# whole run.  The rows are collected in a list and combined once
# (timing_table()).

timing_phases <- c("translate", "read", "execute", "write", "log")

timing_clock <- function() proc.time()[[3L]]

# The timer of a run that starts now, or NULL when options(sasonr.timing)
# is not TRUE.
timing_new <- function() {
  if (!isTRUE(getOption("sasonr.timing", FALSE))) {
    return(NULL)
  }
  tm <- new.env(parent = emptyenv())
  tm$t <- timing_clock()
  tm$rows <- list()
  tm$cur <- NULL
  tm
}

# Adds the time since the last mark to `phase` of the open row (a mark with
# no open row starts the time of the next row: it is not lost).
timing_mark <- function(tm, phase) {
  now <- timing_clock()
  cur <- tm$cur
  if (is.null(cur)) {
    return(invisible())
  }
  cur[[phase]] <- cur[[phase]] + (now - tm$t)
  tm$cur <- cur
  tm$t <- now
  invisible()
}

# Closes the open row and opens one for `step` (a DATA or PROC step, or one
# statement of PROC SQL).  The time since the last mark is the new row's
# "translate" time: the macro processor, the parser and the global
# statements that came before the step.
timing_open <- function(tm, step) {
  timing_close(tm)
  kind <- switch(
    step$type,
    data = "DATA",
    sql = paste("PROC SQL", toupper(step$stmt$kind %||% "")),
    paste("PROC", toupper(step$origin %||% step$name %||% ""))
  )
  level <- switch(step$type, data = NA_character_, sql = "SQL", "PROC")
  cur <- list(line = as.integer(step$line %||% NA_integer_), kind = kind, level = level)
  for (p in timing_phases) {
    cur[[p]] <- 0
  }
  tm$cur <- cur
  timing_mark(tm, "translate")
}

timing_level <- function(tm, level) {
  if (!is.null(tm$cur)) {
    tm$cur$level <- level
  }
  invisible()
}

timing_close <- function(tm) {
  if (!is.null(tm$cur)) {
    env_append(tm, "rows", tm$cur)
    tm$cur <- NULL
  }
  invisible()
}

# The timing table of a run: one row per step, then a row "(end of run)"
# with the time from the end of the last step to the result (the log
# messages and statements after it, the result data sets).
timing_table <- function(tm) {
  timing_close(tm)
  end <- list(line = NA_integer_, kind = "(end of run)", level = NA_character_)
  for (p in timing_phases) {
    end[[p]] <- 0
  }
  tm$cur <- end
  timing_mark(tm, "log")
  timing_close(tm)
  rows <- tm$rows
  col <- function(nm, type) vapply(rows, function(r) r[[nm]], type)
  out <- tibble::tibble(
    step = seq_along(rows),
    line = col("line", NA_integer_),
    kind = col("kind", ""),
    level = col("level", NA_character_)
  )
  for (p in timing_phases) {
    out[[p]] <- col(p, NA_real_)
  }
  out$total <- rowSums(as.matrix(out[timing_phases]))
  out
}
