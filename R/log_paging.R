# The pages of the log under a finite PAGESIZE= (SAS 9.4 System Options,
# PAGESIZE=): a batch log is written in pages of PAGESIZE lines, each new page
# starting with a page header.  Under NODATE NONUMBER the header is a line
# with the default title after a form feed, then one blank line; sasonr's
# default title there is "The sasonr System".
#
# The page breaks depend on every line of the batch log, also the lines sasonr's log
# does not show: the lines of the session start before the program (the
# option `sasonr.log_start_lines`, 0 by default), the timing block of each
# DATA or PROC step (the "used (Total process time)" NOTE, the real and CPU
# time lines and a blank line) with the blank line after it, and the NOTE
# "The PROCEDURE ... printed page(s) ..." of a step that wrote listing output.
# Where those lines cannot be counted exactly the program fails loud (a page
# header in the wrong place is a wrong log).
#
# The plan is made once, when the submission ends (log_page_plan()); the log
# views insert the headers (log_page_items()).

# The end of a submission: the plan of its log page headers, kept with the
# program of the submission for the log views; a log whose lines are not all
# known runs only when it surely fits on its first page.
log_page_finish <- function(eng) {
  plan <- log_page_plan(eng)
  why <- if (!is.null(plan)) plan$why %||% log_page_reason(eng)
  if (!is.null(plan) && is.null(why)) {
    eng$program$paging <- plan
  } else if (!is.null(plan)) {
    # a log whose lines are not all known: only a log that surely fits on
    # its first page runs (40 lines of margin for the session start)
    lines <- log_view_plain(log_result_events(eng), TRUE)
    n_log <- sum(pmax(1L, ceiling(nchar(lines) / max(1L, rt_linesize() - 11L))))
    if (n_log + 40L > plan$ps) {
      abort_unsupported(paste0(
        "the page headers of a log longer than PAGESIZE=",
        plan$ps,
        " allows: its lines are not all known (",
        why,
        ")"
      ))
    }
  }
  invisible()
}

# The OPTIONS statement at line `line` (its last line) has run: the page
# options in effect after it.
log_page_options <- function(eng, line) {
  o <- eng$session$options
  env_append(
    eng,
    "page_opts",
    list(
      line = as.integer(line),
      ps = o$pagesize,
      date = isTRUE(o$date),
      number = isTRUE(o$number),
      notes = !isFALSE(o$notes)
    )
  )
}

# The log shows the NOTE "The PROCEDURE ... printed page" of this step
# (log_printed_note()): its line is a line of the log, not a hidden one.
log_page_listing_shown <- function(eng) {
  env_append(eng, "page_listing_shown", eng$step_no %||% 0L)
}

# A step wrote listing output (the NOTE "The PROCEDURE ... printed page").
log_page_listing <- function(eng) {
  env_append(eng, "page_listing", eng$step_no %||% 0L)
}

# The paging of the submission of `eng`: NULL when PAGESIZE= is MAX all along;
# else list(ps, from, start, listing), or list(ps, why) when the page headers
# are not modelled for these options.
log_page_plan <- function(eng) {
  init <- eng$page_init
  opts <- eng$page_opts %||% list()
  ps_all <- c(init$ps, vapply(opts, function(x) as.numeric(x$ps), 1))
  if (all(!is.finite(ps_all))) {
    return(NULL)
  }
  fin <- unique(ps_all[is.finite(ps_all)])
  # what is not modelled: the plan says why (log_page_reason())
  unknown <- function(why) list(ps = as.integer(min(fin)), why = why)
  # under NONOTES the log has no NOTEs and no timing lines; without the step
  # NOTEs (options(sasonr.step_notes = FALSE)) the log leaves lines out
  notes <- c(init$notes, vapply(opts, function(x) x$notes, NA))
  if (!all(notes) || !isTRUE(eng$step_notes)) {
    return(unknown("OPTIONS NONOTES or sasonr.step_notes = FALSE"))
  }
  if (length(eng$session$log_programs)) {
    return(unknown("PAGESIZE= over several submissions of a session"))
  }
  if (length(fin) > 1L) {
    return(unknown("more than one finite PAGESIZE="))
  }
  # the first point where a finite PAGESIZE= applies: from there on it stays
  k <- which(is.finite(ps_all))[1L]
  if (any(!is.finite(ps_all[k:length(ps_all)]))) {
    return(unknown("PAGESIZE=MAX after a finite PAGESIZE="))
  }
  dn <- c(
    if (k == 1L) init$date || init$number,
    vapply(opts, function(x) x$date || x$number, NA)[seq_along(opts) >= k - 1L]
  )
  if (any(dn)) {
    return(unknown("OPTIONS DATE or NUMBER: only the NODATE NONUMBER page header is modelled"))
  }
  # the lines of the first log page before the program (its page header
  # included): R option sasonr.log_start_lines or the environment variable
  # SASONR_LOG_START_LINES, 0 by default
  start <- getOption("sasonr.log_start_lines", Sys.getenv("SASONR_LOG_START_LINES", "0"))
  start <- suppressWarnings(as.numeric(start))
  if (length(start) != 1L || is.na(start) || start < 0 || start != round(start)) {
    rlang::abort(
      "`sasonr.log_start_lines` must be one whole number of at least 0.",
      class = "sasonr_error"
    )
  }
  list(
    ps = as.integer(fin),
    from = if (k == 1L) 0L else opts[[k - 1L]]$line,
    start = as.integer(start),
    # (a step whose NOTE the log shows, log_page_listing_shown(), is not
    # counted again)
    listing = setdiff(
      unique(as.integer(eng$page_listing %||% integer())),
      as.integer(eng$page_listing_shown %||% integer())
    )
  )
}

# Why the lines of the log of the submission are not known one for one, or
# NULL: the source echo is not known, a line other than the echo is longer
# than LINESIZE (where it wraps is not modelled), or log_page_unknown().
log_page_reason <- function(eng) {
  p <- log_program_record(eng, 1L)
  e <- log_result_events(eng)
  items <- tryCatch(log_sub_items(e, p, 1L, TRUE), sasonr_echo_unknown = function(c) NULL)
  if (is.null(items) || !is.null(p$echo_omit)) {
    return("a source echo that is not known")
  }
  ls <- rt_linesize()
  type <- vapply(items, `[[`, "", "type")
  lines <- unlist(lapply(items[type != "src"], `[[`, "lines"))
  if (any(nchar(lines) > ls)) {
    return(paste0("a line longer than LINESIZE=", ls))
  }
  log_page_unknown(items, p)
}

# The steps whose log lines (the source echo, the NOTEs and the blank lines)
# are known line for line.
log_page_steps <- c(
  "DATA step",
  "PROC PRINT",
  "PROC SORT",
  "PROC REPORT",
  "PROC MEANS",
  "PROC SUMMARY",
  "PROC FREQ",
  "PROC TRANSPOSE"
)

# What in the log of a submission (its items with the echo, program `p`)
# makes its line count unknown, or NULL: a step not in log_page_steps, an
# ERROR or WARNING, a NOTE of sasonr's own, a step that starts after other
# text on its first line or is followed by other text on its last line (SAS
# breaks such a line in the echo).
log_page_unknown <- function(items, p) {
  st <- p$steps
  if (is.data.frame(st) && nrow(st)) {
    bad <- setdiff(st$label, log_page_steps)
    if (length(bad)) {
      return(paste(bad[1], "(its log lines are not modelled)"))
    }
  }
  type <- vapply(items, `[[`, "", "type")
  if (any(type %in% c("error", "warning", "marker"))) {
    return("an ERROR or WARNING")
  }
  txt <- unlist(lapply(items[type != "src"], `[[`, "lines"))
  # a NOTE that names sasonr (a pattern, not a message of the catalogue)
  if (any(grepl("^NOTE: sasonr\\b", txt) | startsWith(txt, "NOTE: Writing HTML"))) {
    return("a NOTE whose text is sasonr's own")
  }
  # where a LIBNAME NOTE breaks its path is not modelled; a NOTE of the
  # compilation phase stands elsewhere among the echo lines
  if (
    any(startsWith(txt, "NOTE: Libref") | grepl("during the compilation phase", txt, fixed = TRUE))
  ) {
    return("a NOTE whose place or line breaks are not modelled")
  }
  if (!is.data.frame(st) || !nrow(st)) {
    return(NULL)
  }
  # the first and last program lines of each step in the echo
  step_of <- vapply(items, function(it) as.integer(it$step %||% 0L), 1L)
  num <- function(l) suppressWarnings(as.integer(sub("^(\\d+) .*$", "\\1", l)))
  src_nums <- lapply(st$step, function(s) {
    w <- which(step_of == s & type == "src")
    n <- num(unlist(lapply(items[w], `[[`, "lines")))
    n[!is.na(n)]
  })
  text <- p$lines
  strip <- function(x) trimws(gsub("/\\*.*?\\*/", " ", x, perl = TRUE))
  for (k in seq_len(nrow(st))) {
    n <- src_nums[[k]]
    if (!length(n)) {
      return("a step without its source echo")
    }
    first <- strip(text[st$line[k]])
    if (!grepl("^(data|proc)\\b", first, ignore.case = TRUE)) {
      return("a step that starts after other statements on its first line")
    }
    last <- strip(text[max(n)])
    tail <- sub("^.*\\b(run|quit)\\s*;", "", last, ignore.case = TRUE, perl = TRUE)
    if (
      grepl("\\b(run|quit)\\s*;", last, ignore.case = TRUE, perl = TRUE) && nzchar(trimws(tail))
    ) {
      return("other statements after RUN; or QUIT; on the line that ends a step")
    }
  }
  NULL
}

# The page header items in the items of one submission (log_sub_items() with
# the echo): returns the items with the headers inserted (type "page").
# `plan`: log_page_plan().
log_page_items <- function(items, plan, steps) {
  ps <- plan$ps
  count <- plan$start
  active <- plan$from == 0L
  run_steps <- if (is.data.frame(steps)) steps$step else integer()
  # the last item of each DATA or PROC step that is not its source echo (the
  # echo of a DATALINES step's last lines comes after its timing block)
  item_step <- vapply(items, function(it) as.integer(it$step %||% 0L), 1L)
  echoed <- vapply(items, function(it) it$type %in% c("src", "marker"), NA)
  last_of <- vapply(
    run_steps,
    function(s) {
      w <- which(item_step == s & !echoed)
      if (!length(w)) {
        w <- which(item_step == s)
      }
      if (length(w)) max(w) else NA_integer_
    },
    1L
  )
  header <- function(extra = 0L) c("\fThe sasonr System", "", rep("", extra))
  out <- vector("list", 2L * length(items) + length(run_steps) + 1L)
  n <- 0L
  put <- function(it) {
    n <<- n + 1L
    out[[n]] <<- it
  }
  for (j in seq_along(items)) {
    it <- items[[j]]
    l <- it$lines
    cut <- integer()
    for (i in seq_along(l)) {
      if (active && count >= ps) {
        cut <- c(cut, i)
        count <- 2L
      }
      count <- count + 1L
      # PAGESIZE= applies after the last line of the OPTIONS statement (a
      # source line wrapped at LINESIZE continues on lines "N        ! ")
      if (!active && it$type == "src") {
        num <- suppressWarnings(as.integer(sub("^(\\d+) .*$", "\\1", l[i])))
        cont <- i < length(l) && grepl("^\\d+ +! ", l[i + 1L])
        if (!is.na(num) && num >= plan$from && !cont) {
          active <- TRUE
        }
      }
    }
    if (!length(cut)) {
      put(it)
    } else {
      b <- c(1L, cut)
      e <- c(cut - 1L, length(l))
      for (k in seq_along(b)) {
        if (k > 1L) {
          put(list(type = "page", step = it$step, sub = it$sub, lines = header()))
        }
        if (e[k] >= b[k]) {
          piece <- it
          piece$lines <- l[b[k]:e[k]]
          put(piece)
        }
      }
    }
    # the lines of the batch log at the end of a step that this log does not show
    s <- which(last_of == j)
    for (si in s) {
      hidden <- c(if (run_steps[si] %in% plan$listing) "printed", "t1", "t2", "t3", "t4", "blank")
      for (h in seq_along(hidden)) {
        if (active && count >= ps) {
          # a header inside the timing block: the blank lines of the block
          # after the header stay in the log
          extra <- switch(hidden[h], t2 = , t3 = , t4 = 2L, blank = 1L, 0L)
          put(list(type = "page", step = it$step, sub = it$sub, lines = header(extra)))
          count <- 2L
        }
        count <- count + 1L
      }
    }
  }
  # a full last page: the lines of the end of the session start a page
  if (active && count >= ps) {
    put(list(type = "page", step = 0L, sub = items[[length(items)]]$sub, lines = header()))
  }
  out[seq_len(n)]
}
