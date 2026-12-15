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
# time lines and a blank line) with the blank line after it (none after a
# PROC step stopped by an ERROR: the log shows two blank lines before the next
# step instead, log_stopped_gaps()), and the NOTE "The PROCEDURE ... printed
# page(s) ..." of a step that wrote listing output.
# Where those lines cannot be counted exactly the program fails loud (a page
# header in the wrong place is a wrong log).
#
# The plan is made once, when the submission ends (log_page_plan()); the log
# views insert the headers (log_page_items()).
#
# In a session (sas_session()) the line count of the log runs on over its
# submissions: nothing restarts where a submission starts, so a page header
# may fall anywhere in a later submission (also inside a timing block).  The
# session keeps the count at the end of its last counted submission
# (`page_carry`); the submissions while PAGESIZE= is MAX are counted only
# when a later submission has a finite PAGESIZE= (log_page_carry()).  A
# submission whose lines are not all known leaves the count unknown: from
# then on the log runs only as long as it surely stays on its page, or until
# an OPTIONS PAGESIZE= surely starts a new page (log_page_from_lo()).

# The page data of a submission (kept with its program for the counting of
# the submissions after it): the page options, the PROC SQL statements and
# QUIT lines, the steps that wrote listing output, whether the step NOTEs are
# on and whether the submission ran to its end.
log_page_data <- function(eng) {
  s <- eng$session
  list(
    init = eng$page_init,
    opts = eng$page_opts %||% list(),
    sql_kinds = as.character(unlist(eng$page_sql_kinds)),
    sql_quit = log_page_sql_quits(eng),
    # (a step whose NOTE the log shows, log_page_listing_shown(), is not
    # counted again)
    listing = setdiff(
      unique(as.integer(eng$page_listing %||% integer())),
      as.integer(eng$page_listing_shown %||% integer())
    ),
    step_notes = isTRUE(eng$step_notes),
    lib_unknown = length(eng$page_lib_unknown) > 0L,
    # a piece of a PROC SQL step (a script): its end is in another submission
    sql_piece = isTRUE(s$sql_piece$cont) || isTRUE(s$sql_piece$open),
    # a session of the user: later submissions go on from this one
    user = isTRUE(s$user),
    complete = isTRUE(eng$page_done)
  )
}

# The end of a submission: the plan of its log page headers, kept with the
# program of the submission for the log views; a log whose lines are not all
# known runs only when it surely stays on its page.
log_page_finish <- function(eng) {
  eng$page_done <- TRUE
  s <- eng$session
  pg <- log_page_data(eng)
  # (only a session of the user has later submissions that count on it)
  if (isTRUE(s$user)) {
    eng$program$page <- pg
  }
  # PAGESIZE=MAX all along: counted when a later submission needs it; a
  # session without the log (sas_session(log = "none")) has no page headers
  if (isTRUE(s$log_none) || is.null(log_page_plan(pg))) {
    return(invisible())
  }
  sub <- length(s$log_programs) + 1L
  carry <- log_page_carry(s, sub - 1L)
  p <- log_program_record(eng, sub)
  e <- log_result_events(eng)
  # a count not known before an OPTIONS PAGESIZE= that surely breaks the page
  known <- log_page_from_lo(carry, pg, p, e, sub)
  if (!is.null(known)) {
    eng$program$paging <- known$plan
    s$page_carry <- list(sub = sub, count = attr(known$paged, "end"))
    return(invisible())
  }
  plan <- log_page_plan(pg, carry$count)
  # the page header after a full last page belongs to the end of the
  # session: a session of the user goes on (its next submission starts with
  # that header)
  if (isTRUE(s$user)) {
    plan$trail <- FALSE
  }
  why <- plan$why %||% carry$why
  items <- NULL
  if (is.null(why)) {
    items <- tryCatch(log_sub_items(e, p, sub, TRUE), sasonr_echo_unknown = function(c) NULL)
    why <- log_page_reason(p, pg, items)
  }
  if (is.null(why)) {
    paged <- log_page_items(items, plan, p$steps)
    eng$program$paging <- plan
    s$page_carry <- list(sub = sub, count = attr(paged, "end"))
    return(invisible())
  }
  # the lines are not all known: the log runs only when it surely stays on
  # its page (40 lines of margin for the session start, 6 a step for the
  # lines at a step's end otherwise)
  count <- log_page_estimate(e, p, carry)
  s$page_carry <- list(
    sub = sub,
    count = count,
    why = why,
    lo = log_page_lo(carry, plan, items)
  )
  if (count > plan$ps) {
    abort_unsupported(paste0(
      "the page headers of a log longer than PAGESIZE=",
      plan$ps,
      " allows: its lines are not all known (",
      why,
      ")"
    ))
  }
  invisible()
}

# The end of a submission in a session of the user that did not reach
# log_page_finish() (an R error): its page data says so (the line count of
# the session log is not known after it).
log_page_flush <- function(eng) {
  if (isTRUE(eng$session$user) && is.null(eng$program$page)) {
    eng$program$page <- log_page_data(eng)
  }
  invisible()
}

# An estimate of the lines on the log page after a submission whose lines are
# not all known (its events `e`, its program `p`; `carry`: the count before
# it): the lines of its log view (a line longer than LINESIZE counts as
# several) and a margin for the lines the view does not show.
log_page_estimate <- function(e, p, carry) {
  lines <- log_view_plain(e, TRUE)
  n_log <- sum(pmax(1L, ceiling(nchar(lines) / max(1L, log_page_linesize(p) - 11L))))
  if (carry$sub == 0L) {
    return(n_log + 40L)
  }
  n_steps <- if (is.data.frame(p$steps)) nrow(p$steps) else 0L
  carry$count + n_log + 6L * max(1L, n_steps)
}

# The line count of the log page at the end of submission `upto` of session
# `s`: list(sub, count) and `why` when the count is not known (an estimate).
# The submissions after the last counted one are counted here, once.
log_page_carry <- function(s, upto) {
  carry <- s$page_carry %||% list(sub = 0L, count = log_page_start_lines())
  progs <- s$log_programs
  j <- carry$sub + 1L
  while (j <= upto) {
    p <- progs[[j]]
    pg <- p$page
    e <- log_events_table(log_submission_events(s, j), stats::setNames(list(p), j), j)
    known <- log_page_from_lo(carry, pg, p, e, j)
    if (!is.null(known)) {
      carry <- list(sub = j, count = attr(known$paged, "end"))
      j <- j + 1L
      next
    }
    why <- carry$why
    if (is.null(why) && is.null(pg)) {
      why <- "a submission whose log lines are not recorded"
    }
    plan <- NULL
    items <- NULL
    if (is.null(why)) {
      plan <- log_page_count_plan(pg, carry$count)
      why <- plan$why
    }
    if (is.null(why)) {
      items <- tryCatch(log_sub_items(e, p, j, TRUE), sasonr_echo_unknown = function(c) NULL)
      why <- log_page_reason(p, pg, items)
    }
    carry <- if (is.null(why)) {
      list(sub = j, count = attr(log_page_items(items, plan, p$steps), "end"))
    } else {
      if (is.null(items) && !is.null(pg) && is.null(plan)) {
        # (the echo for the lower bound of the line count, log_page_lo())
        plan <- log_page_count_plan(pg, carry$count)
        items <- tryCatch(log_sub_items(e, p, j, TRUE), sasonr_echo_unknown = function(c) NULL)
      }
      list(
        sub = j,
        count = log_page_estimate(e, p, carry),
        why = why,
        lo = log_page_lo(carry, plan, items)
      )
    }
    j <- j + 1L
  }
  s$page_carry <- carry
  carry
}

# A lower bound of the lines on the log page after a submission whose lines
# are not all known (`carry`: the count before it, `plan`: its plan,
# log_page_count_plan(), `items`: its items with the echo, NULL when not
# known), or NULL: the count before it plus one line for each program line
# its echo shows (the batch log echoes every line of the program at least
# once).  Only while PAGESIZE= is MAX (no page header can fall between; sasonr
# counts MAX as no limit, as the rest of the page model does).
log_page_lo <- function(carry, plan, items) {
  base <- if (is.null(carry$why)) carry$count else carry$lo
  if (is.null(base) || is.null(plan) || is.finite(plan$ps)) {
    return(NULL)
  }
  type <- vapply(items, `[[`, "", "type")
  l <- unlist(lapply(items[type == "src"], `[[`, "lines"))
  num <- suppressWarnings(as.integer(sub("^(\\d+) .*$", "\\1", l)))
  as.integer(base + length(unique(num[!is.na(num)])))
}

# The paging of submission `sub` (its page data `pg`, program record `p`,
# events `e`) when the line count before it is not known (`carry`, with a
# lower bound `lo`, log_page_lo()) but an OPTIONS PAGESIZE= in it finds the
# page full by that bound: a page header follows the statement (the page
# breaks when the lines already on it are at least PAGESIZE=, measured also
# after PAGESIZE=MAX in earlier submissions of a session), so the lines
# before it do not matter.  list(plan, paged), or NULL.
log_page_from_lo <- function(carry, pg, p, e, sub) {
  if (is.null(carry$why) || is.null(carry$lo) || is.null(pg)) {
    return(NULL)
  }
  plan <- log_page_plan(pg, carry$lo)
  if (is.null(plan) || !is.null(plan$why) || plan$from == 0L) {
    return(NULL)
  }
  if (isTRUE(pg$user)) {
    plan$trail <- FALSE
  }
  items <- tryCatch(log_sub_items(e, p, sub, TRUE), sasonr_echo_unknown = function(c) NULL)
  if (!is.null(log_page_reason(p, pg, items))) {
    return(NULL)
  }
  paged <- log_page_items(items, plan, p$steps)
  if (!isTRUE(attr(paged, "cut"))) {
    return(NULL)
  }
  list(plan = plan, paged = paged)
}

# The plan that counts the lines of a submission: log_page_plan(), or under
# PAGESIZE=MAX all along a plan without pages.
log_page_count_plan <- function(pg, start) {
  plan <- log_page_plan(pg, start)
  if (!is.null(plan)) {
    return(plan)
  }
  notes <- c(pg$init$notes, vapply(pg$opts, function(x) x$notes, NA))
  if (!all(notes) || !isTRUE(pg$step_notes)) {
    return(list(ps = Inf, why = "OPTIONS NONOTES or sasonr.step_notes = FALSE"))
  }
  list(
    ps = Inf,
    from = 0L,
    start = start,
    sql_quit = pg$sql_quit,
    listing = pg$listing,
    user = isTRUE(pg$user)
  )
}

# The lines of the first log page before the program (its page header
# included): R option sasonr.log_start_lines or the environment variable
# SASONR_LOG_START_LINES, 0 by default.
log_page_start_lines <- function() {
  start <- getOption("sasonr.log_start_lines", Sys.getenv("SASONR_LOG_START_LINES", "0"))
  start <- suppressWarnings(as.numeric(start))
  if (length(start) != 1L || is.na(start) || start < 0 || start != round(start)) {
    rlang::abort(
      "`sasonr.log_start_lines` must be one whole number of at least 0.",
      class = "sasonr_error"
    )
  }
  as.integer(start)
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

# A PROC SQL step ends with QUIT at program line `line`: the step's timing
# lines follow the echo of that line.
log_page_sql_quit <- function(eng, line) {
  env_append(eng, "page_sql_quit", c(eng$step_no %||% 0L, as.integer(line)))
}

# A PROC SQL statement of kind `kind` (sql_parse.R) runs: only the log lines
# of some kinds are known (log_page_sql_kinds).
log_page_sql_stmt <- function(eng, st) {
  kind <- as.character(st$kind %||% "unknown")
  # a join that is a Cartesian product has a NOTE of its own in the log,
  # which sasonr does not write: a query of several tables needs an
  # equality of two columns
  if (kind %in% c("select", "create_table") && !log_page_sql_equijoin(st$query)) {
    kind <- "join_without_equality"
  }
  env_append(eng, "page_sql_kinds", kind)
}

# Whether every SELECT of query `q` that reads more than one table has a
# condition (ON or WHERE) with an equality of two columns.
log_page_sql_equijoin <- function(q) {
  if (!is.list(q)) {
    return(TRUE)
  }
  if (identical(q$node, "setop")) {
    return(log_page_sql_equijoin(q$lhs) && log_page_sql_equijoin(q$rhs))
  }
  if (!identical(q$node, "select")) {
    return(TRUE)
  }
  conds <- list(q$where)
  n <- 0L
  walk <- function(src) {
    if (identical(src$kind, "join")) {
      conds[[length(conds) + 1L]] <<- src$on
      walk(src$lhs)
      walk(src$rhs)
    } else {
      n <<- n + 1L
      if (identical(src$kind, "subquery") && !log_page_sql_equijoin(src$query)) {
        n <<- n + 100L
      }
    }
  }
  for (src in q$from) {
    walk(src)
  }
  if (n <= 1L) {
    return(TRUE)
  }
  if (n >= 100L) {
    return(FALSE)
  }
  has_eq <- function(x) {
    if (!is.list(x)) {
      return(FALSE)
    }
    if (
      identical(x$node, "compare") &&
        x$op %in% c("=", "eq") &&
        !isTRUE(x$colon) &&
        identical(x$lhs$node, "col") &&
        identical(x$rhs$node, "col")
    ) {
      return(TRUE)
    }
    identical(x$node, "binary") &&
      identical(x$op, "and") &&
      (has_eq(x$lhs) || has_eq(x$rhs))
  }
  any(vapply(conds, has_eq, NA))
}

# The PROC SQL statements whose log lines are known: SELECT (its NOTEs, no
# blank line after them) and CREATE TABLE ... AS query (its NOTE and a blank
# line).
log_page_sql_kinds <- c("select", "create_table")

# The QUIT lines of the PROC SQL steps: a data frame step, line.
log_page_sql_quits <- function(eng) {
  q <- eng$page_sql_quit %||% list()
  data.frame(
    step = vapply(q, `[`, 1L, 1L),
    line = vapply(q, `[`, 1L, 2L)
  )
}

# The paging of a submission (its page data `pg`, log_page_data(); `start`:
# the lines on the log page before it): NULL when PAGESIZE= is MAX all along;
# else list(ps, from, start, sql_quit, listing), or list(ps, why) when the
# page headers are not modelled for these options.
log_page_plan <- function(pg, start = 0L) {
  init <- pg$init
  opts <- pg$opts %||% list()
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
  if (!all(notes) || !isTRUE(pg$step_notes)) {
    return(unknown("OPTIONS NONOTES or sasonr.step_notes = FALSE"))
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
  list(
    ps = as.integer(fin),
    from = if (k == 1L) 0L else opts[[k - 1L]]$line,
    start = as.integer(start),
    sql_quit = pg$sql_quit,
    listing = pg$listing,
    user = isTRUE(pg$user)
  )
}

# Why the lines of the log of a submission (its program record `p`, its page
# data `pg`, its items with the echo `items`, NULL when the echo is not known)
# are not known one for one, or NULL: the submission did not run to its end
# or holds a piece of a PROC SQL step, the source echo is not known, a line
# other than the echo is longer than LINESIZE (a message line that
# log_wrap_long() could not wrap, a PUT line), a PROC SQL statement not in
# log_page_sql_kinds, or log_page_unknown().
log_page_reason <- function(p, pg, items) {
  if (!isTRUE(pg$complete)) {
    return("a submission that did not run to its end")
  }
  if (isTRUE(pg$sql_piece)) {
    return("a PROC SQL step over several submissions")
  }
  if (is.null(items) || !is.null(p$echo_omit)) {
    return("a source echo that is not known")
  }
  # a LIBNAME path whose line breaks are not known (lib_physical_lines())
  if (isTRUE(pg$lib_unknown)) {
    return("a LIBNAME path with leading, trailing or doubled blanks")
  }
  ls <- log_page_linesize(p)
  type <- vapply(items, `[[`, "", "type")
  lines <- unlist(lapply(items[type != "src"], `[[`, "lines"))
  if (any(nchar(lines) > ls)) {
    return(paste0("a line longer than LINESIZE=", ls))
  }
  bad_sql <- setdiff(pg$sql_kinds, log_page_sql_kinds)
  if (length(bad_sql)) {
    return(paste0(
      "a PROC SQL ",
      toupper(gsub("_", " ", bad_sql[1], fixed = TRUE)),
      " statement (its log lines are not modelled)"
    ))
  }
  log_page_unknown(items, p, pg$sql_quit)
}

# The LINESIZE= at the end of the submission of program record `p`.
log_page_linesize <- function(p) {
  ls <- if (is.data.frame(p$ls) && nrow(p$ls)) p$ls$ls[nrow(p$ls)]
  ls <- suppressWarnings(as.integer(ls))
  if (length(ls) == 1L && !is.na(ls)) ls else rt_linesize()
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
  "PROC TRANSPOSE",
  "PROC FORMAT",
  "PROC SQL"
)

# The ERROR and WARNING messages (their first lines) whose place among the
# lines of the batch log is known: those a function writes when the DATA step
# runs, a data set or variable that does not exist, the numbered syntax
# ERRORs of a statement (with their markers and blank lines,
# log_step_end_at()), the WARNINGs at the end of a stopped step, a macro
# variable reference not resolved.
log_page_messages_known <- c(
  "^WARNING: In a call to the ",
  "^ERROR: File \\S+ does not exist\\.$",
  "^ERROR: Variable \\S+ not found\\.$",
  "^ERROR: No data set open to look up variables\\.$",
  "^ERROR: The following columns were not found in the contributing tables: ",
  "^ERROR (22|76|200)-322: ",
  "^WARNING: The variable \\S+ in the DROP, KEEP, or RENAME list has never been referenced\\.$",
  "^WARNING: The data set \\S+ may be incomplete\\.  When this step was stopped there were ",
  "^WARNING: Data set \\S+ was not replaced because this step was stopped\\.$",
  "^WARNING: Apparent symbolic reference \\S+ not resolved\\.$"
)

# What in the log of a submission (its items with the echo, program `p`,
# the QUIT lines of its PROC SQL steps `sql_quit`) makes its line count
# unknown, or NULL: a step not in log_page_steps, an ERROR or a WARNING
# not in log_page_messages_known, a NOTE of sasonr's own, a step that starts after other text on its
# first line or is followed by other text on its last line (SAS breaks such a
# line in the echo), a PROC SQL step whose QUIT shares its line or that ends
# without QUIT and without a line of its own.
log_page_unknown <- function(items, p, sql_quit = log_page_sql_quits(list())) {
  st <- p$steps
  if (is.data.frame(st) && nrow(st)) {
    bad <- setdiff(st$label, log_page_steps)
    if (length(bad)) {
      return(paste(bad[1], "(its log lines are not modelled)"))
    }
  }
  type <- vapply(items, `[[`, "", "type")
  # the ERRORs and WARNINGs whose place among the lines is known
  # (log_page_messages_known); other WARNINGs, e.g. of the compilation or of
  # a step's options, come before or after the step's blank line
  msg <- which(type %in% c("error", "warning"))
  first <- vapply(items[msg], function(it) it$lines[1L] %||% "", "")
  known <- grepl(paste(log_page_messages_known, collapse = "|"), first)
  if (any(!known)) {
    return(paste0(
      "an ",
      if (type[msg[!known][1L]] == "error") "ERROR" else "WARNING",
      " whose place in the log is not modelled"
    ))
  }
  txt <- as.character(unlist(lapply(items[type != "src"], `[[`, "lines")))
  # a NOTE that names sasonr (a pattern, not a message of the catalogue)
  # (the stopped step and syntax-check NOTEs are documented messages with
  # "sasonr" in place of the product name; their lines break as documented)
  own <- grepl("^NOTE: sasonr\\b", txt) &
    !grepl("^NOTE: sasonr stopped processing this step because of errors\\.$", txt)
  if (any(own | startsWith(txt, "NOTE: Writing HTML"))) {
    return("a NOTE whose text is sasonr's own")
  }
  # a NOTE of the compilation phase stands elsewhere among the echo lines
  if (any(grepl("during the compilation phase", txt, fixed = TRUE))) {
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
  anchors <- log_page_anchors(items, st$step, sql_quit)
  for (k in seq_len(nrow(st))) {
    first <- strip(text[st$line[k]])
    if (!grepl("^(data|proc)\\b", first, ignore.case = TRUE)) {
      return("a step that starts after other statements on its first line")
    }
    if (is.na(anchors[k, 1L])) {
      return("a step whose end in the log is not known")
    }
    if (st$label[k] == "PROC FORMAT") {
      # its NOTEs follow the echo line of each statement's end: statements on
      # the PROC FORMAT line, a wrapped echo line, PICTURE (its NOTE on the
      # default length) or another NOTE are not modelled
      w <- which(step_of == st$step[k])
      l <- unlist(lapply(items[w], `[[`, "lines"))
      note <- l[grepl("^(NOTE|WARNING|ERROR)", l)]
      # (the echo lines before the step that are grouped with it left out)
      own <- num(l) >= st$line[k]
      src <- sub("^\\d+ +!? *", "", l[grepl("^\\d+ ", l) & !is.na(own) & own])
      if (
        !grepl("^proc\\s+format\\b[^;]*;$", first, ignore.case = TRUE) ||
          any(grepl("\\bpicture\\b", src, ignore.case = TRUE)) ||
          any(grepl("^\\d+ +! ", l) & !is.na(own) & own) ||
          any(!grepl("^NOTE: (Format|Informat) \\S+ has been output\\.$", note))
      ) {
        return("a PROC FORMAT step whose log lines are not modelled")
      }
    }
    if (st$label[k] == "PROC SQL") {
      # PROC SQL options (e.g. _METHOD) add log lines
      if (!grepl("^proc\\s+sql(\\s+noprint)?\\s*;", first, ignore.case = TRUE)) {
        return("PROC SQL options whose log lines are not modelled")
      }
      # the NOTEs whose place in a PROC SQL step is known
      w <- which(step_of == st$step[k] & type %in% c("note", "warning"))
      note <- vapply(items[w], function(it) it$lines[1], "")
      known <- paste0(
        "^NOTE: (Table \\S+ created, with|The query as specified involves ordering|",
        "The query requires remerging|The PROCEDURE SQL printed|",
        "PROC SQL set option NOEXEC|Statement not executed due to NOEXEC option|",
        "sasonr stopped processing this step)"
      )
      if (any(!grepl(known, note))) {
        return("a NOTE in a PROC SQL step whose place is not modelled")
      }
      # the echo lines of a PROC SQL step belong to the events after them;
      # its end is its QUIT line (log_page_anchors())
      q <- sql_quit$line[sql_quit$step == st$step[k]]
      if (length(q) && !grepl("^quit\\s*;$", strip(text[q[1L]]), ignore.case = TRUE)) {
        return("a QUIT statement that shares its line")
      }
      next
    }
    n <- src_nums[[k]]
    if (!length(n)) {
      return("a step without its source echo")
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

# The PROC steps (their numbers) in `steps` that an ERROR stopped: the items
# of the step hold the NOTE "... stopped processing this step because of
# errors.".  (A DATA step stopped so writes its timing block as usual.)
log_stopped_procs <- function(items, steps) {
  if (!is.data.frame(steps) || !nrow(steps) || !length(items)) {
    return(integer())
  }
  procs <- steps$step[startsWith(steps$label, "PROC ")]
  hit <- vapply(
    items,
    function(it) {
      identical(it$type, "note") &&
        length(it$lines) > 0L &&
        grepl(log_stopped_note, it$lines[1L])
    },
    NA
  )
  stp <- vapply(items[hit], function(it) as.integer(it$step %||% 0L), 1L)
  intersect(procs, stp)
}

log_stopped_note <- "^NOTE: sasonr stopped processing this step because of errors\\.$"

# Where the lines of the batch log at the end of each step (`steps`, their
# indices) follow in `items`: a matrix of item and line (NA: not known).
# A step ends after the last line of its last item that is not its source
# echo (the echo of a DATALINES step's last lines comes after its timing
# block); a PROC SQL step with QUIT (`sql_quit`, log_page_sql_quits()) after
# the echo of its QUIT line or after its last item when that comes later (the
# NOTE "The PROCEDURE SQL printed page"); a PROC SQL step without QUIT needs an
# item of its own.
log_page_anchors <- function(items, steps, sql_quit) {
  out <- matrix(NA_integer_, length(steps), 2L)
  item_step <- vapply(items, function(it) as.integer(it$step %||% 0L), 1L)
  type <- vapply(items, `[[`, "", "type")
  # (the blank lines before a step after a stopped PROC, log_stopped_gaps(),
  # belong to no step's end)
  echoed <- type %in% c("src", "marker") | vapply(items, function(it) isTRUE(it$gap), NA)
  later <- function(a, b) {
    if (anyNA(a)) {
      b
    } else if (anyNA(b)) {
      a
    } else if (a[1] > b[1] || (a[1] == b[1] && a[2] > b[2])) {
      a
    } else {
      b
    }
  }
  src_at <- which(type == "src")
  for (k in seq_along(steps)) {
    s <- steps[k]
    q <- sql_quit$line[sql_quit$step == s]
    w <- which(item_step == s & !echoed)
    if (!length(w) && !length(q)) {
      w <- which(item_step == s)
    }
    pos <- if (length(w)) c(max(w), length(items[[max(w)]]$lines)) else c(NA_integer_, NA_integer_)
    if (length(q)) {
      # the last echo line of program line q (a wrapped line goes on with "!")
      pq <- c(NA_integer_, NA_integer_)
      for (j in src_at) {
        n <- suppressWarnings(as.integer(sub("^(\\d+) .*$", "\\1", items[[j]]$lines)))
        hit <- which(n == q[1L])
        if (length(hit)) pq <- c(j, max(hit))
      }
      pos <- if (anyNA(pq)) pq else later(pos, pq)
    }
    out[k, ] <- pos
  }
  out
}

# The page header items in the items of one submission (log_sub_items() with
# the echo): returns the items with the headers inserted (type "page"), the
# line count of the page at the end as the attribute "end" and, when the
# PAGESIZE= of an OPTIONS statement applies from `plan$from` on, whether the
# page was full there (a page header right after the statement) as the
# attribute "cut" (NA: no line followed in this submission).
# `plan`: log_page_plan().
log_page_items <- function(items, plan, steps) {
  ps <- plan$ps
  count <- plan$start
  active <- plan$from == 0L
  cut <- NA
  # the first check for a full page after the OPTIONS statement
  full <- function() {
    if (active && is.na(cut)) {
      cut <<- count >= ps
    }
    active && count >= ps
  }
  run_steps <- if (is.data.frame(steps)) steps$step else integer()
  sql_quit <- plan$sql_quit %||% log_page_sql_quits(list())
  anchors <- log_page_anchors(items, run_steps, sql_quit)
  ends_at <- split(seq_along(run_steps), paste(anchors[, 1L], anchors[, 2L]))
  # a PROC step stopped by an ERROR: no blank line after its timing block
  # (two blank lines before the next step's echo, log_stopped_gaps(); one at
  # the end of the log when no step follows; in a session of the user the
  # next step may come in a later submission)
  stopped <- log_stopped_procs(items, steps)
  tail_blank <- !isTRUE(plan$user) &&
    length(run_steps) > 0L &&
    run_steps[length(run_steps)] %in% stopped
  header <- function(extra = 0L) c("\fThe sasonr System", "", rep("", extra))
  out <- vector("list", 4L * length(items) + 2L * length(run_steps) + 1L)
  n <- 0L
  put <- function(it) {
    n <<- n + 1L
    out[[n]] <<- it
  }
  for (j in seq_along(items)) {
    it <- items[[j]]
    l <- it$lines
    if (!length(l)) {
      put(it)
      next
    }
    piece <- integer()
    flush <- function() {
      if (length(piece)) {
        p <- it
        p$lines <- l[piece]
        put(p)
        piece <<- integer()
      }
    }
    page <- function(extra = 0L) {
      flush()
      put(list(type = "page", step = it$step, sub = it$sub, lines = header(extra)))
      count <<- 2L
    }
    for (i in seq_along(l)) {
      if (full()) {
        page()
      }
      count <- count + 1L
      piece <- c(piece, i)
      # PAGESIZE= applies after the last line of the OPTIONS statement (a
      # source line wrapped at LINESIZE continues on lines "N        ! ")
      if (!active && it$type == "src") {
        num <- suppressWarnings(as.integer(sub("^(\\d+) .*$", "\\1", l[i])))
        cont <- i < length(l) && grepl("^\\d+ +! ", l[i + 1L])
        if (!is.na(num) && num >= plan$from && !cont) {
          active <- TRUE
        }
      }
      # the lines of the batch log at the end of a step that this log does
      # not show
      for (si in ends_at[[paste(j, i)]]) {
        hidden <- c(
          if (run_steps[si] %in% plan$listing) "printed",
          "t1",
          "t2",
          "t3",
          "t4",
          if (!run_steps[si] %in% stopped) "blank"
        )
        for (h in hidden) {
          if (full()) {
            # a header inside the timing block: the blank lines of the block
            # after the header stay in the log
            page(switch(h, t2 = , t3 = , t4 = 2L, blank = 1L, 0L))
          }
          count <- count + 1L
        }
      }
    }
    flush()
  }
  if (tail_blank) {
    if (full()) {
      put(list(type = "page", step = 0L, sub = items[[length(items)]]$sub, lines = header()))
      count <- 2L
    }
    count <- count + 1L
  }
  # a full last page: the lines of the end of the session start a page (a
  # session of the user goes on: the header starts its next submission)
  if (active && count >= ps && !isFALSE(plan$trail) && length(items)) {
    put(list(type = "page", step = 0L, sub = items[[length(items)]]$sub, lines = header()))
  }
  out <- out[seq_len(n)]
  # the line count of the page at the end (log_page_carry())
  attr(out, "end") <- as.integer(min(count, .Machine$integer.max))
  attr(out, "cut") <- if (plan$from == 0L) NA else cut
  out
}
