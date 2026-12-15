# The translation as an R script: sas_script() and the step verbs.
#
# The engine records one node per SAS step while it translates (sas_translate())
# or runs (sas_run(), the trace of that run): the SAS text of the step (a slice
# of the expanded program text, from the source span sas_parse() gives each
# step), its SAS lines and, for DATA and PROC steps, the translation.
# script_ir() turns the nodes into a `sasonr_script`: a list of step nodes, each
# with the verb call that runs the step (`lang`), its text (`text`), the SAS
# text and lines, the macro call chain (`macro_stack`, empty for now), the
# %INCLUDE origin (`include`, NULL), `kind` ("static", "deferred" or "traced")
# and `comments` (the SAS comments of the step, script_comments.R).  format() renders the nodes as a script that
# runs after library(sasonr).
#
# The verbs (sas_data_step(), sas_proc_sort() ...) take a session first, run
# one step in it as sas_run() does (the engine of run.R, one submission per
# verb) and return the session invisibly.  sas_data_step() runs the code of
# its function instead of the translation of its SAS text; the SAS text gives
# the step's variable attributes, its log and the row-by-row re-run.

# ---- recording (engine side) -------------------------------------------------

# Record step `step` of the chunk `text` (starting at program line `line`);
# returns the index of the node.
script_record <- function(eng, step, text, line, tr = NULL) {
  stack <- lapply(eng$session$macro$frames, function(fr) fr$name)
  node <- list(
    type = step$type,
    name = step$name,
    kind = step$kind,
    line = step$line,
    col = if (is.null(step$span)) 1L else as.integer(step$span[["col"]]),
    sas = script_slice(text, line, step$span),
    tr = tr,
    macro_stack = stack
  )
  pc <- script_place_cols(eng, node)
  node$src_col <- pc$col
  node$places <- pc$places
  # a PROC step of proc_api_spec is written as its R call (proc_api.R)
  if (identical(step$type, "proc") && isTRUE(proc_api_name(step) %in% names(proc_api_spec))) {
    node$step <- step
  }
  if (eng$execute && !length(stack) && !is.null(node$sas)) {
    node <- script_inner_macro(eng, node)
  }
  # the %PUT lines of the invocations before this step
  script_flush_puts(eng)
  env_append(eng, "script", node)
  eng$cur_recorded <- TRUE
  if (step$type %in% c("sql", "proc")) {
    eng$sql_seen <- TRUE
  }
  if (identical(step$type, "sql_begin")) {
    eng$sql_begin_line <- step$line
  }
  length(eng$script)
}

# The program columns of the NOTE places in the text of script node `node`
# (sas_src() `col` and `places`), from the source of the current chunk
# (rt$place_src, log_place_check()): `col` the program column of the text's
# first character; `places` runs (line, first, last, shift) of program text
# on the macro-affected lines, and (line, 0, 0, 0) for such a line without
# any (a line with a macro call, statement or comment).  NULL fields when
# the columns are the text's own.
script_place_cols <- function(eng, node) {
  rt <- eng$session$rt
  ps <- rt$place_src
  if (is.null(ps) || is.null(ps$col) || is.null(node$sas) || !nzchar(node$sas)) {
    return(list())
  }
  lines <- strsplit(node$sas, "\n", fixed = TRUE)[[1]]
  cp <- utf8ToInt(ps$text)
  nl <- c(0L, which(cp == 10L), length(cp) + 1L)
  pct <- unlist(ps$pct, use.names = FALSE) %||% integer()
  ml <- rt$macro_lines
  col <- 1L
  places <- list()
  for (j in seq_along(lines)) {
    ln <- node$line + j - 1L
    k <- ln - ps$line + 1L
    n <- nchar(lines[[j]])
    macro <- ln %in% ml
    if (k < 1L || k >= length(nl) || !n) {
      if (macro) {
        places[[length(places) + 1L]] <- c(ln, 0L, 0L, 0L)
      }
      next
    }
    start <- if (j == 1L) node$col else 1L
    idx <- nl[[k]] + start + seq_len(n) - 1L
    pcol <- ps$col[idx]
    if (j == 1L && !macro && !is.na(pcol[[1L]])) {
      col <- pcol[[1L]]
    }
    if (!macro) {
      next
    }
    if (length(pct) && any(ln >= pct[c(TRUE, FALSE)] & ln <= pct[c(FALSE, TRUE)])) {
      places[[length(places) + 1L]] <- c(ln, 0L, 0L, 0L)
      next
    }
    sh <- pcol - seq_len(n)
    brk <- c(TRUE, is.na(sh[-1L]) | is.na(sh[-n]) | sh[-1L] != sh[-n])
    first <- which(brk)
    last <- c(first[-1L] - 1L, n)
    keep <- !is.na(sh[first])
    runs <- if (any(keep)) {
      as.vector(rbind(ln, first[keep], last[keep], sh[first][keep]))
    } else {
      c(ln, 0L, 0L, 0L)
    }
    places[[length(places) + 1L]] <- as.integer(runs)
  }
  list(
    col = if (col > 1L) as.integer(col),
    places = if (length(places)) unlist(places, use.names = FALSE)
  )
}

# The place source of a script submission (log_place_check()): text `text`
# from program line `line` with sas_src() `src`'s program columns; the lines
# of `places` count as macro-affected for the places (rt$place_lines).
script_place_src <- function(session, text, line, src) {
  rt <- session$rt
  rt$place_src <- NULL
  rt$place_lines <- NULL
  rt$place_nl <- NULL
  if (is.null(src) || (identical(src$col %||% 1L, 1L) && !length(src$places))) {
    return(invisible())
  }
  cp <- utf8ToInt(text)
  nl <- c(0L, which(cp == 10L), length(cp) + 1L)
  col <- rep(NA_integer_, length(cp))
  if (length(col)) {
    col[[1L]] <- src$col %||% 1L
  }
  pl <- matrix(src$places %||% integer(), nrow = 4L)
  for (r in seq_len(ncol(pl))) {
    k <- pl[1L, r] - line + 1L
    if (pl[2L, r] < 1L || k < 1L || k >= length(nl)) {
      next
    }
    j <- seq.int(pl[2L, r], pl[3L, r])
    i <- nl[[k]] + j
    ok <- i < nl[[k + 1L]]
    col[i[ok]] <- j[ok] + pl[4L, r]
  }
  rt$place_src <- list(text = text, line = line, col = col, pct = list())
  # (line, 0, 0, n): that line and the n after it have no program text
  none <- pl[2L, ] < 1L
  rt$place_lines <- unique(c(
    pl[1L, !none],
    unlist(lapply(which(none), function(r) seq.int(pl[1L, r], length.out = pl[4L, r] + 1L)))
  ))
  invisible()
}

# A step or global statement that stopped with an ERROR before it was
# recorded (its text does not parse, or it stopped while compiled): a node
# that runs it again from its source (sas_step_error()).  `outputs`: the data
# sets the stopped step leaves in WORK.  The step parsed: its source span;
# else the chunk from its first token.
script_record_error <- function(eng, text, outputs, sql = FALSE) {
  if (isTRUE(eng$cur_recorded)) {
    return(invisible())
  }
  line <- eng$chunk_line %||% 1L
  step <- eng$cur_step
  if (is.null(step) || is.null(step$span)) {
    tok <- tryCatch(sas_lex(text), error = function(e) NULL)
    if (is.null(tok) || !nrow(tok)) {
      eng$script <- c(
        eng$script,
        list(list(
          type = "unscriptable",
          line = line,
          why = "a step whose text does not scan",
          macro_stack = list()
        ))
      )
      return(invisible())
    }
    span <- c(
      line = line + tok$line[1] - 1L,
      col = tok$col[1],
      end_line = NA_integer_,
      end_col = NA_integer_
    )
    step <- list(type = "step_error", line = span[["line"]], span = span)
  } else {
    step <- list(type = "step_error", line = step$line, span = step$span)
  }
  # a PROC SQL statement runs in the block of its PROC SQL statement
  if (sql) {
    step$type <- "unscriptable"
  }
  k <- script_record(eng, step, text, line)
  nd <- eng$script[[k]]
  nd$outputs <- outputs
  if (sql) {
    nd$why <- "a PROC SQL statement whose text does not parse"
  }
  # text that a macro generated or changed: its ERROR lines and echo depend on
  # the macro processor (a step with macro statements inside it runs through
  # it again, script_inner_macro())
  if (identical(nd$type, "step_error")) {
    span <- seq.int(nd$line, nd$line + mp_count_nl(nd$sas %||% ""))
    src <- eng$program$lines
    if (length(nd$macro_stack) || any(span %in% eng$session$rt$macro_lines)) {
      nd$type <- "unscriptable"
      nd$why <- "a step that stops with an ERROR in text a macro generated or changed"
    } else if (any(span %in% c(eng$macro_warn_lines, eng$macro_trace_lines))) {
      # a macro WARNING on its lines (an unresolved macro call): the lines,
      # when they hold the step alone, run through the macro processor again
      orig <- if (max(span) <= length(src)) trimws(paste(src[span], collapse = "\n")) else ""
      nd <- if (identical(orig, trimws(nd$sas))) {
        list(
          type = "deferred",
          line = nd$line,
          sas = orig,
          macro_stack = list(),
          why = "a macro WARNING inside the step",
          traced = TRUE
        )
      } else {
        list(
          type = "unscriptable",
          line = nd$line,
          macro_stack = list(),
          why = "a step that stops with an ERROR on a line with a macro WARNING"
        )
      }
    }
  }
  eng$script[[k]] <- nd
  invisible()
}

# A trace: a step with macro statements inside it (%LET, %PUT in a PROC
# DATASETS step ...) is kept as its program lines, run through the macro
# processor, so that what the macro statements write and set is kept.
script_inner_macro <- function(eng, node) {
  last <- node$line + mp_count_nl(node$sas)
  src <- eng$program$lines
  if (
    last > length(src) || !any(seq.int(node$line, last) %in% macro_lines_get(eng$session$macro))
  ) {
    return(node)
  }
  orig <- paste(src[node$line:last], collapse = "\n")
  tok <- tryCatch(sas_lex(orig), error = function(e) NULL)
  warned <- any(seq.int(node$line, last) %in% eng$macro_warn_lines)
  traced <- any(seq.int(node$line, last) %in% eng$macro_trace_lines)
  if (is.null(tok) || (!any(tok$type == "macro") && !warned && !traced)) {
    return(node)
  }
  why <- if (any(tok$type == "macro")) {
    "macro statements inside the step"
  } else if (warned) {
    "a macro WARNING inside the step"
  } else {
    "SYMBOLGEN lines of the step"
  }
  # the lines run through the macro processor again only when they hold this
  # step alone (other steps on them would run twice); otherwise the step has
  # no script
  if (!script_lines_alone(tok, node$type)) {
    return(list(
      type = "unscriptable",
      line = node$line,
      macro_stack = list(),
      why = paste0("a step that shares its lines with other code and has ", why)
    ))
  }
  eng$script_upto <- max(eng$script_upto %||% 0L, last)
  # the step runs through the macro processor again: so do the invocations on
  # its lines, which write their %PUT and trace lines again
  script_drop_puts(eng, node$line, last)
  list(
    type = "deferred",
    line = node$line,
    sas = sub("[[:space:]]+$", "", orig),
    macro_stack = list(),
    why = why,
    traced = TRUE
  )
}

# Whether the tokens `tok` of the lines of a step (or global statement) hold
# that step alone: a DATA or PROC step starts with the first token and ends at
# the last one (its RUN or QUIT statement, or the end of the lines); another
# node is one statement.
script_lines_alone <- function(tok, type) {
  n <- nrow(tok)
  if (!n || !identical(tok$type[n], "semi")) {
    return(FALSE)
  }
  low <- tolower(tok$value)
  at_start <- c(TRUE, tok$type[-n] == "semi")
  if (!type %in% c("data", "proc")) {
    return(sum(tok$type == "semi") == 1L)
  }
  starts <- which(at_start & tok$type == "name" & low %in% c("data", "proc"))
  if (!identical(starts, 1L)) {
    return(FALSE)
  }
  ends <- which(at_start & tok$type == "name" & low %in% c("run", "quit"))
  !length(ends) || ends[1] + 1L == n
}

# A trace: what a macro invocation writes with %PUT while the macro processor
# expands it (outside a step) is not in the code of the steps it generates.
# The lines wait (eng$script_puts) until the invocation generates a step: then
# they become a node before it (script_record()).  An invocation that
# generates no step is kept as open code and runs again, so its lines are
# dropped when an open-code node covers its line (script_open_code()).
script_record_put <- function(eng, ses, text, line) {
  if (!isTRUE(eng$execute) || !length(ses$frames) || is.null(eng$program)) {
    return(invisible())
  }
  # (one put per MPRINT, MLOGIC or SYMBOLGEN line: c() copied the list per
  # line, time n^2 in the traced statements of a step)
  env_append(
    eng,
    "script_puts",
    list(type = "put", line = line, text = text, macro_stack = list())
  )
  invisible()
}

script_drop_puts <- function(eng, from, to) {
  keep <- vapply(eng$script_puts, function(p) p$line < from || p$line > to, TRUE)
  eng$script_puts <- eng$script_puts[keep]
  invisible()
}

# The waiting %PUT lines of invocations before line `from` (their lines are
# covered by steps already) become nodes.
script_flush_puts <- function(eng, before = Inf) {
  now <- vapply(eng$script_puts, function(p) p$line < before, TRUE)
  if (any(now)) {
    eng$script <- c(eng$script, eng$script_puts[now])
    eng$script_puts <- eng$script_puts[!now]
  }
  invisible()
}

# The program lines before a chunk (at `line`) that no chunk covered: open
# code with only macro statements (%LET, %PUT, macro definitions and calls
# that generate no step).  They become a node that runs them through the
# macro processor, in program order.  A chunk that a macro generated covers
# the line of the invocation only.
script_open_code <- function(eng, text, line, end = FALSE) {
  from <- (eng$script_upto %||% 0L) + 1L
  src <- eng$program$lines
  # a chunk can start with comments and with the lines of macro statements
  # that the macro processor consumed: it begins at its first token
  first <- line
  if (!end) {
    ct <- chunk_lex_first(eng, text)
    # a chunk of comments only covers no line
    if (!is.null(ct) && !nrow(ct)) {
      return(invisible())
    }
    if (!is.null(ct)) first <- line + ct$line[1] - 1L
  }
  script_flush_puts(eng, before = from)
  if (first - 1L >= from && from <= length(src)) {
    lines <- src[from:min(first - 1L, length(src))]
    tok <- tryCatch(sas_lex(paste(lines, collapse = "\n")), error = function(e) NULL)
    if (is.null(tok) || nrow(tok) > 0L) {
      skip <- if (is.null(tok)) 0L else tok$line[1] - 1L
      # the invocations on these lines run again: their %PUT lines with them
      script_drop_puts(eng, from, min(first - 1L, length(src)))
      eng$script <- c(
        eng$script,
        list(list(
          type = "macro",
          line = from + skip,
          macro_stack = list(),
          sas = sub("[[:space:]]+$", "", paste(lines[(skip + 1L):length(lines)], collapse = "\n"))
        ))
      )
    }
  }
  if (end) {
    return(invisible())
  }
  inside <- length(eng$session$macro$frames) > 0
  # the line of the macro invocation whose steps are being generated
  eng$script_inv <- if (inside) eng$script_inv %||% line else NULL
  last <- if (inside) line else line + mp_count_nl(text)
  eng$script_upto <- max(eng$script_upto %||% 0L, last)
  invisible()
}

# The text of `lines` from (l1, c1) to (l2, c2), the end exclusive.
script_cut <- function(lines, l1, c1, l2, c2) {
  if (l1 == l2) {
    return(substr(lines[l1], c1, c2 - 1L))
  }
  mid <- if (l2 - l1 > 1L) lines[(l1 + 1L):(l2 - 1L)] else character()
  paste(
    c(substr(lines[l1], c1, nchar(lines[l1])), mid, substr(lines[l2], 1L, c2 - 1L)),
    collapse = "\n"
  )
}

# The text of a step from its source span (sas_parse()), without trailing
# blanks and line breaks; NULL for a statement covered by the span of an
# earlier one (the statements of a PROC SQL block in one chunk).
script_slice <- function(text, line, span) {
  if (is.null(span)) {
    return(NULL)
  }
  # the lines of the chunk only, the span's lines moved by the lines before
  # it (not the line feeds of all earlier lines: time proportional to the
  # step's position in the program)
  off <- max(0L, line - 1L)
  l1 <- span[["line"]]
  if (!nzchar(text) || l1 <= off) {
    off <- 0L
    lines <- strsplit(paste0(strrep("\n", max(0L, line - 1L)), text), "\n", fixed = TRUE)[[1]]
  } else {
    lines <- strsplit(text, "\n", fixed = TRUE)[[1]]
  }
  l2 <- span[["end_line"]] - off
  c2 <- span[["end_col"]]
  if (is.na(l2)) {
    l2 <- length(lines)
    c2 <- nchar(lines[l2]) + 1L
  }
  sub("[[:space:]]+$", "", script_cut(lines, l1 - off, span[["col"]], l2, c2))
}

# Whether the program can make later code depend on run-time values: CALL
# SYMPUT(X/N) / CALL EXECUTE / SYMGET / RESOLVE, %SYSFUNC / %SYSCALL, or the
# automatic macro variables the steps set (&SYS..., &SQL...).  PROC SQL INTO:
# is followed variable by variable (script_defer_rt()).
script_dynamic <- function(code) {
  tok <- tryCatch(sas_lex(code), error = function(e) NULL)
  if (is.null(tok)) {
    return(TRUE)
  }
  v <- tolower(tok$value)
  any(
    tok$type == "name" &
      v %in% c("symput", "symputx", "symputn", "execute", "symget", "symgetn", "resolve")
  ) ||
    any(tok$type == "macro" & v %in% c("%sysfunc", "%qsysfunc", "%syscall")) ||
    any(tok$type == "macro_var" & grepl("^&+(sys|sql)", v))
}

# Whether a chunk of text holds a CALL EXECUTE statement.
script_has_call_execute <- function(text) {
  tok <- tryCatch(sas_lex(text), error = function(e) NULL)
  if (is.null(tok) || nrow(tok) < 3L) {
    return(FALSE)
  }
  v <- tolower(tok$value)
  k <- which(tok$type == "name" & v == "call")
  any(
    k + 2L <= nrow(tok) &
      tok$type[k + 1L] == "name" &
      v[k + 1L] == "execute" &
      tok$type[k + 2L] == "lparen"
  )
}

# sas_translate(): in a program that can depend on run-time values
# (script_dynamic()), the first chunk the macro processor changed and
# everything after it are kept as SAS text (one deferred node); when macro
# definitions or global macro variables exist by then, the whole program is
# (the script has no macro state).  TRUE: the chunk is not translated.
script_defer <- function(eng, text, line, why = NULL, from = NULL) {
  if (isTRUE(eng$deferred)) {
    return(TRUE)
  }
  ses <- eng$session$macro
  if (is.null(why)) {
    if (!isTRUE(eng$dynamic)) {
      return(FALSE)
    }
    span <- seq.int(line, line + mp_count_nl(text))
    if (!any(span %in% macro_lines_get(ses))) return(FALSE)
  }
  eng$deferred <- TRUE
  # inside an open PROC SQL block: from its PROC SQL statement; while PROC
  # DATASETS is active after a RUN group: from its PROC statement
  # (`from`: an earlier line whose macro code the chunk depends on)
  from <- min(c(line, from))
  if (isTRUE(eng$sql_open) && !is.null(eng$sql_begin_line)) {
    from <- min(from, eng$sql_begin_line)
  }
  if (!is.null(eng$dd_line)) {
    from <- min(from, eng$dd_line)
  }
  src <- eng$program$lines
  # open code before the chunk runs first; the steps that the same macro
  # invocation generated before are in the deferred text again
  script_open_code(eng, text, line, end = TRUE)
  eng$script <- Filter(function(n) n$line < from, eng$script)
  why <- why %||% "the macro code from here on depends on values known only at run time"
  eng$script <- c(
    eng$script,
    list(list(
      type = "deferred",
      line = from,
      why = why,
      sas = sub("[[:space:]]+$", "", paste(src[from:length(src)], collapse = "\n"))
    ))
  )
  TRUE
}

# sas_translate() (spec 20, D12): a chunk whose text reads a macro variable
# known only at run time (INTO:, mv_rt_read()) is kept as SAS text.  A read in
# the chunk's own open-code text keeps that chunk only: its program lines, when
# they hold the step (or global statement) alone, without macro statements;
# the data sets it may write lose their layout, so that the steps that read
# them are kept as SAS text too.  Any other read (a macro statement or a macro
# that generates text) keeps the program from there on (script_defer()).
# TRUE: the chunk is not translated.
script_defer_rt <- function(eng, text, line) {
  ses <- eng$session$macro
  if (is.null(ses$rt_vars) || isTRUE(eng$deferred)) {
    return(FALSE)
  }
  code <- isTRUE(ses$rt_touch_code)
  ses$rt_touch_code <- FALSE
  why <- "the macro code from here on depends on values known only at run time (INTO:)"
  if (isTRUE(ses$rt_touch_other)) {
    return(script_defer(eng, text, line, why = why, from = ses$rt_touch_line))
  }
  if (!code) {
    return(FALSE)
  }
  script_defer_chunk(
    eng,
    text,
    line,
    why_rest = why,
    why = "the step reads a macro variable known only at run time (INTO:)"
  )
}

# sas_translate(): chunk `text` (from program line `line`) is kept as SAS text
# alone (`why`) when its program lines hold one step (or global statement)
# without macro statements, in open code outside PROC SQL and PROC DATASETS;
# the data sets it may write lose their layout (script_forget_outputs()).
# Otherwise the program from the chunk on is kept (`why_rest`,
# script_defer()).  TRUE.
script_defer_chunk <- function(eng, text, line, why, why_rest) {
  ses <- eng$session$macro
  ok <- !length(ses$frames) && !isTRUE(eng$sql_open) && is.null(eng$dd_line)
  ct <- if (ok) chunk_lex_first(eng, text)
  if (is.null(ct) || !nrow(ct)) {
    return(script_defer(eng, text, line, why = why_rest))
  }
  src <- eng$program$lines
  first <- line + ct$line[1] - 1L
  last <- line + mp_count_nl(text)
  tok <- if (last <= length(src)) {
    tryCatch(sas_lex(paste(src[first:last], collapse = "\n")), error = function(e) NULL)
  }
  type <- if (!is.null(tok) && nrow(tok)) tolower(tok$value[1]) else ""
  if (
    is.null(tok) ||
      any(tok$type == "macro") ||
      !script_lines_alone(tok, if (type %in% c("data", "proc")) type else "global") ||
      identical(type, "proc") && identical(tolower(tok$value[2]), "sql")
  ) {
    return(script_defer(eng, text, line, why = why_rest))
  }
  script_open_code(eng, text, line)
  eng$script <- c(
    eng$script,
    list(list(
      type = "deferred",
      line = first,
      why = why,
      macro_stack = list(),
      sas = sub("[[:space:]]+$", "", paste(src[first:last], collapse = "\n"))
    ))
  )
  eng$script_upto <- max(eng$script_upto %||% 0L, last)
  eng$deferred_chunks <- TRUE
  script_forget_outputs(eng, tok, type)
  TRUE
}

# The data sets a step kept as SAS text may write (the names of its DATA
# statement and every data set name after `=`, a superset) lose their
# layout; the last of them becomes _LAST_.
script_forget_outputs <- function(eng, tok, type) {
  ses <- eng$session
  n <- nrow(tok)
  low <- tolower(tok$value)
  ref_at <- function(k) {
    if (k > n || tok$type[k] != "name") {
      return(NULL)
    }
    if (k + 2L <= n && tok$type[k + 1L] == "dot" && tok$type[k + 2L] == "name") {
      return(paste0(low[k], ".", low[k + 2L]))
    }
    low[k]
  }
  outs <- character()
  if (identical(type, "data")) {
    k <- 2L
    depth <- 0L
    while (k <= n && !(depth == 0L && tok$type[k] == "semi")) {
      if (tok$type[k] == "lparen") {
        depth <- depth + 1L
      }
      if (tok$type[k] == "rparen") {
        depth <- depth - 1L
      }
      if (depth == 0L && tok$type[k] == "name" && (k == 2L || tok$type[k - 1L] != "dot")) {
        outs <- c(outs, ref_at(k))
      }
      k <- k + 1L
    }
  }
  for (k in which(tok$type == "op" & tok$value == "=")) {
    outs <- c(outs, ref_at(k + 1L))
  }
  outs <- setdiff(unique(outs), c("_null_", "_data_", "_last_"))
  for (x in outs) {
    ses$meta[[x]] <- NULL
    if (lib_is_key(x)) eng$lib_written <- union(eng$lib_written, x)
  }
  if (identical(type, "data") && length(outs)) {
    session_set_last(ses, outs[length(outs)])
  }
  invisible()
}

script_defer_rest <- function(eng, e) {
  if (isTRUE(eng$deferred)) {
    return(invisible())
  }
  # (or a macro statement read a macro variable known only at run time)
  ses <- eng$session$macro
  rt <- isTRUE(ses$rt_touch_other) || isTRUE(ses$rt_touch_code) || isTRUE(ses$rt_let_hit)
  if (!isTRUE(eng$dynamic) && !rt) {
    resignal(e)
  }
  line <- if (!is.null(eng$script_inv)) eng$script_inv else (eng$script_upto %||% 0L) + 1L
  if (line > length(eng$program$lines)) {
    resignal(e)
  }
  script_defer(
    eng,
    "",
    line,
    why = "the macro code from here on needs values known only at run time"
  )
  invisible()
}

# sas_translate() after a PROC SQL or PROC step: a step that cannot be
# translated before that step ran (the layout of its output is known only at
# run time) is kept as SAS text with the rest of the program.
script_exec_after_sql <- function(eng, text, line) {
  n_script <- length(eng$script)
  n_steps <- length(eng$steps)
  ok <- tryCatch(
    {
      engine_exec_steps(eng, text, line)
      TRUE
    },
    sasonr_unsupported = function(e) resignal(e),
    sasonr_error = function(e) {
      if (nzchar(Sys.getenv("S20Q_DEBUG"))) {
        message("DEFER: ", conditionMessage(e))
      }
      FALSE
    }
  )
  if (!ok) {
    eng$script <- eng$script[seq_len(n_script)]
    eng$steps <- eng$steps[seq_len(n_steps)]
    script_defer_chunk(
      eng,
      text,
      line,
      why = "the step reads a data set whose layout is known only at run time",
      why_rest = "the data sets made by an earlier PROC step are known only at run time"
    )
  }
  invisible()
}

# The recorded nodes as kept in a translation; sas_script() builds the IR
# from them (a run never fails because of its script).
script_raw <- function(nodes, mode, inputs, src = character()) {
  structure(
    list(nodes = nodes, mode = mode, inputs = inputs, src = src),
    class = "sasonr_script_raw"
  )
}

# ---- the IR ------------------------------------------------------------------

script_ir <- function(nodes, mode, inputs, src = character()) {
  out <- list()
  pos <- list()
  k <- 1L
  while (k <= length(nodes)) {
    nd <- nodes[[k]]
    if (identical(nd$type, "sql_begin") || identical(nd$type, "sql")) {
      # a PROC SQL block: its statements up to QUIT (or the next step)
      parts <- character()
      first <- nd$line
      # (the program columns of its statements, when they differ from the
      # text's own, are not carried: every NOTE place there fails loud)
      moved <- FALSE
      repeat {
        parts <- c(parts, nodes[[k]]$sas)
        moved <- moved || length(nodes[[k]]$places) || !is.null(nodes[[k]]$src_col)
        last <- nodes[[k]]$line
        end <- identical(nodes[[k]]$type, "sql_end")
        k <- k + 1L
        if (end || k > length(nodes) || !nodes[[k]]$type %in% c("sql", "sql_end")) break
      }
      # a step without QUIT at the end of the program ends with it
      prog_end <- !end && k > length(nodes)
      out <- c(
        out,
        list(script_node_sql(paste(parts, collapse = "\n"), first, last, mode, moved, prog_end))
      )
      pos <- c(pos, list(list(line = as.integer(first), col = nd$col %||% 1L)))
      next
    }
    # a %INCLUDE statement: the steps of the included file follow as nodes
    if (nd$type %in% c("macro", "deferred") && script_include_only(nd$sas)) {
      k <- k + 1L
      next
    }
    node <- script_node(nd, mode)
    node$macro_stack <- nd$macro_stack %||% list()
    out <- c(out, list(node))
    # a step a macro generated starts at the invocation
    pos <- c(
      pos,
      list(list(
        line = as.integer(nd$line),
        col = if (length(node$macro_stack)) 1L else nd$col %||% 1L
      ))
    )
    k <- k + 1L
  }
  out <- script_comments(out, pos, src)
  structure(out, class = "sasonr_script", mode = mode, inputs = inputs, tidy = FALSE)
}

# Is the program text only %INCLUDE statements (whose files are inlined)?
script_include_only <- function(text) {
  text <- text %||% ""
  rest <- gsub(
    "%inc(lude)?[[:space:]]+(['\"])[^'\"]*\\2[[:space:]]*;",
    "",
    text,
    ignore.case = TRUE
  )
  !grepl("[^[:space:]]", rest) && grepl("%inc", text, ignore.case = TRUE)
}

new_script_node <- function(
  verb,
  lang,
  text,
  sas,
  lines,
  kind,
  outputs = character(),
  why = NULL,
  tidy = NULL,
  macro_stack = list()
) {
  structure(
    list(
      verb = verb,
      lang = lang,
      text = text,
      sas = sas,
      sas_lines = as.integer(lines),
      macro_stack = macro_stack,
      include = NULL,
      kind = kind,
      comments = list(),
      outputs = outputs,
      why = why,
      tidy = tidy
    ),
    class = "sasonr_script_step"
  )
}

script_lines_of <- function(line, sas) {
  seq.int(line, length.out = length(strsplit(sas, "\n", fixed = TRUE)[[1]]) %|% 1L)
}

`%|%` <- function(a, b) if (length(a) == 0L || a == 0L) b else a

# The sas_src() of a script node, and its call: with the program columns of
# its NOTE places (script_place_cols()).
script_src_of <- function(lines, stext, nd) {
  sas_src(lines, stext, col = nd$src_col %||% 1L, places = nd$places)
}

script_src_lang <- function(lines, stext, nd) sas_src_lang(script_src_of(lines, stext, nd))

# sas_src() `x` of a text whose program columns are not carried although
# they differ from its own (`moved`; a PROC SQL step written from its
# statements): every line counts as one without program text, so a NOTE
# place there fails loud (log_place_check()) instead of taking the text's
# column.
script_src_unknown <- function(x, moved) {
  if (isTRUE(moved)) {
    x$col <- 1L
    n <- max(length(x$lines), mp_count_nl(x$text) + 1L)
    first <- min(x$lines)
    last <- max(x$lines, first + n - 1L)
    x$places <- as.integer(c(first, 0L, 0L, last - first))
  }
  x
}

script_node <- function(nd, mode) {
  kind <- if (identical(mode, "trace")) "traced" else "static"
  line <- as.integer(nd$line)
  stext <- nd$sas %||% ""
  lines <- script_lines_of(line, stext)
  if (identical(nd$type, "put")) {
    lang <- rlang::call2("sas_macro_put", quote(s), nd$text, line = line)
    text <- script_text(lang)
    return(new_script_node(
      "sas_macro_put",
      lang,
      text,
      "",
      line,
      kind,
      why = "%PUT output or macro trace lines of a macro invocation"
    ))
  }
  if (identical(nd$type, "macro")) {
    lang <- rlang::call2("sas_deferred", quote(s), .sas_src = script_src_lang(lines, stext, nd))
    text <- script_text(lang)
    return(new_script_node(
      "deferred",
      lang,
      text,
      stext,
      lines,
      "deferred",
      why = "macro statements in open code"
    ))
  }
  if (identical(nd$type, "deferred")) {
    lang <- rlang::call2("sas_deferred", quote(s), .sas_src = script_src_lang(lines, stext, nd))
    text <- script_text(lang, lead = paste0("# ", nd$why, ": run by the sasonr engine"))
    return(new_script_node(
      "deferred",
      lang,
      text,
      stext,
      lines,
      if (isTRUE(nd$traced)) kind else "deferred",
      why = nd$why
    ))
  }
  if (identical(nd$type, "step_error")) {
    outs <- nd$outputs %||% character()
    lang <- if (length(outs)) {
      rlang::call2(
        "sas_step_error",
        quote(s),
        outputs = outs,
        .sas_src = script_src_lang(lines, stext, nd)
      )
    } else {
      rlang::call2("sas_step_error", quote(s), .sas_src = script_src_lang(lines, stext, nd))
    }
    return(new_script_node(
      "step_error",
      lang,
      script_text(lang),
      stext,
      lines,
      kind,
      outs,
      why = "the step stops with an ERROR"
    ))
  }
  if (identical(nd$type, "unscriptable")) {
    abort_unsupported(paste0("the script of ", nd$why), line)
  }
  if (identical(nd$type, "global")) {
    st <- script_stmts(stext)
    key <- if (length(st)) st[[1]]$key else ""
    if (identical(key, "options")) {
      lang <- rlang::call2(
        "sas_options",
        quote(s),
        st[[1]]$rest,
        .sas_src = script_src_lang(lines, stext, nd)
      )
      text <- script_text(lang)
    } else if (length(st) == 1L && grepl("^title([1-9]|10)?$", key)) {
      n <- suppressWarnings(as.integer(sub("^title", "", key)))
      if (is.na(n)) {
        n <- 1L
      }
      lang <- rlang::call2(
        "sas_title",
        quote(s),
        st[[1]]$rest,
        n = n,
        .sas_src = script_src_lang(lines, stext, nd)
      )
      # TITLE (n = 1, the default) is written without `n`
      if (n == 1L) {
        lang$n <- NULL
      }
      text <- script_text(lang)
    } else {
      lang <- rlang::call2("sas_global", quote(s), .sas_src = script_src_lang(lines, stext, nd))
      text <- script_text(lang)
    }
    return(new_script_node("global", lang, text, stext, lines, kind, why = "a global statement"))
  }
  tr <- nd$tr
  outs <- tr$outputs %||% character()
  if (identical(nd$type, "data")) {
    level <- if (isTRUE(nd$rerun)) "L3" else NULL
    form <- script_data_form(nd, tr, level, lines, stext)
    if (!is.null(form$form)) {
      f <- form$form
      lang <- rlang::call2(
        "sas_data_step",
        quote(s),
        !!!ds_form_decl_args(f),
        f$fn,
        .sas_src = script_src_lang(lines, stext, nd)
      )
      text <- script_text(lang, body = script_form_body_lines(f))
    } else {
      # a `function` call has four elements (the last one the srcref); with
      # three rlang fails to capture the call stack of a condition raised in
      # the step
      fn <- rlang::call2(
        "function",
        as.pairlist(alist(work = )),
        rlang::call2("{", !!!as.list(cg_exec(tr$exprs))),
        NULL
      )
      lang <- rlang::call2(
        "sas_data_step",
        quote(s),
        outs,
        fn,
        .sas_src = script_src_lang(lines, stext, nd),
        level = level
      )
      if (is.null(level)) {
        lang$level <- NULL
      }
      text <- script_text(
        lang,
        body = script_body_lines(tr),
        lead = if (isTRUE(nd$check)) {
          "# syntax-check mode: the step is checked, not run"
        } else {
          paste0("# a function of WORK, not of declared inputs: ", form$why)
        }
      )
    }
    why <- if (isTRUE(nd$check)) {
      "the step runs in syntax-check mode"
    } else {
      script_why_data(tr, level)
    }
    td <- if (is.null(why)) script_tidy_code(tr) else NULL
    if (is.null(why) && is.null(td)) {
      why <- "the step reads or writes WORK in a way the tidy form does not cover"
    }
    node <- new_script_node("data", lang, text, stext, lines, kind, outs, why, td$code)
    node$tidy_anchors <- td$anchors
    return(node)
  }
  name <- nd$name %||% ""
  # a PROC step of proc_api_spec: the R call of the step (proc_api.R)
  lang <- if (identical(nd$type, "proc") && !is.null(nd$step) && !length(nd$step$titles)) {
    proc_call_of_ir(nd$step, script_src_of(lines, stext, nd))
  }
  if (!is.null(lang)) {
    verb <- paste0("sas_proc_", name)
    return(new_script_node(
      verb,
      lang,
      script_text(lang),
      stext,
      lines,
      kind,
      outs,
      paste0("PROC ", toupper(name), " runs in the session")
    ))
  }
  lang <- rlang::call2("sas_proc", quote(s), .sas_src = script_src_lang(lines, stext, nd))
  text <- script_text(lang)
  new_script_node(
    "proc",
    lang,
    text,
    stext,
    lines,
    kind,
    outs,
    paste0("PROC ", toupper(name), " runs in the session")
  )
}

script_node_sql <- function(stext, first, last, mode, moved = FALSE, prog_end = FALSE) {
  st <- script_stmts(stext)
  opts <- if (length(st) && identical(st[[1]]$key, "proc")) {
    sub("^sql[[:space:]]*", "", st[[1]]$rest)
  } else {
    ""
  }
  body <- st[if (length(st) && identical(st[[1]]$key, "proc")) -1L else seq_along(st)]
  body <- Filter(function(x) !identical(x$key, "quit"), body)
  sql <- paste(vapply(body, function(x) paste0(x$text, ";"), ""), collapse = "\n")
  lines <- seq.int(first, max(first, last))
  src <- script_src_unknown(sas_src(lines, stext, end = prog_end), moved)
  # `sas_proc_step(s, sas_proc_sql(sql, options = sas_sql_options(...)))`;
  # options that sas_sql_options() does not take (or an ERROR in the PROC
  # SQL statement): the step as SAS text, in sas_proc()
  oc <- script_sql_options_call(opts)
  lang <- if (!is.null(oc)) {
    inner <- rlang::call2("sas_proc_sql", sql)
    if (!is.null(oc$call)) {
      inner$options <- oc$call
    }
    rlang::call2("sas_proc_step", quote(s), inner, .sas_src = sas_src_lang(src))
  } else {
    psrc <- sas_src(lines, paste0("proc sql", if (nzchar(opts)) " ", opts, ";\n", sql, "\nquit;"))
    rlang::call2("sas_proc", quote(s), .sas_src = sas_src_lang(script_src_unknown(psrc, moved)))
  }
  text <- script_text(lang)
  new_script_node(
    "sas_proc_sql",
    lang,
    text,
    stext,
    seq.int(first, max(first, last)),
    if (identical(mode, "trace")) "traced" else "static",
    why = "PROC SQL runs in the session"
  )
}

# The declared-input form of a DATA step node (codegen_form.R): list(form),
# or list(why) for the function of WORK.  The SAS text of the node must
# declare the same reading (sas_data_step() checks it again when it runs).
script_data_form <- function(nd, tr, level, lines, stext) {
  if (isTRUE(nd$check)) {
    return(list(why = "the step runs in syntax-check mode"))
  }
  if (!is.null(level)) {
    return(list(why = "the step ran row by row (a data error)"))
  }
  f <- tr$dsform
  if (is.null(f)) {
    return(list(why = tr$dsform_why %||% "the translation does not give the form"))
  }
  d <- ds_form_decl(f)
  ok <- tryCatch(
    {
      ds_form_check_src(
        sas_src(lines, stext),
        f$data,
        f$kind,
        ds_form_inputs(f$kind, if (f$kind == "set") d$set else d$merge),
        f$by,
        f$end,
        f$dow
      )
      TRUE
    },
    sasonr_error = function(e) FALSE
  )
  if (!ok) {
    return(list(why = "the source text of the step is not one DATA step"))
  }
  list(form = f)
}

# Why a DATA step needs the session in the tidy form (NULL: it does not).
script_why_data <- function(tr, level) {
  nm <- all.names(as.call(c(quote(`{`), as.list(cg_exec(tr$exprs)))))
  # MERGE has only a row-by-row form
  if ("sas_rt_merge_reader" %in% nm) {
    return("a MERGE step (MERGE runs row by row, L3)")
  }
  if (!is.null(level) || !tr$level %in% c("L1", "L2")) {
    return("a row-by-row (L3) step")
  }
  if (any(c(".log", ".lst") %in% nm)) {
    return("the step writes to the log or the listing (PUT, INFILE ...)")
  }
  if (any(c(".symtab", ".titles", ".meta") %in% nm)) {
    return("the step uses macro variables, titles or run-time attributes")
  }
  # a running sum of a sum statement adds in row order in double precision
  # only with collapse::fcumsum() (dplyr's cumsum() accumulates in extended
  # precision): the step keeps the code of the session
  if ("fcumsum" %in% nm) {
    return("a sum statement (a running sum exact only with collapse::fcumsum())")
  }
  NULL
}

# The tidy form of the code of a step, rewritten from the structures the
# display is rendered from (`tr$disp`, codegen_format.R) and laid out by
# cg_format(): WORK reads and writes become R variables (`sas_rt_ds(work, "a",
# keep = ...)` -> `a |> sas_rt_ds(keep = ...)`, `work$a <-` -> `a <-`), what only
# serves the log goes (sas_rt_note_read() stages, the `.at = c(line, col)`
# positions of the log NOTEs), dplyr verbs lose their prefix (so that tidylog
# can report them) and the step pipeline `.df <- src |> ...` with its output
# `out <- .df |> select(...)` becomes one pipeline.  Returns `code` and
# `anchors` (the SAS position of each mutate() column and its line in `code`,
# for the comments), NULL when the result still refers to WORK.
script_tidy_code <- function(tr) {
  items <- lapply(tr$disp, tidy_rw)
  items <- tidy_merge(items)
  run <- lapply(items, cg_lang)
  nm <- all.names(as.call(c(quote(`{`), run)))
  if (any(c("work", ".log", ".lst", ".meta", ".symtab", ".titles") %in% nm)) {
    return(NULL)
  }
  lines <- vector("list", length(items))
  anchors <- list()
  at <- 0L
  for (j in seq_along(items)) {
    it <- items[[j]]
    txt <- cg_emit(cg_backend(), it)
    ats <- tidy_mutate_at(it, tr$disp)
    ks <- tidy_anchor_lines(vapply(ats, function(a) a$name, ""), txt)
    for (i in seq_along(ats)) {
      a <- ats[[i]]
      k <- ks[i]
      if (!is.na(k)) {
        anchors[[length(anchors) + 1L]] <- c(line = a$line, col = a$col, at = at + k)
      }
    }
    lines[[j]] <- txt
    at <- at + length(txt)
  }
  list(code = paste(unlist(lines, use.names = FALSE), collapse = "\n"), anchors = anchors)
}

# The line of `txt` (laid-out code) that assigns each column of `names`
# (`  name = ...`, the first one), the only line of a one-line item, else NA.
# The assigned names are read once: a grep() per column made a step of n
# columns take time n^2.
tidy_anchor_lines <- function(names, txt) {
  lhs <- rep(NA_character_, length(txt))
  hit <- grepl("^ +[^ ]+ = ", txt)
  lhs[hit] <- sub("^ +([^ ]+) = .*$", "\\1", txt[hit])
  k <- match(names, lhs)
  if (length(txt) == 1L) {
    k[is.na(k)] <- 1L
  }
  k
}

tidy_dplyr_verbs <- c(
  "mutate",
  "select",
  "filter",
  "arrange",
  "rename",
  "summarise",
  "summarize",
  "group_by",
  "ungroup",
  "distinct",
  "transmute",
  "relocate",
  "left_join",
  "right_join",
  "inner_join",
  "full_join",
  "anti_join",
  "semi_join",
  "count",
  "slice"
)

tidy_is_work <- function(x) {
  is.call(x) && identical(x[[1]], as.name("$")) && identical(x[[2]], as.name("work"))
}

# One display structure in the tidy form; a pipeline stays a cg_pipe.
tidy_rw <- function(e) {
  if (inherits(e, "cg_pipe")) {
    st <- Filter(
      function(s) !(is.call(s) && identical(s[[1]], as.name("sas_rt_note_read"))),
      e$stages
    )
    st <- lapply(st, function(s) cg_lang(tidy_rw(s)))
    src <- tidy_rw(e$src)
    if (inherits(src, "cg_pipe")) {
      st <- c(src$stages, st)
      src <- src$src
    }
    tgt <- e$target
    if (tidy_is_work(tgt)) {
      tgt <- as.character(tgt[[3]])
    }
    if (!length(st)) {
      return(if (is.null(tgt)) src else call("<-", cg_target(tgt), src))
    }
    return(cg_pipe(src, st, tgt))
  }
  if (!is.call(e)) {
    return(e)
  }
  if (
    identical(e[[1]], as.name("sas_rt_ds")) &&
      length(e) >= 3L &&
      identical(e[[2]], as.name("work")) &&
      is.character(e[[3]])
  ) {
    a <- rlang::sym(e[[3]])
    rest <- as.list(e)[-(1:3)]
    if (!length(rest)) {
      return(a)
    }
    return(cg_pipe(
      a,
      list(as.call(c(list(as.name("sas_rt_ds")), lapply(rest, function(x) cg_lang(tidy_rw(x))))))
    ))
  }
  if (identical(e[[1]], as.name("<-")) && length(e) == 3L) {
    lhs <- if (tidy_is_work(e[[2]])) as.character(e[[2]][[3]]) else e[[2]]
    rhs <- tidy_rw(e[[3]])
    if (inherits(rhs, "cg_pipe") && is.null(rhs$target)) {
      return(cg_pipe(rhs$src, rhs$stages, lhs))
    }
    return(call("<-", cg_target(lhs), cg_lang(rhs)))
  }
  args <- as.list(e)
  if (!is.null(names(args))) {
    args <- args[names(args) != ".at"]
  }
  args <- tidy_public_op(args)
  f <- args[[1]]
  if (
    cg_is_ns(f) && identical(f[[2]], as.name("dplyr")) && as.character(f[[3]]) %in% tidy_dplyr_verbs
  ) {
    args[[1]] <- f[[3]]
  }
  for (k in seq_along(args)[-1]) {
    if (!identical(args[[k]], quote(expr = )) && !is.null(args[[k]])) {
      args[[k]] <- cg_lang(tidy_rw(args[[k]]))
    }
  }
  as.call(args)
}

# The arguments of a call (`args`, the function first): an arithmetic operator
# in its place-recording form (sas_rt_arith(a, b, "+", .gen_a = TRUE)) becomes
# the public function (sas_add(a, b)): the tidy form keeps no log places.
tidy_public_op <- function(args) {
  f <- args[[1]]
  if (!is.name(f)) {
    return(args)
  }
  f <- as.character(f)
  if (!f %in% c("sas_rt_arith", "sas_rt_div", "sas_rt_pow", "sas_rt_neg")) {
    return(args)
  }
  nm <- names(args) %||% rep("", length(args))
  ops <- args[-1][!startsWith(nm[-1], ".")]
  if (f == "sas_rt_arith") {
    op <- ops[[3]]
    if (!is.character(op) || !op %in% c("+", "-", "*")) {
      return(args)
    }
    return(c(
      list(as.name(c("+" = "sas_add", "-" = "sas_sub", "*" = "sas_mul")[[op]])),
      unname(ops[1:2])
    ))
  }
  c(list(as.name(sub("^sas_rt_", "sas_", f))), unname(ops))
}

# `.df <- src |> stages` followed by `out <- .df |> more`: one pipeline, when
# `.df` is used nowhere else (no PUT reads it).
tidy_merge <- function(items) {
  run <- lapply(items, cg_lang)
  if (sum(all.names(as.call(c(quote(`{`), run))) == ".df") != 2L) {
    return(items)
  }
  target <- function(x) {
    if (inherits(x, "cg_pipe")) {
      x$target
    } else if (is.call(x) && identical(x[[1]], as.name("<-"))) {
      x[[2]]
    }
  }
  for (k in seq_len(length(items) - 1L)) {
    a <- items[[k]]
    b <- items[[k + 1L]]
    if (!identical(cg_target(target(a) %||% ""), as.name(".df"))) {
      next
    }
    src <- if (inherits(a, "cg_pipe")) list(a$src, a$stages) else list(a[[3]], list())
    if (inherits(b, "cg_pipe") && identical(b$src, as.name(".df"))) {
      items[[k]] <- cg_pipe(src[[1]], c(src[[2]], b$stages), b$target)
    } else if (
      is.call(b) && identical(b[[1]], as.name("<-")) && identical(b[[3]], as.name(".df"))
    ) {
      items[[k]] <- if (length(src[[2]])) {
        cg_pipe(src[[1]], src[[2]], b[[2]])
      } else {
        call("<-", b[[2]], src[[1]])
      }
    } else {
      next
    }
    items[[k + 1L]] <- NULL
    break
  }
  items
}

# The mutate() columns of a tidy item that carry SAS positions: list of
# (name, line, col) from the `.at` arguments of the display structures.
tidy_mutate_at <- function(it, disp) {
  if (!inherits(it, "cg_pipe")) {
    return(list())
  }
  cols <- unlist(lapply(it$stages, function(s) {
    if (is.call(s) && identical(s[[1]], as.name("mutate"))) names(as.list(s))[-1]
  }))
  if (!length(cols)) {
    return(list())
  }
  out <- list()
  walk <- function(x, col) {
    if (inherits(x, "cg_pipe")) {
      walk(x$src, col)
      for (s in x$stages) {
        walk(s, col)
      }
      return()
    }
    if (!is.call(x)) {
      return()
    }
    a <- as.list(x)
    nm <- names(a) %||% rep("", length(a))
    mut <- (cg_is_ns(a[[1]]) || is.name(a[[1]])) &&
      identical(sub("^dplyr::", "", paste(deparse(a[[1]]), collapse = "")), "mutate")
    for (k in seq_along(a)[-1]) {
      c2 <- if (mut && nzchar(nm[k])) nm[k] else col
      if (nm[k] == ".at" && is.call(a[[k]]) && !is.null(col) && col %in% cols) {
        v <- as.integer(as.list(a[[k]])[-1])
        if (length(v) == 2L && !anyNA(v)) {
          out[[length(out) + 1L]] <<- list(name = col, line = v[1], col = v[2])
        }
      } else if (!identical(a[[k]], quote(expr = ))) {
        walk(a[[k]], c2)
      }
    }
  }
  for (d in disp) {
    walk(d, NULL)
  }
  out
}

# The statements of SAS text (split at the semicolon tokens): `key` (the
# first word, lower case), `rest` (the text after it) and `text`.
script_stmts <- function(stext) {
  tok <- sas_lex(stext)
  lines <- strsplit(stext, "\n", fixed = TRUE)[[1]]
  if (!length(lines)) {
    lines <- ""
  }
  out <- list()
  start <- 1L
  for (i in seq_len(nrow(tok))) {
    if (!identical(tok$type[i], "semi")) {
      next
    }
    if (i > start) {
      text <- script_cut(lines, tok$line[start], tok$col[start], tok$line[i], tok$col[i])
      key <- tolower(tok$value[start])
      rest <- if (i > start + 1L) {
        script_cut(lines, tok$line[start + 1L], tok$col[start + 1L], tok$line[i], tok$col[i])
      } else {
        ""
      }
      out <- c(
        out,
        list(list(
          key = key,
          rest = sub("[[:space:]]+$", "", rest),
          text = sub("[[:space:]]+$", "", text),
          line = as.integer(tok$line[start])
        ))
      )
    }
    start <- i + 1L
  }
  out
}

# R literals: a string, a raw string for SAS text.
r_str <- function(x) encodeString(x, quote = "\"")
r_raw <- function(x) {
  d <- ""
  while (grepl(paste0(")", d, "\""), x, fixed = TRUE)) {
    d <- paste0(d, "-")
  }
  paste0("r\"", d, "(", x, ")", d, "\"")
}

# ---- rendering ---------------------------------------------------------------

#' The translation of a SAS program as an R script
#'
#' `sas_script()` turns the result of [sas_translate()] (the translation of
#' the program, before it runs) or of [sas_run()] (the trace of that run: the
#' code that ran) into a script: one call of a step verb per SAS step
#' ([sas_data_step()], [sas_proc_sort()], [sas_proc_step()] (with
#' [sas_proc_sql()] for PROC SQL), [sas_proc()], [sas_options()], [sas_title()],
#' [sas_global()], [sas_deferred()]), each running its step in a session
#' created by [sas_session()]. Printing the object writes the script;
#' `as.character()` gives its lines.
#'
#' Each DATA step is written as the R code sasonr generated for it, unchanged,
#' inside `sas_data_step()`. A PROC SORT or PROC MEANS step shows only the
#' options and statements the program gave; a PROC SQL step shows its SQL text
#' and its options; other PROC steps keep
#' their SAS text. In a translation, macro code whose result depends on values
#' known only at run time (CALL SYMPUT, PROC SQL INTO:, `%SYSFUNC`, automatic
#' macro variables) is kept as SAS text in `sas_deferred()`, which runs it
#' through the macro processor; a trace has no such steps, but it is valid for
#' the data of that run only.
#'
#' SAS comments (`/* ... */` and `* ... ;`) are kept as R comment lines: a
#' comment on the line where a statement ends belongs to that statement, any
#' other comment to the next statement. Comments of the first statement of a
#' step go above the step verb; comments of a later statement of a DATA step
#' go above the line of the generated code for that statement, or above the
#' step when there is no such line. Macro comments (`%* ... ;`) and comments
#' in macro definitions or in code a macro generates are not copied.
#'
#' With `tidy = TRUE` the script has no session where it does not need one:
#' DATA steps that run vectorised (levels L1 and L2) read and
#' write R variables (`adsl <- dm |> mutate(...)`), and the script starts with
#' `library(dplyr)` and `library(tidylog)` (tidylog then reports what each verb
#' did; see [sasonr_tidy_log()]). The other steps (row loops, PUT or INFILE,
#' macro variables, user formats, PROC steps, PROC SQL, global statements) run in
#' a session block with a comment that says why; the data sets go into the
#' session with [sas_work_add()] and come back with
#' `sas_work(s, trim = FALSE)`. The values are the same, but data sets made by
#' the tidy steps carry no labels or formats into later session steps.
#'
#' @param x A `sasonr_translation` ([sas_translate()]) or a `sasonr_result`
#'   ([sas_run()]).
#' @param tidy `FALSE` (one session for the whole script) or `TRUE` (see
#'   Details).
#' @return A `sasonr_script`: a list of step nodes, each with `verb`, `lang`
#'   (the call that runs the step), `text` (its R text), `sas` (the SAS text),
#'   `sas_lines` (its SAS lines), `macro_stack` (empty list), `include` (NULL),
#'   `kind` (`"static"`, `"deferred"` or `"traced"`) and `comments` (the SAS
#'   comments of the step: `lines` (the R comment lines), `line`, `position`
#'   (`"leading"` or `"trailing"`) and `place` (`"step"`: above the step verb,
#'   `"body"`: above the line of the generated code of the statement,
#'   `"after"`: below the last step)).
#' @examples
#' tr <- sas_translate(
#'   "
#' data b;
#'   set a;
#'   y = x * 2;
#' run;
#' proc sort data=b; by descending y; run;
#' ",
#'   work = list(a = data.frame(x = c(1, 3, 2)))
#' )
#' sas_script(tr)
#' sas_script(tr, tidy = TRUE)
#' @export
sas_script <- function(x, tidy = FALSE) {
  tr <- if (inherits(x, "sasonr_result")) x$translation else x
  if (!inherits(tr, "sasonr_translation") || is.null(tr$script)) {
    rlang::abort(
      "`x` must be the result of `sas_translate()` or `sas_run()`.",
      class = "sasonr_error"
    )
  }
  raw <- tr$script
  ir <- script_ir(raw$nodes, raw$mode, raw$inputs, raw$src %||% character())
  attr(ir, "tidy") <- isTRUE(tidy)
  ir
}

#' @export
format.sasonr_script <- function(x, ...) {
  mode <- attr(x, "mode")
  inputs <- attr(x, "inputs") %||% character()
  head <- if (identical(mode, "trace")) {
    c(
      "# Trace of this run of the SAS program, written by sasonr: the code that ran.",
      "# It is valid for the data of this run (macro code was resolved at run time)."
    )
  } else {
    "# Translation of the SAS program, written by sasonr."
  }
  wl <- paste0("list(", paste0(inputs, " = ", inputs, collapse = ", "), ")")
  if (!isTRUE(attr(x, "tidy"))) {
    body <- vapply(x, `[[`, "", "text")
    out <- c(
      head,
      "library(sasonr)",
      "",
      paste0("s <- sas_session(", if (length(inputs)) paste0("work = ", wl), ")"),
      "",
      paste0(body, "\n")
    )
    return(unlist(strsplit(paste(out, collapse = "\n"), "\n", fixed = TRUE)))
  }
  out <- c(
    head,
    "# Tidy form: steps that need a sasonr session run in a session block.",
    "library(sasonr)",
    "library(dplyr)",
    "library(tidylog)",
    ""
  )
  for (nm in inputs) {
    rn <- r_name(nm)
    out <- c(
      out,
      paste0(
        rn,
        " <- sas_work(sas_session(work = list(",
        rn,
        " = ",
        rn,
        ")), trim = FALSE)$",
        rn,
        " |> rename_with(tolower)",
        "  # SAS character values"
      )
    )
  }
  fresh <- inputs
  has_s <- FALSE
  k <- 1L
  fmt <- FALSE
  while (k <= length(x)) {
    nd <- x[[k]]
    # user formats and OPTIONS MISSING= live in the session: later steps stay there
    if (script_session_from(nd)) {
      fmt <- TRUE
    }
    if (fmt) {
      x[[k]]$tidy <- NULL
    }
    if (fmt && is.null(nd$why)) {
      x[[k]]$why <- "the step can use user formats or OPTIONS MISSING= of the session"
    }
    nd <- x[[k]]
    if (!is.null(nd$tidy)) {
      above <- unlist(lapply(nd$comments, function(c) if (identical(c$place, "step")) c$lines))
      out <- c(out, above, paste0("# ", script_tidy_title(nd)), nd$tidy, "")
      fresh <- union(fresh, nd$outputs)
      k <- k + 1L
      next
    }
    block <- list()
    while (k <= length(x) && (is.null(x[[k]]$tidy) || fmt)) {
      if (script_session_from(x[[k]])) {
        fmt <- TRUE
      }
      if (fmt && !is.null(x[[k]]$tidy)) {
        x[[k]]$why <- "the step can use user formats or OPTIONS MISSING= of the session"
      }
      block <- c(block, list(x[[k]]))
      k <- k + 1L
    }
    why <- unique(vapply(block, function(b) b$why %||% "it runs in the session", ""))
    out <- c(out, paste0("# In a sasonr session: ", paste(why, collapse = "; ")))
    push <- if (length(fresh)) {
      paste0("list(", paste0(r_name(fresh), " = ", r_name(fresh), collapse = ", "), ")")
    } else {
      NULL
    }
    # the session is `.s` here: a data set can be called `s`
    if (!has_s) {
      out <- c(out, paste0(".s <- sas_session(", if (!is.null(push)) paste0("work = ", push), ")"))
      has_s <- TRUE
    } else if (!is.null(push)) {
      out <- c(out, paste0("sas_work_add(.s, ", push, ", attrs = \"columns\")"))
    }
    out <- c(
      out,
      gsub("(^|\n)s [|]>", "\\1.s |>", vapply(block, `[[`, "", "text")),
      "list2env(lapply(sas_work(.s, trim = FALSE), rename_with, tolower), environment())",
      ""
    )
    fresh <- character()
  }
  unlist(strsplit(paste(out, collapse = "\n"), "\n", fixed = TRUE))
}

# A node after which the steps of the tidy form stay in the session: PROC
# FORMAT (user formats) and an OPTIONS statement with MISSING= (the text of
# missing values, miss_text()).
script_session_from <- function(nd) {
  t <- tolower(nd$sas %||% "")
  (identical(nd$verb, "proc") && grepl("^proc[[:space:]]+format\\b", t)) ||
    grepl("^[[:space:]]*options?\\b[^;]*\\bmissing[[:space:]]*=", t)
}

script_tidy_title <- function(nd) {
  first <- strsplit(nd$sas, "\n", fixed = TRUE)[[1]][1]
  paste0(substr(first, 1L, 70L), "  (SAS line ", nd$sas_lines[1], ")")
}

#' @export
print.sasonr_script <- function(x, ...) {
  cat(format(x), sep = "\n")
  invisible(x)
}

#' @export
as.character.sasonr_script <- function(x, ...) format(x)

#' @export
`[.sasonr_script` <- function(x, i) {
  structure(
    unclass(x)[i],
    class = "sasonr_script",
    mode = attr(x, "mode"),
    inputs = attr(x, "inputs"),
    tidy = attr(x, "tidy")
  )
}

# ---- the step verbs ------------------------------------------------------------

# Submit the program text to `session` as one submission: with `macro = FALSE` straight
# to the executor (the text is already macro-expanded), else through the
# macro processor.  `override`: the code a DATA step runs (sas_data_step();
# `form`: the procedure form of data_step_form.R, run as vectorised code;
# `echo = FALSE`: the text is not the user's (a step of the form written
# without `.sas_src`): no source echo, messages without places).
# Syntax-check mode carries over from the verb before (session$check_mode).
# `expect_error`: the text must stop with an ERROR that leaves these data sets
# in WORK (sas_step_error()), under the batch error handling.
script_submit <- function(
  session,
  text,
  line = 1L,
  macro = FALSE,
  override = NULL,
  level = "auto",
  step = NULL,
  expect_error = NULL,
  sql = FALSE,
  proc_form = NULL,
  form = FALSE,
  echo = TRUE,
  src = NULL
) {
  check_session(session)
  if (!rlang::is_string(text)) {
    rlang::abort("The SAS text must be a single string.", class = "sasonr_error")
  }
  line <- vctrs::vec_cast(line, integer())
  session_enter(session)
  on.exit(session_leave(session), add = TRUE)
  # the step of sas_proc_step(): its procedure form computes it (sas_rt_proc())
  session$rt$proc_form <- proc_form
  on.exit(session$rt$proc_form <- NULL, add = TRUE)
  eng <- new_engine(session, level, execute = TRUE)
  on_error <- getOption("sasonr.on_error", "sas")[1]
  eng$on_error <- if (is.null(expect_error)) {
    rlang::arg_match(on_error, c("sas", "abort"))
  } else {
    "sas"
  }
  eng$status <- "ok"
  eng$override <- override
  eng$override_form <- isTRUE(form)
  cm <- session$check_mode
  eng$syntax_check <- isTRUE(cm$on)
  eng$sc_pending <- isTRUE(cm$pending)
  eng$sc_pending_what <- cm$pending_what
  # a step built from R arguments (proc_api.R): run instead of parsing `text`
  if (!is.null(step)) {
    eng$prog_override <- structure(list(steps = list(step)), class = "sasonr_program")
  }
  old <- .active$session
  on.exit(sas_rt_active(old), add = TRUE)
  sas_rt_active(session)
  on.exit(log_approx_close(eng), add = TRUE)
  on.exit(engine_flush(eng), add = TRUE)
  full <- paste0(strrep("\n", line - 1L), text)
  log_program(eng, full)
  if (!echo) {
    log_program_placeless(eng)
  }
  # the source echo starts at the step's first line
  if (line > 1L) {
    log_source_skip(eng, seq_len(line - 1L))
  }
  if (macro) {
    script_place_src(session, text, line, NULL)
    msrc <- mp_src(full, line_of = TRUE)
    # a text that starts after other text on its first program line: the
    # program columns of that line (the NOTE places, log_place_check())
    if ((src$col %||% 1L) > 1L) {
      first <- msrc$line_of == line
      msrc$col_of[first] <- msrc$col_of[first] + src$col - 1L
    }
    sink <- code_sink(session$macro)
    tryCatch(
      {
        mp_scan(msrc, session$macro, sink, mode = "code")
        sink$finish()
      },
      sasonr_syntax_error = function(e) macro_error_unsupported(e),
      sasonr_runtime_error = function(e) macro_error_unsupported(e)
    )
  } else {
    session$rt$macro_lines <- integer()
    script_place_src(session, text, line, src)
    # PROC SQL runs each statement as soon as it is complete (as the macro
    # processor passes it on, code_sink()): an ERROR in one statement leaves
    # the next ones and QUIT to run
    chunks <- if (sql) script_sql_chunks(text, line) else list(list(text = text, line = line))
    for (k in seq_along(chunks)) {
      eng$chunk_no <- k
      engine_exec(eng, chunks[[k]]$text, chunks[[k]]$line)
    }
  }
  # (also when the checks below fail: WORK and the mode have changed)
  session$check_mode <- list(
    on = isTRUE(eng$syntax_check),
    pending = isTRUE(eng$sc_pending),
    pending_what = eng$sc_pending_what
  )
  if (!is.null(expect_error)) {
    # the steps of this text that stopped (err_step_stopped())
    evs <- eng$step_errors
    if (!length(evs)) {
      rlang::abort("The step of `.sas_src` did not stop with an ERROR.", class = "sasonr_error")
    }
    got <- unique(unlist(lapply(evs, `[[`, "outputs")))
    if (!setequal(got, expect_error)) {
      rlang::abort(
        c(
          "`outputs` are not the data sets the stopped step leaves in WORK.",
          i = paste0(
            "The step leaves: ",
            if (length(got)) paste(toupper(got), collapse = ", ") else "none",
            "."
          )
        ),
        class = "sasonr_error"
      )
    }
  }
  # the log page headers of the submission (log_paging.R)
  log_page_finish(eng)
  log_approx_close(eng)
  invisible(session)
}

# The statements of a PROC SQL step as chunks: each ends at its semicolon,
# the next starts right after it; list(text, line).
script_sql_chunks <- function(text, line) {
  tok <- tryCatch(sas_lex(text), error = function(e) NULL)
  if (is.null(tok)) {
    return(list(list(text = text, line = line)))
  }
  semi <- which(tok$type == "semi")
  lines <- strsplit(text, "\n", fixed = TRUE)[[1]]
  start <- c(0L, cumsum(nchar(lines) + 1L))
  ends <- start[tok$line[semi]] + tok$col[semi]
  ends <- unique(c(ends[ends < nchar(text)], nchar(text)))
  from <- c(1L, utils::head(ends, -1L) + 1L)
  lapply(seq_along(ends), function(k) {
    list(
      text = substr(text, from[k], ends[k]),
      line = line + mp_count_nl(substr(text, 1L, from[k] - 1L))
    )
  })
}

#' Run one SAS step in a session
#'
#' The verbs of a script written by [sas_script()]. Each takes a session from
#' [sas_session()], runs one step in it as [sas_run()] does (the log, the
#' listing, WORK and the macro variables of the session change), and returns
#' the session invisibly, so the calls can be chained with `|>`.
#'
#' * `sas_data_step()` runs the R code of `fn` (the code sasonr generated for
#'   the DATA step of `.sas_src`) in place of its translation; the SAS text
#'   gives the variable attributes of the output data sets and the log. When
#'   vectorised code meets a data error the step is run again row by row from
#'   its SAS text, as in [sas_run()].
#' * The PROC verbs ([sas_proc_sort()] and the others) take R arguments
#'   (their own page, [sas_proc_verbs]); PROC MEANS, SUMMARY, UNIVARIATE, FREQ,
#'   TABULATE, COMPARE, CONTENTS, TRANSPOSE, RANK, PRINT and FORMAT steps are
#'   [sas_proc_step()] with the call of the procedure form
#'   ([sas_proc_means()], [sas_proc_univariate()], [sas_proc_freq()],
#'   [sas_proc_tabulate()], [sas_proc_compare()], [sas_proc_contents()],
#'   [sas_proc_transpose()], [sas_proc_rank()], [sas_proc_print()],
#'   [sas_proc_format()]); a
#'   PROC SQL step is `sas_proc_step()` with [sas_proc_sql()].
#' * `sas_macro_put()`: in the trace of a run, the log lines a macro invocation
#'   wrote while it was expanded (outside its steps): %PUT output and the
#'   MLOGIC, MPRINT and SYMBOLGEN lines.
#' * `sas_proc()`: a PROC step whose R call the translation does not write,
#'   as its source (a PROC SQL step runs each statement as soon as it is
#'   complete, as in a program).
#' * `sas_options()`, `sas_title()`, `sas_global()`: global statements
#'   (`sas_global()` from its source).
#' * `sas_deferred()`: source with macro code, run through the macro
#'   processor (code that depends on values known only at run time).
#' * `sas_step_error()`: a step (or global statement) that stops with an
#'   ERROR, as its source: its text does not parse or does not compile, so
#'   it has no R call. It writes the ERROR messages, starts syntax-check mode
#'   where the step does, and leaves the data sets of `outputs` in WORK: a new
#'   one with 0 observations (its variables as the step compiled them), one
#'   that already exists as it was. It runs with the batch error handling
#'   whatever `options(sasonr.on_error)` says. The call fails when the source
#'   does not stop with an ERROR, or leaves other data sets; a PROC SQL step
#'   is not taken (an ERROR in one of its statements does not stop it; use
#'   `sas_proc_step(s, sas_proc_sql(sql))`).
#'
#' A script is one program: syntax-check mode, once started, carries over
#' from one verb to the next in the session, so the steps after an ERROR are
#' checked but not run, as in [sas_run()]. A printed script marks such a
#' DATA step with a comment. A [sas_run()] on the session is a program of its
#' own: it starts outside syntax-check mode, and so do the verbs after it.
#'
#' @param session A session from [sas_session()].
#' @param data The output data sets of the DATA step (for the reader; the SAS
#'   text names them).
#' @param fn A function of `work` whose body is the code of the step.
#' @param .sas_src The SAS source of the step or statement, [sas_src()]: its
#'   program lines and text (required for `sas_data_step()` with a function
#'   of `work`, for `sas_proc()`,
#'   `sas_global()`, `sas_deferred()` and `sas_step_error()`; for the others
#'   it gives the line numbers of the log).
#' @param level `NULL` (the level of the translation) or `"L3"` (the step ran
#'   row by row).
#' @param set,merge,by,end,dow The procedure form of the DATA step (its
#'   declared inputs): the data sets of its SET or MERGE statement (names or
#'   [sas_dataset()]), its BY variables, the END= variable of SET, and
#'   `dow = TRUE` for a DO UNTIL (LAST.x) loop around SET and BY (one output
#'   row per BY group). With them `fn` is a function of one data frame that
#'   ends with `sas_step()` ([sas_step_stages], [sas_data_output()]). In the
#'   form, `.sas_src` is optional: without it the step writes its log
#'   messages without line, column and source echo, and a data error is
#'   reported by its NOTE and an R warning (class `sasonr_data_error`)
#'   instead of the values of the variables.
#'
#'   **Character values keep their trailing blanks** in the function (a
#'   variable of length 8 holds `"AB      "`): compare them with [sas_eq()],
#'   not `==`, which counts the blanks (a warning says so when the function
#'   uses `==` or `!=` on a character column).
#'
#'   Without `.sas_src` the output columns are the input variables, then the
#'   new ones in the order the function makes them; a LENGTH or other
#'   statement placed before SET in the SAS program, which puts new variables
#'   first, cannot be written that way.
#'
#'   With `dow = TRUE` the function computes the values of each BY group
#'   (`dplyr::summarise(.by = )`); the other variables take the values of
#'   the last row of the group. Written by hand outside a step, the same
#'   result is `dplyr::mutate(.by = ) |> dplyr::slice_tail(n = 1, by = c(...))`.
#'
#'   [sas_script()] writes a DATA step in this form when it reads one data
#'   set with SET, or several with MERGE and BY, in one statement at its top
#'   (or in a DOW loop), and runs as whole vectors; [sas_run()] runs the same
#'   function. Such a function is the translation of `.sas_src`: it reads the
#'   variables by their lower-case names and its log messages carry their
#'   places. Edited, it runs as a function written by hand: display names,
#'   messages without places, never a re-run from `.sas_src`.
#' @param options Options of the OPTIONS statement as SAS text.
#' @param title The text of a TITLE statement (quoted SAS strings).
#' @param n The title line (`TITLEn`).
#' @param text The lines a macro invocation wrote with %PUT.
#' @param line The program line of the macro invocation.
#' @param outputs The names of the data sets the stopped step leaves in WORK
#'   (`character()`: none).
#' @return The session, invisibly.
#' @examples
#' s <- sas_session(work = list(a = data.frame(x = c(2, 1, 3))))
#' s |> sas_proc_sort(data = "a", out = "b", by = desc(x))
#' s |>
#'   sas_proc_step(sas_proc_means(
#'     data = "b",
#'     options = sas_means_options(noprint = TRUE),
#'     var = x,
#'     output = sas_stats_output(out = "m", mean = xm)
#'   ))
#' sas_work(s)$m
#' # a step that stops with an ERROR: B2 is left with 0 observations, and the
#' # step after it is checked but not run
#' s |> sas_step_error(outputs = "b2", .sas_src = sas_src(1L, "data b2; set a; y = ; run;"))
#' s |> sas_proc_sort(data = "a", out = "c", by = x)
#' nrow(sas_work(s)$c)
#' @name sas_step_verbs
NULL

#' @rdname sas_step_verbs
#' @export
sas_data_step <- function(
  session,
  data,
  fn,
  .sas_src = NULL,
  level = NULL,
  set = NULL,
  merge = NULL,
  by = NULL,
  end = NULL,
  dow = FALSE
) {
  # the procedure form (data_step_form.R): the inputs declared, the function
  # computes the step on one data frame
  if (!is.null(set) || !is.null(merge)) {
    if (!is.null(level)) {
      rlang::abort("`level` is not used with `set` or `merge`.", class = "sasonr_error")
    }
    if (!is.character(data)) {
      rlang::abort("`data` must be a character vector.", class = "sasonr_error")
    }
    by <- ds_form_by(rlang::enexpr(by))
    check_session(session)
    p <- ds_form_plan(session, data, fn, .sas_src, set, merge, by, end, dow)
    return(script_submit(
      session,
      p$text,
      p$line,
      override = p$code,
      form = TRUE,
      echo = p$echo,
      src = p$src
    ))
  }
  if (!is.null(rlang::enexpr(by)) || !is.null(end) || !isFALSE(dow)) {
    rlang::abort("`by`, `end` and `dow` go with `set` or `merge`.", class = "sasonr_error")
  }
  if (!is.function(fn)) {
    rlang::abort("`fn` must be a function of `work`.", class = "sasonr_error")
  }
  # the SAS text gives the variable attributes of the outputs and the log
  if (!inherits(.sas_src, "sas_src")) {
    rlang::abort(
      "`.sas_src` must come from `sas_src()` (the source of the DATA step).",
      class = "sasonr_error"
    )
  }
  if (!is.character(data)) {
    rlang::abort("`data` must be a character vector.", class = "sasonr_error")
  }
  b <- body(fn)
  exprs <- if (is.call(b) && identical(b[[1]], as.name("{"))) as.list(b)[-1] else list(b)
  level <- if (is.null(level)) "auto" else rlang::arg_match(level, "L3")
  script_submit(
    session,
    .sas_src$text,
    .sas_src$lines[1],
    override = exprs,
    level = level,
    src = .sas_src
  )
}

#' PROC SORT, DATASETS and other procedures as R calls
#'
#' Run a PROC SORT, DATASETS, APPEND or DELETE step in a session from R arguments; the log,
#' the listing and WORK of the session change as with [sas_run()]. These are
#' the calls [sas_script()] writes for these steps, and the calls
#' [sas_run()] itself runs for them.
#'
#' Options of the PROC statement are arguments: `data` and `out` name data
#' sets (`"adsl"`, `"lib.adsl"`; with data set options built by
#' [sas_dataset()]: `sas_dataset("adsl", where = sas_expr("age > 30"))`);
#' switches are `TRUE` (`nodupkey = TRUE`); valued options are strings or
#' numbers.
#'
#' Each statement is an argument named after it, in the order of the step
#' (a statement given twice is two arguments): variable names
#' (`by = c(usubjid, desc(age))`, `var = c(a, b)`), or the statement's SAS
#' text as strings (`by = c("usubjid", "descending age")`, `var = "x1-x5"`,
#' `format = "aval 8.2"`); a WHERE condition is built by [sas_expr()]
#' (`where = sas_expr("age > 30")`). A vector held in a variable
#' is injected with `!!`.
#'
#' @param session A session from [sas_session()].
#' @param data,out The input and output data sets (`out` for PROC SORT only;
#'   without it PROC SORT sorts `data` in place).
#' @param ... Switches and valued options of the PROC statement, and the
#'   statements. PROC SORT: `nodupkey`, `noduprecs`, `equals`, `noequals`, `force`,
#'   `tagsort`, `threads`, `nothreads`, `overwrite`; statements `by`
#'   (required) and `where`. PROC MEANS, SUMMARY, UNIVARIATE, FREQ,
#'   TABULATE, COMPARE, CONTENTS, TRANSPOSE, RANK and PRINT: see
#'   [sas_proc_step()], [sas_proc_means()], [sas_proc_univariate()],
#'   [sas_proc_freq()], [sas_proc_tabulate()], [sas_proc_compare()],
#'   [sas_proc_contents()], [sas_proc_transpose()], [sas_proc_rank()] and
#'   [sas_proc_print()].
#'   PROC APPEND: `base`, `data`, `force`, `nowarn`. PROC DELETE: `data`,
#'   one data set or several (`data = c("a", "b")`). PROC DATASETS:
#'   `library` (WORK), `nolist`, `nodetails`, `details`, `kill`, `noprint`,
#'   `nowarn`, `force`; statements `delete`, `change`, `modify`, `format`,
#'   `informat`, `label`, `rename`, `attrib`, `contents`, `append`, in the
#'   order of the step (`modify = "a"` before the statements that change
#'   data set `a`). PROC FORMAT: see [sas_proc_format()] (the step is
#'   `sas_proc_step(s, sas_proc_format(...))`). The FORMAT statement takes a named vector
#'   (`format = c(aval = "8.2")`). A statement value held in a variable is
#'   injected with `!!`. Any other argument fails.
#' @param base The BASE= data set of PROC APPEND (a name).
#' @param .sas_src The SAS source of the step, [sas_src()]: the source echo
#'   and line numbers of the log. Without it the log echoes a SAS form of the
#'   call from line 1.
#' @return The session, invisibly.
#' @examples
#' s <- sas_session(work = list(a = data.frame(id = c(2, 1, 3), x = c(5, NA, 7))))
#' s |> sas_proc_sort(data = "a", out = "b", by = desc(id))
#' sas_work(s)$b
#' s |>
#'   sas_proc_step(sas_proc_print(
#'     data = "b",
#'     options = sas_print_options(noobs = TRUE),
#'     var = c(id, x),
#'     where = sas_expr("id > 1")
#'   ))
#' cat(sas_listing(s), sep = "\n")
#' @name sas_proc_verbs
NULL

#' @rdname sas_proc_verbs
#' @export
sas_proc_sort <- function(session, data = NULL, out = NULL, ..., .sas_src = NULL) {
  dots <- rlang::enexprs(...)
  proc_verb_args("sort", session, list(data = data, out = out), dots, parent.frame(), .sas_src)
}

# The verb of a procedure: the IR from the arguments, run in the session.
proc_verb_run <- function(name, session, opts, stmts, .sas_src) {
  if (!is.null(.sas_src) && !inherits(.sas_src, "sas_src")) {
    rlang::abort("`.sas_src` must come from `sas_src()`.", class = "sasonr_error")
  }
  line <- if (is.null(.sas_src)) 1L else .sas_src$lines[1]
  step <- proc_ir_of_args(name, opts, stmts, line)
  proc_step_submit(name, session, step, .sas_src)
}

# Run the IR of a step in the session.  `.sas_src`: its source (checked to be
# the same step, which then runs as parsed from it); `form_call`: the call of
# a procedure form (sas_proc_step()), which then computes the step.
proc_step_submit <- function(name, session, step, .sas_src, form_call = NULL) {
  line <- if (is.null(.sas_src)) 1L else .sas_src$lines[1]
  step$span <- proc_text_span(line)
  text <- if (is.null(.sas_src)) proc_step_text(step) else .sas_src$text
  if (!is.null(.sas_src)) {
    # the source must be the step of the arguments; it then runs as parsed
    # from the source (the line numbers of its parts, for the messages)
    # a later RUN group of PROC DATASETS: its source has no PROC statement;
    # it runs with the options of the call (engine_datasets_open())
    dd_open <- if (identical(name, "datasets") && !script_starts_proc(text)) {
      list(options = step$options, opt_text = step$opt_text)
    }
    prog <- parse_program(lex_tokens(text, line), resolved = TRUE, dd_open = dd_open)
    src <- if (length(prog$steps) == 1L) prog$steps[[1]]
    if (is.null(src) || !identical(proc_ir_core(src), proc_ir_core(step))) {
      rlang::abort(
        paste0("`.sas_src` of `sas_proc_", name, "()` is not the step of its arguments."),
        class = "sasonr_error"
      )
    }
    step <- src
  }
  form <- if (!is.null(form_call)) list(step = step, call = form_call)
  script_submit(session, text, line, step = step, proc_form = form, src = .sas_src)
}

# Whether a step source starts with a PROC statement (after null statements).
script_starts_proc <- function(text) {
  tok <- tryCatch(sas_lex(text), error = function(e) NULL)
  if (is.null(tok)) {
    return(TRUE)
  }
  tok <- tok[tok$type != "semi", , drop = FALSE]
  nrow(tok) > 0L && tok$type[1] == "name" && tolower(tok$value[1]) == "proc"
}

# The arguments of a verb: options are evaluated, statements kept as
# expressions (names, desc(), strings).
proc_verb_args <- function(name, session, opts, dots, env, .sas_src) {
  sp <- proc_api_spec[[name]]
  # SAS syntax in a plain string (a plain string is a name or a value)
  plain_syntax <- (is.character(dots$where) && !inherits(dots$where, "sas_stmt_text")) ||
    any(vapply(
      opts,
      function(v) {
        rlang::is_string(v) && !inherits(v, "sas_stmt_text") && grepl("(", v, fixed = TRUE)
      },
      NA
    ))
  if (plain_syntax) {
    rlang::abort(
      c(
        "A WHERE condition or data set options in a plain string.",
        i = "Use `sas_expr()` for WHERE and `sas_dataset()` for data set options."
      ),
      class = "sasonr_error"
    )
  }
  if (length(dots) && (is.null(names(dots)) || any(!nzchar(names(dots))))) {
    rlang::abort(
      paste0("Every argument of `sas_proc_", name, "()` must be named."),
      class = "sasonr_error"
    )
  }
  is_stmt <- names(dots) %in% sp$stmts
  # `stats` is a list of names, like a statement
  ev <- dots[!is_stmt]
  ev[names(ev) != "stats"] <- lapply(ev[names(ev) != "stats"], eval, envir = env)
  opts <- c(Filter(Negate(is.null), opts), ev)
  if (name == "sort" && sum(names(dots) == "by") != 1L) {
    rlang::abort("`sas_proc_sort()` needs one `by` argument.", class = "sasonr_error")
  }
  proc_verb_run(name, session, opts, dots[is_stmt], .sas_src)
}

#' A PROC step in a session
#'
#' Runs one PROC step in a session from the call of its procedure form: the
#' log, the listing, WORK and the macro variables of the session change as
#' with [sas_run()]. This is the call [sas_script()] writes for PROC MEANS,
#' SUMMARY, UNIVARIATE, FREQ, TABULATE, COMPARE, CONTENTS, TRANSPOSE, RANK, PRINT, FORMAT and SQL steps; for
#' all but SQL it is also the call [sas_run()] itself runs. For PROC FORMAT the step adds the
#' formats of [sas_proc_format()] to the format catalog of the session. For
#' PROC SQL ([sas_proc_sql()]) the statements read and write the WORK library
#' of the session, `INTO :` sets macro variables of the session, and the log
#' and the reports go to the session.
#'
#' `call` is a call of a procedure form such as [sas_proc_means()], written
#' as for a data frame except that `data` names a data set of the session
#' (`data = "adlb"`, `data = sas_dataset("adlb", where = sas_expr("aval >
#' 0"))`; without it the last data set created). The call is not run as
#' written. The step reads the data set (with its data set options and the
#' WHERE statement, writing the NOTE of the log), gives it to the procedure
#' with the labels, formats and lengths of the session on its columns,
#' together with the settings of the session ([sas_settings()]: LINESIZE, the
#' user formats, the TITLE lines, ...), and merges the result into the
#' session: the listing with titles and page numbers, the NOTEs and WARNINGs
#' of the log, the OUTPUT data sets with their attributes in WORK, the
#' automatic macro variables. Errors name the arguments of the inner call.
#'
#' Other procedures have their session verbs ([sas_proc_verbs]) until they get
#' their procedure forms.
#'
#' @param session A session from [sas_session()].
#' @param call The call of a procedure form (`sas_proc_means(data = "adlb",
#'   ...)`).
#' @param .sas_src The SAS source of the step, [sas_src()]: the source echo
#'   and line numbers of the log. Without it the log echoes a SAS form of the
#'   call from line 1.
#' @return The session, invisibly.
#' @examples
#' s <- sas_session(work = list(adlb = data.frame(arm = c("A", "A", "B"), aval = c(1, 2, 4))))
#' s |> sas_proc_step(sas_proc_means(data = "adlb", stats = c(n, mean), class = arm, var = aval))
#' cat(sas_listing(s), sep = "\n")
#' s |>
#'   sas_proc_step(sas_proc_summary(
#'     data = "adlb",
#'     options = sas_means_options(nway = TRUE),
#'     class = arm,
#'     var = aval,
#'     output = sas_stats_output(out = "m", mean = m_aval)
#'   ))
#' sas_work(s)$m
#' @export
sas_proc_step <- function(session, call, .sas_src = NULL) {
  check_session(session)
  q <- rlang::enquo(call)
  expr <- rlang::quo_get_expr(q)
  env <- rlang::quo_get_env(q)
  fn <- if (is.call(expr)) expr[[1]]
  # sasonr::sas_proc_means(...)
  if (
    is.call(fn) &&
      length(fn) == 3L &&
      (identical(fn[[1]], as.name("::")) || identical(fn[[1]], as.name(":::")))
  ) {
    fn <- fn[[3]]
  }
  name <- if (is.symbol(fn)) sub("^sas_proc_", "", as.character(fn))
  # PROC FORMAT: the step of the program in the session (proc_format_form.R)
  if (identical(name, "format") && identical(as.character(fn), "sas_proc_format")) {
    if (!is.null(.sas_src) && !inherits(.sas_src, "sas_src")) {
      rlang::abort("`.sas_src` must come from `sas_src()`.", class = "sasonr_error")
    }
    line <- if (is.null(.sas_src)) 1L else .sas_src$lines[1]
    step <- format_form_step_ir(expr, env, line)
    return(invisible(proc_step_submit("format", session, step, .sas_src)))
  }
  # PROC SQL: the statements run in the session (proc_sql_form.R)
  if (identical(name, "sql") && identical(as.character(fn), "sas_proc_sql")) {
    return(invisible(sql_step_submit(session, expr, env, .sas_src)))
  }
  if (is.null(name) || !proc_has_form(name) || !startsWith(as.character(fn), "sas_proc_")) {
    rlang::abort(
      c(
        "`call` must be the call of a procedure form, such as `sas_proc_means(data = \"adlb\", ...)`.",
        i = "Procedures without a procedure form keep their session verbs (`s |> sas_proc_sort(...)`)."
      ),
      class = "sasonr_error"
    )
  }
  if (!is.null(.sas_src) && !inherits(.sas_src, "sas_src")) {
    rlang::abort("`.sas_src` must come from `sas_src()`.", class = "sasonr_error")
  }
  a <- proc_form_split(name, rlang::call_args(expr))
  if (a$has_settings) {
    rlang::abort(
      paste0(
        "`.settings` of `sas_proc_",
        name,
        "()` is given by `sas_proc_step()` (the settings of the session)."
      ),
      class = "sasonr_error"
    )
  }
  # every data set argument names a data set of the session (an input) or
  # the WORK member a data set is written to (an output)
  ds <- lapply(a$ds, rlang::eval_tidy, env = env)
  for (arg in names(ds)) {
    if (!is.data.frame(ds[[arg]])) {
      next
    }
    rlang::abort(
      c(
        paste0(
          "`",
          arg,
          "` of `sas_proc_",
          name,
          "()` inside `sas_proc_step()` names a data set of the session."
        ),
        i = paste0("Call `sas_proc_", name, "()` without `sas_proc_step()` for a data frame.")
      ),
      class = "sasonr_error"
    )
  }
  options <- if (!is.null(a$options)) rlang::eval_tidy(a$options, env = env)
  line <- if (is.null(.sas_src)) 1L else .sas_src$lines[1]
  step <- proc_form_ir(name, ds, options, a$stats, a$stmts, line)
  proc_step_submit(name, session, step, .sas_src, form_call = expr)
}

#' @rdname sas_proc_verbs
#' @export
sas_proc_datasets <- function(session, ..., .sas_src = NULL) {
  proc_verb_args("datasets", session, list(), rlang::enexprs(...), parent.frame(), .sas_src)
}

#' @rdname sas_proc_verbs
#' @export
sas_proc_append <- function(session, base = NULL, data = NULL, ..., .sas_src = NULL) {
  proc_verb_args(
    "append",
    session,
    list(base = base, data = data),
    rlang::enexprs(...),
    parent.frame(),
    .sas_src
  )
}

#' @rdname sas_proc_verbs
#' @export
sas_proc_delete <- function(session, data = NULL, ..., .sas_src = NULL) {
  proc_verb_args(
    "delete",
    session,
    list(data = data),
    rlang::enexprs(...),
    parent.frame(),
    .sas_src
  )
}

#' @rdname sas_step_verbs
#' @export
sas_proc <- function(session, .sas_src) {
  .sas_src <- script_src_checked(.sas_src)
  # a PROC SQL step runs each statement as soon as it is complete
  script_submit(
    session,
    .sas_src$text,
    .sas_src$lines[1],
    sql = script_is_proc_sql(.sas_src$text),
    src = .sas_src
  )
}

# Whether a step source starts with a PROC SQL statement.
script_is_proc_sql <- function(text) {
  tok <- tryCatch(sas_lex(text), error = function(e) NULL)
  !is.null(tok) && nrow(tok) >= 2L && identical(tolower(tok$value[1:2]), c("proc", "sql"))
}

#' @rdname sas_step_verbs
#' @export
sas_options <- function(session, options, .sas_src = NULL) {
  script_submit(session, paste0("options ", options, ";"), script_src_line(.sas_src))
}

#' @rdname sas_step_verbs
#' @export
sas_title <- function(session, title = "", n = 1L, .sas_src = NULL) {
  script_submit(
    session,
    paste0("title", if (n != 1L) n, if (nzchar(title)) " ", title, ";"),
    script_src_line(.sas_src)
  )
}

#' @rdname sas_step_verbs
#' @export
sas_global <- function(session, .sas_src) {
  .sas_src <- script_src_checked(.sas_src)
  script_submit(session, .sas_src$text, .sas_src$lines[1], src = .sas_src)
}

#' @rdname sas_step_verbs
#' @export
sas_deferred <- function(session, .sas_src) {
  .sas_src <- script_src_checked(.sas_src)
  script_submit(session, .sas_src$text, .sas_src$lines[1], macro = TRUE, src = .sas_src)
}

#' @rdname sas_step_verbs
#' @export
sas_step_error <- function(session, outputs = character(), .sas_src) {
  .sas_src <- script_src_checked(.sas_src)
  if (!rlang::is_character(outputs) || anyNA(outputs) || anyDuplicated(tolower(outputs))) {
    rlang::abort(
      "`outputs` must be a character vector of distinct data set names.",
      class = "sasonr_error"
    )
  }
  # a PROC SQL step goes on after an ERROR in one statement (NOEXEC): it is
  # not a step that stops, and its statements run one at a time
  tok <- tryCatch(sas_lex(.sas_src$text), error = function(e) NULL)
  if (!is.null(tok) && nrow(tok) >= 2L && identical(tolower(tok$value[1:2]), c("proc", "sql"))) {
    rlang::abort(
      c(
        "`sas_step_error()` does not take a PROC SQL step.",
        i = "Use `sas_proc_step(s, sas_proc_sql(sql))`."
      ),
      class = "sasonr_error"
    )
  }
  script_submit(
    session,
    .sas_src$text,
    .sas_src$lines[1],
    expect_error = tolower(outputs),
    src = .sas_src
  )
}

# A `.sas_src` argument (an error when it is not one).
script_src_checked <- function(x) {
  if (!inherits(x, "sas_src")) {
    rlang::abort("`.sas_src` must come from `sas_src()`.", class = "sasonr_error")
  }
  x
}

# The first program line of an optional `.sas_src` (1 without one).
script_src_line <- function(x) if (is.null(x)) 1L else script_src_checked(x)$lines[1]

#' @rdname sas_step_verbs
#' @export
sas_macro_put <- function(session, text, line = 1L) {
  check_session(session)
  if (!is.character(text)) {
    rlang::abort("`text` must be a character vector.", class = "sasonr_error")
  }
  line <- vctrs::vec_cast(line, integer())
  session_enter(session)
  on.exit(session_leave(session), add = TRUE)
  eng <- new_engine(session, "auto", execute = TRUE)
  on.exit(engine_flush(eng), add = TRUE)
  # the lines as given, in one event (as the run wrote them, log_bind_callbacks())
  log_emit(eng, "put", text = text, src = line, split = FALSE)
  log_page_finish(eng)
  invisible(session)
}

#' Show tidylog messages for an expression
#'
#' Runs `expr` with `options(tidylog.display = list(message))`, so that the
#' dplyr verbs of a script from `sas_script(tidy = TRUE)` report what they did
#' as messages, and restores the option afterwards.
#' @param expr Code to run.
#' @return The value of `expr`.
#' @examples
#' sasonr_tidy_log(1 + 1)
#' @export
sasonr_tidy_log <- function(expr) {
  old <- options(tidylog.display = list(message))
  on.exit(options(old), add = TRUE)
  expr
}
