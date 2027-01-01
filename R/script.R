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
  stack <- lapply(eng$mses$frames, function(fr) fr$name)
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
  # an ODS statement is written as its verb (script_node_ods())
  if (identical(step$type, "global") && startsWith(step$kind %||% "", "ods_")) {
    node$g <- step[setdiff(names(step), c("line", "span", "col"))]
  }
  pc <- script_place_cols(eng, node)
  node$src_col <- pc$col
  node$places <- pc$places
  # a PROC step of proc_api_spec is written as its R call (proc_api.R)
  if (
    identical(step$type, "proc") &&
      (isTRUE(proc_api_name(step) %in% names(proc_api_spec)) || identical(step$name, "copy"))
  ) {
    node$step <- step
  }
  if (!length(stack) && !is.null(node$sas)) {
    node <- script_inner_macro(eng, node)
  } else if (length(stack)) {
    node$macro_calls <- script_inv_call(
      eng,
      stack[[1]],
      eng$mses$frames[[1]]$inv_col %||% NA_integer_
    )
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
  # only the first line (its column) and the macro-affected lines give places
  # (one vector test, not a pass per line: a DATALINES block has thousands)
  is_macro <- (node$line + seq_along(lines) - 1L) %in% ml
  todo <- which(is_macro | seq_along(lines) == 1L)
  places <- vector("list", length(todo))
  np <- 0L
  for (j in todo) {
    ln <- node$line + j - 1L
    k <- ln - ps$line + 1L
    n <- nchar(lines[[j]])
    macro <- is_macro[[j]]
    if (k < 1L || k >= length(nl) || !n) {
      if (macro) {
        np <- np + 1L
        places[[np]] <- c(ln, 0L, 0L, 0L)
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
      np <- np + 1L
      places[[np]] <- c(ln, 0L, 0L, 0L)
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
    np <- np + 1L
    places[[np]] <- as.integer(runs)
  }
  list(
    col = if (col > 1L) as.integer(col),
    places = if (np) unlist(places[seq_len(np)], use.names = FALSE)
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
  keep_rest <- FALSE
  if (identical(nd$type, "step_error")) {
    span <- seq.int(nd$line, nd$line + mp_count_nl(nd$sas %||% ""))
    src <- eng$program$lines
    # the chunk's own lines ran to script_upto (script_open_code() moved it
    # there at the start of the chunk)
    to <- max(eng$chunk_end %||% max(span), eng$script_upto %||% 0L)
    if (length(nd$macro_stack) || any(span %in% eng$session$rt$macro_lines)) {
      nd$type <- "unscriptable"
      nd$why <- "a step that stops with an ERROR in text a macro generated or changed"
    } else if (any(span %in% c(eng$macro_warn_lines, eng$macro_trace_lines))) {
      # a macro WARNING on its lines (an unresolved macro call): the lines,
      # when they hold the step alone, run through the macro processor again
      orig <- if (max(span) <= length(src)) trimws(paste(src[span], collapse = "\n")) else ""
      # the rest of the chunk's lines join the node - unless they start a
      # step of their own (its node comes separately): then only the errored
      # line's text is kept
      rest_span <- if (to > max(span) && to <= length(src)) {
        seq.int(max(span) + 1L, to)
      } else {
        integer()
      }
      rest_step <- if (length(rest_span)) {
        rtok <- tryCatch(sas_lex(paste(src[rest_span], collapse = "\n")), error = function(e) NULL)
        !is.null(rtok) &&
          nrow(rtok) > 0L &&
          identical(rtok$type[1], "name") &&
          tolower(rtok$value[1]) %in% c("data", "proc")
      } else {
        FALSE
      }
      keep_rest <- !rest_step
      span2 <- if (keep_rest) seq.int(nd$line, min(to, length(src))) else span
      orig2 <- if (max(span2) <= length(src) && to <= length(src)) {
        trimws(paste(src[span2], collapse = "\n"))
      } else {
        ""
      }
      nd <- if (identical(orig, trimws(nd$sas))) {
        list(
          type = "deferred",
          line = nd$line,
          sas = orig2,
          macro_stack = list(),
          why = "a macro WARNING inside the step",
          traced = TRUE
        )
      } else {
        # (the errored step's lines with the unresolved invocation before it:
        # kept fail loud; its step node is dropped when the chunk runs as a
        # whole: see script_record_error()'s callers)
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
  # lines after the errored step in the same chunk: script_open_code() had
  # moved script_upto past them, so they get their own open-code node (run
  # through the macro processor again)
  last <- nd$line + mp_count_nl(nd$sas %||% "")
  # the chunk's own lines ran to script_upto (script_open_code() moved it
  # there at the start of the chunk): the lines after the errored step up to
  # it have no node yet
  to <- max(eng$chunk_end %||% last, eng$script_upto %||% 0L)
  src <- eng$program$lines
  if (isTRUE(keep_rest) && last < to && to <= length(src)) {
    from <- last + 1L
    env_append(
      eng,
      "script",
      list(
        type = "macro",
        line = from,
        macro_stack = list(),
        sas = sub("[[:space:]]+$", "", paste(src[from:to], collapse = "\n"))
      )
    )
  }
  invisible()
}

# A step with macro code on its lines.  The calls of macros the session
# defines are written above the step's code (`macro_calls`, both forms).  A
# trace keeps the step as its program lines, run through the macro processor
# again, when that is needed to keep what the macro code writes and sets:
# macro statements or macro functions on the lines (%LET, %PUT in a PROC
# DATASETS step ...), a macro WARNING or SYMBOLGEN lines (the global macro
# variables its invocations set are set before it, script_macro_write()).  Otherwise the step keeps its translation,
# as in sas_translate(); the %PUT and MPRINT lines of its invocations are
# nodes before it (script_record_put()).
script_inner_macro <- function(eng, node) {
  last <- node$line + mp_count_nl(node$sas)
  src <- eng$program$lines
  if (last > length(src) || !any(seq.int(node$line, last) %in% macro_lines_get(mac_ctx()))) {
    return(node)
  }
  span <- seq.int(node$line, last)
  orig <- paste(src[span], collapse = "\n")
  tok <- tryCatch(sas_lex(orig), error = function(e) NULL)
  mc <- if (is.null(tok)) {
    list(calls = character(), other = FALSE)
  } else {
    script_macro_calls(eng, tok, src, node$line)
  }
  node$macro_calls <- mc$calls
  if (!eng$execute) {
    return(script_macro_src(eng, node, tok, mc, orig, last))
  }
  warned <- any(span %in% eng$macro_warn_lines)
  traced <- any(span %in% eng$macro_trace_lines)
  # (global macro variables that the calls set are set by sas_macro_let()
  # before the step: script_macro_write())
  if (is.null(tok) || (!mc$other && !warned && !traced)) {
    return(script_macro_src(eng, node, tok, mc, orig, last))
  }
  why <- if (mc$other) {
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
    traced = TRUE,
    # the invocations on the lines (the call comment; the per-call-site metric)
    macro_calls = mc$calls
  )
}

# A translated DATA step whose lines hold calls of macros the session defines
# (and no other macro code): its `.sas_src` is its program text, the calls as
# written (sas_src(macro = TRUE)); the macro processor expands them again when
# the script runs, as sas_run() does, and writes their MPRINT, MLOGIC and %PUT
# lines again (the lines recorded now are dropped).  The expanded text, which
# the translation was made from, is kept for the checks of the script
# (`sas_check`).  Steps that share their lines with other code keep the
# expanded text.
script_macro_src <- function(eng, node, tok, mc, orig, last) {
  if (
    !identical(node$type, "data") ||
      is.null(tok) ||
      !length(mc$calls) ||
      mc$other ||
      !script_lines_alone(tok, "data")
  ) {
    return(node)
  }
  # (what the node was, for script_macro_src_check())
  node$conv <- list(
    sas = node$sas,
    col = node$col,
    src_col = node$src_col,
    places = node$places,
    puts = Filter(function(p) p$line >= node$line && p$line <= last, eng$script_puts)
  )
  script_drop_puts(eng, node$line, last)
  node$sas_check <- node$sas
  node$sas <- sub("[[:space:]]+$", "", orig)
  node$col <- 1L
  node$src_col <- NULL
  node$places <- NULL
  node$macro_src <- TRUE
  node
}

# The nodes with the steps of script_macro_src() checked: such a step reads
# the macro state the script has built when it runs, which is this run's only
# when every earlier program line with macro code is run by a node.  A line
# that no node covers (an open-code call whose generated text went into a
# later chunk) gives the step back its expanded text and the %PUT, MPRINT and
# MLOGIC lines of its calls.
script_macro_src_check <- function(nodes, src) {
  conv <- which(vapply(nodes, function(n) !is.null(n$conv), TRUE))
  tok <- if (length(src)) {
    tryCatch(sas_lex(paste(src, collapse = "\n")), error = function(e) NULL)
  }
  mlines <- if (is.null(tok)) NULL else unique(tok$line[tok$type %in% c("macro", "macro_var")])
  # a line with a %SYSMACDELETE statement: a translated step on that line
  # would lose the deletion (no R verb records the macro definition table),
  # so the whole line is kept as a deferred node, run by the macro processor
  sdl <- if (is.null(tok)) {
    integer()
  } else {
    unique(tok$line[tok$type == "macro" & tolower(tok$value) == "%sysmacdelete"])
  }
  if (!length(conv) && !length(sdl)) {
    return(nodes)
  }
  if (length(sdl)) {
    # one deferred node per line holding %SYSMACDELETE: the whole source line
    # runs through the macro processor; the other nodes on that line go (their
    # code is in the deferred node's text)
    sd_done <- logical(length(src))
    drop <- logical(length(nodes))
    for (k in seq_along(nodes)) {
      nd <- nodes[[k]]
      runs_macro <- nd$type %in% c("macro", "deferred") || !is.null(nd$conv) || isTRUE(nd$macro_src)
      if (runs_macro || is.null(nd$line)) {
        next
      }
      # a node a macro generated counts at its invocation's line only
      span <- if (length(nd$macro_stack)) {
        as.integer(nd$line)
      } else {
        seq.int(as.integer(nd$line), length.out = mp_count_nl(nd$sas %||% "") + 1L)
      }
      span <- span[span <= length(src)]
      hits <- span[span %in% sdl]
      if (!length(hits)) {
        next
      }
      l <- hits[1]
      if (sd_done[l]) {
        drop[k] <- TRUE
        next
      }
      sd_done[l] <- TRUE
      nodes[[k]] <- list(
        type = "deferred",
        line = as.integer(nd$line),
        sas = paste(src[span], collapse = "\n"),
        macro_stack = list(),
        why = "the line holds %SYSMACDELETE: run by the macro processor",
        traced = TRUE
      )
    }
    if (any(drop)) {
      nodes <- nodes[!drop]
    }
  }

  covered <- unique(unlist(lapply(nodes, function(n) {
    # (sas_macro_let() sets variables, not the macros the line defines)
    if (is.null(n$line) || identical(n$type, "macro_set")) {
      return(integer())
    }
    if (length(n$macro_stack)) {
      return(as.integer(n$line))
    }
    span <- seq.int(as.integer(n$line), length.out = mp_count_nl(n$sas %||% "") + 1L)
    # a step written as its translation runs the macro code on its lines only
    # when they hold that step alone (the calls inside it); open code beside
    # it on a shared line is run by no node
    runs_macro <- n$type %in% c("macro", "deferred") || !is.null(n$conv) || isTRUE(n$macro_src)
    if (!runs_macro && any(span %in% mlines) && all(span <= length(src))) {
      stok <- tryCatch(sas_lex(paste(src[span], collapse = "\n")), error = function(e) NULL)
      if (is.null(stok) || !script_lines_alone(stok, n$type)) {
        span <- setdiff(span, mlines)
      }
    }
    span
  })))
  out <- vector("list", length(nodes))
  for (k in seq_along(nodes)) {
    nd <- nodes[[k]]
    if (!is.null(nd$conv)) {
      ok <- !is.null(mlines) && all(mlines[mlines < nd$line] %in% covered)
      if (length(sdl)) {
        ok <- ok && all(sdl[sdl < nd$line] %in% covered)
      }
      if (!ok) {
        cv <- nd$conv
        nd$sas <- cv$sas
        nd$col <- cv$col
        nd$src_col <- cv$src_col
        nd$places <- cv$places
        nd$sas_check <- NULL
        nd$macro_src <- NULL
        nd$conv <- NULL
        out[[k]] <- c(cv$puts, list(nd))
        next
      }
      nd$conv <- NULL
    }
    out[[k]] <- list(nd)
  }
  unlist(out, recursive = FALSE)
}

# Lines the engine took (chunk_lines) that no script node covers, and a
# whole-line node (deferred, or a macro = TRUE .sas_src node) sharing a line
# The calls of the macros the session defines among the tokens `tok` of
# program lines `src` from line `line`: `calls`, one per call, as
# "SAS line N: %name(args)" (the call from its name to the parenthesis that
# closes its arguments, white space squeezed); `other`: whether the tokens
# hold other macro code (a macro statement, a macro function, an unknown
# name) outside the arguments of those calls.
script_macro_calls <- function(eng, tok, src, line) {
  defined <- ls(eng$mses$macros, all.names = TRUE)
  calls <- character()
  other <- FALSE
  n <- nrow(tok)
  k <- 1L
  while (k <= n) {
    if (!identical(tok$type[k], "macro")) {
      k <- k + 1L
      next
    }
    nm <- tolower(sub("^%", "", tok$value[k]))
    if (!nm %in% defined) {
      other <- TRUE
      k <- k + 1L
      next
    }
    end <- k
    if (k < n && identical(tok$type[k + 1L], "lparen")) {
      depth <- 0L
      for (j in seq.int(k + 1L, n)) {
        depth <- depth + (tok$type[j] == "lparen") - (tok$type[j] == "rparen")
        if (depth == 0L) {
          end <- j
          break
        }
      }
    }
    l1 <- line + tok$line[k] - 1L
    l2 <- line + tok$line[end] - 1L
    txt <- src[l1:l2]
    txt[length(txt)] <- substr(txt[length(txt)], 1L, tok$col[end] + nchar(tok$value[end]) - 1L)
    txt[1] <- substring(txt[1], tok$col[k])
    calls <- c(
      calls,
      paste0("SAS line ", l1, ": ", gsub("[[:space:]]+", " ", trimws(paste(txt, collapse = " "))))
    )
    k <- end + 1L
  }
  list(calls = calls, other = other)
}

# The call of macro `name` that generated the current step: the invocation
# at program line eng$script_inv (script_open_code()), as script_macro_calls()
# writes it; character() when it is not found there.
script_inv_call <- function(eng, name, col = NA_integer_) {
  src <- eng$program$lines
  at <- eng$script_inv
  if (is.null(at) || is.null(src) || at > length(src)) {
    return(character())
  }
  # an invocation's arguments can span lines: up to 50 lines from its start
  rng <- seq.int(at, min(length(src), at + 50L))
  tok <- tryCatch(sas_lex(paste(src[rng], collapse = "\n")), error = function(e) NULL)
  if (is.null(tok)) {
    return(character())
  }
  hit <- which(tok$type == "macro" & tolower(sub("^%", "", tok$value)) == tolower(name))
  if (!length(hit)) {
    return(character())
  }
  if (!is.na(col)) {
    # the invocation at that column on the first line of `rng` (two calls of
    # one macro on the same line)
    cand <- hit[tok$line[hit] == 1L & tok$col[hit] == col]
    if (length(cand)) {
      hit <- cand
    }
  }
  mc <- script_macro_calls(eng, tok[seq.int(hit[1], nrow(tok)), , drop = FALSE], src, at)
  utils::head(mc$calls, 1L)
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
    # nor does a chunk of empty statements that open-code macro calls
    # generated: the open code (the calls) is run by the next node
    if (script_empty_from_macro(eng, ct, line)) {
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
      code <- lines[(skip + 1L):length(lines)]
      visible <- tryCatch(
        script_open_macro_nodes(eng, code, from + skip),
        error = function(e) NULL
      )
      eng$script <- c(
        eng$script,
        if (!is.null(visible)) {
          visible
        } else {
          list(list(
            type = "macro",
            line = from + skip,
            macro_stack = list(),
            sas = sub("[[:space:]]+$", "", paste(code, collapse = "\n"))
          ))
        }
      )
    }
  }
  if (end) {
    return(invisible())
  }
  inside <- length(eng$mses$frames) > 0
  # the line of the macro invocation whose steps are being generated
  eng$script_inv <- if (inside) line else NULL
  last <- if (inside) line else line + mp_count_nl(text)
  eng$script_upto <- max(eng$script_upto %||% 0L, last)
  invisible()
}

# A single %LET / %PUT, or one %IF %SYMEXIST(...) %THEN %DO; ... %END; block
# whose body is made of those statements.  Anything else stays a macro node.
script_open_macro_nodes <- function(eng, code, line) {
  text <- trimws(code)
  active <- which(nzchar(text) & !grepl("^/\\*", text) & !grepl("^\\*", text))
  if (!length(active)) {
    return(NULL)
  }
  out <- vector("list", length(active))
  n <- 0L
  i <- 1L
  while (i <= length(active)) {
    k <- active[i]
    if (grepl("^%if\\s+", text[k], ignore.case = TRUE, perl = TRUE)) {
      cond <- regmatches(
        text[k],
        regexec(
          "^%if\\s+%symexist\\(([A-Za-z_][A-Za-z0-9_]*)\\)\\s*=\\s*([01])\\s+%then\\s+%do;\\s*$",
          text[k],
          perl = TRUE,
          ignore.case = TRUE
        )
      )[[1L]]
      if (length(cond) != 3L) {
        return(NULL)
      }
      j <- i + 1L
      body <- vector("list", length(active))
      nb <- 0L
      while (j <= length(active)) {
        kk <- active[j]
        if (grepl("^%end;\\s*$", text[kk], ignore.case = TRUE, perl = TRUE)) {
          break
        }
        if (grepl("^%if\\s+", text[kk], ignore.case = TRUE, perl = TRUE)) {
          return(NULL)
        }
        node <- script_open_macro_stmt(eng, text[kk], code[kk], line + kk - 1L)
        if (is.null(node)) {
          return(NULL)
        }
        nb <- nb + 1L
        body[[nb]] <- node
        j <- j + 1L
      }
      if (j > length(active)) {
        return(NULL)
      }
      n <- n + 1L
      out[[n]] <- list(
        type = "macro_if",
        line = line + k - 1L,
        cond = rlang::call2(
          "==",
          rlang::call2("sas_macro_symexist", quote(s), cond[[2L]]),
          as.integer(cond[[3L]])
        ),
        body = body[seq_len(nb)],
        macro_stack = list(),
        sas = paste(code[k:active[j]], collapse = "\n")
      )
      i <- j + 1L
      next
    }
    node <- script_open_macro_stmt(eng, text[k], code[k], line + k - 1L)
    if (is.null(node)) {
      return(NULL)
    }
    n <- n + 1L
    out[[n]] <- node
    i <- i + 1L
  }
  out[seq_len(n)]
}

# A complete literal %EVAL/%SYSEVALF expression in open code, as a pure script
# call without a session argument (spec 30 step C). Inner expressions with
# macro triggers fall back to run-time expansion.
script_open_eval_lang <- function(text) {
  text <- trimws(text)
  m <- regmatches(
    text,
    regexec("^%eval\\s*\\((.*)\\)\\s*$", text, perl = TRUE, ignore.case = TRUE)
  )[[1L]]
  if (length(m) == 2L) {
    # pure sas_macro_eval() evaluates literal text; macro triggers expand at run time
    if (grepl("[&%]", m[[2L]])) {
      return(NULL)
    }
    return(rlang::call2("sas_macro_eval", m[[2L]]))
  }
  m <- regmatches(
    text,
    regexec("^%sysevalf\\s*\\((.*)\\)\\s*$", text, perl = TRUE, ignore.case = TRUE)
  )[[1L]]
  if (length(m) == 2L) {
    if (grepl("[&%]", m[[2L]])) {
      return(NULL)
    }
    a <- vapply(mq_split_commas(m[[2L]]), mq_strip, "", USE.NAMES = FALSE)
    if (!length(a) || length(a) > 2L) {
      return(NULL)
    }
    conv <- if (length(a) == 2L && nzchar(a[2L])) a[2L] else NULL
    if (!is.null(conv) && grepl("[&%]", conv)) {
      return(NULL)
    }
    if (is.null(conv)) {
      return(rlang::call2("sas_macro_evalf", a[1L]))
    }
    return(rlang::call2("sas_macro_evalf", a[1L], conv))
  }
  NULL
}

script_open_macro_stmt <- function(eng, text, sas, line) {
  if (grepl("^%let\\s+", text, ignore.case = TRUE, perl = TRUE)) {
    m <- regmatches(
      text,
      regexec(
        "^%let\\s+([A-Za-z_][A-Za-z0-9_]*)\\s*=\\s*(.*);\\s*$",
        text,
        perl = TRUE,
        ignore.case = TRUE
      )
    )[[1L]]
    if (length(m) != 3L) {
      return(NULL)
    }
    v <- trimws(m[[3L]])
    ev <- script_open_eval_lang(v)
    if (!is.null(ev)) {
      return(list(
        type = "macro_let",
        line = line,
        name = tolower(m[[2L]]),
        value = ev,
        macro_stack = list(),
        sas = sas
      ))
    }
    if (grepl("[&%]", v)) {
      return(NULL)
    }
    return(list(
      type = "macro_let",
      line = line,
      name = tolower(m[[2L]]),
      value = as.character(v),
      macro_stack = list(),
      sas = sas
    ))
  }
  if (grepl("^%put\\s+", text, ignore.case = TRUE, perl = TRUE)) {
    m <- regmatches(
      text,
      regexec("^%put\\s+(.*);\\s*$", text, perl = TRUE, ignore.case = TRUE)
    )[[1L]]
    if (length(m) != 2L) {
      return(NULL)
    }
    if (grepl("%", m[[2L]], fixed = TRUE)) {
      ev <- script_open_eval_lang(m[[2L]])
      if (is.null(ev)) {
        return(NULL)
      }
      return(list(
        type = "put",
        line = line,
        text = ev,
        macro_stack = list(),
        sas = sas
      ))
    }
    return(list(
      type = "put",
      line = line,
      text = m[[2L]],
      macro_stack = list(),
      sas = sas
    ))
  }
  NULL
}

# Whether chunk tokens `ct` (the chunk starting at program line `line`) are
# empty statements only, in open code, with macro code on their program lines:
# the text that open-code macro calls generated.
script_empty_from_macro <- function(eng, ct, line) {
  if (is.null(ct) || !nrow(ct) || !all(ct$type == "semi") || length(eng$mses$frames)) {
    return(FALSE)
  }
  src <- eng$program$lines
  span <- unique(line + ct$line - 1L)
  span <- span[span >= 1L & span <= length(src)]
  if (!length(span)) {
    return(FALSE)
  }
  tok <- tryCatch(sas_lex(paste(src[span], collapse = "\n")), error = function(e) NULL)
  is.null(tok) || any(tok$type %in% c("macro", "macro_var"))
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
  ses <- eng$mses
  if (is.null(why) && length(eng$rt_gate0_lines %||% integer())) {
    if (isTRUE(script_gate0_defer(eng, ses, text, line))) {
      return(TRUE)
    }
  }
  if (is.null(why)) {
    if (!isTRUE(eng$dynamic)) {
      return(FALSE)
    }
    span <- seq.int(line, line + mp_count_nl(text))
    if (!any(span %in% macro_lines_get(mac_ctx()))) return(FALSE)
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

# sas_translate() narrow Gate 0: emit deferred session steps for the skipped
# interleaved macro call lines recorded on engine eng$rt_gate0_lines, and consume only
# non-step chunks (blank or semicolons). Real DATA/PROC chunks are checked by
# script_gate0_step_defer() so only steps reading macro variables written by the
# interleaved macro defer; independent later steps translate normally.
script_gate0_defer <- function(eng, ses, text, line) {
  gl <- eng$rt_gate0_lines %||% integer(0L)
  if (!length(gl)) {
    return(FALSE)
  }
  src <- eng$program$lines
  gm <- eng$rt_gate0_macros %||% character(0L)
  if (length(gm)) {
    dls <- lapply(gm, function(mn) {
      ms <- grep(
        paste0("(?i)^[[:space:]]*%macro[[:space:]]+", mn, "(?![A-Za-z0-9_])"),
        src,
        perl = TRUE
      )
      if (!length(ms)) {
        return(integer(0L))
      }
      me <- grep("(?i)^[[:space:]]*%mend", src, perl = TRUE)
      me <- me[me >= ms[1L]]
      if (!length(me)) {
        return(integer(0L))
      }
      seq.int(ms[1L], me[1L])
    })
    def_all <- unlist(dls, use.names = FALSE)
    if (length(def_all)) gl <- union(gl, as.integer(def_all))
  }
  upto <- eng$script_upto %||% 0L
  rem <- sort(unique(gl[gl > upto]))
  if (length(rem)) {
    runs <- split(rem, cumsum(c(TRUE, diff(rem) != 1L)))
    nodes_new <- lapply(runs, function(ln) {
      a <- as.integer(min(ln))
      b <- min(as.integer(max(ln)), length(src))
      list(
        type = "deferred",
        line = a,
        why = macro_interleave_why_text(),
        macro_stack = list(),
        sas = sub("[[:space:]]+$", "", paste(src[seq.int(a, b)], collapse = "\n"))
      )
    })
    old_n <- length(eng$script)
    all_n <- vector("list", old_n + length(nodes_new))
    if (old_n > 0L) {
      all_n[seq_len(old_n)] <- eng$script
    }
    all_n[old_n + seq_along(nodes_new)] <- nodes_new
    eng$script <- all_n
    eng$script_upto <- max(upto, max(rem))
    eng$deferred_chunks <- TRUE
  }
  tk <- tryCatch(sas_lex(text), error = function(e) NULL)
  if (is.null(tk) || nrow(tk) == 0L || all(tk$type == "semi")) {
    return(TRUE)
  }
  script_gate0_step_defer(eng, ses, text, line)
}

# Walk translation structure replacing macro-variable probes with run-time
# reads on session s via sas_macro_symval(): numeric probes as as.numeric(read),
# whole string markers as string read. Unreplaced probes fail verification below.
script_gate0_walk <- function(x, probes, seen) {
  if (is.function(x) && !is.primitive(x)) {
    body(x) <- script_gate0_walk(body(x), probes, seen)
    return(x)
  }
  if (is.call(x)) {
    for (i in seq_along(x)) {
      if (identical(x[[i]], quote(expr = )) || is.null(x[[i]])) {
        next
      }
      x[i] <- list(script_gate0_walk(x[[i]], probes, seen))
    }
    return(x)
  }
  if (is.list(x) && !is.data.frame(x)) {
    for (i in seq_along(x)) {
      if (!is.null(x[[i]])) {
        x[i] <- list(script_gate0_walk(x[[i]], probes, seen))
      }
    }
    return(x)
  }
  if (is.character(x) && length(x) == 1L && !is.na(x)) {
    for (pn in names(probes)) {
      if (startsWith(pn, "\001") && identical(x, pn)) {
        assign(pn, TRUE, envir = seen)
        return(rlang::call2("sas_macro_symval", quote(s), as.character(probes[[pn]])))
      }
    }
    return(x)
  }
  if (is.double(x) && length(x) && is.null(attributes(x))) {
    txt <- sprintf("%.6e", x)
    if (!any(txt %in% names(probes))) {
      return(x)
    }
    parts <- lapply(seq_along(x), function(i) {
      p <- txt[[i]]
      if (!p %in% names(probes) || is.na(x[[i]])) {
        return(x[[i]])
      }
      assign(p, TRUE, envir = seen)
      rlang::call2(
        "as.numeric",
        rlang::call2("sas_macro_symval", quote(s), as.character(probes[[p]]))
      )
    })
    if (length(parts) == 1L) {
      return(parts[[1L]])
    }
    return(as.call(c(list(as.name("c")), parts)))
  }
  x
}

# Try translating one pure DATA chunk with run-time sas_macro_symval() reads for
# its probes. Returns TRUE and leaves the translated node in eng$script when
# every probe is replaced and no probe marker remains; FALSE (with eng restored)
# otherwise so caller falls back to deferring that single step.
script_gate0_try_value <- function(eng, ses, text, line, probes, first_try, end_line, mode, log) {
  if (
    !length(probes) || isTRUE(eng$sql_open) || (length(eng$dd_line) > 0L && !is.na(eng$dd_line[1L]))
  ) {
    return(FALSE)
  }
  if (length(ses$frames)) {
    return(FALSE)
  }
  src <- eng$program$lines
  n_script <- length(eng$script)
  n_steps <- length(eng$steps)
  ok <- tryCatch(
    {
      engine_exec_chunk(eng, text, line)
      TRUE
    },
    sasonr_unsupported = function(e) FALSE,
    error = function(e) FALSE
  )
  rollback <- function() {
    eng$script <- if (n_script == 0L) list() else eng$script[seq_len(n_script)]
    eng$steps <- if (n_steps == 0L) list() else eng$steps[seq_len(n_steps)]
    FALSE
  }
  if (!ok || (length(eng$script) - n_script) != 1L) {
    return(rollback())
  }
  nd <- eng$script[[n_script + 1L]]
  if (!identical(nd$type, "data") || is.null(nd$tr) || isTRUE(nd$check)) {
    return(rollback())
  }
  seen <- new.env(parent = emptyenv(), hash = TRUE)
  tr2 <- script_gate0_walk(nd$tr, probes, seen)
  if (!setequal(ls(seen), names(probes))) {
    return(rollback())
  }
  nd$tr <- tr2
  nd$conv <- NULL
  nd$sas_check <- nd$sas_check %||% nd$sas
  nd$sas <- sub("[[:space:]]+$", "", paste(src[seq.int(first_try, end_line)], collapse = "\n"))
  nd$line <- as.integer(first_try)
  nd$col <- 1L
  nd$src_col <- NULL
  nd$places <- NULL
  nd$macro_src <- TRUE
  sn <- tryCatch(script_node(nd, mode, log), error = function(e) NULL)
  if (
    is.null(sn) ||
      inherits(sn, "sasonr_script_nodes") ||
      is.null(sn$lang) ||
      !identical(sn$lang[[1L]], as.name("sas_data_step"))
  ) {
    return(rollback())
  }
  txt_all <- paste(c(sn$text, deparse(sn$lang)), collapse = "\n")
  if (
    !grepl("sas_macro_symval", txt_all, fixed = TRUE) ||
      grepl("[0-9]e-30[0-9]", txt_all) ||
      grepl("\001", txt_all, fixed = TRUE)
  ) {
    return(rollback())
  }
  # non-form DATA steps carry their function in lang[[4]]; form steps use items
  eng$script[n_script + 1L] <- list(nd)
  eng$script_upto <- max(eng$script_upto %||% 0L, end_line)
  TRUE
}

# sas_translate() narrow Gate 0 per-step deferral: one deferred node for one
# dependent step that changes structure; value reads translate via sas_macro_symval().
script_gate0_step_defer <- function(eng, ses, text, line) {
  probes <- script_rt_chunk_probes(eng, text)
  ad <- mac_ctx()
  code <- isTRUE(ad$rt_touch_code)
  other <- isTRUE(ad$rt_touch_other)
  if (!code && !other && !length(probes)) {
    return(FALSE)
  }
  ad$rt_touch_code <- FALSE
  ad$rt_touch_other <- FALSE
  ad$rt_let_hit <- FALSE

  src <- eng$program$lines
  trimmed <- sub("[\r\n]+$", "", text)
  n_lines <- length(strsplit(trimmed, "\n", fixed = TRUE)[[1L]])
  last_try <- min(as.integer(line) + n_lines - 1L, length(src))
  first_try <- as.integer(line)
  if (
    isTRUE(eng$sql_open) ||
      (length(eng$dd_line) > 0L && !is.na(eng$dd_line[1L])) ||
      length(ses$frames) > 0L
  ) {
    script_defer(eng, text, line, why = "the macro code here depends on run-time macro values")
    return(TRUE)
  }
  tok <- if (last_try >= first_try) {
    tryCatch(
      sas_lex(paste(src[seq.int(first_try, last_try)], collapse = "\n")),
      error = function(e) NULL
    )
  } else {
    NULL
  }
  pure_one <- !is.null(tok) &&
    nrow(tok) > 0L &&
    !any(tok$type %in% c("macro")) &&
    tolower(tok$value[1L]) %in% c("data", "proc") &&
    script_lines_alone(tok, tolower(tok$value[1L]))
  if (!pure_one) {
    script_defer(eng, text, line, why = "the macro code here depends on run-time macro values")
    return(TRUE)
  }
  semi_lines <- unique(tok$line[tok$type == "semi"])
  end_line <- first_try + max(semi_lines) - 1L
  stype <- tolower(tok$value[1L])
  if (
    identical(stype, "data") &&
      script_gate0_try_value(
        eng,
        ses,
        text,
        line,
        probes,
        first_try,
        end_line,
        "translation",
        "sas"
      )
  ) {
    return(TRUE)
  }
  script_open_code(eng, text, line)
  keep_n <- vapply(eng$script, function(nd) as.integer(nd$line) < first_try, logical(1L))
  eng$script <- eng$script[keep_n]
  old_n <- length(eng$script)
  new_list <- vector("list", old_n + 1L)
  new_list[seq_len(old_n)] <- eng$script
  node_val <- list(
    type = "deferred",
    line = first_try,
    why = "the step reads a macro variable written by an interleaved macro at run time",
    macro_stack = list(),
    sas = sub("[[:space:]]+$", "", paste(src[seq.int(first_try, end_line)], collapse = "\n"))
  )
  new_list[old_n + 1L] <- list(node_val)
  eng$script <- new_list
  eng$script_upto <- max(eng$script_upto %||% 0L, end_line)
  eng$deferred_chunks <- TRUE
  script_forget_outputs(eng, tok, stype)
  TRUE
}


# sas_translate() (spec 20, D12): a chunk whose text reads a macro variable
# known only at run time (INTO:, mv_rt_read()) is kept as SAS text.  A read in
# the chunk's own open-code text keeps that chunk only: its program lines, when
# they hold the step (or global statement) alone, without macro statements;
# the data sets it may write lose their layout, so that the steps that read
# them are kept as SAS text too.  Any other read (a macro statement or a macro
# that generates text) keeps the program from there on (script_defer()).
# A chunk whose reads are all probes (mv_rt_probe()) is handled by
# script_rt_probe_exec().  TRUE: the chunk is handled here.

script_defer_rt <- function(eng, text, line) {
  ad <- mac_ctx()
  if (is.null(ad$rt_vars) || isTRUE(eng$deferred)) {
    return(FALSE)
  }
  code <- isTRUE(ad$rt_touch_code)
  ad$rt_touch_code <- FALSE
  why <- "the macro code from here on depends on values known only at run time (INTO:)"
  if (isTRUE(ad$rt_touch_other)) {
    return(script_defer(eng, text, line, why = why, from = ad$rt_touch_line))
  }
  if (!code) {
    # probes of such values (mv_rt_probe()): the chunk translated with
    # run-time reads of them, or kept as SAS text (script_rt_probe.R)
    probes <- script_rt_chunk_probes(eng, text)
    if (length(probes)) {
      script_rt_probe_exec(eng, text, line, probes)
      return(TRUE)
    }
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
  ses <- eng$mses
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
  ad <- mac_ctx()
  rt <- isTRUE(ad$rt_touch_other) || isTRUE(ad$rt_touch_code) || isTRUE(ad$rt_let_hit)
  # an unresolved macro invocation in open code (after %SYSMACDELETE, say):
  # the text goes on unchanged to the compiler (WARNING, ERROR 180-322); the
  # rest of the program is kept as SAS text and runs through the macro
  # processor at run time (the invocation may resolve when the script runs).
  # The chunk's own prov says whether its text holds such an invocation
  # (macro_sink.R; macro_stmt.R)
  if (!isTRUE(eng$dynamic) && !rt && !isTRUE(eng$chunk_prov$unresolved)) {
    resignal(e)
  }
  # the line of the error (a chunk may run past it: script_open_code() had
  # already moved script_upto to the end of the chunk)
  line <- if (!is.null(eng$script_inv)) {
    eng$script_inv
  } else if (!is.null(e$sas_line) && !is.na(e$sas_line)) {
    as.integer(e$sas_line)
  } else {
    (eng$script_upto %||% 0L) + 1L
  }
  if (line > length(eng$program$lines)) {
    resignal(e)
  }
  script_defer(
    eng,
    "",
    line,
    why = if (isTRUE(eng$deferring_interleave)) {
      macro_interleave_why_text()
    } else {
      "the macro code from here on needs values known only at run time"
    }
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
    sasonr_error = function(e) FALSE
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
# Split macro argument text at top-level commas, returning trimmed argument
# strings, exact separators between them and the trailing text after the last
# argument. Explicit code-point loop, no recursion.
script_top_commas <- function(txt) {
  cp <- utf8ToInt(txt)
  n <- length(cp)
  if (n == 0L) {
    return(list(args = character(), seps = character(), tail = ""))
  }
  starts <- integer(n + 1L)
  ends <- integer(n + 1L)
  n_st <- 0L
  depth <- 0L
  q <- 0L
  st <- 1L
  i <- 1L
  while (i <= n) {
    c1 <- cp[i]
    if (q != 0L) {
      if (c1 == q) {
        if (i < n && cp[i + 1L] == q) {
          i <- i + 2L
          next
        }
        q <- 0L
      }
      i <- i + 1L
      next
    }
    if (c1 == 39L || c1 == 34L) {
      q <- c1
    } else if (c1 == 40L) {
      depth <- depth + 1L
    } else if (c1 == 41L) {
      depth <- max(0L, depth - 1L)
    } else if (c1 == 44L && depth == 0L) {
      n_st <- n_st + 1L
      starts[n_st] <- st
      ends[n_st] <- i - 1L
      st <- i + 1L
      while (st <= n && cp[st] %in% c(32L, 9L, 10L, 13L)) {
        st <- st + 1L
      }
    }
    i <- i + 1L
  }
  n_st <- n_st + 1L
  starts[n_st] <- st
  ends[n_st] <- n
  length(starts) <- n_st
  length(ends) <- n_st
  args <- vapply(
    seq_len(n_st),
    function(k) if (ends[k] >= starts[k]) intToUtf8(cp[seq.int(starts[k], ends[k])]) else "",
    ""
  )
  seps <- if (n_st > 1L) {
    vapply(
      seq_len(n_st - 1L),
      function(k) {
        a <- ends[k] + 1L
        b <- starts[k + 1L] - 1L
        if (b >= a) intToUtf8(cp[seq.int(a, b)]) else ""
      },
      ""
    )
  } else {
    character()
  }
  tail_txt <- if (ends[n_st] < n) {
    intToUtf8(cp[seq.int(ends[n_st] + 1L, n)])
  } else {
    ""
  }
  list(args = trimws(args), seps = seps, tail = tail_txt)
}

# Map `%mname(...)` on program line `line0` of `src` onto macro parameters.
# Returns list(vals = named character vector in params order for non-missing
# params, pieces = list of literal strings / param symbols for exact source
# reconstruction, close = trailing text including ")"), or NULL when arguments
# are not clean literals (containing no & or %).
script_r4_call_args <- function(src, line0, mname, params) {
  n_src <- length(src)
  if (line0 < 1L || line0 > n_src) {
    return(NULL)
  }
  end_ln <- min(n_src, line0 + 40L)
  lines_sub <- src[seq.int(line0, end_ln)]
  full <- paste(lines_sub, collapse = "\n")
  pm <- regexpr(
    paste0("(?i)%", mname, "(?![A-Za-z0-9_])"),
    full,
    perl = TRUE
  )[[1L]]
  if (pm < 0L) {
    return(NULL)
  }
  cp <- utf8ToInt(full)
  n <- length(cp)
  pos <- as.integer(pm) + nchar(mname, type = "chars") + 1L
  while (pos <= n && cp[pos] %in% c(32L, 9L, 10L, 13L)) {
    pos <- pos + 1L
  }
  if (pos > n) {
    return(NULL)
  }
  inner <- ""
  end_cp <- NA_integer_
  if (cp[pos] == 40L) {
    depth <- 0L
    q <- 0L
    st_in <- pos + 1L
    en_in <- NA_integer_
    end_cp <- NA_integer_
    i <- pos
    while (i <= n) {
      c1 <- cp[i]
      if (q != 0L) {
        if (c1 == q) {
          if (i < n && cp[i + 1L] == q) {
            i <- i + 2L
            next
          }
          q <- 0L
        }
        i <- i + 1L
        next
      }
      if (c1 == 39L || c1 == 34L) {
        q <- c1
        i <- i + 1L
        next
      }
      if (c1 == 40L) {
        depth <- depth + 1L
      } else if (c1 == 41L) {
        depth <- depth - 1L
        if (depth == 0L) {
          en_in <- i - 1L
          end_cp <- i
          break
        }
      }
      i <- i + 1L
    }
    if (is.na(en_in)) {
      return(NULL)
    }
    if (en_in >= st_in) {
      inner <- intToUtf8(cp[seq.int(st_in, en_in)])
    }
    # find last non-space character before closing paren to slice exact close tail
    last_nonsp <- en_in
    while (last_nonsp >= st_in && cp[last_nonsp] %in% c(32L, 9L, 10L, 13L)) {
      last_nonsp <- last_nonsp - 1L
    }
    if (end_cp > last_nonsp + 1L) {
      # preserve whitespace before ')' via tail from trimmed split below instead
    }
  } else if (cp[pos] != 59L) {
    return(NULL)
  }

  pnames <- vapply(params, function(p) p$name, "")
  vals <- rep(NA_character_, length(params))
  names(vals) <- pnames
  sp_parts <- script_top_commas(inner)
  raw_args <- sp_parts$args
  # empty positional slots (%m(, 5)) stay on the baseline macro path
  if (length(raw_args) > 0L && any(!nzchar(raw_args))) {
    return(NULL)
  }
  seps <- sp_parts$seps
  used <- rep(FALSE, length(params))
  slot_param <- integer(length(raw_args))
  slot_pref <- character(length(raw_args))
  next_pos <- 1L
  for (j in seq_along(raw_args)) {
    a <- raw_args[j]
    if (!nzchar(a)) {
      next
    }
    eq <- regexpr("=", a, fixed = TRUE)[[1L]]
    hit <- 0L
    if (eq > 1L) {
      nm <- tolower(trimws(substr(a, 1L, eq - 1L)))
      v <- trimws(substr(a, eq + 1L, nchar(a, type = "chars")))
      h <- match(nm, pnames)
      if (!is.na(h) && !used[h]) {
        vals[h] <- v
        used[h] <- TRUE
        hit <- h
        after_eq <- substr(a, eq + 1L, nchar(a, type = "chars"))
        sp_after <- regmatches(after_eq, regexpr("^[[:space:]]*", after_eq))[[1L]]
        slot_pref[j] <- paste0(substr(a, 1L, eq), sp_after)
      }
    }
    if (hit == 0L) {
      while (next_pos <= length(params) && used[next_pos]) {
        next_pos <- next_pos + 1L
      }
      if (next_pos > length(params)) {
        return(NULL)
      }
      vals[next_pos] <- trimws(a)
      used[next_pos] <- TRUE
      hit <- next_pos
      slot_pref[j] <- ""
    }
    slot_param[j] <- hit
  }
  # fill defaults for unsupplied parameters (passed at call site, omitted from text)
  for (k in seq_along(params)) {
    if (!used[k]) vals[k] <- trimws(params[[k]]$default %||% "")
  }
  # every param value needs to be non-empty and free of & or %
  if (any(is.na(vals) | !nzchar(vals) | grepl("[&%]", vals))) {
    return(NULL)
  }
  if (any(grepl("[;]", vals))) {
    return(NULL)
  }

  # build pieces rebuilding the original invocation text exactly
  used_slots <- slot_param > 0L
  keep_idx <- which(used_slots)
  # build cleanly with preallocated capacity
  n_keep <- length(keep_idx)
  cap_p <- 2L * n_keep + 3L
  pieces <- vector("list", cap_p)
  n_out <- 1L
  pieces[[1L]] <- paste0("%", mname, "(")
  for (r in seq_along(keep_idx)) {
    jj <- keep_idx[r]
    # separator: for first kept arg, text between "(" and its start (usually "");
    # for later kept arg, exact seps[jj - 1L] from source
    sep_txt <- if (r == 1L) "" else seps[jj - 1L]
    # use exact original separator; ensure ends with comma when args separated
    if (r > 1L && !grepl(",", sep_txt, fixed = TRUE)) {
      sep_txt <- ", "
    }
    lead_txt <- paste0(sep_txt, slot_pref[jj])
    if (nzchar(lead_txt)) {
      n_out <- n_out + 1L
      pieces[[n_out]] <- lead_txt
    }
    n_out <- n_out + 1L
    pieces[[n_out]] <- as.name(pnames[slot_param[jj]])
  }
  close_base <- if (length(keep_idx) > 0L && grepl("[^[:space:]]", sp_parts$tail)) {
    sp_parts$tail
  } else {
    ")"
  }
  # include the statement-terminating semicolon from the source when present
  after_paren <- if (is.na(end_cp)) pos else end_cp
  has_semi <- FALSE
  if (after_paren < n) {
    p_scan <- after_paren + 1L
    while (p_scan <= n && cp[p_scan] %in% c(32L, 9L, 10L, 13L)) {
      p_scan <- p_scan + 1L
    }
    has_semi <- p_scan <= n && cp[p_scan] == 59L
  }
  close_txt <- paste0(close_base, if (has_semi) ";" else "")
  pieces[[n_out + 1L]] <- close_txt
  length(pieces) <- n_out + 1L
  vals_clean <- unname(vals)
  vals_named <- stats::setNames(as.list(vals_clean), pnames)
  list(vals = vals_named, pieces = pieces)
}


# Build the R AST and formatted text of a rung-4 session verb and call site.
# The function runs macro expansion on session s via sas_deferred() so macro
# parameter scoping and side effects are the macro processor's own at run time.
# Build the R AST and air-compatible text (line width 80, indent 2, persistent
# line breaks) of a rung-4 session verb definition and its pipe call site.
# The function runs macro expansion on session s via sas_deferred() so macro
# parameter scoping and side effects are the macro processor's own at run time.
script_r4_emit <- function(def, arg_map, line0) {
  mname <- tolower(def$name)
  vals <- arg_map$vals
  pnames <- names(vals)
  n_p <- length(pnames)
  val_deparse <- vapply(vals, function(v) deparse(v), "")
  pipe_txt <- paste0(
    "s |> ",
    mname,
    "(",
    paste(val_deparse, collapse = ", "),
    ")"
  )
  lang <- parse(text = pipe_txt, keep.source = FALSE)[[1L]]
  if (nchar(pipe_txt, type = "width") <= 80L) {
    call_text <- pipe_txt
  } else {
    arg_lines <- paste0("    ", val_deparse)
    if (n_p > 1L) {
      arg_lines[seq_len(n_p - 1L)] <- paste0(arg_lines[seq_len(n_p - 1L)], ",")
    }
    call_text <- paste(c("s |>", paste0("  ", mname, "("), arg_lines, "  )"), collapse = "\n")
  }

  # air-stable multi-line call body for sas_deferred(s, sas_src(...))
  pieces <- arg_map$pieces
  n_pc <- length(pieces)
  piece_txt <- vapply(pieces, function(x) if (is.character(x)) deparse(x) else deparse(x), "")
  paste_lines <- vector("character", n_pc + 2L)
  paste_lines[1L] <- "      paste0("
  if (n_pc > 0L) {
    sfx_v <- c(rep(",", n_pc - 1L), "")
    paste_lines[seq.int(2L, n_pc + 1L)] <- paste0("        ", piece_txt, sfx_v)
  }
  paste_lines[n_pc + 2L] <- "      )"
  body_inner <- c(
    "  sas_deferred(",
    "    s,",
    "    sas_src(",
    paste0("      ", as.integer(line0), "L,"),
    paste_lines,
    "    )",
    "  )"
  )
  hdr1 <- paste0(
    mname,
    " <- function(s",
    if (n_p > 0L) paste0(", ", paste(pnames, collapse = ", ")) else "",
    ") {"
  )
  if (nchar(hdr1, type = "width") <= 80L) {
    fn_lines <- c(hdr1, body_inner, "}")
  } else {
    fml <- c("s", pnames)
    if (length(fml) > 1L) {
      fml[seq_len(length(fml) - 1L)] <- paste0(fml[seq_len(length(fml) - 1L)], ",")
    }
    fn_lines <- c(paste0(mname, " <- function("), paste0("  ", fml), ") {", body_inner, "}")
  }
  fn_text <- paste(fn_lines, collapse = "\n")
  fn_ast <- parse(text = fn_text, keep.source = FALSE)[[1L]]
  list(lang = lang, call_text = call_text, fn_ast = fn_ast, fn_text = fn_text)
}

# Replace eligible spans of macro-generated step nodes from one pure template
# macro call with a synthetic rung-4 node per invocation. Calls on the same
# line are kept apart by column and macro_calls.
# Map sentinel values or symbols back to macro parameter symbols.
script_r4p_map <- function(ast, sent_to_par, proc = FALSE) {
  menv <- new.env(parent = emptyenv(), hash = TRUE)
  walk <- function(x) {
    if (is.symbol(x)) {
      s <- as.character(x)
      if (!is.null(sent_to_par[[s]])) {
        p <- sent_to_par[[s]]
        assign(p, TRUE, envir = menv)
        if (isTRUE(proc)) {
          # bare symbol in procedure form (by/var statement slot): inject value
          # at run time via !!param so rlang quosure capture supplies it.
          return(rlang::call2("!", rlang::call2("!", as.name(p))))
        }
        return(as.name(p))
      }
      return(x)
    }
    if (is.atomic(x) && length(x) == 1L && !is.null(x)) {
      if (is.character(x) && !is.na(x) && !is.null(sent_to_par[[x]])) {
        assign(sent_to_par[[x]], TRUE, envir = menv)
        return(as.name(sent_to_par[[x]]))
      }
      if (is.numeric(x) && !is.na(x)) {
        key <- format(x, scientific = FALSE, trim = TRUE)
        if (!is.null(sent_to_par[[key]])) {
          assign(sent_to_par[[key]], TRUE, envir = menv)
          return(as.name(sent_to_par[[key]]))
        }
      }
      return(x)
    }
    if (is.call(x)) {
      if (identical(x[[1L]], as.name("$")) && length(x) == 3L) {
        tag <- x[[3L]]
        tc <- if (is.symbol(tag)) {
          as.character(tag)
        } else if (is.character(tag)) {
          tag
        } else {
          ""
        }
        if (nzchar(tc) && !is.null(sent_to_par[[tc]])) {
          assign(sent_to_par[[tc]], TRUE, envir = menv)
          return(rlang::call2("[[", walk(x[[2L]]), as.name(sent_to_par[[tc]])))
        }
      }
      out <- x
      for (i in seq_along(out)) {
        if (identical(x[[1L]], as.name("$")) && i == 3L) {
          next
        }
        out[i] <- list(walk(x[[i]]))
      }
      return(out)
    }
    x
  }
  list(ast = walk(ast), matched = ls(menv, all.names = TRUE))
}

script_r4p_strip_src <- function(cl) {
  nms <- names(as.list(cl))
  keep <- is.null(nms) | !nms %in% ".sas_src"
  if (length(keep)) {
    keep[1L] <- TRUE
  }
  cl[keep]
}

# Every parameter symbol must sit in an R value position (never a formal, tag or target).
script_r4p_pos_ok <- function(ast, pnames) {
  bad <- FALSE
  walk <- function(x, parent = NULL, idx = 0L) {
    if (bad) {
      return(invisible(NULL))
    }
    if (is.symbol(x)) {
      s <- as.character(x)
      if (s %in% pnames && !is.null(parent)) {
        h <- if (is.call(parent) && is.symbol(parent[[1L]])) as.character(parent[[1L]]) else ""
        if (h %in% c("$", "::", ":::") || idx == 1L) {
          bad <<- TRUE
        }
        if (h %in% c("<-", "=", "<<-") && idx == 2L) bad <<- TRUE
      }
      return(invisible(NULL))
    }
    if (is.call(x)) {
      for (i in seq_along(x)) {
        if (identical(x[[1L]], as.name("function")) && i == 2L) {
          next
        }
        walk(x[[i]], x, i)
        if (bad) return(invisible(NULL))
      }
    }
    invisible(NULL)
  }
  walk(ast)
  !bad
}

# PROC rung-4 position check: dataset args (data/out) take plain value symbols;
# statement slots (by, var, etc.) take !!param rlang injection AST.
script_r4p_proc_pos_ok <- function(ast, pnames) {
  if (!is.call(ast) || !identical(ast[[1L]], as.name("sas_proc_step")) || length(ast) < 3L) {
    return(FALSE)
  }
  pc <- ast[[3L]]
  if (!is.call(pc) || !is.symbol(pc[[1L]]) || !startsWith(as.character(pc[[1L]]), "sas_proc_")) {
    return(FALSE)
  }
  if (identical(as.character(pc[[1L]]), "sas_proc_sql")) {
    return(FALSE)
  }
  has_par <- function(x) {
    if (is.symbol(x)) {
      return(as.character(x) %in% pnames)
    }
    if (is.call(x)) {
      for (i in seq_along(x)) {
        if (has_par(x[[i]])) return(TRUE)
      }
    }
    FALSE
  }
  # outside inner proc form call: only .sas_src and non-parameter args allowed
  top_args <- as.list(ast)[-c(1L, 2L, 3L)]
  top_nms <- names(top_args) %||% rep("", length(top_args))
  for (i in seq_along(top_args)) {
    if (!identical(top_nms[i], ".sas_src") && has_par(top_args[[i]])) return(FALSE)
  }
  # inside inner form call: each named arg must be data/out to carry param symbols
  p_args <- as.list(pc)[-1L]
  p_nms <- names(p_args) %||% rep("", length(p_args))
  # check param symbol sits under direct !! (nested two ! calls)
  bang_ok <- function(x, n_bang = 0L) {
    if (is.symbol(x)) {
      return(!as.character(x) %in% pnames || n_bang >= 2L)
    }
    if (is.call(x)) {
      nb <- if (identical(x[[1L]], as.name("!")) && length(x) == 2L) n_bang + 1L else 0L
      for (i in seq_along(x)) {
        if (!bang_ok(x[[i]], nb)) return(FALSE)
      }
    }
    TRUE
  }
  for (i in seq_along(p_args)) {
    a <- p_args[[i]]
    if (has_par(a)) {
      if (p_nms[i] %in% c("data", "out")) {
        if (!script_r4p_pos_ok(a, pnames)) return(FALSE)
      } else if (!bang_ok(a)) {
        return(FALSE)
      }
      if (!script_r4p_pos_ok(a, pnames)) return(FALSE)
    }
  }
  TRUE
}

script_r4p_int_ast <- function(v) {
  v <- as.integer(v)
  if (length(v) == 1L) {
    return(v)
  }
  as.call(c(list(as.name("c")), as.list(v)))
}

# Build sas_src(lines, paste0(...)) AST with step text parameterized by params.
script_r4p_src_ast <- function(lines, text, s_to_p) {
  ids <- names(s_to_p)
  pat <- paste0("\\Q", ids, "\\E", collapse = "|")
  m <- gregexpr(pat, text, perl = TRUE)[[1L]]
  n_hit <- if (m[1L] < 0L) 0L else length(m)
  ml <- attr(m, "match.length")
  n_pc <- 2L * n_hit + 2L
  pcs <- vector("list", n_pc)
  pos <- 1L
  pi <- 1L
  for (h in seq_len(n_hit)) {
    a <- m[h]
    b <- a + ml[h] - 1L
    if (a >= pos) {
      pcs[[pi]] <- substr(text, pos, a - 1L)
      pi <- pi + 1L
    }
    pcs[[pi]] <- as.name(s_to_p[[substr(text, a, b)]])
    pi <- pi + 1L
    pos <- b + 1L
  }
  pcs[[pi]] <- substr(text, pos, nchar(text))
  pi <- pi + 1L
  length(pcs) <- pi - 1L
  keep_pc <- vapply(pcs, function(z) !(is.character(z) && !nzchar(z)), logical(1L))
  pieces_nonnull <- pcs[keep_pc]
  paste_call <- as.call(c(list(as.name("paste0")), pieces_nonnull))
  rlang::call2("sas_src", script_r4p_int_ast(lines), paste_call)
}

script_r4p_set_src <- function(cl, src_ast) {
  cl[[".sas_src"]] <- src_ast
  cl
}

# Two-sentinel proof for pure DATA rung-4 translation into session verbs.
script_r4p_proof <- function(mdef_sas, mname, arg_map, span_nodes, mode, log) {
  vals <- arg_map$vals
  pnames <- names(vals)
  reserved_r <- c(
    "if",
    "else",
    "for",
    "while",
    "repeat",
    "function",
    "TRUE",
    "FALSE",
    "NULL",
    "Inf",
    "NaN",
    "NA",
    "in",
    "next",
    "break"
  )
  if (
    !length(pnames) ||
      any(make.names(pnames) != pnames) ||
      any(tolower(pnames) %in% c("s", "work")) ||
      any(pnames %in% reserved_r) ||
      "..." %in% pnames
  ) {
    return(list(ok = FALSE, reason = "param-name"))
  }
  kinds <- vapply(
    vals,
    function(v) {
      sv <- trimws(as.character(v)[1L])
      if (grepl("^[+-]?[0-9]+([.][0-9]*)?$", sv)) "num" else "id"
    },
    character(1L)
  )
  build_sents <- function(pfx) {
    sents <- character(length(kinds))
    for (k in seq_along(kinds)) {
      if (kinds[k] == "num") {
        base_num <- if (pfx == "A") 910000L else 970000L
        sents[k] <- sprintf("9%06d", (base_num + k * 13L) %% 999999L)
      } else {
        sents[k] <- if (pfx == "A") sprintf("zqa%04d", k * 11L) else sprintf("zqb%04d", k * 17L)
      }
    }
    sents
  }
  sA <- build_sents("A")
  sB <- build_sents("B")
  if (anyDuplicated(c(sA, sB))) {
    return(list(ok = FALSE, reason = "sentinel-collision"))
  }
  if (any(grepl(paste(sA, collapse = "|"), mdef_sas, fixed = FALSE))) {
    return(list(ok = FALSE, reason = "sentinel-in-source"))
  }
  ids <- sA[kinds == "id"]
  col_nm_list <- lapply(span_nodes, function(nd) {
    st <- nd$step$stmts %||% list()
    unlist(
      lapply(st, function(s1) {
        txt <- s1$text %||% ""
        if (!is.character(txt) || !length(txt) || !nzchar(txt[1L])) {
          return(character(0L))
        }
        tk <- tryCatch(sas_lex(txt[1L]), error = function(e) NULL)
        if (is.null(tk) || !nrow(tk)) {
          return(character(0L))
        }
        unique(tk$value[tk$type == "name"])
      }),
      use.names = FALSE
    )
  })
  col_all <- unique(c("v1", unlist(col_nm_list, use.names = FALSE), ids, sB[kinds == "id"]))
  make_dummy <- function() {
    df <- as.data.frame(stats::setNames(
      replicate(length(col_all), numeric(0L), simplify = FALSE),
      col_all
    ))
    df
  }
  ids_all <- union(ids, sB[kinds == "id"])
  w_sent <- stats::setNames(lapply(ids_all, function(...) make_dummy()), ids_all)
  p_kw <- vapply(arg_map$param_defs_kw %||% list(), function(z) isTRUE(z), logical(1L))
  if (length(p_kw) != length(pnames)) {
    p_kw <- rep(FALSE, length(pnames))
  }
  build_call_txt <- function(sv) {
    toks <- character(length(sv))
    for (k in seq_along(sv)) {
      pre <- if (isTRUE(p_kw[k])) paste0(pnames[k], "=") else ""
      toks[k] <- paste0(pre, sv[k])
    }
    paste0("%", mname, "(", paste(toks, collapse = ", "), ");")
  }
  mk_tr <- function(sv) {
    cl <- build_call_txt(sv)
    tryCatch(sas_translate(paste(mdef_sas, cl, sep = "\n"), work = w_sent), error = function(e) e)
  }
  trA <- mk_tr(sA)
  if (inherits(trA, "condition")) {
    return(list(ok = FALSE, reason = "translate-A"))
  }
  trB <- mk_tr(sB)
  if (inherits(trB, "condition")) {
    return(list(ok = FALSE, reason = "translate-B"))
  }

  raw_a <- Filter(
    function(nd) {
      nd$type %in%
        c("data", "proc") &&
        !isTRUE(nd$macro_src) &&
        length(nd$macro_stack %||% list()) > 0L &&
        tolower(as.character(nd$macro_stack[[1L]])) == mname
    },
    trA$script$nodes
  )
  raw_b <- Filter(
    function(nd) {
      nd$type %in%
        c("data", "proc") &&
        !isTRUE(nd$macro_src) &&
        length(nd$macro_stack %||% list()) > 0L &&
        tolower(as.character(nd$macro_stack[[1L]])) == mname
    },
    trB$script$nodes
  )
  n_span <- length(span_nodes)
  if (length(raw_a) != n_span || length(raw_b) != n_span || n_span == 0L) {
    return(list(ok = FALSE, reason = "step-count"))
  }
  ok_type <- vapply(
    raw_a,
    function(nd) {
      nd$type == "data" ||
        (nd$type == "proc" && !(tolower(nd$name %||% "") %in% c("sql", "datasets", "copy")))
    },
    logical(1L)
  )
  if (!all(ok_type)) {
    return(list(ok = FALSE, reason = "proc-kind"))
  }
  sA_map <- as.list(stats::setNames(pnames, sA))
  sB_map <- as.list(stats::setNames(pnames, sB))
  step_fn <- function(k) {
    sa <- script_node_impl(raw_a[[k]], mode, log)
    sb <- script_node_impl(raw_b[[k]], mode, log)
    if (inherits(sa, "sasonr_script_nodes") || inherits(sb, "sasonr_script_nodes")) {
      return(list(ok = FALSE, reason = "multi-node-step"))
    }
    is_d_a <- identical(sa$lang[[1L]], as.name("sas_data_step"))
    is_d_b <- identical(sb$lang[[1L]], as.name("sas_data_step"))
    is_p_a <- identical(sa$lang[[1L]], as.name("sas_proc_step"))
    is_p_b <- identical(sb$lang[[1L]], as.name("sas_proc_step"))
    if (!((is_d_a && is_d_b) || (is_p_a && is_p_b))) {
      return(list(ok = FALSE, reason = "not-session-step"))
    }
    if (is_d_a) {
      nms_sd <- names(as.list(sa$lang))
      if (!is.null(nms_sd) && any(nms_sd %in% c("set", "merge", "level"))) {
        return(list(ok = FALSE, reason = "data-form-step"))
      }
    } else {
      pa <- sa$lang[[3L]]
      pb <- sb$lang[[3L]]
      if (!is.call(pa) || !is.call(pb) || !identical(pa[[1L]], pb[[1L]])) {
        return(list(ok = FALSE, reason = "proc-form-mismatch"))
      }
    }
    fns <- c(
      all.names(sa$lang, functions = TRUE, unique = TRUE),
      all.names(sb$lang, functions = TRUE, unique = TRUE)
    )
    if (any(fns %in% c("sas_deferred", "sas_rt_untranslated", "sas_global"))) {
      return(list(ok = FALSE, reason = "untranslated-step-code"))
    }
    ma <- script_r4p_map(sa$lang, sA_map, proc = !is_d_a)
    mb <- script_r4p_map(sb$lang, sB_map, proc = !is_d_b)
    da <- paste(deparse(script_r4p_strip_src(ma$ast), width.cutoff = 500L), collapse = "\n")
    db <- paste(deparse(script_r4p_strip_src(mb$ast), width.cutoff = 500L), collapse = "\n")
    if (!identical(da, db)) {
      return(list(ok = FALSE, reason = "sentinel-ast-diff"))
    }
    pos_ok <- if (is_d_a) {
      script_r4p_pos_ok(ma$ast, pnames)
    } else {
      script_r4p_proc_pos_ok(ma$ast, pnames)
    }
    if (!pos_ok) {
      return(list(
        ok = FALSE,
        reason = if (is_d_a) "param-nonvalue-position" else "proc-param-position"
      ))
    }
    lines_k <- script_lines_of(as.integer(span_nodes[[k]]$line), span_nodes[[k]]$sas %||% "")
    src_ast <- script_r4p_src_ast(lines_k, raw_a[[k]]$sas, sA_map)
    list(
      ok = TRUE,
      body_ast = script_r4p_set_src(ma$ast, src_ast),
      matched = ma$matched
    )
  }
  res <- lapply(seq_len(n_span), step_fn)
  bad_idx <- which(!vapply(res, function(r) isTRUE(r$ok), logical(1L)))
  if (length(bad_idx)) {
    return(list(ok = FALSE, reason = res[[bad_idx[1L]]]$reason))
  }
  all_matched <- unique(unlist(lapply(res, `[[`, "matched"), use.names = FALSE))
  if (!all(pnames %in% all_matched)) {
    return(list(ok = FALSE, reason = "param-not-mapped"))
  }
  list(
    ok = TRUE,
    reason = "ok",
    body_asts = lapply(res, `[[`, "body_ast"),
    param_kinds = kinds
  )
}

script_r4p_fn <- function(mname, pnames, body_asts) {
  step_lines_list <- lapply(body_asts, function(cl) cg_format(cl, 2L, 0L, 2L))
  body_ind <- paste0("  ", unlist(step_lines_list, use.names = FALSE))
  fml <- c("s", pnames)
  hdr1 <- paste0(mname, " <- function(", paste(fml, collapse = ", "), ") {")
  if (nchar(hdr1, type = "width") <= 80L) {
    hdr_lines <- hdr1
  } else {
    fml_s <- fml
    fml_s[seq_len(length(fml_s) - 1L)] <- paste0(fml_s[seq_len(length(fml_s) - 1L)], ",")
    hdr_lines <- c(paste0(mname, " <- function("), paste0("  ", fml_s), ") {")
  }
  fn_lines <- c(hdr_lines, body_ind, "  s", "}")
  fn_text <- paste(fn_lines, collapse = "\n")
  fn_ast <- parse(text = fn_text, keep.source = FALSE)[[1L]]
  list(text = fn_text, ast = fn_ast)
}

script_r4p_call <- function(mname, arg_map, param_kinds) {
  vals <- arg_map$vals
  n_p <- length(vals)
  rvals <- lapply(seq_len(n_p), function(k) {
    v <- as.character(vals[[k]])
    if (isTRUE(unname(param_kinds)[k] == "num")) as.numeric(v) else v
  })
  val_deparse <- vapply(rvals, function(v) deparse(v), character(1L))
  pipe_full <- paste0("s |> ", mname, "(", paste(val_deparse, collapse = ", "), ")")
  if (nchar(pipe_full, type = "width") <= 80L) {
    call_text <- pipe_full
  } else {
    arg_lines <- paste0("    ", val_deparse)
    if (n_p > 1L) {
      arg_lines[seq_len(n_p - 1L)] <- paste0(arg_lines[seq_len(n_p - 1L)], ",")
    }
    call_text <- paste(c("s |>", paste0("  ", mname, "("), arg_lines, "  )"), collapse = "\n")
  }
  list(lang = parse(text = call_text, keep.source = FALSE)[[1L]], text = call_text)
}

script_r4_prepare <- function(nodes, macro_defs, src, mode = "translation", log = "sas") {
  if (!length(nodes) || !length(macro_defs) || !length(src)) {
    return(list(nodes = nodes))
  }
  menv <- new.env(parent = emptyenv(), hash = TRUE)
  for (d in macro_defs) {
    menv[[tolower(d$name)]] <- d
  }
  summ <- macro_static_all(menv)

  n <- length(nodes)
  out <- vector("list", n)
  n_out <- 0L
  used_fn <- new.env(parent = emptyenv(), hash = TRUE)
  proof_env <- new.env(parent = emptyenv(), hash = TRUE)
  pure_names_env <- new.env(parent = emptyenv(), hash = TRUE)
  pure_idx <- rep(FALSE, n)
  mdef_env <- new.env(parent = emptyenv(), hash = TRUE)
  for (mi in seq_len(n)) {
    z <- nodes[[mi]]
    if (is.list(z) && identical(z$type, "macro") && !is.null(z$sas)) {
      zt <- z$sas %||% ""
      nm_g <- regexpr("(?i)%macro[[:space:]]+[A-Za-z_][A-Za-z0-9_]*", zt, perl = TRUE)
      if (nm_g[1L] > 0L) {
        frag <- substr(zt, nm_g[1L], nm_g[1L] + attr(nm_g, "match.length")[1L] - 1L)
        mkey <- tolower(sub("(?i)^%macro[[:space:]]+", "", frag))
        mdef_val <- list(sas = z$sas, lines = script_lines_of(as.integer(z$line), zt), def_idx = mi)
        mdef_env[[mkey]] <- mdef_val
      }
    }
  }

  i <- 1L
  while (i <= n) {
    nd <- nodes[[i]]
    ms <- nd$macro_stack
    nd_col <- as.integer(nd$col %||% 1L)
    if (
      is.list(nd) && length(ms) == 1L && nd$type %in% c("data", "proc") && !isTRUE(nd$macro_src)
    ) {
      mname <- tolower(as.character(ms[[1L]]))
      ln0 <- as.integer(nd$line)
      j <- i
      while (j + 1L <= n) {
        nx <- nodes[[j + 1L]]
        if (!is.list(nx) || is.null(nx$line) || as.integer(nx$line) != ln0) {
          break
        }
        if (as.integer(nx$col %||% 1L) != nd_col) {
          break
        }
        if (!identical(nx$macro_calls, nd$macro_calls)) {
          break
        }
        if (is.null(nx$macro_stack) || length(nx$macro_stack) != 1L) {
          break
        }
        j <- j + 1L
      }
      clean_span <- TRUE
      for (k in seq.int(i, j)) {
        nk <- nodes[[k]]
        if (
          isTRUE(nk$macro_src) ||
            !nk$type %in% c("data", "proc") ||
            length(nk$macro_stack) != 1L ||
            tolower(as.character(nk$macro_stack[[1L]])) != mname
        ) {
          clean_span <- FALSE
          break
        }
      }
      s <- summ[[mname]]
      elig <- clean_span &&
        !is.null(s) &&
        length(s$params) > 0L &&
        isTRUE(s$has_steps) &&
        (s$n_macro_tokens %||% 1L) == 0L &&
        !isTRUE(s$interleave) &&
        !isTRUE(s$has_let) &&
        !isTRUE(s$has_if_do) &&
        !isTRUE(s$has_macro_fn) &&
        !isTRUE(s$has_indirect) &&
        length(s$free_reads) == 0L &&
        length(s$free_writes %||% character()) == 0L &&
        length(s$calls) == 0L
      line_txt <- src[ln0]
      m_tokens <- gregexpr("%[A-Za-z_]", line_txt, perl = TRUE)[[1L]]
      n_m_tokens <- if (m_tokens[1L] > 0L) length(m_tokens) else 0L
      own_line <- n_m_tokens == 1L &&
        grepl(paste0("(?i)^[[:space:]]*%", mname, "(?![A-Za-z0-9_])"), line_txt, perl = TRUE) &&
        grepl(";[[:space:]]*$", line_txt)
      if (elig && own_line) {
        def <- get0(mname, envir = menv, inherits = FALSE)
        arg_map <- if (
          !is.null(def) && !isTRUE(def$parmbuff) && !grepl("%goto", def$body, ignore.case = TRUE)
        ) {
          script_r4_call_args(src, ln0, mname, def$params)
        } else {
          NULL
        }
        if (!is.null(arg_map)) {
          wide_arg <- any(
            nchar(vapply(arg_map$vals, function(v) deparse(v), character(1L)), type = "width") > 60L
          )
          if (!wide_arg) {
            span_lines <- sort(unique(unlist(
              lapply(nodes[i:j], function(z) z$sas_lines %||% as.integer(z$line)),
              use.names = FALSE
            )))
            span_sas <- paste(
              vapply(nodes[i:j], function(z) z$sas %||% "", character(1L)),
              collapse = "\n"
            )
            call_verb <- if (j == i && nd$type == "data") "data" else mname

            # Try pure DATA rung-4 proof (cached per macro and numeric/name kind vector).
            pv <- arg_map$vals
            kind_vec <- vapply(
              pv,
              function(v) {
                sv <- trimws(as.character(v)[1L])
                if (grepl("^[+-]?[0-9]+([.][0-9]*)?$", sv)) "num" else "id"
              },
              character(1L)
            )
            ck <- paste0(mname, "|", paste(kind_vec, collapse = ","))
            md_info <- if (exists(mname, envir = mdef_env, inherits = FALSE)) {
              mdef_env[[mname]]
            } else {
              NULL
            }
            pr <- NULL
            if (!is.null(md_info) && exists(ck, envir = proof_env, inherits = FALSE)) {
              pr <- proof_env[[ck]]
            } else if (!is.null(md_info)) {
              arg_for_proof <- arg_map
              arg_for_proof$param_defs_kw <- lapply(def$params, function(z) isTRUE(z$keyword))
              pr <- script_r4p_proof(
                md_info$sas,
                mname,
                arg_for_proof,
                nodes[i:j],
                mode,
                log
              )
              if (isTRUE(pr$ok)) {
                fne <- script_r4p_fn(mname, names(arg_map$vals), pr$body_asts)
                pr$fn_text <- fne$text
                pr$fn_ast <- fne$ast
              }
              proof_env[[ck]] <- pr
            }

            if (!is.null(pr) && isTRUE(pr$ok)) {
              cm <- script_r4p_call(mname, arg_map, pr$param_kinds)
              emit_pure_def <- !exists(mname, envir = used_fn, inherits = FALSE)
              fn_node_pure <- if (emit_pure_def) {
                fn_node <- new_script_node(
                  verb = paste0("rung4_def_", mname),
                  lang = pr$fn_ast,
                  text = pr$fn_text,
                  sas = md_info$sas,
                  lines = md_info$lines,
                  kind = "static"
                )
                script_rung_meta(fn_node, "rung4", detail = "translated-session-verbs")
              } else {
                NULL
              }
              syn <- list(
                type = "macro_rung4",
                line = ln0,
                col = nd_col,
                sas = span_sas,
                macro_stack = list(),
                macro_calls = nd$macro_calls,
                r4_verb = call_verb,
                r4_lang = cm$lang,
                r4_text = cm$text,
                r4_emit_def = emit_pure_def,
                r4_fn_node = fn_node_pure,
                r4_sas_lines = as.integer(span_lines),
                r4_pure = TRUE,
                r4_proof_reason = "ok"
              )
              n_out <- n_out + 1L
              out[n_out] <- list(syn)
              pure_idx[seq.int(i, j)] <- TRUE
              assign(mname, TRUE, envir = pure_names_env)
              assign(mname, TRUE, envir = used_fn)
              i <- j + 1L
              next
            }

            pr_reason <- if (is.null(pr)) "no-proof-candidate" else pr$reason
            em <- script_r4_emit(def, arg_map, ln0)
            emit_def <- !exists(mname, envir = used_fn, inherits = FALSE)
            syn <- list(
              type = "macro_rung4",
              line = ln0,
              col = nd_col,
              sas = span_sas,
              macro_stack = list(),
              macro_calls = nd$macro_calls,
              r4_verb = call_verb,
              r4_lang = em$lang,
              r4_text = em$call_text,
              r4_emit_def = emit_def,
              r4_fn_node = if (emit_def) {
                fn_node <- new_script_node(
                  verb = paste0("rung4_def_", mname),
                  lang = em$fn_ast,
                  text = em$fn_text,
                  sas = span_sas,
                  lines = span_lines,
                  kind = "static"
                )
                script_rung_meta(fn_node, "rung4", detail = "template-session-verb")
              } else {
                NULL
              },
              r4_sas_lines = as.integer(span_lines),
              r4_pure = FALSE,
              r4_proof_reason = pr_reason
            )
            n_out <- n_out + 1L
            out[n_out] <- list(syn)
            if (emit_def) {
              assign(mname, TRUE, envir = used_fn)
            }
            i <- j + 1L
            next
          }
        }
      }
    }
    n_out <- n_out + 1L
    out[n_out] <- list(nd)
    i <- i + 1L
  }
  length(out) <- n_out

  # Omit macro definition on session only when every invocation and reference
  # of this macro went through pure rung-4 translation (function is standalone).
  pure_mnames <- ls(pure_names_env, all.names = TRUE)
  drop_def <- rep(FALSE, length(out))
  if (length(pure_mnames)) {
    for (pm in pure_mnames) {
      md_info <- if (exists(pm, envir = mdef_env, inherits = FALSE)) mdef_env[[pm]] else NULL
      if (is.null(md_info)) {
        next
      }
      all_pure <- TRUE
      out_pos_vec <- integer(length(out))
      n_def_hits <- 0L
      for (oi in seq_along(out)) {
        oz <- out[[oi]]
        if (is.list(oz) && identical(oz$type, "macro")) {
          onm <- grepl(
            paste0("(?i)%macro[[:space:]]+", pm, "(?![A-Za-z0-9_])"),
            oz$sas %||% "",
            perl = TRUE
          )
          if (isTRUE(onm)) {
            n_def_hits <- n_def_hits + 1L
            out_pos_vec[n_def_hits] <- oi
            next
          }
        }
        if (isTRUE(oz$r4_pure)) {
          next
        }
        if (
          is.list(oz) &&
            length(oz$macro_stack %||% list()) > 0L &&
            tolower(as.character(oz$macro_stack[[1L]])) == pm
        ) {
          all_pure <- FALSE
          break
        }
        if (is.list(oz) && length(oz$macro_calls %||% character()) > 0L) {
          mc_all <- paste(oz$macro_calls, collapse = " ")
          if (grepl(paste0("(?i)%", pm, "(?![A-Za-z0-9_])"), mc_all, perl = TRUE)) {
            all_pure <- FALSE
            break
          }
        }
      }
      if (all_pure && n_def_hits == 1L) {
        drop_def[out_pos_vec[1L]] <- TRUE
      }
    }
  }
  if (any(drop_def)) {
    out <- out[!drop_def]
  }
  list(nodes = out)
}


script_raw <- function(
  nodes,
  mode,
  inputs,
  src = character(),
  chunk_lines = integer(),
  macro_defs = list()
) {
  # The coverage check needs one scan of the whole program.  Keep it lazy: a
  # run that never asks for a script must not pay for that scan; sas_script()
  # performs it and fails loud with a gap.
  structure(
    list(
      nodes = nodes,
      mode = mode,
      inputs = inputs,
      src = src,
      uncovered = NULL,
      check = list(nodes = nodes, src = src, chunk_lines = chunk_lines),
      macro_defs = macro_defs
    ),
    class = "sasonr_script_raw"
  )
}

# ---- the IR ------------------------------------------------------------------

# `log`: "sas" (the script writes the log) or "none" (spec 20 D15: no
# source echo, line numbers or NOTE places in the calls; script_node()).
script_ir <- function(nodes, mode, inputs, src = character(), log = "sas", macro_defs = list()) {
  nodes <- script_macro_src_check(nodes, src)
  nodes <- script_macro_sets(nodes)
  nodes <- script_r4_prepare(nodes, macro_defs, src, mode = mode, log = log)$nodes
  extra <- sum(
    vapply(
      nodes,
      function(nd) {
        if (!is.null(nd$step) && length(nd$step$titles)) length(nd$step$titles) else 0L
      },
      1L
    )
  )
  cap_n <- length(nodes) + extra + length(macro_defs) + 4L
  out <- vector("list", cap_n)
  pos <- vector("list", cap_n)
  n_out <- 0L
  # the sas_macro_let() calls, placed before node `at` of `out` at the end
  # (they take no comments)
  sets <- vector("list", length(nodes))
  n_sets <- 0L
  k <- 1L
  while (k <= length(nodes)) {
    nd <- nodes[[k]]
    if (identical(nd$type, "macro_rung4")) {
      if (!is.null(nd$r4_fn_node)) {
        n_out <- n_out + 1L
        if (!is.null(nd$r4_proof_reason)) {
          nd$r4_fn_node$r4_proof_reason <- nd$r4_proof_reason
        }
        out[[n_out]] <- nd$r4_fn_node
        pos[[n_out]] <- list(line = as.integer(nd$line), col = as.integer(nd$col %||% 1L))
      }
      n_out <- n_out + 1L
      call_node <- new_script_node(
        verb = nd$r4_verb,
        lang = nd$r4_lang,
        text = nd$r4_text,
        sas = nd$sas,
        lines = nd$r4_sas_lines,
        kind = "static"
      )
      call_node$macro_calls <- nd$macro_calls
      call_node <- script_rung_meta(
        call_node,
        "rung4",
        detail = if (isTRUE(nd$r4_pure)) "translated-session-verbs" else "template-session-verb"
      )
      if (!is.null(nd$r4_proof_reason)) {
        call_node$r4_proof_reason <- nd$r4_proof_reason
      }
      out[[n_out]] <- call_node
      pos[[n_out]] <- list(line = as.integer(nd$line), col = as.integer(nd$col %||% 1L))
      k <- k + 1L
      next
    }
    if (identical(nd$type, "macro_set")) {
      n_sets <- n_sets + 1L
      sets[[n_sets]] <- list(at = n_out + 1L, node = script_node_macro_set(nd, mode))
      k <- k + 1L
      next
    }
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
      n_out <- n_out + 1L
      out[[n_out]] <- script_node_sql(
        paste(parts, collapse = "\n"),
        first,
        last,
        mode,
        moved,
        prog_end,
        log = log
      )
      pos[[n_out]] <- list(line = as.integer(first), col = nd$col %||% 1L)
      next
    }
    # ODS RESULTS changes no output: no call in the script
    if (identical(nd$type, "global") && identical(nd$kind, "ods_results")) {
      k <- k + 1L
      next
    }
    # a %INCLUDE statement: the steps of the included file follow as nodes
    if (nd$type %in% c("macro", "deferred") && script_include_only(nd$sas)) {
      k <- k + 1L
      next
    }
    node <- script_node(nd, mode, log)
    if (inherits(node, "sasonr_script_nodes")) {
      n_nodes <- length(node)
      for (j in seq_len(n_nodes)) {
        nj <- node[[j]]
        nj$macro_stack <- nd$macro_stack %||% list()
        nj$macro_calls <- if (j == n_nodes && !isTRUE(nd$macro_src)) nd$macro_calls else character()
        n_out <- n_out + 1L
        out[[n_out]] <- nj
        pos[[n_out]] <- list(
          line = as.integer(nj$sas_lines[1]),
          col = if (j == n_nodes && length(nj$macro_stack)) 1L else nd$col %||% 1L
        )
      }
      k <- k + 1L
      next
    }
    node$macro_stack <- nd$macro_stack %||% list()
    # (a step whose `.sas_src` shows its macro calls needs no comment naming them)
    node$macro_calls <- if (!isTRUE(nd$macro_src)) nd$macro_calls
    n_out <- n_out + 1L
    out[[n_out]] <- node
    # a step a macro generated starts at the invocation
    pos[[n_out]] <- list(
      line = as.integer(nd$line),
      col = if (length(node$macro_stack)) 1L else nd$col %||% 1L
    )
    k <- k + 1L
  }
  out <- out[seq_len(n_out)]
  pos <- pos[seq_len(n_out)]
  out <- script_comments(out, pos, src)
  out <- lapply(out, script_macro_call_lines)
  sets <- sets[seq_len(n_sets)]
  if (length(sets)) {
    at <- vapply(sets, `[[`, 1L, "at")
    grp <- split(lapply(sets, `[[`, "node"), factor(at, levels = seq_len(length(out) + 1L)))
    out <- unlist(
      lapply(seq_along(grp), function(j) c(grp[[j]], if (j <= length(out)) list(out[[j]]))),
      recursive = FALSE
    )
  }
  structure(
    out,
    class = "sasonr_script",
    mode = mode,
    inputs = inputs,
    log = log,
    gaps = script_gaps(out)
  )
}

# The "macro_set" nodes (script_macro_write()) that the script needs: those
# whose line no node runs through the macro processor again (open code,
# deferred text, a step whose `.sas_src` holds its macro calls); next to each
# other they become one node, the last value of each variable kept.
script_macro_sets <- function(nodes) {
  is_set <- vapply(nodes, function(n) identical(n$type, "macro_set"), TRUE)
  if (!any(is_set)) {
    return(nodes)
  }
  rerun <- unique(unlist(lapply(nodes[!is_set], function(n) {
    if (
      is.null(n$line) ||
        !(n$type %in% c("macro", "deferred", "macro_let", "macro_if") || isTRUE(n$macro_src))
    ) {
      return(integer())
    }
    seq.int(as.integer(n$line), length.out = mp_count_nl(n$sas %||% "") + 1L)
  })))
  keep <- !is_set | !vapply(nodes, function(n) isTRUE(n$line %in% rerun), TRUE)
  nodes <- nodes[keep]
  is_set <- is_set[keep]
  out <- vector("list", length(nodes))
  prev <- 0L
  for (k in seq_along(nodes)) {
    nd <- nodes[[k]]
    if (!is_set[[k]]) {
      out[[k]] <- nd
      next
    }
    vals <- as.list(nd$vars, all.names = TRUE, sorted = TRUE)
    if (prev && k == prev + 1L) {
      merged <- out[[prev]]
      merged$vals[names(vals)] <- vals
      out[prev] <- list(NULL)
      out[[k]] <- merged
    } else {
      out[[k]] <- list(type = "macro_set", line = nd$line, vals = vals, macro_stack = list())
    }
    prev <- k
  }
  Filter(Negate(is.null), out)
}

# A "macro_set" node: the sas_macro_let() call.  A value known only at run
# time (sas_translate()) cannot be written: the script fails loud.
script_node_macro_set <- function(nd, mode) {
  vals <- nd$vals
  rt <- vapply(vals, function(v) isTRUE(v$rt), TRUE)
  if (any(rt)) {
    abort_unsupported(
      paste0(
        "the script of a global macro variable set from a value known only at run time (",
        toupper(names(vals)[rt][1]),
        ") that no step of the script sets again"
      ),
      nd$line
    )
  }
  args <- lapply(vals, `[[`, "value")
  args <- args[order(names(args))]
  lang <- rlang::call2("sas_macro_let", quote(s), !!!args)
  new_script_node(
    "sas_macro_let",
    lang,
    script_text(lang),
    "",
    as.integer(nd$line),
    if (identical(mode, "trace")) "traced" else "static",
    why = "global macro variables that macro code on a translated line set"
  )
}

# The macro calls that generated a node (or are on its lines) as comment lines
# right above its code (below the comments of the step).
script_macro_call_lines <- function(node) {
  calls <- node$macro_calls
  if (!length(calls)) {
    return(node)
  }
  tl <- strsplit(node$text, "\n", fixed = TRUE)[[1]]
  at <- match(FALSE, startsWith(tl, "#"), nomatch = length(tl) + 1L)
  node$text <- paste(append(tl, paste0("# macro call, ", calls), after = at - 1L), collapse = "\n")
  node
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
      why = why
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
  sas_src(
    lines,
    stext,
    col = nd$src_col %||% 1L,
    places = nd$places,
    macro = isTRUE(nd$macro_src)
  )
}

script_src_lang <- function(lines, stext, nd) sas_src_lang(script_src_of(lines, stext, nd))

# ---- the script without the log (spec 20 D15) ---------------------------------
# With `log = "none"` a call keeps no bookkeeping that only the log reads:
# a verb whose SAS text gives only the source echo and the line numbers of
# the log (PROC verbs, OPTIONS, TITLE) is written without `.sas_src` and with
# a comment naming its program lines; the NOTE places of the run-time calls
# (`.at = c(line, col)`) are left out.  A DATA step keeps its `.sas_src`: its
# SAS text gives the variable attributes of its outputs and the row-by-row
# re-run.

# The comment that names program lines `lines`.
script_lines_comment <- function(lines) {
  a <- min(lines)
  b <- max(lines)
  if (a == b) paste("# SAS line", a) else paste0("# SAS lines ", a, "-", b)
}

# A translated step (or its declared-input form) without NOTE places: its
# display, the text of the items that change and the code that runs.
script_tr_none <- function(tr) {
  if (is.null(tr$disp)) {
    return(tr)
  }
  disp <- lapply(tr$disp, cg_strip_at)
  items <- tr$items %||% as.list(disp_items(tr$disp))
  be <- cg_backend()
  for (k in seq_along(disp)) {
    if (!identical(disp[[k]], tr$disp[[k]])) {
      items[[k]] <- cg_raw_expand(paste(cg_emit(be, disp[[k]]), collapse = "\n"))
    }
  }
  tr$disp <- disp
  tr$items <- items
  if (!is.null(tr$exprs)) {
    tr$exprs <- lapply(disp, cg_lang)
  }
  if (!is.null(tr$fn)) {
    tr$fn <- cg_strip_at(tr$fn)
  }
  tr
}

# `lang` without a `.sas_src = NULL` argument.
script_call_src <- function(lang) {
  if (".sas_src" %in% names(lang) && is.null(lang$.sas_src)) {
    lang$.sas_src <- NULL
  }
  lang
}

# The text of call `lang`; without `.sas_src`, below a comment that names
# its program lines.
script_text_log <- function(lang, lines) {
  if (".sas_src" %in% names(lang)) {
    script_text(lang)
  } else {
    script_text(lang, lead = script_lines_comment(lines))
  }
}

# The `.sas_src` of a verb whose SAS text the log alone reads: NULL without
# the log (a text with macro references resolved at run time keeps it).
script_src_log <- function(lines, stext, nd, log) {
  if (identical(log, "none") && !isTRUE(nd$macro_src)) {
    return(NULL)
  }
  script_src_lang(lines, stext, nd)
}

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

script_node <- function(nd, mode, log = "sas") {
  out <- script_node_impl(nd, mode, log)
  if (inherits(out, "sasonr_script_nodes")) {
    for (i in seq_along(out)) {
      out[[i]] <- script_rung_tag_node(out[[i]], nd)
    }
    return(out)
  }
  script_rung_tag_node(out, nd)
}

script_rung_tag_node <- function(out, nd) {
  if (is.null(out$text) || !is.list(out)) {
    return(out)
  }
  w <- out$why %||% ""
  if (identical(w, macro_interleave_why_text())) {
    return(script_rung_meta(out, "rung4", detail = "interleave-session-step"))
  }
  t_nd <- nd$type %||% ""
  if (identical(t_nd, "macro")) {
    return(script_rung_meta(out, "rung5", reason = "rung5:open-macro-step"))
  }
  if (
    identical(t_nd, "deferred") &&
      (length(nd$macro_calls %||% character()) > 0L || length(nd$macro_stack %||% list()) > 0L)
  ) {
    return(script_rung_meta(out, "rung5", reason = "rung5:deferred-macro-code"))
  }
  if (isTRUE(nd$macro_src)) {
    return(script_rung_meta(out, "rung5", reason = "rung5:expanded-in-place"))
  }
  out
}

script_node_impl <- function(nd, mode, log = "sas") {
  kind <- if (identical(mode, "trace")) "traced" else "static"
  line <- as.integer(nd$line)
  stext <- nd$sas %||% ""
  lines <- script_lines_of(line, stext)
  if (identical(nd$type, "put")) {
    args <- list(quote(s), nd$text)
    if (!identical(log, "none") && nzchar(stext)) {
      args$.sas_src <- script_src_lang(lines, stext, nd)
    }
    if (!nzchar(stext)) {
      # trace lines (MPRINT/MLOGIC/SYMBOLGEN and the %PUT lines of a macro
      # invocation) are already rendered by the macro processor; resolving
      # their &name again would report the macro's local parameters as
      # unresolved in the translated script
      args$resolve <- FALSE
    }
    lang <- rlang::call2("sas_macro_put", !!!args)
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
  if (identical(nd$type, "macro_let")) {
    args <- stats::setNames(list(nd$value), nd$name)
    lang <- rlang::call2("sas_macro_let", quote(s), !!!args)
    text <- script_text(lang)
    return(new_script_node(
      "sas_macro_let",
      lang,
      text,
      stext,
      lines,
      kind,
      why = "an open-code %LET statement"
    ))
  }
  if (identical(nd$type, "macro_if")) {
    calls <- lapply(nd$body, function(b) script_node(b, mode, log)$lang)
    lang <- rlang::call2("if", nd$cond, rlang::call2("{", !!!calls))
    text <- script_text(lang)
    return(new_script_node(
      "macro_if",
      lang,
      text,
      stext,
      lines,
      kind,
      why = "an open-code %IF %SYMEXIST block"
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
    # OPTIONS, TITLE, FOOTNOTE, LIBNAME as R arguments (script_global.R)
    lang <- if (length(st) == 1L) {
      gs_call(st[[1]], stext, script_src_log(lines, stext, nd, log))
    }
    if (!is.null(lang)) {
      lang <- script_call_src(lang)
      text <- script_text_log(lang, lines)
    } else if (!is.null(lang <- script_node_ods(nd, lines, stext, log))) {
      text <- script_text_log(lang, lines)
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
    if (identical(log, "none")) {
      tr <- script_tr_none(tr)
    }
    if (!is.null(form$form)) {
      f <- form$form
      if (identical(log, "none")) {
        f <- script_tr_none(f)
      }
      lang <- rlang::call2(
        "sas_data_step",
        quote(s),
        !!!ds_form_decl_args(f),
        f$fn,
        !!!if (length(tr$expect_cols)) list(.expect_cols = tr$expect_cols) else list(),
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
        !!!if (length(tr$expect_cols)) list(.expect_cols = tr$expect_cols) else list(),
        .sas_src = script_src_lang(lines, stext, nd),
        level = level
      )
      lang <- script_with_by(lang, tr$by)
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
    why <- if (isTRUE(nd$check)) "the step runs in syntax-check mode"
    return(new_script_node("data", lang, text, stext, lines, kind, outs, why))
  }
  name <- nd$name %||% ""
  # a PROC step of proc_api_spec: the R call of the step (proc_api.R)
  lang <- if (identical(nd$type, "proc") && !is.null(nd$probe_lang)) {
    nd$probe_lang
  } else if (identical(nd$type, "proc") && !is.null(nd$step)) {
    if (identical(nd$name, "copy")) {
      copy_call_of_ir(
        nd$step,
        if (!identical(log, "none") || isTRUE(nd$macro_src)) script_src_of(lines, stext, nd)
      )
    } else {
      proc_call_of_ir(
        nd$step,
        if (!identical(log, "none") || isTRUE(nd$macro_src)) script_src_of(lines, stext, nd)
      )
    }
  }
  if (!is.null(lang)) {
    verb <- paste0("sas_proc_", name)
    proc_node <- new_script_node(
      verb,
      lang,
      script_text_log(lang, lines),
      stext,
      lines,
      kind,
      outs,
      paste0("PROC ", toupper(name), " runs in the session")
    )
    if (identical(nd$type, "proc") && length(nd$step$titles)) {
      title_nodes <- lapply(nd$step$titles, script_title_node, kind = kind)
      return(structure(
        c(title_nodes, list(proc_node)),
        class = "sasonr_script_nodes"
      ))
    }
    return(proc_node)
  }
  lang <- rlang::call2("sas_deferred", quote(s), .sas_src = script_src_lang(lines, stext, nd))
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

# A TITLE / FOOTNOTE statement inside a PROC step: the verb call runs before
# the PROC verb, while the step's source echo stays on the PROC node.
script_title_node <- function(t, kind) {
  verb <- paste0("sas_", t$kind)
  args <- c(
    list(quote(s)),
    if (isTRUE(t$quoted) || nzchar(t$text)) list(text = t$text),
    if (!identical(t$level, 1L)) list(n = as.integer(t$level)),
    list(.echo = FALSE)
  )
  lang <- rlang::call2(verb, !!!args)
  new_script_node(
    verb,
    lang,
    script_text(lang),
    "",
    as.integer(t$line),
    kind,
    why = paste0(toupper(t$kind), " inside a PROC step")
  )
}

# The R call of a PROC COPY step (its procedure form, proc_copy.R).
copy_call_of_ir <- function(step, src = NULL) {
  args <- list(inlib = step$inlib, outlib = step$outlib)
  if (length(step$select)) {
    args$select <- step$select
  }
  if (length(step$exclude)) {
    args$exclude <- step$exclude
  }
  if (isTRUE(step$memtype_data)) {
    args$options <- rlang::call2("sas_copy_options", memtype = "data")
  }
  inner <- rlang::call2("sas_proc_copy", !!!args)
  if (is.null(src)) {
    rlang::call2("sas_proc_step", quote(s), inner)
  } else {
    rlang::call2("sas_proc_step", quote(s), inner, .sas_src = sas_src_lang(src))
  }
}

# The verb call of an ODS statement (sas_ods_verbs), or NULL when the
# statement has none (ODS TRACE, ODS ESCAPECHAR) or its text has macro
# references (the arguments hold the resolved values, `.sas_src` the text).
script_node_ods <- function(nd, lines, stext, log) {
  g <- nd$g
  if (is.null(g) || grepl("[&%]", stext)) {
    return(NULL)
  }
  args <- switch(
    g$kind,
    ods_listing = ,
    ods_html = ,
    ods_rtf = {
      dest <- sub("^ods_", "", g$kind)
      if (isTRUE(g$open)) {
        c(
          list("sas_ods_open", quote(s), dest),
          if (!is.null(g$file)) list(file = g$file),
          if (!is.null(g$style)) list(style = g$style),
          if (isTRUE(g$bodytitle)) list(bodytitle = TRUE)
        )
      } else {
        list("sas_ods_close", quote(s), dest)
      }
    },
    ods_all_close = list("sas_ods_close", quote(s), "_all_"),
    ods_output = {
      if (any(vapply(g$requests, function(r) isTRUE(r$match_all), NA))) {
        # MATCH_ALL cannot be expressed by the ODS output verb arguments;
        # keep the statement as SAS text so its source check and output agree.
        return(NULL)
      }
      req <- lapply(g$requests, function(r) r$ds)
      names(req) <- vapply(g$requests, function(r) paste(r$object, collapse = "."), "")
      c(list("sas_ods_output", quote(s)), req)
    },
    ods_proclabel = list("sas_ods_proclabel", quote(s), g$label),
    NULL
  )
  if (is.null(args)) {
    return(NULL)
  }
  lang <- rlang::call2(args[[1]], !!!args[-1], .sas_src = script_src_log(lines, stext, nd, log))
  script_call_src(lang)
}

script_node_sql <- function(
  stext,
  first,
  last,
  mode,
  moved = FALSE,
  prog_end = FALSE,
  log = "sas"
) {
  st <- script_stmts(stext)
  opts <- if (length(st) && identical(st[[1]]$key, "proc")) {
    sub("^sql[[:space:]]*", "", st[[1]]$rest)
  } else {
    ""
  }
  body <- st[if (length(st) && identical(st[[1]]$key, "proc")) -1L else seq_along(st)]
  body <- Filter(function(x) !identical(x$key, "quit"), body)
  sql <- paste(vapply(body, function(x) paste0(x$text, ";"), ""), collapse = "\n")
  # one clause per line (sql_format.R; the same statements, checked)
  sql <- sql_layout(sql)
  lines <- seq.int(first, max(first, last))
  src <- script_src_unknown(sas_src(lines, stext, end = prog_end), moved)
  # `sas_proc_step(s, sas_proc_sql(sql, options = sas_sql_options(...)))`;
  # options that sas_sql_options() does not take (or an ERROR in the PROC
  # SQL statement): the step as SAS text, in sas_deferred()
  oc <- script_sql_options_call(opts)
  lang <- if (!is.null(oc)) {
    inner <- rlang::call2("sas_proc_sql", sql)
    if (!is.null(oc$call)) {
      inner$options <- oc$call
    }
    if (identical(log, "none") && !prog_end) {
      rlang::call2("sas_proc_step", quote(s), inner)
    } else {
      rlang::call2("sas_proc_step", quote(s), inner, .sas_src = sas_src_lang(src))
    }
  } else {
    psrc <- sas_src(lines, paste0("proc sql", if (nzchar(opts)) " ", opts, ";\n", sql, "\nquit;"))
    rlang::call2("sas_deferred", quote(s), .sas_src = sas_src_lang(script_src_unknown(psrc, moved)))
  }
  text <- script_text_log(lang, lines)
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

# The BY argument of a function-of-work sas_data_step() call: the variables,
# with desc() for a DESCENDING BY.
script_by_lang <- function(by) {
  if (is.null(by) || !length(by$vars)) {
    return(NULL)
  }
  items <- lapply(seq_along(by$vars), function(k) {
    v <- rlang::sym(by$vars[k])
    if (isTRUE(by$descending[k])) rlang::call2("desc", v) else v
  })
  if (length(items) == 1L) items[[1L]] else rlang::call2("c", !!!items)
}

script_with_by <- function(lang, by) {
  by_lang <- script_by_lang(by)
  if (is.null(by_lang)) {
    return(lang)
  }
  parts <- as.list(lang)
  parts <- c(parts[1:3], list(by = by_lang), parts[-(1:3)])
  as.call(parts)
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
        # (a text with references resolved at run time: its text with the
        # probes, script_rt_probe_node())
        sas_src(lines, nd$sas_check %||% stext),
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

# R literals: a string; a raw string for SAS text is r_raw() (codegen_format.R).
r_str <- function(x) encodeString(x, quote = "\"")

# ---- rendering ---------------------------------------------------------------

#' The translation of a SAS program as an R script
#'
#' `sas_script()` turns the result of [sas_translate()] (the translation of
#' the program, before it runs) or of [sas_run()] (the trace of that run: the
#' code that ran) into a script: one call of a step verb per SAS step
#' ([sas_data_step()], [sas_proc_sort()], [sas_proc_step()] (with
#' [sas_proc_sql()] for PROC SQL), [sas_options()], [sas_title()],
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
#' A step a macro generated is written as R code like any other step; a
#' comment above it names the macro call (`# macro call, SAS line 12:
#' %derive(in = dm)`). Only the macro definitions and the macro code that
#' depends on run-time values stay SAS text.
#'
#' `log` chooses what the script writes besides the data: `"sas"` (the
#' default) the log, as [sas_run()] writes it; `"none"` the code without
#' what only the log needs, in a session without the log NOTEs of the steps
#' and without page headers (`sas_session(log = "none")`):
#'
#' * PROC steps, OPTIONS and TITLE statements have no `.sas_src`; a comment
#'   names their program lines (`# SAS lines 12-14`);
#' * the run-time calls of a DATA step have no `.at` argument (the line and
#'   column of their log messages);
#' * a DATA step keeps its `.sas_src`: its SAS text gives the variable
#'   attributes of its output data sets.
#'
#' The data sets are the same in both.
#'
#' @param x A `sasonr_translation` ([sas_translate()]) or a `sasonr_result`
#'   ([sas_run()]).
#' @param log `"sas"` (the default) or `"none"`; see Details.
#' @param tidy Removed: there is one code form; use `log = "none"` for a
#'   script without log NOTEs and page headers.
#' @return A `sasonr_script`: a list of step nodes, each with `verb`, `lang`
#'   (the call that runs the step), `text` (its R text), `sas` (the SAS text),
#'   `sas_lines` (its SAS lines), `macro_stack` (empty list), `include` (NULL),
#'   `kind` (`"static"`, `"deferred"` or `"traced"`) and `comments` (the SAS
#'   comments of the step: `lines` (the R comment lines), `line`, `position`
#'   (`"leading"` or `"trailing"`) and `place` (`"step"`: above the step verb,
#'   `"body"`: above the line of the generated code of the statement,
#'   `"after"`: below the last step)). Its attribute `gaps` is the gap table:
#'   a data frame with a row per step kept as SAS text (`sas_global()`,
#'   `sas_deferred()`): `kind`, `name` and its first SAS `line`.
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
#' sas_script(tr, log = "none")
#' @export
sas_script <- function(x, log = c("sas", "none"), tidy) {
  if (!missing(tidy)) {
    rlang::abort(
      c(
        "`tidy` was removed from `sas_script()`: there is one code form.",
        i = "Use `log = \"none\"` for a script without log output."
      ),
      class = "sasonr_error"
    )
  }
  log <- rlang::arg_match(log)
  result <- if (inherits(x, "sasonr_result")) x else NULL
  tr <- if (!is.null(result)) result$translation else x
  if (!inherits(tr, "sasonr_translation") || is.null(tr$script)) {
    rlang::abort(
      "`x` must be the result of `sas_translate()` or `sas_run()`.",
      class = "sasonr_error"
    )
  }
  raw <- tr$script
  coverage_note <- NULL
  if (is.null(raw$uncovered) && !is.null(raw$check)) {
    raw$uncovered <- script_coverage_check(
      raw$check$src,
      raw$check$nodes,
      raw$check$chunk_lines
    )
  }
  lines_unchecked <- !is.null(raw$uncovered) && !is.null(raw$uncovered$not_checked)
  if (!lines_unchecked && !is.null(raw$check) && !length(raw$check$chunk_lines)) {
    probe <- script_coverage_check(
      raw$check$src,
      raw$check$nodes,
      list(seq_along(raw$check$src))
    )
    lines_unchecked <- !is.null(probe) && !is.null(probe$not_checked)
  }
  script_shape_check(
    raw$src %||% character(),
    raw$nodes,
    events = if (!is.null(result)) result$log_events else tr$log_events,
    tokens = !lines_unchecked
  )
  if (!is.null(raw$uncovered)) {
    if (!is.null(raw$uncovered$not_checked)) {
      coverage_note <- raw$uncovered$not_checked
    } else {
      abort_unsupported(raw$uncovered$why, raw$uncovered$lines)
    }
  }
  out <- script_ir(
    raw$nodes,
    raw$mode,
    raw$inputs,
    raw$src %||% character(),
    log = log,
    macro_defs = raw$macro_defs %||% list()
  )
  if (!is.null(coverage_note)) {
    attr(out, "coverage_note") <- coverage_note
  }
  out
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
  body <- vapply(x, `[[`, "", "text")
  out <- c(
    head,
    if (!is.null(attr(x, "coverage_note"))) {
      paste0("# coverage not checked: ", attr(x, "coverage_note"))
    },
    "library(sasonr)",
    "",
    paste0(
      "s <- sas_session(",
      paste(
        c(
          if (length(inputs)) paste0("work = ", wl),
          if (identical(attr(x, "log"), "none")) "log = \"none\""
        ),
        collapse = ", "
      ),
      ")"
    ),
    "",
    paste0(body, "\n")
  )
  unlist(strsplit(paste(out, collapse = "\n"), "\n", fixed = TRUE))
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
    log = attr(x, "log")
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
  src = NULL,
  override_by = NULL,
  prog = NULL,
  override_vars = NULL
) {
  check_session(session)
  if (!rlang::is_string(text)) {
    rlang::abort("The SAS text must be a single string.", class = "sasonr_error")
  }
  if (!macro && is.null(expect_error)) {
    sas_src_check_unresolved(session, src)
  }
  line <- vctrs::vec_cast(line, integer())
  session_enter(session)
  on.exit(session_leave(session), add = TRUE)
  macro_session_local_options(session)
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
  # macro-time ERRORs (mac_eval_catch()): written and continued in "sas" mode
  old_rt_mode <- session$rt$on_error_mode
  session$rt$on_error_mode <- eng$on_error
  on.exit(session$rt$on_error_mode <- old_rt_mode, add = TRUE)
  eng$status <- "ok"
  eng$override <- override
  eng$override_vars <- override_vars
  eng$override_form <- isTRUE(form)
  eng$override_by <- override_by
  cm <- session$check_mode
  eng$syntax_check <- isTRUE(cm$on)
  eng$sc_pending <- isTRUE(cm$pending)
  eng$sc_pending_what <- cm$pending_what
  # a step built from R arguments (proc_api.R): run instead of parsing `text`
  if (!is.null(step)) {
    eng$prog_override <- structure(list(steps = list(step)), class = "sasonr_program")
  }
  if (!is.null(prog)) {
    eng$prog_override <- prog
    eng$skip_open_code <- TRUE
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
    sink <- code_sink(eng$mses)
    scan <- function() {
      mp_scan(msrc, eng$mses, sink, mode = "code")
      sink$finish()
    }
    if (eng$on_error == "sas") {
      # as in sas_run(): step ERRORs are handled by engine_exec(); a condition
      # that reaches this level was raised by the macro processor
      tryCatch(
        scan(),
        sasonr_syntax_error = function(e) macro_error_unsupported(e),
        sasonr_runtime_error = function(e) macro_error_unsupported(e)
      )
    } else {
      scan()
    }
  } else {
    session$rt$macro_lines <- integer()
    script_place_src(session, text, line, src)
    # PROC SQL runs each statement as soon as it is complete (as the macro
    # processor passes it on, code_sink()): an ERROR in one statement leaves
    # the next ones and QUIT to run
    if (!is.null(prog)) {
      engine_exec(eng, text, line)
    } else {
      chunks <- if (sql) script_sql_chunks(text, line) else list(list(text = text, line = line))
      for (k in seq_along(chunks)) {
        eng$chunk_no <- k
        engine_exec(eng, chunks[[k]]$text, chunks[[k]]$line)
      }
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
#' * The PROC verbs (PROC DATASETS, APPEND, DELETE) take R arguments
#'   (their own page, [sas_proc_verbs]); PROC SORT, MEANS, SUMMARY, UNIVARIATE, FREQ,
#'   TABULATE, COMPARE, CONTENTS, TRANSPOSE, RANK, PRINT and FORMAT steps are
#'   [sas_proc_step()] with the call of the procedure form
#'   ([sas_proc_sort()], [sas_proc_means()], [sas_proc_univariate()], [sas_proc_freq()],
#'   [sas_proc_tabulate()], [sas_proc_compare()], [sas_proc_contents()],
#'   [sas_proc_transpose()], [sas_proc_rank()], [sas_proc_print()],
#'   [sas_proc_format()]); a
#'   PROC SQL step is `sas_proc_step()` with [sas_proc_sql()].
#' * `sas_macro_put()`: in the trace of a run, the log lines a macro invocation
#'   wrote while it was expanded (outside its steps): %PUT output and the
#'   MLOGIC, MPRINT and SYMBOLGEN lines.
#' * `sas_macro_let()`: global macro variables that macro code set on a line
#'   the script runs as translated R code (a macro call inside a step, or
#'   open code that shares its line with a step), so that later steps see
#'   them.
#' * `sas_global()`: a global statement from its source (OPTIONS, TITLE,
#'   FOOTNOTE and LIBNAME have verbs with R arguments: [sas_options()]).
#' * `sas_deferred()`: a step kept as its SAS text (source with macro code,
#'   or a PROC step whose R call the translation does not write), run through
#'   the macro processor as in a program (a PROC SQL step runs each statement
#'   as soon as it is complete).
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
#' @param .expect_cols The variables the DATA step's declared inputs must
#'   have; a missing expected variable is an ERROR before the step runs.
#' @param fn A function of `work` whose body is the code of the step.
#' @param .sas_src The SAS source of the step or statement, [sas_src()]: its
#'   program lines and text (required for `sas_data_step()` with a function
#'   of `work`, for
#'   `sas_global()`, `sas_deferred()` and `sas_step_error()`; for the others
#'   it gives the line numbers of the log).
#' @param level `NULL` (the level of the translation) or `"L3"` (the step ran
#'   row by row).
#' @param set,merge,by,end,dow The procedure form of the DATA step (its
#'   declared inputs): the data sets of its SET or MERGE statement (names or
#'   [sas_dataset()]), its BY variables, the END= variable of SET, and
#'   `dow = TRUE` for a DO UNTIL (LAST.x) loop around SET and BY (one output
#'   row per BY group). With them `fn` is a function of one data frame: its
#'   [sas_data_output()] calls write the output data sets (without one, every
#'   row it returns goes to every data set of `data`; [sas_data_output()]). In the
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
#' @param ... For `sas_macro_let()`: global macro variables as `name = value`
#'   (a string; `NULL` deletes the variable, as %SYMDEL does).
#' @param text The lines a macro invocation wrote with %PUT.
#' @param line The program line of the macro invocation.
#' @param outputs The names of the data sets the stopped step leaves in WORK
#'   (`character()`: none).
#' @return The session, invisibly.
#' @examples
#' s <- sas_session(work = list(a = data.frame(x = c(2, 1, 3))))
#' s |> sas_proc_step(sas_proc_sort(data = "a", out = "b", by = desc(x)))
#' s |>
#'   sas_proc_step(sas_proc_means(
#'     data = "b",
#'     options = sas_means_options(noprint = TRUE),
#'     var = x,
#'     output = sas_means_output(out = "m", mean = xm)
#'   ))
#' sas_work(s)$m
#' # a step that stops with an ERROR: B2 is left with 0 observations, and the
#' # step after it is checked but not run
#' s |> sas_step_error(outputs = "b2", .sas_src = sas_src(1L, "data b2; set a; y = ; run;"))
#' s |> sas_proc_step(sas_proc_sort(data = "a", out = "c", by = x))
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
  dow = FALSE,
  .expect_cols = NULL
) {
  by_expr <- rlang::enexpr(by)
  if (!is.null(.expect_cols)) {
    check_session(session)
    if (!is.character(.expect_cols) || anyNA(.expect_cols)) {
      rlang::abort("`.expect_cols` must be a character vector.", class = "sasonr_error")
    }
    inputs <- unique(unlist(c(set, merge), use.names = FALSE))
    for (nm in inputs) {
      d <- session$work[[nm]]
      if (!is.null(d)) {
        miss <- setdiff(tolower(.expect_cols), tolower(names(d)))
        if (length(miss)) {
          rlang::abort(
            paste0(
              "the data set ",
              toupper(nm),
              " does not have the column ",
              toupper(miss[1]),
              " the translated step expects."
            ),
            class = "sasonr_unsupported"
          )
        }
      }
    }
  }
  # the procedure form (data_step_form.R): the inputs declared, the function
  # computes the step on one data frame
  if (!is.null(set) || !is.null(merge)) {
    if (!is.null(level)) {
      rlang::abort("`level` is not used with `set` or `merge`.", class = "sasonr_error")
    }
    if (!is.character(data)) {
      rlang::abort("`data` must be a character vector.", class = "sasonr_error")
    }
    by <- ds_form_by(by_expr)
    check_session(session)
    p <- ds_form_plan(session, data, fn, .sas_src, set, merge, by, end, dow)
    return(script_submit(
      session,
      p$text,
      p$line,
      macro = isTRUE(p$src$macro),
      override = p$code,
      form = TRUE,
      echo = p$echo,
      src = p$src
    ))
  }
  if (!is.null(end) || !isFALSE(dow)) {
    rlang::abort("`end` and `dow` go with `set` or `merge`.", class = "sasonr_error")
  }
  by_spec <- ds_data_step_by(by_expr)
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
  fn_env <- environment(fn)
  ov_vars <- NULL
  if (!is.null(fn_env)) {
    used_vars <- intersect(all.vars(body(fn), functions = FALSE), ls(fn_env, all.names = TRUE))
    used_vars <- setdiff(used_vars, "work")
    if (length(used_vars)) {
      ov_vars <- mget(used_vars, envir = fn_env, inherits = FALSE)
    }
  }
  script_submit(
    session,
    .sas_src$text,
    .sas_src$lines[1],
    macro = isTRUE(.sas_src$macro),
    override = exprs,
    level = level,
    src = .sas_src,
    override_by = by_spec,
    override_vars = ov_vars
  )
}

#' PROC DATASETS and other procedures as R calls
#'
#' Run a PROC DATASETS, APPEND or DELETE step in a session from R arguments; the log,
#' the listing and WORK of the session change as with [sas_run()]. These are
#' the calls [sas_script()] writes for these steps, and the calls
#' [sas_run()] itself runs for them.
#'
#' Options of the PROC statement are arguments: `data` names data
#' sets (`"adsl"`, `"lib.adsl"`; with data set options built by
#' [sas_dataset()]: `sas_dataset("adsl", where = sas_expr("age > 30"))`);
#' switches are `TRUE` (`nolist = TRUE`); valued options are strings or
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
#' @param data The input data set.
#' @param ... Switches and valued options of the PROC statement, and the
#'   statements. PROC SORT: see [sas_proc_sort()]. PROC MEANS, SUMMARY, UNIVARIATE, FREQ,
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
#' s |> sas_proc_step(sas_proc_sort(data = "a", out = "b", by = desc(id)))
#' sas_work(s)$b
#' s |>
#'   sas_proc_step(sas_proc_print(
#'     data = "b",
#'     options = sas_print_options(noobs = TRUE),
#'     var = c(id, x),
#'     where = sas_expr("id > 1")
#'   ))
#' cat(sas_ods_listing(s), sep = "\n")
#' @name sas_proc_verbs
NULL

#' Sort a data set as PROC SORT does
#'
#' `sas_proc_sort()` is the procedure form of PROC SORT. Called on a data
#' frame it returns the data frame sorted as PROC SORT sorts a data set: a
#' stable sort by the BY variables, missing values before every number,
#' character values in the SAS collating sequence.
#'
#' In a session the step is `sas_proc_step(s, sas_proc_sort(...))`
#' ([sas_proc_step()]): `data` and `out` then name data sets of the session,
#' and without `out` the step sorts `data` in place.
#'
#' @param data A data frame. Inside [sas_proc_step()]: the input data set of
#'   the session (a name or [sas_dataset()]; without it the last data set
#'   created).
#' @param ... The switches of the PROC SORT statement (`nodupkey`,
#'   `noduprecs`, `equals`, `noequals`, `force`, `tagsort`, `threads`,
#'   `nothreads`, `overwrite`, each `= TRUE`) and the statements: `by`
#'   (required; `by = c(usubjid, desc(age))` or the SAS text as strings) and
#'   `where` ([sas_expr()]).
#' @param out Inside [sas_proc_step()]: the output data set (a name or
#'   [sas_dataset()]). A call on a data frame does not take it.
#' @return The sorted data frame (a tibble, trailing blanks of character
#'   values removed). Inside [sas_proc_step()] the step runs in the session.
#' @examples
#' df <- data.frame(id = c(2, NA, 1), x = 1:3)
#' # missing values sort first
#' sas_proc_sort(df, by = id)
#' sas_proc_sort(data.frame(g = c("a", "a", "b")), by = g, nodupkey = TRUE)
#'
#' # in a session
#' s <- sas_session(work = list(a = df))
#' s |> sas_proc_step(sas_proc_sort(data = "a", out = "b", by = desc(id)))
#' sas_work(s)$b
#' @export
sas_proc_sort <- function(data, ..., out = NULL) {
  if (!is.data.frame(data)) {
    rlang::abort(
      c(
        "`data` of `sas_proc_sort()` must be a data frame.",
        i = "Inside `sas_proc_step()` it names a data set of the session instead."
      ),
      class = "sasonr_error"
    )
  }
  if (!is.null(out)) {
    rlang::abort(
      c(
        "`out` of `sas_proc_sort()` names a data set of a session.",
        i = "Use `sas_proc_step(s, sas_proc_sort(data = , out = , ...))`."
      ),
      class = "sasonr_error"
    )
  }
  member <- proc_form_data_name(substitute(data))
  tmp <- proc_form_import(stats::setNames(list(data), member))
  on.exit(tmp$close(), add = TRUE)
  # an ERROR of the step is an R error here: there is no log to read
  old <- options(sasonr.on_error = "abort")
  on.exit(options(old), add = TRUE)
  proc_verb_args("sort", tmp, list(data = member), rlang::enexprs(...), parent.frame(), NULL)
  sas_work(tmp)[[1]]
}

# The PROC SORT step of sas_proc_step() in the session.
sort_step_submit <- function(session, expr, env, .sas_src, .expect_cols = NULL) {
  args <- sort_form_args(expr)
  ds <- lapply(args[intersect(c("data", "out"), names(args))], rlang::eval_tidy, env = env)
  for (arg in names(ds)) {
    if (is.data.frame(ds[[arg]])) {
      rlang::abort(
        c(
          paste0(
            "`",
            arg,
            "` of `sas_proc_sort()` inside `sas_proc_step()` names a data set of the session."
          ),
          i = "Call `sas_proc_sort()` without `sas_proc_step()` for a data frame."
        ),
        class = "sasonr_error"
      )
    }
  }
  if (!is.null(.expect_cols) && is.character(ds$data) && length(ds$data) == 1L) {
    d <- session$work[[tolower(ds$data)]]
    if (!is.null(d)) {
      miss <- setdiff(tolower(.expect_cols), tolower(names(d)))
      if (length(miss)) {
        rlang::abort(
          paste0(
            "the data set ",
            toupper(ds$data),
            " does not have the column ",
            toupper(miss[1]),
            " the translated step expects."
          ),
          class = "sasonr_unsupported"
        )
      }
    }
  }
  dots <- args[!names(args) %in% c("data", "out")]
  proc_verb_args("sort", session, list(data = ds$data, out = ds$out), dots, env, .sas_src)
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
  sas_src_check_unresolved(session, .sas_src)
  step$span <- proc_text_span(line)
  text <- if (is.null(.sas_src)) proc_step_text(step) else .sas_src$text
  if (!is.null(.sas_src) && isTRUE(.sas_src$macro)) {
    ms <- mac_session_live(session)
    tmp_mp <- NULL
    if (is.null(ms)) {
      tmp_mp <- MacroProcessor$new(symtab = session$symtab, macros = session$macros)
      ms <- tmp_mp$live
    }
    text <- mp_resolve(text, ms, mode = "code")
    if (!is.null(tmp_mp)) {
      vals <- tmp_mp$sync()
      session$symtab <- vals$symtab
      session$macros <- vals$macros
    }
  }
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
    # TITLE / FOOTNOTE statements of the step run before the PROC verb (their
    # own script nodes); the call's step has no titles
    if (!is.null(src) && length(src$titles)) {
      src$titles <- list()
    }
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
#' @param .expect_cols The variables the data set's declared inputs must have;
#'   a missing expected variable is an ERROR before the step runs.
#' @return The session, invisibly.
#' @examples
#' s <- sas_session(work = list(adlb = data.frame(arm = c("A", "A", "B"), aval = c(1, 2, 4))))
#' s |> sas_proc_step(sas_proc_means(data = "adlb", stats = c(n, mean), class = arm, var = aval))
#' cat(sas_ods_listing(s), sep = "\n")
#' s |>
#'   sas_proc_step(sas_proc_summary(
#'     data = "adlb",
#'     options = sas_means_options(nway = TRUE),
#'     class = arm,
#'     var = aval,
#'     output = sas_means_output(out = "m", mean = m_aval)
#'   ))
#' sas_work(s)$m
#' @export
sas_proc_step <- function(session, call, .sas_src = NULL, .expect_cols = NULL) {
  check_session(session)
  old <- sas_rt_active()
  on.exit(sas_rt_active(old), add = TRUE)
  sas_rt_active(session)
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
  # PROC COPY: the procedure form returns a plan; the step applies it
  if (identical(name, "copy") && identical(as.character(fn), "sas_proc_copy")) {
    plan <- rlang::eval_tidy(expr, env = env)
    return(invisible(copy_plan_apply(session, plan, .sas_src)))
  }
  # PROC SORT: the step of its arguments in the session
  if (identical(name, "sort") && identical(as.character(fn), "sas_proc_sort")) {
    return(invisible(sort_step_submit(session, expr, env, .sas_src, .expect_cols)))
  }
  # PROC SQL: the statements run in the session (proc_sql_form.R)
  if (identical(name, "sql") && identical(as.character(fn), "sas_proc_sql")) {
    return(invisible(sql_step_submit(session, expr, env, .sas_src)))
  }
  if (is.null(name) || !proc_has_form(name) || !startsWith(as.character(fn), "sas_proc_")) {
    rlang::abort(
      c(
        "`call` must be the call of a procedure form, such as `sas_proc_means(data = \"adlb\", ...)`.",
        i = "Procedures without a procedure form keep their session verbs (`s |> sas_proc_datasets(...)`)."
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
  if (!is.null(.expect_cols)) {
    if (!is.character(.expect_cols) || anyNA(.expect_cols)) {
      rlang::abort("`.expect_cols` must be a character vector.", class = "sasonr_error")
    }
    for (role in proc_form_ds(name)$input) {
      nm <- ds[[role]]
      if (!is.character(nm) || length(nm) != 1L) {
        next
      }
      d <- session$work[[tolower(nm)]]
      if (!is.null(d)) {
        miss <- setdiff(tolower(.expect_cols), tolower(names(d)))
        if (length(miss)) {
          rlang::abort(
            paste0(
              "the data set ",
              toupper(nm),
              " does not have the column ",
              toupper(miss[1]),
              " the translated step expects."
            ),
            class = "sasonr_unsupported"
          )
        }
      }
    }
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
sas_global <- function(session, .sas_src) {
  .sas_src <- script_src_checked(.sas_src)
  script_submit(session, .sas_src$text, .sas_src$lines[1], src = .sas_src)
}

#' @rdname sas_step_verbs
#' @export
sas_deferred <- function(session, .sas_src) {
  .sas_src <- script_src_checked(.sas_src)
  # every text goes through the macro processor, as SAS's word scanner passes
  # it on (a PROC SQL step runs each statement as soon as it is complete)
  script_submit(session, .sas_src$text, .sas_src$lines[1], macro = TRUE, src = .sas_src)
}

#' @rdname sas_step_verbs
#' @export
sas_macro_let <- function(session, ...) {
  check_session(session)
  vals <- rlang::list2(...)
  nm <- names(vals)
  ok <- length(vals) == 0L ||
    (!is.null(nm) &&
      all(vapply(tolower(nm), mv_valid_name, TRUE)) &&
      !anyDuplicated(tolower(nm)) &&
      all(vapply(vals, function(v) is.null(v) || rlang::is_string(v), TRUE)))
  if (!ok) {
    rlang::abort(
      "`...` must be distinct macro variable names, each a string or `NULL`.",
      class = "sasonr_error"
    )
  }
  ms <- mac_session_live(session)
  if (!is.null(ms)) {
    for (k in seq_along(vals)) {
      v <- tolower(nm[[k]])
      if (is.null(vals[[k]])) {
        mv_global_del(ms, v)
      } else {
        mv_global_set(ms, v, vals[[k]])
      }
    }
  } else {
    st <- session$symtab
    for (k in seq_along(vals)) {
      v <- tolower(nm[[k]])
      st <- if (is.null(vals[[k]])) {
        symtab_global_del(st, v)
      } else {
        symtab_global_set(st, v, vals[[k]])
      }
    }
    session$symtab <- st
  }
  invisible(session)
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
#' @param resolve Resolve macro references in `text`.
sas_macro_put <- function(session, text, line = 1L, .sas_src = NULL, resolve = TRUE) {
  check_session(session)
  if (!is.character(text)) {
    rlang::abort("`text` must be a character vector.", class = "sasonr_error")
  }
  if (!is.logical(resolve) || length(resolve) != 1L || is.na(resolve)) {
    rlang::abort("`resolve` must be TRUE or FALSE.", class = "sasonr_error")
  }
  if (!is.null(.sas_src)) {
    line <- script_src_line(.sas_src)
  }
  line <- vctrs::vec_cast(line, integer())
  session_enter(session)
  on.exit(session_leave(session), add = TRUE)
  macro_session_local_options(session)
  eng <- new_engine(session, "auto", execute = TRUE)
  on.exit(engine_flush(eng), add = TRUE)
  if (!is.null(.sas_src)) {
    full <- paste0(strrep("\n", line - 1L), .sas_src$text)
    log_program(eng, full)
    if (line > 1L) {
      log_source_skip(eng, seq_len(line - 1L))
    }
  }
  if (isTRUE(resolve)) {
    # a %PUT written by open code may still hold run-time macro references
    # (INTO:, CALL SYMPUT): use the macro processor's resolver, so &&, &x.
    # delimiters and % calls have the same meaning as in a SAS %PUT
    ms <- eng$mses
    old_line <- ms$line
    ms$line <- line
    on.exit(ms$line <- old_line, add = TRUE)
    text <- mp_resolve(text, ms, mode = "macro")
    # the resolver leaves an unresolved name as &name; report it like a %PUT
    hit <- regmatches(text, gregexpr("&([A-Za-z_][A-Za-z0-9_]*)", text, perl = TRUE))
    for (nm in unique(tolower(sub("^&", "", unlist(hit, use.names = FALSE))))) {
      log_emit(
        eng,
        "warning",
        text = paste0("WARNING: Apparent symbolic reference ", toupper(nm), " not resolved."),
        src = line
      )
    }
  }
  text <- sub("[[:space:]]+$", "", text)
  # the lines as given, in one event (as the run wrote them, log_bind_callbacks())
  log_emit(eng, "put", text = text, src = line, split = FALSE)
  log_page_finish(eng)
  invisible(session)
}

#' @rdname sas_step_verbs
#' @export
sas_macro_eval <- function(text) {
  if (!rlang::is_string(text)) {
    rlang::abort("`text` must be one macro expression.", class = "sasonr_error")
  }
  v <- mac_eval(text, float = FALSE, what = "%EVAL", ses = NULL)
  if (is.null(v)) {
    ""
  } else if (v$kind != "num") {
    mac_eval_abort(
      "A character operand was found in the %EVAL function or %IF condition where a numeric operand is required. The condition was:",
      mq_unmask(text)
    )
    ""
  } else {
    mac_num_text(v$value)
  }
}

#' @rdname sas_step_verbs
#' @export
#' @param conversion `NULL` or a conversion name for the macro expression.
sas_macro_evalf <- function(text, conversion = NULL) {
  if (!rlang::is_string(text)) {
    rlang::abort("`text` must be one macro expression.", class = "sasonr_error")
  }
  if (!is.null(conversion) && !rlang::is_string(conversion)) {
    rlang::abort("`conversion` must be one string or NULL.", class = "sasonr_error")
  }
  v <- mac_sysevalf(text, if (is.null(conversion)) NULL else trimws(conversion), NULL)
  if (is.null(v)) "" else v
}

#' @rdname sas_step_verbs
#' @export
#' @param name A macro variable name.
sas_macro_symexist <- function(session, name) {
  check_session(session)
  if (!rlang::is_string(name) || !mv_valid_name(name)) {
    rlang::abort("`name` must be one macro variable name.", class = "sasonr_error")
  }
  ms <- mac_session_live(session)
  if (is.null(ms)) {
    tmp_mp <- MacroProcessor$new(symtab = session$symtab, macros = session$macros)
    ms <- tmp_mp$live
  }
  if (is.null(mv_get(ms, tolower(name)))) 0L else 1L
}

#' Read one macro variable value from a session's symbol table
#'
#' A plain function of its `session` argument (no active-session global or
#' closure): looks `name` up in the session's macro symbol table in the same
#' scope order as macro evaluation (innermost local frame, then outer frames,
#' then global symbols). Fails loud if the macro variable does not exist.
#'
#' @param session A session created by [sas_session()].
#' @param name One macro variable name.
#' @return The macro variable's value as a single character string.
#' @examples
#' s <- sas_session()
#' s <- sas_macro_let(s, myvar = "42")
#' sas_macro_symval(s, "myvar")
#' @export
sas_macro_symval <- function(session, name) {
  check_session(session)
  if (!rlang::is_string(name) || !mv_valid_name(name)) {
    rlang::abort("`name` must be one macro variable name.", class = "sasonr_error")
  }
  ms <- mac_session_live(session)
  if (is.null(ms)) {
    tmp_mp <- MacroProcessor$new(symtab = session$symtab, macros = session$macros)
    ms <- tmp_mp$live
  }
  v <- mv_get(ms, tolower(name))
  if (is.null(v)) {
    rlang::abort(
      paste0("Macro variable ", toupper(name), " is not set in the session."),
      class = "sasonr_error"
    )
  }
  as.character(v)[1L]
}

#' @rdname sas_step_verbs
#' @export
#' @param name A macro variable name (possibly a vector).
#' @param nowarn Suppress the WARNING for a variable that does not exist.
sas_macro_symdel <- function(session, name, nowarn = FALSE) {
  check_session(session)
  if (
    !is.character(name) ||
      !length(name) ||
      anyNA(name) ||
      !all(vapply(tolower(name), mv_valid_name, TRUE))
  ) {
    rlang::abort("`name` must be a macro variable name.", class = "sasonr_error")
  }
  if (!is.logical(nowarn) || length(nowarn) != 1L || is.na(nowarn)) {
    rlang::abort("`nowarn` must be TRUE or FALSE.", class = "sasonr_error")
  }
  ms <- mac_session_live(session)
  if (!is.null(ms)) {
    for (n in tolower(name)) {
      if (!mv_global_del(ms, n) && !nowarn) {
        mac_warn(paste0(
          "Attempt to delete macro variable ",
          toupper(n),
          " failed. Variable not found."
        ))
      }
    }
  } else {
    st <- session$symtab
    for (n in tolower(name)) {
      if (!n %in% names(st@globals) && !nowarn) {
        mac_warn(paste0(
          "Attempt to delete macro variable ",
          toupper(n),
          " failed. Variable not found."
        ))
      }
      st <- symtab_global_del(st, n)
    }
    session$symtab <- st
  }
  invisible(session)
}

#' Show tidylog messages for an expression
#'
#' Runs `expr` with `options(tidylog.display = list(message))`, so that the
#' dplyr verbs of a script report what they did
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
