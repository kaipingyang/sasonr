# Sinks of the macro processor -------------------------------------------------
#
# The macro processor has three parts with narrow interfaces between them:
#
# - the scanner (mp_scan(), macro.R) walks a source for `&` and `%`
#   triggers and hands the text between them to a sink;
# - the resolver (mp_trigger(), mp_amp(), macro_stmt.R, macro_eval.R) turns a
#   trigger into text, which it hands to the same sink;
# - the sink receives that text piece by piece.
#
# A sink is an environment with
#
#   add(text, mapped = FALSE, cols = NULL)   a piece of text (`mapped`: program
#                                            text whose line breaks are program
#                                            lines; `cols`: its program columns)
#   comment(text)                            a /* */ comment of the program
#   compiler                                 TRUE for the compiler-bound sink
#
# and the compiler-bound sink (code_sink()) also with
#
#   at_stmt_start()       no statement text since the last semicolon
#   resync(line, in_quote) the text that follows starts on program line `line`
#   mprint_end(depth)     the macro call at `depth` ended (OPTIONS MPRINT)
#   end_datalines()       the data lines ended
#   finish()              the end of the program
#   dl, dl4, step, acc_n  read-only state (active bindings)

str_sink <- function() {
  s <- new.env(parent = emptyenv())
  # the pieces in a list combined when read (sink_text()): an append to a
  # character vector kept in the environment copied it per piece
  parts <- vector("list", 8L)
  n <- 0L
  s$compiler <- FALSE
  s$add <- function(x, mapped = FALSE, cols = NULL, moff = NULL) {
    n <<- n + 1L
    if (n > length(parts)) {
      length(parts) <<- 2L * length(parts)
    }
    parts[[n]] <<- x
    invisible()
  }
  s$comment <- s$add
  s$text <- function() paste(unlist(parts[seq_len(n)], use.names = FALSE), collapse = "")
  s
}

sink_text <- function(s) s$text()

datalines_stmt_words <- c("datalines", "cards", "lines", "datalines4", "cards4", "lines4")
# the first words of the statements whose text after the word the sink reads
sink_rest_words <- c("run", "quit", "data", "proc", "options", "option", datalines_stmt_words)

# is_ws_cp() and the blanks that trimws() removes, by comparisons (%in%
# builds a hash table per call: most of the time on the short texts of the
# sink)
sink_is_ws <- function(cp) cp == 32L | (cp >= 9L & cp <= 13L) | cp == 160L
sink_is_blank <- function(cp) cp == 32L | cp == 10L | cp == 9L | cp == 13L
# cp_trim(): the ends are tested character by character (statement text
# has few blanks at its ends)
sink_trim <- function(cp) {
  e <- length(cp)
  while (e > 0L && (cp[[e]] == 32L || cp[[e]] == 10L || cp[[e]] == 9L || cp[[e]] == 13L)) {
    e <- e - 1L
  }
  b <- 1L
  while (b <= e && (cp[[b]] == 32L || cp[[b]] == 10L || cp[[b]] == 9L || cp[[b]] == 13L)) {
    b <- b + 1L
  }
  if (b == 1L && e == length(cp)) cp else cp[seq.int(b, length.out = e - b + 1L)]
}

# The compiler-bound sink: tracks statements (outside quotes and comments) and
# cuts complete steps out of the text.
#
# Global statements take effect as soon as they are complete (SAS 9.4 Global
# Statements: Reference describes them as declarative statements that take
# effect when the program statements are compiled), interleaved with macro
# execution: OPTIONS
# MINOPERATOR and OPTIONS SASAUTOS= apply to the macro call that follows them
# with no step boundary in between.  So every statement outside a step (open code)
# is handed to the executor when its semicolon is seen, before the macro
# processor runs the code after it; PROC SQL statements run one by one too.
# Inside a DATA or PROC step sasonr runs the statements with the step, when it
# is complete; an OPTIONS statement of the step is also handed to
# `ses$on_step_options` at its semicolon (engine_step_options(), run.R), which
# keeps the options the macro code after it in the step sees (`ses$step_opts`;
# they apply when the statement is compiled).
#
# Batching: a piece is only recorded when it is added (with the program line
# and the macro call current at that moment); the pieces are processed
# together (drain()) when a piece holds a semicolon, before the sink's state
# is read (at_stmt_start(), resync(), the active bindings) and before any
# other method.  Only a semicolon can end a statement, so every statement end
# (and with it every step or statement handed to the executor, every MPRINT
# line) happens while the piece with its semicolon is added, as when each
# piece was processed on its own; the pieces before it only extend the
# statement.  Text in data lines is processed as it comes.  A line break of
# macro-generated text inside a quoted string fails loud while its piece is
# added (the piece is processed then).
code_sink <- function(ses, processor = NULL) {
  if (inherits(ses, "MacroProcessor")) {
    proc <- if (is.null(processor)) ses else processor
    ses <- proc$live
  } else {
    proc <- processor %||% mac_ctx()$macro_proc
    if (is.null(ses) && !is.null(proc)) {
      ses <- proc$live
    }
  }
  # a new sink for a new submission: the macro-error state of the previous
  # one cannot leak (rt$on_error sets ses$macro_error / ses$in_step while a
  # step's text is built; cleared here as well as in flush_upto())
  ses$in_step <- FALSE
  ses$macro_error <- NULL
  ad <- mac_ctx()
  s <- new.env(parent = emptyenv())
  s$compiler <- TRUE
  s$processor <- proc

  # Pending pieces (preallocated, doubled when full) ---------------------------
  # (each piece as code points)
  pend_cp <- vector("list", 16L)
  pend_map <- logical(16L)
  pend_line <- integer(16L)
  pend_cols <- vector("list", 16L)
  # the macro call current when the piece was added (text a macro generates;
  # depth 0: program text or a macro variable's value in open code)
  pend_depth <- integer(16L)
  pend_cid <- rep(NA_integer_, 16L)
  pend_name <- character(16L)
  pend_lead <- integer(16L)
  # the macro place of each character: the reported
  # column, the piece and the offset in the definition text
  pend_mcol <- vector("list", 16L)
  pend_mpiece <- vector("list", 16L)
  pend_moff <- vector("list", 16L)
  n_pend <- 0L

  # The text not yet handed to the executor (`acc`) ----------------------------
  # code points, kept as pieces combined when read (acc_cp()); its length
  # (`acc_n`), its line breaks (`acc_nl`, resync()) and the program line on
  # which it starts (`acc_line`, NA: `acc` is empty; every line break in
  # `acc` is a line break of the program)
  acc_parts <- list()
  acc_n <- 0L
  acc_nl <- 0L
  acc_line <- NA_integer_
  # the source of each character of `acc` (spec 09 contract 2): the macro call
  # that generated it (`call`, NA: the program), its place in the text of that
  # call (`off`) and the program column of open-code program text (`col`, NA:
  # text a macro generated or a macro variable's value; log_place_check()).
  # Kept per piece of `acc` (length, call, place of its first character - 1,
  # columns; `md_*`) and expanded per character only when text is handed to
  # the executor (md_expand()); `md_rest`: the expanded source of the text
  # left in `acc` by the last flush.
  md_len <- integer(16L)
  md_cid <- rep(NA_integer_, 16L)
  md_off <- rep(NA_integer_, 16L)
  md_cols <- vector("list", 16L)
  md_mcol <- vector("list", 16L)
  md_mpiece <- vector("list", 16L)
  md_moff <- vector("list", 16L)
  md_n <- 0L
  md_rest <- list(
    call = integer(),
    off = integer(),
    col = integer(),
    mcol = integer(),
    mpiece = integer(),
    moff = integer()
  )
  # `ctext`: the text of each call, line breaks as blanks (the new code points
  # of the calls in `ct_parts`, one flat list of pieces with their call ids in
  # `ct_ids`, until the next flush; each call's length in `ct_len`; both keyed
  # by call id in hashed environments: a named list was searched and copied
  # per call, time n^2 in the macro calls of a step; the text of a call is
  # kept as pieces, `parts`, joined when it is read, err_macro_echo())
  ctext <- new.env(hash = TRUE, parent = emptyenv())
  ct_parts <- list()
  ct_ids <- character()
  ct_len <- new.env(hash = TRUE, parent = emptyenv())

  # Statement state ------------------------------------------------------------
  state <- "code"
  qchar <- 0L
  # the code points of the statement so far (blanks as single blanks), kept
  # as runs combined at its end
  stmt_parts <- list()
  stmt_len <- 0L
  stmt_begin <- NA_integer_
  stmt_line <- 1L
  # OPTIONS MPRINT: the text of each active macro call since its last semicolon
  mp <- list()
  dl <- FALSE
  dl4 <- FALSE
  sql <- FALSE
  # after a RUN of PROC DATASETS (before its QUIT or the next step): the
  # procedure is still active and a statement of it starts a new RUN group
  dd_run <- FALSE
  dd <- FALSE
  # inside such a RUN group (from its first statement to its RUN or QUIT)
  dd_cont <- FALSE
  # inside a DATA or PROC step other than PROC SQL (from its DATA / PROC
  # statement to its RUN / QUIT, the end of its data lines or the next step)
  step <- FALSE
  ad$step_opts <- NULL

  ints <- function(parts) unlist(parts, use.names = FALSE) %||% integer()
  acc_cp <- function() {
    if (length(acc_parts) != 1L) {
      acc_parts <<- list(ints(acc_parts))
    }
    acc_parts[[1L]]
  }
  # text added to `acc` and the source of its pieces (vectors, one element
  # per piece)
  acc_push <- function(cp, len, cid, off, cols, mcol, mpiece, moff) {
    acc_parts[[length(acc_parts) + 1L]] <<- cp
    acc_n <<- acc_n + length(cp)
    acc_nl <<- acc_nl + sum(cp == 10L)
    k <- md_n + seq_along(len)
    if (k[[length(k)]] > length(md_len)) {
      m <- 2L * (k[[length(k)]])
      length(md_len) <<- m
      length(md_cid) <<- m
      length(md_off) <<- m
      length(md_cols) <<- m
      length(md_mcol) <<- m
      length(md_mpiece) <<- m
      length(md_moff) <<- m
    }
    md_len[k] <<- len
    md_cid[k] <<- cid
    md_off[k] <<- off
    md_cols[k] <<- cols
    md_mcol[k] <<- mcol
    md_mpiece[k] <<- mpiece
    md_moff[k] <<- moff
    md_n <<- k[[length(k)]]
  }
  # the source of every character of `acc`
  md_expand <- function() {
    m <- seq_len(md_n)
    len <- md_len[m]
    total <- sum(len)
    starts <- cumsum(c(1L, len))[m]
    call <- rep.int(md_cid[m], len)
    off <- rep.int(md_off[m] - starts + 1L, len) + seq_len(total)
    expandv <- function(lst) {
      has <- lengths(lst) == len
      if (all(has)) {
        ints(lst)
      } else if (!any(has)) {
        rep.int(NA_integer_, total)
      } else {
        ints(lapply(m, function(p) if (has[[p]]) lst[[p]] else rep.int(NA_integer_, len[[p]])))
      }
    }
    col <- expandv(md_cols[m])
    mcol <- expandv(md_mcol[m])
    mpiece <- expandv(md_mpiece[m])
    moff <- expandv(md_moff[m])
    md_cols[m] <<- list(NULL)
    md_mcol[m] <<- list(NULL)
    md_mpiece[m] <<- list(NULL)
    md_moff[m] <<- list(NULL)
    md_n <<- 0L
    list(
      call = c(md_rest$call, call),
      off = c(md_rest$off, off),
      col = c(md_rest$col, col),
      mcol = c(md_rest$mcol, mcol),
      mpiece = c(md_rest$mpiece, mpiece),
      moff = c(md_rest$moff, moff)
    )
  }
  # the code points of the calls added since the last flush joined to their text
  ctext_sync <- function() {
    if (length(ct_ids)) {
      by_id <- split(ct_parts, factor(ct_ids, levels = unique(ct_ids)))
      for (id in names(by_id)) {
        env_append(ctext[[id]], "parts", ints(by_id[[id]]))
      }
    }
    ct_parts <<- list()
    ct_ids <<- character()
  }
  flush_upto <- function(p, dd = NULL) {
    acc <- acc_cp()
    cp <- acc[seq_len(p)]
    rest <- acc[seq.int(p + 1L, length.out = length(acc) - p)]
    acc_parts <<- list(rest)
    acc_n <<- length(rest)
    nl_text <- sum(cp == 10L)
    acc_nl <<- acc_nl - nl_text
    src <- md_expand()
    keep <- seq_len(min(p, length(src$call)))
    ctext_sync()
    prov <- list(
      call = src$call[keep],
      off = src$off[keep],
      col = src$col[keep],
      ctext = ctext,
      mcol = src$mcol[keep],
      mpiece = src$mpiece[keep],
      moff = src$moff[keep],
      # an unresolved macro invocation in open code: this chunk's text
      # (macro_stmt.R sets it on the sink while the chunk is built);
      # script_defer_rest() reads it from the chunk's prov
      unresolved = isTRUE(s$unresolved),
      # a macro-time ERROR in the middle of this step (macro_sink.R,
      # macro_stmt.R; mac_error_note() in log.R): the engine fails loud with
      # the chunk
      macro_error = isTRUE(s$macro_error) || isTRUE(ses$macro_error)
    )
    s$unresolved <- NULL
    s$macro_error <- NULL
    ses$macro_error <- NULL
    md_rest <<- list(
      call = src$call[-keep],
      off = src$off[-keep],
      col = src$col[-keep],
      mcol = src$mcol[-keep],
      mpiece = src$mpiece[-keep],
      moff = src$moff[-keep]
    )
    line <- acc_line
    acc_line <<- if (acc_n > 0L) line + nl_text else NA_integer_
    if (!all(sink_is_blank(cp))) {
      ad$exec(intToUtf8(cp), if (is.na(line)) 1L else line, prov, dd)
    }
  }
  step_done <- function() {
    step <<- FALSE
    ses$in_step <- FALSE
    ad$step_opts <- NULL
  }
  # a run of statement text
  push <- function(x) {
    stmt_parts[[length(stmt_parts) + 1L]] <<- x
    stmt_len <<- stmt_len + length(x)
  }

  stmt_end <- function(pos) {
    # trimws() on the code points (its regular expressions cost more than the
    # rest of the statement bookkeeping)
    # The first word, lowercase, and the text after it (`rest`), only for the
    # words whose statements read it (NA otherwise).  The statement starts
    # with a character other than a blank; the first word is found in its
    # first 16 characters (the words looked for are shorter) unless they are
    # other than ASCII (the statement through tolower(), whose lowercase
    # letters may be ASCII) or all letters.
    cp <- ints(stmt_parts)
    head <- cp[seq_len(min(length(cp), 16L))]
    k <- if (any(head > 127L)) {
      NA_integer_
    } else {
      match(FALSE, is_name_cp(head), nomatch = NA_integer_)
    }
    if (is.na(k)) {
      if (length(cp) <= 16L && !any(head > 127L)) {
        k <- length(cp) + 1L
      } else {
        cp <- sink_trim(cp)
        if (any(cp > 127L)) {
          cp <- utf8ToInt(tolower(intToUtf8(cp)))
        }
        k <- match(FALSE, is_name_cp(cp), nomatch = length(cp) + 1L)
      }
    }
    first <- tolower(intToUtf8(cp[seq_len(k - 1L)]))
    rest <- if (any(first == sink_rest_words)) {
      tolower(intToUtf8(sink_trim(cp[seq_len(length(cp) - k + 1L) + k - 1L])))
    } else {
      NA_character_
    }
    begin <- stmt_begin
    stmt_parts <<- list()
    stmt_len <<- 0L
    stmt_begin <<- NA_integer_
    # (an open-code %PUT right after RUN or QUIT writes its WARNINGs before
    # the echo of its line, mp_put_stmt())
    ses$after_step_end <- FALSE
    if ((first == "run" || first == "quit") && (rest == "" || rest == "cancel")) {
      on.exit(ses$after_step_end <- TRUE, add = TRUE)
      if (first == "quit") {
        sql <<- FALSE
      }
      # PROC DATASETS: the procedure was active after an earlier RUN; the
      # text ends a RUN group that continues it
      open <- dd_run
      cont <- dd_cont
      dd_cont <<- FALSE
      dd_run <<- first == "run" && dd
      if (first == "quit") {
        dd <<- FALSE
      }
      flush_upto(pos, list(cont = cont, open = dd_run))
      step_done()
      # QUIT after a RUN group: the procedure ends here
      if (open && !cont && is.function(ad$on_dd_end)) {
        ad$on_dd_end(stmt_line)
      }
      return(pos)
    } else if (dd_run && any(first == dd_run_group_words)) {
      # RUN-group processing of PROC DATASETS: after RUN the procedure is
      # still active, so its statement starts a new RUN group, which runs at
      # its RUN (or QUIT) with the options of the PROC DATASETS statement
      shift <- 0L
      if (!is.na(begin) && begin > 1L) {
        flush_upto(begin - 1L)
        shift <- begin - 1L
      }
      dd_run <<- FALSE
      dd_cont <<- TRUE
      step <<- TRUE
      ses$in_step <- TRUE
      return(shift)
    } else if (any(first == datalines_stmt_words) && rest == "" && !sql) {
      # data lines that a macro generates stop the DATA step and the macro:
      # the ERROR, the step so far runs (its output data
      # set has 0 observations), then the macro stops and syntax-check mode
      # starts at the next step
      if (length(ses$frames) > 0L) {
        nm <- toupper(ses$frames[[length(ses$frames)]]$name)
        rt_diag()$on_macro_step_error(paste0(
          "The macro ",
          nm,
          " generated CARDS (data lines) for the DATA step, which could cause incorrect results. ",
          "The DATA step and the macro will stop executing."
        ))
        flush_upto(pos)
        step_done()
        rt_diag()$on_macro_step_syntax_check()
        mac_error_note(paste0("The macro ", nm, " will stop executing."))
        mac_jump("abort")
      }
      dl <<- TRUE
      dl4 <<- endsWith(first, "4")
    } else if ((first == "data" || first == "proc") && !startsWith(rest, "=")) {
      if (dd_cont) {
        abort_unsupported(
          "a PROC DATASETS RUN group that the next step ends (without RUN or QUIT)",
          stmt_line
        )
      }
      # the next step ends PROC DATASETS, active after a RUN group
      if (dd_run && is.function(ad$on_dd_end)) {
        ad$on_dd_end(NA_integer_)
      }
      shift <- 0L
      if (!is.na(begin) && begin > 1L) {
        flush_upto(begin - 1L)
        shift <- begin - 1L
      }
      step_done()
      dd <<- first == "proc" && first_word(rest) == "datasets"
      dd_run <<- FALSE
      # PROC SQL executes each statement as soon as it is complete
      sql <<- first == "proc" && first_word(rest) == "sql"
      if (sql) {
        flush_upto(pos - shift)
        return(pos)
      }
      step <<- TRUE
      ses$in_step <- TRUE
      return(shift)
    } else if (sql) {
      flush_upto(pos)
      return(pos)
    } else if (!step && nzchar(first)) {
      # a global statement in open code: executed now (text before it is
      # blank, comments or null statements)
      shift <- 0L
      if (!is.na(begin) && begin > 1L) {
        flush_upto(begin - 1L)
        shift <- begin - 1L
      }
      flush_upto(pos - shift)
      return(pos)
    } else if (
      step &&
        (first == "options" || first == "option") &&
        is.function(ad$on_step_options) &&
        !substr(rest, 1L, 1L) %in% c("=", "+", "{", "(", "[")
    ) {
      # not an assignment, sum statement or array element named OPTIONS
      # (the same distinction as parse_statement())
      ad$on_step_options(intToUtf8(acc_cp()[begin:pos]), stmt_line)
    }
    0L
  }

  # the MPRINT line of the text kept for the macro call at `depth`
  mprint_flush <- function(depth) {
    b <- if (depth <= length(mp)) mp[[depth]]
    if (is.null(b)) {
      return(invisible())
    }
    mp[[depth]] <<- list(name = b$name, cp = integer())
    txt <- intToUtf8(b$cp)
    if (grepl("\\S", txt) && is.function(ad$on_mprint)) {
      ad$on_mprint(txt, b$name, ses$line)
    }
    invisible()
  }
  # the MPRINT buffer of the macro call at `depth` (named `name`): a new one
  # when the call there is another
  mprint_open <- function(depth, name) {
    b <- if (depth <= length(mp)) mp[[depth]]
    if (is.null(b) || !identical(b$name, name)) {
      mp[[depth]] <<- list(name = name, cp = integer())
    }
  }

  # Processes the pending pieces as one text (see "Batching" above).  A
  # piece's program line and macro call apply to its characters.
  drain <- function() {
    n <- n_pend
    if (n == 0L) {
      return(invisible())
    }
    n_pend <<- 0L
    idx <- seq_len(n)
    pieces <- pend_cp[idx]
    pend_cp[idx] <<- list(NULL)
    cols <- pend_cols[idx]
    pend_cols[idx] <<- list(NULL)
    mcol <- pend_mcol[idx]
    pend_mcol[idx] <<- list(NULL)
    mpiece <- pend_mpiece[idx]
    pend_mpiece[idx] <<- list(NULL)
    moff <- pend_moff[idx]
    pend_moff[idx] <<- list(NULL)
    mapped <- pend_map[idx]
    if (n == 1L) {
      cps <- pieces[[1L]]
      lens <- length(cps)
    } else {
      lens <- lengths(pieces)
      cps <- unlist(pieces, use.names = FALSE)
    }
    total <- length(cps)
    is_nl <- cps == 10L
    # (`acc` empty: the text starts on the line current when its first piece
    # was added)
    if (acc_n == 0L) {
      acc_line <<- pend_line[[1L]]
    }
    base <- acc_n
    # text that is not program text: its line breaks are blanks (outside
    # data lines)
    unmapped_nl <- NULL
    acc <- cps
    if (!dl && !all(mapped) && any(is_nl)) {
      unmapped_nl <- if (n == 1L) is_nl else is_nl & !rep.int(mapped, lens)
      acc[unmapped_nl] <- 32L
    }
    # the source of the pieces: macro call and place in its text
    cid <- pend_cid[idx]
    off <- rep.int(NA_integer_, n)
    if (!all(is.na(cid))) {
      for (id_i in unique(cid[!is.na(cid)])) {
        id <- as.character(id_i)
        ps <- which(cid == id_i)
        if (is.null(ctext[[id]])) {
          ent <- new.env(parent = emptyenv())
          ent$name <- pend_name[[ps[[1L]]]]
          ent$parts <- list(rep(32L, max(0L, pend_lead[[ps[[1L]]]])))
          ctext[[id]] <- ent
          ct_len[[id]] <- length(ent$parts[[1L]])
        }
        off0 <- ct_len[[id]]
        off[ps] <- off0 + cumsum(c(0L, lens[ps]))[seq_along(ps)]
        cpt <- if (n == 1L) cps else unlist(pieces[ps], use.names = FALSE)
        cpt[cpt == 10L] <- 32L
        # (a flat list: appending to a list nested in another copied the
        # inner list per piece, time n^2 in the pieces of one call)
        np <- length(ct_ids) + 1L
        ct_parts[[np]] <<- cpt
        ct_ids[np] <<- id
        ct_len[[id]] <- off0 + length(cpt)
      }
    }
    acc_push(acc, lens, cid, off, cols, mcol, mpiece, moff)
    if (dl) {
      return(invisible())
    }

    # OPTIONS MPRINT: the text a macro generates, kept per macro call until
    # its semicolon or the end of the call (mprint_flush()); only the last
    # piece can hold a semicolon
    depth <- pend_depth[idx]
    mac <- !mapped & depth > 0L
    if (n > 1L) {
      for (p in which(mac[-n])) {
        d <- depth[[p]]
        mprint_open(d, pend_name[[p]])
        mp[[d]]$cp <<- c(mp[[d]]$cp, pieces[[p]])
      }
    }
    mac_n <- mac[[n]]
    depth_n <- depth[[n]]
    start_n <- total - lens[[n]] + 1L
    if (mac_n) {
      mprint_open(depth_n, pend_name[[n]])
    }
    # the characters from `mp_from` on are added to the MPRINT text at the
    # next semicolon or at the end (one c() per statement, not per character)
    mp_from <- start_n

    # The text is scanned run by run, not character by character: the
    # positions of the characters that change the state (blanks, semicolons,
    # quotes) are found when first needed, and the cursors into them (`c_*`)
    # only move forward.
    ws <- NULL
    pos_nonws <- NULL
    c_nonws <- 1L
    pos_stop <- NULL
    c_stop <- 1L
    pos_semi <- NULL
    c_semi <- 1L
    pos_dq <- NULL
    c_dq <- 1L
    pos_sq <- NULL
    c_sq <- 1L
    pos_nl <- if (is.null(unmapped_nl)) integer() else which(unmapped_nl)
    c_nl <- 1L
    pid <- NULL
    cum_nl <- NULL
    k <- 1L
    while (k <= total) {
      if (state == "code") {
        if (stmt_len == 0L) {
          # blanks before a statement are dropped
          if (is.null(pos_nonws)) {
            ws <- sink_is_ws(cps)
            pos_nonws <- which(!ws)
          }
          while (c_nonws <= length(pos_nonws) && pos_nonws[[c_nonws]] < k) {
            c_nonws <- c_nonws + 1L
          }
          k <- if (c_nonws <= length(pos_nonws)) pos_nonws[[c_nonws]] else total + 1L
          if (k > total) {
            break
          }
        } else {
          # a run of the statement up to the next semicolon or quote, its
          # blanks (line breaks included) as single blanks
          if (is.null(pos_stop)) {
            pos_stop <- which(cps == 59L | cps == 34L | cps == 39L)
          }
          while (c_stop <= length(pos_stop) && pos_stop[[c_stop]] < k) {
            c_stop <- c_stop + 1L
          }
          j <- if (c_stop <= length(pos_stop)) pos_stop[[c_stop]] else total + 1L
          if (j > k) {
            run <- cps[k:(j - 1L)]
            if (is.null(ws)) {
              ws <- sink_is_ws(cps)
            }
            run[ws[k:(j - 1L)]] <- 32L
            push(run)
          }
          k <- j
          if (k > total) {
            break
          }
        }
        c <- cps[[k]]
        if (c == 59L) {
          if (mac_n && k >= start_n) {
            mp[[depth_n]]$cp <<- c(mp[[depth_n]]$cp, cps[mp_from:k])
            mp_from <- k + 1L
            mprint_flush(depth_n)
          }
          base <- base - stmt_end(base + k)
        } else if (stmt_len == 0L && c == 42L) {
          state <<- "star"
        } else {
          if (stmt_len == 0L) {
            stmt_begin <<- base + k
            # the program line of the character: that of its piece, plus the
            # line breaks before it in its piece when it is program text
            p <- if (n == 1L) {
              1L
            } else {
              pid <- pid %||% rep.int(idx, lens)
              pid[[k]]
            }
            stmt_line <<- if (mapped[[p]]) {
              cum_nl <- cum_nl %||% c(0L, cumsum(is_nl))
              pend_line[[p]] + cum_nl[[k]] - cum_nl[[total - sum(lens[p:n]) + 1L]]
            } else {
              pend_line[[p]]
            }
          }
          push(c)
          if (c == 34L || c == 39L) {
            state <<- "q"
            qchar <<- c
          }
        }
        k <- k + 1L
      } else if (state == "q") {
        if (qchar == 34L) {
          if (is.null(pos_dq)) {
            pos_dq <- which(cps == 34L)
          }
          while (c_dq <= length(pos_dq) && pos_dq[[c_dq]] < k) {
            c_dq <- c_dq + 1L
          }
          j <- if (c_dq <= length(pos_dq)) pos_dq[[c_dq]] else total + 1L
        } else {
          if (is.null(pos_sq)) {
            pos_sq <- which(cps == 39L)
          }
          while (c_sq <= length(pos_sq) && pos_sq[[c_sq]] < k) {
            c_sq <- c_sq + 1L
          }
          j <- if (c_sq <= length(pos_sq)) pos_sq[[c_sq]] else total + 1L
        }
        last <- min(j, total)
        while (c_nl <= length(pos_nl) && pos_nl[[c_nl]] < k) {
          c_nl <- c_nl + 1L
        }
        if (c_nl <= length(pos_nl) && pos_nl[[c_nl]] <= last) {
          pid <- pid %||% rep.int(idx, lens)
          abort_unsupported_construct(
            "a line break inside a quoted string in macro-generated text",
            pend_line[[pid[[pos_nl[[c_nl]]]]]]
          )
        }
        push(cps[k:last])
        if (j <= total) {
          state <<- "code"
        }
        k <- j + 1L
      } else {
        # "star": a `*` comment statement up to its semicolon
        if (is.null(pos_semi)) {
          pos_semi <- which(cps == 59L)
        }
        while (c_semi <= length(pos_semi) && pos_semi[[c_semi]] < k) {
          c_semi <- c_semi + 1L
        }
        j <- if (c_semi <= length(pos_semi)) pos_semi[[c_semi]] else total + 1L
        if (j <= total) {
          state <<- "code"
        }
        k <- j + 1L
      }
    }
    if (mac_n && mp_from <= total) {
      mp[[depth_n]]$cp <<- c(mp[[depth_n]]$cp, cps[mp_from:total])
    }
    invisible()
  }

  # `mapped`: program text whose lines are those of the submission; other
  # text (a macro body, a macro variable's value) is generated at the line of
  # the invocation, so its line breaks are blanks there and do not count as
  # program lines (statement lines, OPTIONS SOURCE / LINESIZE in the echo)
  s$add <- function(text, mapped = FALSE, cols = NULL, moff = NULL) {
    cp <- utf8ToInt(enc2utf8(text))
    if (!length(cp)) {
      return(invisible())
    }
    if (anyNA(cp)) {
      abort_unsupported_construct("text that is not valid UTF-8 passed to the compiler", ses$line)
    }
    # macro quoting removed (mq_unmask() on the code points)
    if (any(cp >= 0xE000L)) {
      k <- match(cp, mq_masked_cp)
      hit <- !is.na(k)
      cp[hit] <- mq_plain_cp[k[hit]]
    }
    n <- n_pend + 1L
    if (n > length(pend_cp)) {
      m <- 2L * length(pend_cp)
      length(pend_cp) <<- m
      length(pend_map) <<- m
      length(pend_line) <<- m
      length(pend_cols) <<- m
      length(pend_depth) <<- m
      length(pend_cid) <<- m
      length(pend_name) <<- m
      length(pend_lead) <<- m
      length(pend_mcol) <<- m
      length(pend_mpiece) <<- m
      length(pend_moff) <<- m
    }
    pend_cp[n] <<- list(cp)
    pend_map[[n]] <<- mapped
    pend_line[[n]] <<- ses$line
    pend_cols[n] <<- list(cols)
    depth <- if (mapped) 0L else length(ses$frames)
    if (depth > 0L) {
      fr <- ses$frames[[depth]]
      pend_depth[[n]] <<- depth
      pend_cid[[n]] <<- fr$call_id %||% NA_integer_
      pend_name[[n]] <<- fr$name
      pend_lead[[n]] <<- fr$lead %||% 0L
    } else {
      pend_depth[[n]] <<- 0L
      pend_cid[[n]] <<- NA_integer_
    }
    # the macro place of each character (the definition offsets `moff` of a
    # macro body): the reported column and piece of the current frame
    mcol <- NULL
    mpiece <- NULL
    mo <- NULL
    if (!is.null(moff) && length(moff) == length(cp) && depth > 0L) {
      fr0 <- ses$frames[[depth]]
      if (!is.null(fr0$mCol)) {
        # (mPiece[NA] is NA: the piece follows the offset without ifelse())
        mcol <- fr0$mCol[moff]
        mpiece <- fr0$mPiece0 + fr0$mPiece[moff]
        mo <- moff
      }
    }
    pend_mcol[n] <<- list(mcol)
    pend_mpiece[n] <<- list(mpiece)
    pend_moff[n] <<- list(mo)
    n_pend <<- n
    # processed now: a semicolon (a statement may end), data lines, or a line
    # break of macro-generated text that may be inside a quoted string (it
    # fails loud while its piece is added)
    if (
      dl ||
        any(cp == 59L) ||
        (!mapped &&
          any(cp == 10L) &&
          (state == "q" || any(unlist(pend_cp[seq_len(n)]) %in% c(34L, 39L))))
    ) {
      drain()
    }
    invisible()
  }
  # After program text that the macro processor consumed: the text that
  # follows starts on program line `line`.  The line breaks that did not
  # reach `acc` are added; inside a quoted string they would change its
  # value, and `acc` ahead of the program means its lines are not known:
  # both fail loud.
  s$resync <- function(line, in_quote = FALSE) {
    drain()
    if (is.na(line) || acc_n == 0L) {
      return(invisible())
    }
    end <- acc_line + acc_nl
    if (end > line) {
      abort_unsupported_construct(
        "program text whose line numbers are not known after macro processing",
        line
      )
    }
    if (end < line) {
      if (in_quote) {
        abort_unsupported_construct("a macro reference spanning lines inside a quoted string", line)
      }
      s$add(strrep("\n", line - end), mapped = TRUE)
    }
    invisible()
  }
  s$at_stmt_start <- function() {
    drain()
    state == "code" && stmt_len == 0L && !dl
  }
  s$comment <- function(text) {
    drain()
    if (acc_n == 0L) {
      acc_line <<- ses$line
    }
    cp <- utf8ToInt(text)
    acc_push(
      cp,
      length(cp),
      NA_integer_,
      NA_integer_,
      list(NULL),
      list(NULL),
      list(NULL),
      list(NULL)
    )
  }
  s$mprint_end <- function(depth) {
    drain()
    mprint_flush(depth)
    if (depth <= length(mp)) {
      mp[[depth]] <<- list(name = "", cp = integer())
    }
    invisible()
  }
  s$end_datalines <- function() {
    drain()
    dl <<- FALSE
    stmt_parts <<- list()
    stmt_len <<- 0L
    stmt_begin <<- NA_integer_
    flush_upto(acc_n)
    step_done()
  }
  s$finish <- function() {
    drain()
    blank <- all(sink_is_blank(acc_cp()))
    if (dd_cont && !blank) {
      abort_unsupported(
        "a PROC DATASETS RUN group at the end of the program (without RUN or QUIT)",
        stmt_line
      )
    }
    if (!blank) {
      flush_upto(acc_n)
    }
    step_done()
  }
  # state read by the scanner and the resolver (after the pending pieces)
  makeActiveBinding(
    "acc_n",
    function() {
      drain()
      acc_n
    },
    s
  )
  makeActiveBinding(
    "dl",
    function() {
      drain()
      dl
    },
    s
  )
  makeActiveBinding(
    "dl4",
    function() {
      drain()
      dl4
    },
    s
  )
  makeActiveBinding(
    "step",
    function() {
      drain()
      step
    },
    s
  )
  s
}
