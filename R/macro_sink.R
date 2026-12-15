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
  s$add <- function(x, mapped = FALSE, cols = NULL) {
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

# The blanks that trimws() removes (the test whether text is blank)
sink_blank_cp <- c(32L, 9L, 13L, 10L)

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
code_sink <- function(ses) {
  s <- new.env(parent = emptyenv())
  s$compiler <- TRUE

  # Pending pieces (preallocated, doubled when full) ---------------------------
  pend_txt <- character(16L)
  pend_map <- logical(16L)
  pend_line <- integer(16L)
  pend_cols <- vector("list", 16L)
  # the macro call current when the piece was added (text a macro generates;
  # depth 0: program text or a macro variable's value in open code)
  pend_depth <- integer(16L)
  pend_cid <- rep(NA_integer_, 16L)
  pend_name <- character(16L)
  pend_lead <- integer(16L)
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
  # that generated it (`pcall`, NA: the program) and its place in the text of
  # that call (`poff`), pieces as for `acc`; `ctext`: the text of each call,
  # line breaks as blanks (the new code points of the calls in `ct_parts`, one
  # flat list of pieces with their call ids in `ct_ids`, until the next flush;
  # each call's length in `ct_len`; both keyed by call id in hashed
  # environments: a named list was searched and copied per call, time n^2 in
  # the macro calls of a step; the text of a call is kept as pieces, `parts`,
  # joined when it is read, err_macro_echo())
  pc_parts <- list()
  po_parts <- list()
  # the program column of each character of `acc` that is open-code program
  # text (NA: text a macro generated or a macro variable's value), pieces as
  # for `acc` (log_place_check())
  pl_parts <- list()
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
  ses$step_opts <- NULL

  ints <- function(parts) unlist(parts, use.names = FALSE) %||% integer()
  acc_cp <- function() {
    if (length(acc_parts) != 1L) {
      acc_parts <<- list(ints(acc_parts))
    }
    acc_parts[[1L]]
  }
  acc_push <- function(cp, pc, po, pl) {
    k <- length(acc_parts) + 1L
    acc_parts[[k]] <<- cp
    pc_parts[[k]] <<- pc
    po_parts[[k]] <<- po
    pl_parts[[k]] <<- pl
    acc_n <<- acc_n + length(cp)
    acc_nl <<- acc_nl + sum(cp == 10L)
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
  flush_upto <- function(p) {
    acc <- acc_cp()
    cp <- acc[seq_len(p)]
    rest <- acc[seq.int(p + 1L, length.out = length(acc) - p)]
    acc_parts <<- list(rest)
    acc_n <<- length(rest)
    nl_text <- sum(cp == 10L)
    acc_nl <<- acc_nl - nl_text
    pcall <- ints(pc_parts)
    poff <- ints(po_parts)
    pcol <- ints(pl_parts)
    keep <- seq_len(min(p, length(pcall)))
    ctext_sync()
    prov <- list(call = pcall[keep], off = poff[keep], col = pcol[keep], ctext = ctext)
    pc_parts <<- list(pcall[-keep])
    po_parts <<- list(poff[-keep])
    pl_parts <<- list(pcol[-keep])
    line <- acc_line
    acc_line <<- if (acc_n > 0L) line + nl_text else NA_integer_
    ses$exec_prov <- prov
    if (any(!cp %in% sink_blank_cp)) {
      ses$exec(intToUtf8(cp), if (is.na(line)) 1L else line)
    }
  }
  step_done <- function() {
    step <<- FALSE
    ses$step_opts <- NULL
  }

  stmt_end <- function(pos) {
    # trimws() on the code points (its regular expressions cost more than the
    # rest of the statement bookkeeping)
    cp <- utf8ToInt(tolower(intToUtf8(cp_trim(ints(stmt_parts)))))
    k <- 1L
    while (k <= length(cp) && is_name_cp(cp[k])) {
      k <- k + 1L
    }
    first <- intToUtf8(cp[seq_len(k - 1L)])
    rest <- intToUtf8(cp_trim(cp[seq_len(length(cp) - k + 1L) + k - 1L]))
    begin <- stmt_begin
    stmt_parts <<- list()
    stmt_len <<- 0L
    stmt_begin <<- NA_integer_
    # (an open-code %PUT right after RUN or QUIT writes its WARNINGs before
    # the echo of its line, mp_put_stmt())
    ses$after_step_end <- FALSE
    if (first %in% c("run", "quit") && rest %in% c("", "cancel")) {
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
      ses$exec_dd <- list(cont = cont, open = dd_run)
      on.exit(ses$exec_dd <- NULL, add = TRUE)
      flush_upto(pos)
      ses$exec_dd <- NULL
      step_done()
      # QUIT after a RUN group: the procedure ends here
      if (open && !cont && is.function(ses$on_dd_end)) {
        ses$on_dd_end(stmt_line)
      }
      return(pos)
    } else if (dd_run && first %in% dd_run_group_words) {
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
      return(shift)
    } else if (first %in% datalines_stmt_words && rest == "" && !sql) {
      # data lines that a macro generates stop the DATA step and the macro with
      # an ERROR; that error handling is not implemented
      if (length(ses$frames) > 0L) {
        abort_unsupported(
          paste0(
            "DATALINES or CARDS generated by the macro ",
            toupper(ses$frames[[length(ses$frames)]]$name),
            " (the ERROR that stops the DATA step and the macro)"
          ),
          stmt_line
        )
      }
      dl <<- TRUE
      dl4 <<- endsWith(first, "4")
    } else if (first %in% c("data", "proc") && !startsWith(rest, "=")) {
      if (dd_cont) {
        abort_unsupported(
          "a PROC DATASETS RUN group that the next step ends (without RUN or QUIT)",
          stmt_line
        )
      }
      # the next step ends PROC DATASETS, active after a RUN group
      if (dd_run && is.function(ses$on_dd_end)) {
        ses$on_dd_end(NA_integer_)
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
        first %in% c("options", "option") &&
        is.function(ses$on_step_options) &&
        !substr(rest, 1L, 1L) %in% c("=", "+", "{", "(", "[")
    ) {
      # not an assignment, sum statement or array element named OPTIONS
      # (the same distinction as parse_statement())
      ses$on_step_options(intToUtf8(acc_cp()[begin:pos]), stmt_line)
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
    if (grepl("\\S", txt) && is.function(ses$on_mprint)) {
      ses$on_mprint(txt, b$name, ses$line)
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

  # Processes the pending pieces as one text (see "Batching" above).  The
  # characters of the text carry their piece (`pid`); a piece's program line
  # and macro call apply to its characters.
  drain <- function() {
    n <- n_pend
    if (n == 0L) {
      return(invisible())
    }
    n_pend <<- 0L
    idx <- seq_len(n)
    txt <- pend_txt[idx]
    mapped <- pend_map[idx]
    cps <- utf8ToInt(enc2utf8(if (n == 1L) txt else paste(txt, collapse = "")))
    lens <- nchar(txt)
    if (anyNA(cps) || length(cps) != sum(lens)) {
      abort_unsupported_construct("macro-generated text that is not valid UTF-8", ses$line)
    }
    total <- length(cps)
    pid <- rep.int(idx, lens)
    is_nl <- cps == 10L
    # (`acc` empty: the text starts on the line current when its first piece
    # was added)
    if (acc_n == 0L) {
      acc_line <<- pend_line[[1L]]
    }
    base <- acc_n
    # text that is not program text: its line breaks are blanks (outside
    # data lines)
    unmapped_nl <- if (!dl && !all(mapped)) is_nl & !mapped[pid] else logical(total)
    acc <- cps
    if (any(unmapped_nl)) {
      acc[unmapped_nl] <- 32L
    }
    # the source of each character: macro call and place in its text
    cid <- pend_cid[idx]
    pc <- rep.int(cid, lens)
    po <- rep.int(NA_integer_, total)
    if (!all(is.na(cid))) {
      for (id_i in unique(cid[!is.na(cid)])) {
        id <- as.character(id_i)
        if (is.null(ctext[[id]])) {
          first_p <- match(id_i, cid)
          ent <- new.env(parent = emptyenv())
          ent$name <- pend_name[[first_p]]
          ent$parts <- list(rep(32L, max(0L, pend_lead[[first_p]])))
          ctext[[id]] <- ent
          ct_len[[id]] <- length(ent$parts[[1L]])
        }
        sel <- which(pc == id_i)
        off0 <- ct_len[[id]]
        po[sel] <- off0 + seq_along(sel)
        cpt <- cps[sel]
        cpt[cpt == 10L] <- 32L
        # (a flat list: appending to a list nested in another copied the
        # inner list per piece, time n^2 in the pieces of one call)
        np <- length(ct_ids) + 1L
        ct_parts[[np]] <<- cpt
        ct_ids[np] <<- id
        ct_len[[id]] <- off0 + length(sel)
      }
    }
    cols <- pend_cols[idx]
    has_cols <- lengths(cols) == lens
    pl <- if (all(has_cols)) {
      ints(cols)
    } else if (!any(has_cols)) {
      rep.int(NA_integer_, total)
    } else {
      ints(lapply(idx, function(p) {
        if (has_cols[[p]]) cols[[p]] else rep.int(NA_integer_, lens[[p]])
      }))
    }
    acc_push(acc, pc, po, pl)
    if (dl) {
      return(invisible())
    }

    # OPTIONS MPRINT: the text a macro generates, kept per macro call until
    # its semicolon or the end of the call (mprint_flush()); only the last
    # piece can hold a semicolon
    depth <- pend_depth[idx]
    mac <- !mapped & depth > 0L
    for (p in which(mac[-n])) {
      mprint_open(depth[[p]], pend_name[[p]])
      mp[[depth[[p]]]]$cp <<- c(mp[[depth[[p]]]]$cp, cps[pid == p])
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
    # quotes) are found once for the whole text, and the cursors into them
    # only move forward.
    ws <- is_ws_cp(cps)
    pos_nonws <- which(!ws)
    pos_stop <- which(cps == 59L | cps == 34L | cps == 39L)
    pos_semi <- which(cps == 59L)
    pos_dq <- which(cps == 34L)
    pos_sq <- which(cps == 39L)
    pos_nl <- which(unmapped_nl)
    # the program line of a character: that of its piece, plus the line
    # breaks before it in its piece when the piece is program text
    cum_nl <- c(0L, cumsum(is_nl))
    piece_start <- cumsum(c(1L, lens))[idx]
    line_at <- function(k) {
      p <- pid[[k]]
      if (mapped[[p]]) {
        pend_line[[p]] + cum_nl[[k]] - cum_nl[[piece_start[[p]]]]
      } else {
        pend_line[[p]]
      }
    }
    cur <- c(nonws = 1L, stop = 1L, semi = 1L, dq = 1L, sq = 1L, nl = 1L)
    # the first position >= k in `pos` (total + 1 when none)
    nxt <- function(pos, key, k) {
      p <- cur[[key]]
      while (p <= length(pos) && pos[[p]] < k) {
        p <- p + 1L
      }
      cur[[key]] <<- p
      if (p <= length(pos)) pos[[p]] else total + 1L
    }
    push <- function(x) {
      stmt_parts[[length(stmt_parts) + 1L]] <<- x
      stmt_len <<- stmt_len + length(x)
    }
    k <- 1L
    while (k <= total) {
      if (state == "code") {
        if (stmt_len == 0L) {
          # blanks before a statement are dropped
          k <- nxt(pos_nonws, "nonws", k)
          if (k > total) {
            break
          }
        } else {
          # a run of the statement up to the next semicolon or quote, its
          # blanks (line breaks included) as single blanks
          j <- nxt(pos_stop, "stop", k)
          if (j > k) {
            run <- cps[k:(j - 1L)]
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
            stmt_line <<- line_at(k)
          }
          push(c)
          if (c == 34L || c == 39L) {
            state <<- "q"
            qchar <<- c
          }
        }
        k <- k + 1L
      } else if (state == "q") {
        j <- if (qchar == 34L) nxt(pos_dq, "dq", k) else nxt(pos_sq, "sq", k)
        last <- min(j, total)
        if (nxt(pos_nl, "nl", k) <= last) {
          abort_unsupported_construct(
            "a line break inside a quoted string in macro-generated text",
            pend_line[[pid[[nxt(pos_nl, "nl", k)]]]]
          )
        }
        push(cps[k:last])
        if (j <= total) {
          state <<- "code"
        }
        k <- j + 1L
      } else {
        # "star": a `*` comment statement up to its semicolon
        j <- nxt(pos_semi, "semi", k)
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
  s$add <- function(text, mapped = FALSE, cols = NULL) {
    # (masked code points U+E000... start with the byte 0xEE in UTF-8)
    if (grepl("\xee", text, fixed = TRUE, useBytes = TRUE)) {
      text <- mq_unmask(text)
    }
    if (!nzchar(text)) {
      return(invisible())
    }
    n <- n_pend + 1L
    if (n > length(pend_txt)) {
      m <- 2L * length(pend_txt)
      length(pend_txt) <<- m
      length(pend_map) <<- m
      length(pend_line) <<- m
      length(pend_cols) <<- m
      length(pend_depth) <<- m
      length(pend_cid) <<- m
      length(pend_name) <<- m
      length(pend_lead) <<- m
    }
    pend_txt[[n]] <<- text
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
    n_pend <<- n
    # processed now: a semicolon (a statement may end), data lines, or a line
    # break of macro-generated text that may be inside a quoted string (it
    # fails loud while its piece is added)
    if (
      dl ||
        grepl(";", text, fixed = TRUE) ||
        (!mapped &&
          grepl("\n", text, fixed = TRUE) &&
          (state == "q" || any(grepl("[\"']", pend_txt[seq_len(n)]))))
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
    na <- rep.int(NA_integer_, length(cp))
    acc_push(cp, na, na, na)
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
    blank <- all(acc_cp() %in% sink_blank_cp)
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
