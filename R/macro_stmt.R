# Macro statements, %IF / %DO control flow, macro definition and invocation.

mp_percent <- function(nm, raw, src, ses, sink, mode, in_dq) {
  # (only the first macro statement after RUN or QUIT, mp_put_stmt())
  after_step_end <- isTRUE(ses$after_step_end)
  ses$after_step_end <- FALSE
  line <- src_line(src)
  # %label: a label inside a macro body (the target of %GOTO); no text
  if (src_at(src) == 58L && length(ses$frames) > 0) {
    src$i <- src$i + 1L
    return(invisible())
  }
  if (nm %in% mac_builtin_functions) {
    mac_autocall_check(ses, nm, line)
    res <- mp_function(nm, src, ses, mode)
    if (nm == "unquote" && grepl("[&%]", res)) {
      mp_scan(mp_src(res), ses, sink, mode = mode)
    } else {
      sink$add(res)
    }
    return(invisible())
  }
  def <- ses$macros[[nm]]
  if (!is.null(def)) {
    return(mp_call(def, src, ses, sink))
  }
  # MLOGIC traces only the statements of mac_mlogic()
  if (
    mac_mlogic_on(ses) &&
      nm %in%
        c(
          "symdel",
          "macro",
          "syscall",
          "sysexec",
          "include",
          "input",
          "window",
          "display",
          "copy",
          "syslput",
          "sysrput",
          "sysmstoreclear"
        )
  ) {
    abort_unsupported(paste0("OPTIONS MLOGIC with the macro statement %", toupper(nm)), line)
  }
  if (isTRUE(mac_opt_get("mlogic")) && length(ses$frames) == 0L && nm == "if") {
    abort_unsupported("OPTIONS MLOGIC with an open-code %IF", line)
  }
  ad <- mac_ctx()
  switch(
    nm,
    let = {
      if (!is.null(ad$rt_vars)) {
        ad$rt_ctx <- "let"
        ad$rt_let_hit <- FALSE
        on.exit(ad$rt_ctx <- NULL, add = TRUE)
      }
      mp_let(src, ses)
    },
    put = {
      if (!is.null(ad$rt_vars)) {
        ad$rt_ctx <- "put"
        on.exit(ad$rt_ctx <- NULL, add = TRUE)
      }
      # an open-code %PUT that follows RUN or QUIT (only blanks and comments
      # in between): the WARNINGs of its unresolved references come before
      # the echo of its line
      ses$warn_before_line <- after_step_end && length(ses$frames) == 0L
      on.exit(ses$warn_before_line <- FALSE, add = TRUE)
      mp_put_stmt(src, ses)
    },
    global = ,
    local = mp_scope_stmt(nm, src, ses),
    symdel = {
      r <- mp_scan_text(src, ses, stop = list(chars = 59L, nodepth = TRUE))
      mp_expect_semi(src, "%SYMDEL")
      for (v in strsplit(trimws(mq_unmask(r$text)), "[[:space:]]+")[[1]]) {
        if (nzchar(v)) {
          v <- tolower(v)
          mac_auto_write(ses, v, "%SYMDEL")
          if (mv_global_del(ses, v)) {
            mac_global_touch(ses, v)
          }
        }
      }
    },
    macro = mp_define(src, ses),
    goto = {
      seq0 <- ses$call_seq
      a <- src$i
      r <- mp_scan_text(src, ses, stop = list(chars = 59L, nodepth = TRUE))
      raw <- mac_raw(src, a, src$i - 1L)
      mp_expect_semi(src, "%GOTO")
      if (length(ses$frames) == 0) {
        mac_error_note("The %GOTO statement is not valid in open code.")
      } else {
        lab <- tolower(trimws(mq_unmask(r$text)))
        if (!nzchar(lab)) {
          abort_syntax("%GOTO requires a label", line)
        }
        mac_mlogic_stmt(
          ses,
          seq0,
          paste0("%GOTO ", toupper(raw), " (label resolves to ", toupper(lab), ")."),
          line
        )
        mac_jump("goto", label = lab)
      }
    },
    "return" = {
      j <- src_skip_ws(src)
      if (src_at(src, j) != 59L) {
        abort_syntax("missing semicolon after %RETURN", line)
      }
      src$i <- j + 1L
      if (length(ses$frames) == 0) {
        mac_error_note("The %RETURN statement is not valid in open code.")
      } else {
        # (no MLOGIC line)
        mac_jump("return")
      }
    },
    abort = {
      seq0 <- ses$call_seq
      a <- src$i
      r <- mp_scan_text(src, ses, stop = list(chars = 59L, nodepth = TRUE))
      raw <- mac_raw(src, a, src$i - 1L)
      mp_expect_semi(src, "%ABORT")
      if (length(ses$frames) == 0) {
        mac_error_note("The %ABORT statement is not valid in open code.")
      } else {
        mac_mlogic_stmt(ses, seq0, paste0("%ABORT ", raw), line)
        arg <- tolower(trimws(mq_unmask(r$text)))
        if (identical(arg, "cancel")) {
          abort_unsupported("%ABORT CANCEL (stopping the submission)", line)
        } else if (nzchar(arg)) {
          abort_unsupported(paste0("%ABORT ", toupper(arg)), line)
        } else {
          mac_error_note("Execution terminated by an %ABORT statement.")
          mac_jump("abort")
        }
      }
    },
    "if" = mp_if(src, ses, sink, mode),
    do = mp_do(src, ses, sink, mode),
    mend = abort_syntax("%MEND without a matching %MACRO", line),
    end = abort_syntax("%END without a matching %DO", line),
    "else" = abort_syntax("%ELSE without a matching %IF-%THEN", line),
    then = abort_syntax("%THEN without a matching %IF", line),
    to = ,
    by = ,
    "while" = ,
    until = abort_syntax(paste0("%", toupper(nm), " outside a %DO statement"), line),
    sysmacdelete = {
      r <- mp_scan_text(src, ses, stop = list(chars = 59L, nodepth = TRUE))
      mp_expect_semi(src, "%SYSMACDELETE")
      w <- trimws(mq_unmask(r$text))
      if (grepl("/", w, fixed = TRUE)) {
        abort_unsupported("%SYSMACDELETE options", line)
      }
      if (!nzchar(w)) {
        abort_syntax("%SYSMACDELETE requires a macro name", line)
      }
      if (exists(tolower(w), envir = ses$macros, inherits = FALSE)) {
        rm(list = tolower(w), envir = ses$macros)
      } else {
        mac_warn(paste0(
          "Attempt to delete macro definition for ",
          toupper(w),
          " failed.  Macro definition not found."
        ))
      }
    },
    {
      if (nm %in% mac_reserved_unsupported) {
        abort_unsupported(paste0("macro statement %", toupper(nm)), line)
      }
      mac_autocall_search(ses, nm, line)
      def <- ses$macros[[nm]]
      if (!is.null(def)) {
        return(mp_call(def, src, ses, sink))
      }
      if (in_dq || mode != "code") {
        mac_warn(paste0("Apparent invocation of macro ", toupper(nm), " not resolved."))
        sink$add(paste0("%", raw))
      } else if (
        isTRUE(sink$compiler) &&
          !isTRUE(sink$step) &&
          isTRUE(sink$at_stmt_start())
      ) {
        sa <- mac_opt_get("sasautos")
        has_user_autocall <- !is.null(sa) &&
          length(setdiff(sa, "sasautos")) > 0L
        if (
          !isTRUE(mac_opt_get("mautosource")) &&
            has_user_autocall &&
            grepl("[^[:space:]]", src_text(src, src$i, src$n))
        ) {
          abort_unsupported(
            "an unresolved autocall macro followed by more code",
            line
          )
        }
        # in open code, at the start of a statement: the WARNING, then the
        # text goes on unchanged to the compiler, which finds no statement
        # there (whatever follows the invocation: `;`, arguments, or more
        # program text); in sas_translate() the rest of the program is kept
        # as SAS text (script_defer_rest())
        sink$unresolved <- TRUE
        mac_warn(
          paste0("Apparent invocation of macro ", toupper(nm), " not resolved."),
          before_line = TRUE
        )
        # the compiler's ERROR 180-322 at the invocation comes before the
        # symbolic-reference WARNINGs of the text after it (reference log order):
        # hold those WARNINGs until the first ERROR has been written
        rt <- rt_diag()
        rt$defer_warn <- TRUE
        sink$add(paste0("%", raw))
        src$unchanged <- TRUE
      } else if (isTRUE(sink$compiler) && isTRUE(sink$step) && isTRUE(sink$at_stmt_start())) {
        # in a DATA or PROC step at the start of a statement: the text goes on
        # unchanged; the compiler reports ERROR 180-322 at the % and writes the
        # macro processor's WARNING just before it (the step's id is known only
        # then).  The R warning is still signalled.
        cli::cli_warn(
          paste0("Apparent invocation of macro ", toupper(nm), " not resolved."),
          class = "sasonr_macro_warning"
        )
        sink$add(paste0("%", raw))
        src$unchanged <- TRUE
      } else {
        abort_unsupported(
          paste0("macro %", toupper(nm), " is not defined (autocall library not available)"),
          line
        )
      }
    }
  )
  # a macro-time ERROR in the middle of a step (the sink already holds the
  # step's text): the step cannot run (the SAS step stops with errors); the
  # chunk carries the mark (macro_sink.R, prov$macro_error) and the engine
  # fails loud instead of running a step the macro stopped in
  if (isTRUE(ses$mac_stop) && isTRUE(sink$step)) {
    sink$macro_error <- TRUE
  }
  # a macro-time %EVAL / %IF error raises ses$mac_stop: after the statement
  # has finished (its %PUT output written) the ERROR is written and the macro
  # stops
  mac_stop_macro(ses, line)
  invisible()
}

mp_expect_semi <- function(src, what) {
  if (src_at(src) != 59L) {
    abort_syntax(paste("missing semicolon after", what), src_line(src))
  }
  src$i <- src$i + 1L
}

mp_let <- function(src, ses) {
  line <- src_line(src)
  seq0 <- ses$call_seq
  r <- mp_scan_text(src, ses, stop = list(chars = c(61L, 59L), nodepth = TRUE))
  if (src_at(src) != 61L) {
    abort_syntax("expected '=' in %LET statement", line)
  }
  name <- trimws(mq_unmask(r$text))
  src$i <- src$i + 1L
  v <- mp_scan_text(src, ses, stop = list(chars = 59L, nodepth = TRUE))
  mp_expect_semi(src, "%LET")
  if (!mv_valid_name(tolower(name))) {
    abort_syntax(paste0("Invalid symbolic variable name ", toupper(name), " in %LET"), line)
  }
  mac_mlogic_stmt(ses, seq0, paste0("%LET (variable name is ", toupper(name), ")"), line)
  mv_let(ses, name, mq_strip(v$text))
  # sas_translate(): a value made from a run-time value is one too (mv_rt_read())
  ad <- mac_ctx()
  if (!is.null(ad$rt_vars)) {
    lname <- tolower(name)
    ad$rt_vars <- if (isTRUE(ad$rt_let_hit)) {
      union(ad$rt_vars, lname)
    } else {
      setdiff(ad$rt_vars, lname)
    }
  }
}

# The MLOGIC line of a traced statement; a macro call inside the statement
# (its own trace lines and theirs in order) is not implemented.
mac_mlogic_stmt <- function(ses, seq0, msg, line) {
  if (!mac_mlogic_on(ses)) {
    return(invisible())
  }
  if (!identical(ses$call_seq, seq0)) {
    abort_unsupported(
      "OPTIONS MLOGIC with a macro call inside a %LET, %PUT, %IF or %DO statement",
      line
    )
  }
  if (!is.null(msg)) {
    mac_mlogic(ses, msg)
  }
}

mp_put_stmt <- function(src, ses) {
  line <- src_line(src)
  a <- src$i
  seq0 <- ses$call_seq
  r <- mp_scan_text(src, ses, stop = list(chars = 59L, nodepth = TRUE), put_eq = TRUE)
  raw <- mac_raw(src, a, src$i - 1L)
  mp_expect_semi(src, "%PUT")
  txt <- mq_unmask(r$text)
  txt <- chartr("\n\t", "  ", txt)
  txt <- sub("^ +", "", txt)
  txt <- chr_rtrim(txt)
  # %PUT _USER_ / _LOCAL_ / _GLOBAL_ / _AUTOMATIC_ / _ALL_: one line per
  # macro variable (mac_put_list()); the MLOGIC line is the statement as
  # written, e.g. "%PUT _local_"
  w <- tolower(txt)
  if (w %in% c("_user_", "_local_", "_global_", "_automatic_", "_all_")) {
    mac_mlogic_stmt(ses, seq0, paste("%PUT", raw), line)
    lines <- mac_put_list(ses, w, line)
    if (length(lines)) {
      mac_put(ses, lines)
    }
    return(invisible())
  }
  # what a %PUT with empty text writes is not implemented yet
  if (!nzchar(txt)) {
    # a macro-time ERROR from %VERIFY with an empty argument leaves an empty
    # %PUT text; only that ERROR is written and processing continues.
    suppress_empty <- isTRUE(ses$mac_error_empty_put)
    ses$mac_error_empty_put <- FALSE
    if (suppress_empty) {
      return(invisible())
    }
    abort_unsupported("%PUT with no text", line)
  }
  mac_mlogic_stmt(ses, seq0, paste("%PUT", raw), line)
  mac_put(ses, txt)
}

# The lines of %PUT _USER_ / _LOCAL_ / _GLOBAL_: one line per macro variable,
# "<scope> <NAME> <value>".  Scope is GLOBAL or the (upper-case) name of the
# macro a local variable belongs to.  Local tables come from the innermost
# macro out, the global table next; each group is sorted by the upper-case
# name with a radix sort (the locale does not change the order).
#
# %PUT _AUTOMATIC_ and %PUT _ALL_ list the automatic macro variables too: the
# full list of those is not listed here, so both forms fail loud rather
# than list only a part of it.  A macro variable whose value holds macro
# quoting fails loud as well: its printed value is the quoting text with its
# control bytes.
mac_put_list <- function(ses, what, line = NULL) {
  if (what %in% c("_automatic_", "_all_")) {
    abort_unsupported(
      paste0("%PUT ", toupper(what), ": the automatic macro variables"),
      line
    )
  }
  want <- c("_user_" = "lg", "_local_" = "l", "_global_" = "g")[[what]]
  # one vector per scope: mget() fetches the values in one call (not a get()
  # per name) and paste() covers the whole scope — not a growing vector in a
  # loop
  group <- function(scope, names, env) {
    if (!length(names)) {
      return(character())
    }
    names <- names[order(toupper(names), method = "radix")]
    val <- unlist(mget(names, envir = env, inherits = FALSE), use.names = FALSE)
    if (any(mq_unmask(val) != val)) {
      abort_unsupported(
        paste0("%PUT ", toupper(what), " with a macro variable that holds macro quoting"),
        line
      )
    }
    paste(scope, toupper(names), val)
  }
  parts <- vector("list", length(ses$frames) + 1L)
  n_parts <- 0L
  if (grepl("l", want)) {
    for (k in rev(seq_along(ses$frames))) {
      fr <- ses$frames[[k]]
      n_parts <- n_parts + 1L
      parts[[n_parts]] <- group(toupper(fr$name), ls(fr$vars, all.names = TRUE), fr$vars)
    }
  }
  if (grepl("g", want)) {
    auto <- c(mac_auto_rw, mac_auto_ro)
    gnames <- setdiff(ls(ses$globals, all.names = TRUE), auto)
    n_parts <- n_parts + 1L
    parts[[n_parts]] <- group("GLOBAL", gnames, ses$globals)
  }
  if (n_parts) unlist(parts[seq_len(n_parts)], use.names = FALSE) else character()
}

mp_scope_stmt <- function(nm, src, ses) {
  line <- src_line(src)
  a <- src$i
  seq0 <- ses$call_seq
  r <- mp_scan_text(src, ses, stop = list(chars = 59L, nodepth = TRUE))
  raw <- mac_raw(src, a, src$i - 1L)
  mp_expect_semi(src, paste0("%", toupper(nm)))
  if (mac_mlogic_on(ses) && grepl("[&%]", raw)) {
    abort_unsupported(paste0("OPTIONS MLOGIC with a %", toupper(nm), " list holding & or %"), line)
  }
  mac_mlogic_stmt(ses, seq0, paste0("%", toupper(nm), "  ", toupper(raw)), line)
  txt <- trimws(mq_unmask(r$text))
  if (grepl("/", txt, fixed = TRUE)) {
    abort_unsupported(paste0("%", toupper(nm), " options"), line)
  }
  names <- tolower(strsplit(txt, "[[:space:]]+")[[1]])
  names <- names[nzchar(names)]
  for (v in names) {
    if (!mv_valid_name(v)) abort_syntax(paste0("Invalid macro variable name ", toupper(v)), line)
  }
  for (v in names) {
    mac_auto_write(ses, v, paste0("%", toupper(nm)))
  }
  if (nm == "local") {
    if (length(ses$frames) == 0) {
      abort_syntax("%LOCAL is not valid in open code", line)
    }
    tab <- mv_current(ses)
    for (v in names) {
      if (!exists(v, envir = tab, inherits = FALSE)) {
        assign(v, "", envir = tab)
      }
    }
  } else {
    for (v in names) {
      if (!mv_global_exists(ses, v)) {
        mv_global_set(ses, v, "")
        mac_global_touch(ses, v)
      }
    }
  }
}

# Raw (unexpanded) scanning helpers ---------------------------------------------

# Position of the `)` matching the `(` at k (quotes and comments respected).
raw_match_paren <- function(src, k) {
  depth <- 0L
  n <- src$n
  while (k <= n) {
    c <- src$cp[k]
    if (c == 37L && src_at(src, k + 1L) %in% c(40L, 41L, 39L, 34L, 37L)) {
      k <- k + 2L
      next
    }
    if (c == 39L || c == 34L) {
      j <- k + 1L
      while (j <= n && src$cp[j] != c) {
        j <- j + 1L
      }
      k <- j + 1L
      next
    }
    if (c == 40L) {
      depth <- depth + 1L
    }
    if (c == 41L) {
      depth <- depth - 1L
      if (depth == 0L) return(k)
    }
    k <- k + 1L
  }
  NA_integer_
}

# Skip a quoted literal, a comment or the argument of %STR / %NRSTR / %QUOTE /
# %NRQUOTE (where %' %" %( %) mark a quotation mark or parenthesis that is not
# matched) starting at k; returns the next position or NA when k does not start
# one.  A %' or %" anywhere else (in %BQUOTE, %NRBQUOTE or in plain macro text)
# is not supported: the extent of the statement or block it stands in is not
# known.
raw_skip_opaque <- function(src, k) {
  c <- src$cp[k]
  n <- src$n
  if (c == 37L && is_alpha_cp(src_at(src, k + 1L))) {
    w <- tolower(src_word(src, k + 1L))
    if (w %in% c("str", "nrstr", "quote", "nrquote")) {
      j <- src_skip_ws(src, k + 1L + nchar(w))
      if (src_at(src, j) == 40L) {
        e <- raw_match_paren(src, j)
        if (!is.na(e)) return(e + 1L)
      }
    }
    return(NA_integer_)
  }
  if (c == 37L && src_at(src, k + 1L) %in% c(39L, 34L)) {
    abort_unsupported(
      paste0(
        "a %",
        intToUtf8(src_at(src, k + 1L)),
        " outside the argument of %STR, %NRSTR, %QUOTE or %NRQUOTE in macro code"
      ),
      src_line(src, k)
    )
  }
  if (c == 39L || c == 34L) {
    j <- k + 1L
    while (j <= n && src$cp[j] != c) {
      j <- j + 1L
    }
    return(j + 1L)
  }
  if (c == 47L && src_at(src, k + 1L) == 42L) {
    j <- k + 2L
    while (j < n && !(src$cp[j] == 42L && src$cp[j + 1L] == 47L)) {
      j <- j + 1L
    }
    return(j + 2L)
  }
  if (c == 37L && src_at(src, k + 1L) == 42L) {
    return(mp_skip_macro_comment(src, k + 2L))
  }
  NA_integer_
}

# Find the %END matching an already-opened %DO; body starts at k.
# Returns list(end = position of `%` of %END, after = position after `%END;`).
raw_find_end <- function(src, k, open = "do", close = "end") {
  depth <- 1L
  n <- src$n
  while (k <= n) {
    nx <- raw_skip_opaque(src, k)
    if (!is.na(nx)) {
      k <- nx
      next
    }
    if (src$cp[k] == 37L && is_alpha_cp(src_at(src, k + 1L))) {
      w <- tolower(src_word(src, k + 1L))
      if (w == open) {
        depth <- depth + 1L
      }
      if (w == close) {
        depth <- depth - 1L
        if (depth == 0L) {
          after <- k + 1L + nchar(w)
          j <- src_skip_ws(src, after)
          if (close == "mend") {
            if (is_alpha_cp(src_at(src, j))) j <- src_skip_ws(src, j + nchar(src_word(src, j)))
          }
          if (src_at(src, j) == 59L) {
            after <- j + 1L
          }
          return(list(end = k, after = after))
        }
      }
      k <- k + 1L + nchar(w)
      next
    }
    k <- k + 1L
  }
  NULL
}

# End of a %THEN/%ELSE statement action: the first top-level `;` (inclusive),
# or just before a top-level %ELSE.
raw_find_stmt_end <- function(src, k) {
  depth <- 0L
  n <- src$n
  while (k <= n) {
    nx <- raw_skip_opaque(src, k)
    if (!is.na(nx)) {
      k <- nx
      next
    }
    c <- src$cp[k]
    if (c == 40L) {
      depth <- depth + 1L
    }
    if (c == 41L) {
      depth <- max(0L, depth - 1L)
    }
    if (c == 59L && depth == 0L) {
      return(list(last = k, after = k + 1L))
    }
    if (c == 37L && depth == 0L && tolower(src_word(src, k + 1L)) == "else") {
      return(list(last = k - 1L, after = k))
    }
    k <- k + 1L
  }
  list(last = n, after = n + 1L)
}

# %IF ---------------------------------------------------------------------------

mp_action <- function(src) {
  j <- src_skip_ws(src)
  if (src_at(src, j) == 37L && tolower(src_word(src, j + 1L)) == "do") {
    k <- j + 3L
    k2 <- src_skip_ws(src, k)
    e <- raw_find_end(src, k)
    if (is.null(e)) {
      abort_syntax("%DO without a matching %END", src_line(src, j))
    }
    src$i <- e$after
    if (src_at(src, k2) == 59L) {
      return(list(kind = "block", a = k2 + 1L, b = e$end - 1L))
    }
    return(list(kind = "do", a = j, b = e$after - 1L))
  }
  if (
    src_at(src, j) == 37L &&
      tolower(src_word(src, j + 1L)) == "if" &&
      !is_name_cp(src_at(src, j + 3L))
  ) {
    # a nested %IF (`%else %if c %then %do; ... %end;`): the action extends over
    # its %THEN action and its own %ELSE action
    k <- raw_find_then(src, j + 3L)
    if (!is.na(k)) {
      src$i <- k + 5L
      mp_action(src)
      j2 <- src_skip_ws(src)
      if (
        src_at(src, j2) == 37L &&
          tolower(src_word(src, j2 + 1L)) == "else" &&
          !is_name_cp(src_at(src, j2 + 5L))
      ) {
        src$i <- j2 + 5L
        mp_action(src)
      }
      return(list(kind = "text", a = j, b = src$i - 1L))
    }
  }
  e <- raw_find_stmt_end(src, j)
  src$i <- e$after
  list(kind = "text", a = j, b = e$last)
}

# Position of the `%` of the first top-level %THEN at or after k (NA if none).
raw_find_then <- function(src, k) {
  n <- src$n
  while (k <= n) {
    nx <- raw_skip_opaque(src, k)
    if (!is.na(nx)) {
      k <- nx
      next
    }
    c <- src$cp[k]
    if (c == 59L) {
      return(NA_integer_)
    }
    if (c == 37L && tolower(src_word(src, k + 1L)) == "then" && !is_name_cp(src_at(src, k + 5L))) {
      return(k)
    }
    k <- k + 1L
  }
  NA_integer_
}

mp_if <- function(src, ses, sink, mode) {
  line <- src_line(src)
  a <- src$i
  seq0 <- ses$call_seq
  r <- mp_scan_text(src, ses, stop = list(kw = "then"))
  if (r$reason != "kw") {
    abort_syntax("%IF without %THEN", line)
  }
  raw <- mac_raw(src, a, src$i - 1L)
  src$i <- src$i + 5L
  ses$mac_eval_err <- FALSE
  cond <- mac_eval_bool(r$text, ses = ses, cond = raw)
  if (length(ses$frames) == 0 && isTRUE(ses$mac_eval_err)) {
    # in open code the scanner skips to the next %END statement after a %IF
    # condition ERROR and goes on with the %ELSE action; inside a macro the
    # macro stops instead (mac_eval_error())
    mac_error_note("Skipping to next %END statement.")
  }
  ses$mac_eval_err <- FALSE
  mac_mlogic_stmt(
    ses,
    seq0,
    paste("%IF condition", raw, "is", if (cond) "TRUE" else "FALSE"),
    line
  )
  then_act <- mp_action(src)
  else_act <- NULL
  j <- src_skip_ws(src)
  if (
    src_at(src, j) == 37L &&
      tolower(src_word(src, j + 1L)) == "else" &&
      !is_name_cp(src_at(src, j + 5L))
  ) {
    src$i <- j + 5L
    else_act <- mp_action(src)
  }
  if (length(ses$frames) == 0) {
    kinds <- c(then_act$kind, else_act$kind)
    if (any(kinds != "block")) {
      abort_syntax("%IF-%THEN/%ELSE in open code requires %DO-%END blocks", line)
    }
  }
  if (isTRUE(ses$mac_stop)) {
    # the condition ERROR ends the macro: neither action runs
    return(invisible())
  }
  act <- if (cond) then_act else else_act
  if (!is.null(act) && act$kind == "text" && src_at(src, act$b) == 59L) {
    # The `;` ends the %IF statement; it is generated text only when the
    # action itself is a macro statement (`%then %put x;`).
    first <- if (src_at(src, act$a) == 37L) tolower(src_word(src, act$a + 1L)) else ""
    if (
      !first %in%
        c(
          "let",
          "put",
          "global",
          "local",
          "symdel",
          "if",
          "do",
          "goto",
          "return",
          "macro",
          "include",
          "syscall",
          "abort",
          "sysexec"
        )
    ) {
      act$b <- act$b - 1L
    }
  }
  if (!is.null(act)) {
    mp_scan(mp_sub(src, act$a, act$b), ses, sink, mode = mode)
  }
  invisible()
}

# %DO ---------------------------------------------------------------------------

# %DO loops have no iteration limit; sasonr's macro processor needs about
# 1.5 ms per iteration, so longer loops fail loud instead of running for minutes
mac_max_iter <- 1e4

mp_do <- function(src, ses, sink, mode) {
  line <- src_line(src)
  j <- src_skip_ws(src)
  if (src_at(src, j) == 59L) {
    e <- raw_find_end(src, j + 1L)
    if (is.null(e)) {
      abort_syntax("%DO without a matching %END", line)
    }
    src$i <- e$after
    if (length(ses$frames) == 0) {
      abort_syntax("%DO is not valid in open code", line)
    }
    mp_scan(mp_sub(src, j + 1L, e$end - 1L), ses, sink, mode = mode)
    return(invisible())
  }
  if (length(ses$frames) == 0) {
    abort_syntax("The %DO statement is not valid in open code", line)
  }
  w <- if (src_at(src, j) == 37L) tolower(src_word(src, j + 1L)) else ""
  if (w %in% c("while", "until")) {
    k <- src_skip_ws(src, j + 1L + nchar(w))
    if (src_at(src, k) != 40L) {
      abort_syntax(paste0("expected '(' after %", toupper(w)), line)
    }
    rp <- raw_match_paren(src, k)
    if (is.na(rp)) {
      abort_syntax(paste0("unclosed %", toupper(w), " condition"), line)
    }
    cond_src <- function() mp_sub(src, k + 1L, rp - 1L)
    src$i <- src_skip_ws(src, rp + 1L)
    mp_expect_semi(src, "%DO")
    body_a <- src$i
    e <- raw_find_end(src, body_a)
    if (is.null(e)) {
      abort_syntax("%DO without a matching %END", line)
    }
    src$i <- e$after
    raw <- mac_raw(src, k + 1L, rp - 1L)
    head <- paste0("%DO %", toupper(w), "(", raw, ")")
    test <- function() {
      seq0 <- ses$call_seq
      ses$mac_eval_err <- FALSE
      v <- mac_eval_bool(
        mp_scan_text(cond_src(), ses)$text,
        paste0("%", toupper(w), " condition"),
        ses,
        cond = raw
      )
      if (isTRUE(ses$mac_eval_err)) {
        # the condition ERROR writes this second ERROR, then the macro stops
        mac_error_note(paste0(
          "The condition in the %DO %",
          toupper(w),
          " loop, ",
          raw,
          ", yielded an invalid or missing value, .  The macro will stop executing."
        ))
      }
      ses$mac_eval_err <- FALSE
      mac_mlogic_stmt(ses, seq0, NULL, line)
      v
    }
    lg <- function(msg) mac_mlogic(ses, msg)
    if (w == "until") {
      lg(paste0(head, " loop beginning."))
    }
    for (iter in seq_len(mac_max_iter + 1)) {
      if (iter > mac_max_iter) {
        abort_unsupported("a %DO loop of more than 10000 iterations", line)
      }
      if (w == "while") {
        ok <- test()
        if (isTRUE(ses$mac_stop)) {
          break
        }
        if (iter == 1L) {
          lg(paste0(
            head,
            " loop beginning; condition is ",
            if (ok) "TRUE." else "FALSE.  Loop will not be executed."
          ))
        } else if (ok) {
          lg(paste0(head, " condition is TRUE; loop will iterate again."))
        } else {
          lg("%DO %WHILE() condition is FALSE; loop will not iterate again.")
        }
        if (!ok) break
      }
      mp_scan(mp_sub(src, body_a, e$end - 1L), ses, sink, mode = mode)
      if (w == "until") {
        if (test()) {
          lg("%DO %UNTIL() condition is TRUE; loop will not iterate again.")
          break
        }
        if (isTRUE(ses$mac_stop)) {
          break
        }
        lg(paste0(head, " condition is FALSE; loop will iterate again."))
      }
    }
    return(invisible())
  }
  # %DO var = from %TO to [%BY by];
  seq0 <- ses$call_seq
  r <- mp_scan_text(src, ses, stop = list(chars = c(61L, 59L), nodepth = TRUE))
  if (src_at(src) != 61L) {
    abort_syntax("invalid %DO statement", line)
  }
  var <- tolower(trimws(mq_unmask(r$text)))
  if (!mv_valid_name(var)) {
    abort_syntax(paste0("invalid %DO index variable ", toupper(var)), line)
  }
  src$i <- src$i + 1L
  r <- mp_scan_text(src, ses, stop = list(kw = "to", chars = 59L, nodepth = TRUE))
  if (r$reason != "kw") {
    abort_syntax("%DO without %TO", line)
  }
  from <- mac_eval_catch(mac_eval_int(r$text, "%DO start value", ses), ses)
  if (is.null(from)) {
    # the condition ERROR, then this ERROR, then the macro stops
    # (mac_stop_macro(), after this statement)
    mac_error_note(paste0("The %FROM value of the %DO ", toupper(var), " loop is invalid."))
    return(invisible())
  }
  src$i <- src$i + 3L
  r <- mp_scan_text(src, ses, stop = list(kw = "by", chars = 59L, nodepth = TRUE))
  to <- mac_eval_catch(mac_eval_int(r$text, "%DO %TO value", ses), ses)
  if (is.null(to)) {
    mac_error_note(paste0("The %TO value of the %DO ", toupper(var), " loop is invalid."))
    return(invisible())
  }
  by <- 1
  if (r$reason == "kw") {
    src$i <- src$i + 3L
    r <- mp_scan_text(src, ses, stop = list(chars = 59L, nodepth = TRUE))
    by <- mac_eval_catch(mac_eval_int(r$text, "%DO %BY value", ses), ses)
    if (is.null(by)) {
      mac_error_note(paste0("The %BY value of the %DO ", toupper(var), " loop is invalid."))
      return(invisible())
    }
  }
  mp_expect_semi(src, "%DO")
  if (isTRUE(ses$mac_stop)) {
    return(invisible())
  }
  if (is.na(by) || by == 0) {
    if (identical(rt_diag()$on_error_mode, "sas")) {
      # no %EVAL error, just this ERROR and the macro stop
      mac_error_note(paste0("The %BY value of the %DO ", toupper(var), " loop is zero."))
      ses$mac_stop <- TRUE
      return(invisible())
    }
    abort_runtime("%DO %BY value is zero", line)
  }
  body_a <- src$i
  e <- raw_find_end(src, body_a)
  if (is.null(e)) {
    abort_syntax("%DO without a matching %END", line)
  }
  src$i <- e$after
  mac_mlogic_stmt(ses, seq0, NULL, line)
  mv_let(ses, var, mac_num_text(from), how = "%DO")
  past <- function(cur) (by > 0 && cur > to) || (by < 0 && cur < to)
  mac_mlogic(
    ses,
    paste0(
      "%DO loop beginning; index variable ",
      toupper(var),
      "; start value is ",
      mac_num_text(from),
      "; stop value is ",
      mac_num_text(to),
      "; by value is ",
      mac_num_text(by),
      if (past(from)) ".  Loop will not be executed." else "."
    )
  )
  for (iter in seq_len(mac_max_iter + 1)) {
    if (iter > mac_max_iter) {
      abort_unsupported("a %DO loop of more than 10000 iterations", line)
    }
    cur <- mac_eval_int(mv_get(ses, var) %||% "", "%DO index")
    if (past(cur)) {
      break
    }
    mp_scan(mp_sub(src, body_a, e$end - 1L), ses, sink, mode = mode)
    cur <- mac_eval_int(mv_get(ses, var) %||% "", "%DO index")
    mv_let(ses, var, mac_num_text(cur + by), how = "%DO")
    mac_mlogic(
      ses,
      paste0(
        "%DO loop index variable ",
        toupper(var),
        " is now ",
        mac_num_text(cur + by),
        if (past(cur + by)) "; loop will not iterate again." else "; loop will iterate again."
      )
    )
  }
  invisible()
}

# %MACRO ------------------------------------------------------------------------

mp_define <- function(src, ses) {
  line <- src_line(src)
  k <- src_skip_ws(src)
  name <- tolower(src_word(src, k))
  if (!mv_valid_name(name)) {
    abort_syntax("invalid macro name in %MACRO", line)
  }
  if (
    name %in%
      c(mac_builtin_functions, "let", "put", "if", "do", "end", "macro", "mend", "global", "local")
  ) {
    abort_syntax(paste0("macro name ", toupper(name), " is reserved"), line)
  }
  k <- src_skip_ws(src, k + nchar(name))
  params <- list()
  if (src_at(src, k) == 40L) {
    rp <- raw_match_paren(src, k)
    if (is.na(rp)) {
      abort_syntax("unclosed %MACRO parameter list", line)
    }
    ptxt <- src_text(src, k + 1L, rp - 1L)
    if (nzchar(trimws(ptxt))) {
      for (p in mq_split_commas(ptxt)) {
        eq <- regexpr("=", p, fixed = TRUE)
        pname <- tolower(trimws(if (eq > 0) substr(p, 1L, eq - 1L) else p))
        if (!mv_valid_name(pname)) {
          abort_syntax(paste0("invalid macro parameter ", p), line)
        }
        mac_auto_write(ses, pname, "a macro parameter named")
        params[[length(params) + 1L]] <- list(
          name = pname,
          keyword = eq > 0,
          default = if (eq > 0) trimws(substr(p, eq + 1L, nchar(p))) else ""
        )
      }
    }
    k <- src_skip_ws(src, rp + 1L)
  }
  parmbuff <- FALSE
  minop <- NULL
  mindelim <- NULL
  if (src_at(src, k) == 47L) {
    e <- k + 1L
    while (e <= src$n && src$cp[e] != 59L) {
      nx <- raw_skip_opaque(src, e)
      e <- if (is.na(nx)) e + 1L else nx
    }
    opts <- src_text(src, k + 1L, e - 1L)
    # MINDELIMITER='c': the delimiter of the IN lists of this macro
    md <- regmatches(opts, regexec("(?i)mindelimiter\\s*=\\s*(['\"])(.)\\1", opts, perl = TRUE))[[
      1
    ]]
    if (length(md)) {
      mindelim <- md[3]
      opts <- sub(md[1], " ", opts, fixed = TRUE)
    }
    words <- tolower(strsplit(trimws(gsub("=", " = ", opts, fixed = TRUE)), "[[:space:]]+")[[1]])
    w <- 1L
    while (w <= length(words)) {
      o <- words[w]
      if (o %in% c("parmbuff", "pbuff")) {
        parmbuff <- TRUE
      } else if (o %in% c("minoperator", "nominoperator")) {
        minop <- o == "minoperator"
      } else if (o == "des" && identical(words[w + 1L], "=")) {
        w <- w + 2L # quoted description, ignored
        while (w <= length(words) && !grepl("['\"]$", words[w])) {
          w <- w + 1L
        }
      } else if (nzchar(o)) {
        abort_unsupported(paste0("%MACRO option ", toupper(o)), line)
      }
      w <- w + 1L
    }
    k <- e
  }
  if (src_at(src, k) != 59L) {
    abort_syntax("missing semicolon after %MACRO statement", line)
  }
  body_a <- k + 1L
  e <- raw_find_end(src, body_a, open = "macro", close = "mend")
  if (is.null(e)) {
    abort_syntax(paste0("%MACRO ", toupper(name), " has no matching %MEND"), line)
  }
  src$i <- e$after
  raw_body <- src_text(src, body_a, e$end - 1L)
  # Line breaks are not part of generated text; leading/trailing blanks of the
  # body are dropped.
  body_text <- mq_strip(chartr("\n\t", "  ", raw_body))
  # (the dropped leading blanks still start the line of generated text a
  # numbered ERROR echoes; err_macro_echo())
  lead <- attr(regexpr("^[[:space:]]*", raw_body), "match.length")
  # the macro-place text (NOTE places of the generated code) and the %GOTO
  # labels depend only on the definition: computed once here,
  # not on every call (mp_call())
  pt <- mp_place_text(raw_body)
  bscan <- mp_body_scan(body_text)
  if (bscan$goto && !length(bscan$labels)) {
    # a %GOTO statement in a macro that defines no
    # %label: at all is a compile-time ERROR; the macro is not compiled (a
    # dummy macro is compiled instead, so a call is unresolved)
    mac_error_note(paste0(
      "The macro ",
      toupper(name),
      " contains at least one %GOTO statement, but no valid labels were defined.  The macro will not be compiled."
    ))
    mac_error_note("A dummy macro will be compiled.")
    if (!is.null(ses$macros[[name]])) {
      ses$macros[[name]] <- NULL
    }
    ad <- mac_ctx()
    if (!is.null(ad$mp_tab)) {
      ad$mp_tab[[name]] <- NULL
    }
    return(invisible())
  }
  ses$macros[[name]] <- list(
    name = name,
    params = params,
    parmbuff = parmbuff,
    # MINOPERATOR of the %MACRO statement (NULL: the system option when the
    # macro runs); the IN delimiter: its own MINDELIMITER= or the system
    # option when the macro is compiled
    minop = minop,
    mindelim = mindelim %||% mac_opt_get("mindelimiter") %||% " ",
    body = body_text,
    # the definition text as written and the place data derived from it
    raw_body = raw_body,
    lead = lead,
    mpt = pt,
    # the T position of each scanned-body character: body position i is raw
    # position lead + i
    mTmap = pt$map[lead + seq_len(nchar(body_text))],
    mTcp = utf8ToInt(pt$T),
    labels = bscan$labels,
    # a computed %GOTO: the label after %goto holds & or %.  A CALL SYMPUT then
    # creates a CALL SYMPUT variable in this macro's local table even when the
    # table is empty; the tokens decide (a %goto to a plain label is not one)
    computed_goto = {
      m <- regmatches(body_text, gregexpr("(?i)%goto[ \t]*[^; \t\r\n]+", body_text, perl = TRUE))[[
        1
      ]]
      any(grepl("[&%]", sub("(?i)^%goto[ \t]*", "", m)))
    }
  )
  # a redefined macro invalidates the place tables cached for its text
  ad <- mac_ctx()
  if (!is.null(ad$mp_tab)) {
    ad$mp_tab[[name]] <- NULL
  }
  invisible()
}

# The labels of a macro body: `%name:` outside quotes and comments, mapped to
# the position just after the colon (the scanner resumes there after %GOTO);
# and whether the body holds a %GOTO statement (the compile-time check of
# a macro with a %GOTO and no label is not compiled).
mp_body_scan <- function(text) {
  cp <- utf8ToInt(text)
  n <- length(cp)
  out <- list()
  goto <- FALSE
  i <- 1L
  quote <- 0L
  while (i <= n) {
    ch <- cp[i]
    if (quote != 0L) {
      if (ch == quote) {
        quote <- 0L
      }
      i <- i + 1L
      next
    }
    if (ch == 39L || ch == 34L) {
      quote <- ch
      i <- i + 1L
      next
    }
    if (ch == 47L && i < n && cp[i + 1L] == 42L) {
      j <- i + 2L
      while (j < n && !(cp[j] == 42L && cp[j + 1L] == 47L)) {
        j <- j + 1L
      }
      i <- j + 2L
      next
    }
    if (ch == 37L && i < n && cp[i + 1L] == 42L) {
      j <- i + 2L
      while (j <= n && cp[j] != 59L) {
        j <- j + 1L
      }
      i <- j + 1L
      next
    }
    if (ch == 37L && i < n && is_alpha_cp(cp[i + 1L])) {
      j <- i + 2L
      while (j <= n && is_name_cp(cp[j])) {
        j <- j + 1L
      }
      w <- tolower(intToUtf8(cp[(i + 1L):(j - 1L)]))
      if (j <= n && cp[j] == 58L) {
        out[[w]] <- j + 1L
        i <- j + 1L
        next
      }
      if (w == "goto") {
        goto <- TRUE
      }
      i <- j
      next
    }
    i <- i + 1L
  }
  list(labels = out, goto = goto)
}

# Macro invocation ----------------------------------------------------------------

# A macro-call-time parameter error: this ERROR is written and the macro does
# not run; the program goes on, with no "will stop executing" line.
# In the other modes (abort / translate) it is a syntax error as before.
mac_call_error <- function(msg, line, ses) {
  if (!identical(rt_diag()$on_error_mode, "sas")) {
    abort_syntax(msg, line)
  }
  mac_error_note(msg)
  invisible()
}

mp_call <- function(def, src, ses, sink) {
  line <- src_line(src)
  # the macro-place context of the call (mp_trigger()): the outermost call's
  # program line and the base column of the call's text
  ctx <- ses$call_place
  ses$call_place <- NULL
  mline <- if (!is.null(ctx)) ctx$line else line
  mbase <- if (!is.null(ctx)) ctx$base else 1L
  # the program column of the invocation on its line (open-code calls): two
  # calls of one macro on the same line differ by column (the call comment)
  mcol <- if (length(ses$frames) == 0L && !is.null(ctx) && !is.null(ctx$col)) {
    ctx$col
  } else {
    NA_integer_
  }
  # Spec 30 step D interleaving gate: an interleaved macro never runs its
  # logic at translation time on stale values. At open-code top level with
  # literal write targets, narrow Gate 0 skips expansion here, marks its macro
  # write targets as run-time-only in ses$rt_vars and records its source lines
  # (script.R defers those lines or translates value reads); other cases
  # signal the D1 condition handled by script_defer_rest().
  narrow_g0 <- FALSE
  narrow_w <- character(0L)
  narrow_loc <- character(0L)
  ad <- mac_ctx()
  if (!is.null(ad$rt_vars)) {
    macro_static_local_cached(def, ses)
    summ <- macro_static_all_cached(ses)
    sone <- summ[[tolower(def$name)]]
    if (!is.null(sone) && isTRUE(sone$interleave)) {
      if (length(ses$frames) == 0L && !isTRUE(sone$symput_dynamic)) {
        narrow_g0 <- TRUE
        narrow_w <- unique(c(sone$step_written %||% character(), sone$free_writes %||% character()))
        narrow_loc <- sone$local_names %||% character(0L)
      } else {
        ad$rt_touch_other <- TRUE
        signalCondition(structure(
          list(sas_line = as.integer(mline)),
          class = c("sasonr_macro_interleave_defer", "condition")
        ))
      }
    }
  }
  j <- src_skip_ws(src)
  args <- NULL
  buff <- ""
  if (src_at(src, j) == 40L) {
    src$i <- j + 1L
    r <- mp_scan_text(src, ses, stop = list(chars = 41L))
    if (r$reason != "char") {
      abort_syntax(paste0("unclosed argument list in call to %", toupper(def$name)), line)
    }
    src$i <- src$i + 1L
    buff <- paste0("(", r$text, ")")
    args <- mq_split_commas(r$text)
    if (length(args) == 1 && !nzchar(trimws(mq_unmask(args)))) args <- character()
  }
  pnames <- vapply(def$params, `[[`, "", "name")
  pos_names <- pnames[!vapply(def$params, `[[`, TRUE, "keyword")]
  vals <- list()
  for (p in def$params) {
    vals[[p$name]] <- if (p$keyword) mq_strip(mp_resolve(p$default, ses)) else ""
  }
  k_pos <- 0L
  seen_kw <- FALSE
  for (a in args) {
    cp <- utf8ToInt(a)
    s <- 1L
    while (s <= length(cp) && is_ws_cp(cp[s])) {
      s <- s + 1L
    }
    e <- s
    while (e <= length(cp) && is_name_cp(cp[e])) {
      e <- e + 1L
    }
    e2 <- e
    while (e2 <= length(cp) && is_ws_cp(cp[e2])) {
      e2 <- e2 + 1L
    }
    kw <- if (e > s && e2 <= length(cp) && cp[e2] == 61L) {
      tolower(intToUtf8(cp[s:(e - 1L)]))
    } else {
      NA_character_
    }
    if (!is.na(kw) && kw %in% pnames) {
      vals[[kw]] <- mq_strip(if (e2 < length(cp)) intToUtf8(cp[(e2 + 1L):length(cp)]) else "")
      seen_kw <- TRUE
      next
    }
    if (!is.na(kw) && !def$parmbuff) {
      mac_call_error(
        paste0("The keyword parameter ", toupper(kw), " was not defined with the macro."),
        line,
        ses
      )
      return(invisible())
    }
    k_pos <- k_pos + 1L
    if (k_pos > length(pos_names)) {
      if (def$parmbuff) {
        next
      }
      mac_call_error(
        "More positional parameters found than defined.",
        line,
        ses
      )
      return(invisible())
    }
    if (seen_kw) {
      mac_call_error(
        "All positional parameters must precede keyword parameters.",
        line,
        ses
      )
      return(invisible())
    }
    vals[[pos_names[k_pos]]] <- mq_strip(a)
  }
  if (narrow_g0) {
    # Interleaved macro skipped at translation time; its written macro variables
    # become run-time values so only steps reading them defer at run time.
    w_use <- setdiff(narrow_w, narrow_loc)
    ad$rt_vars <- union(ad$rt_vars, w_use)
    end_l <- src_line(src, max(1L, src$i - 1L)) %||% line
    a_l <- min(as.integer(line), as.integer(end_l))
    b_l <- max(as.integer(line), as.integer(end_l))
    if (is.function(ad$on_gate0_skip)) {
      ad$on_gate0_skip(w_use, a_l, b_l, tolower(def$name))
    }
    return(invisible())
  }
  if (length(ses$frames) >= 400) {
    abort_runtime("macro calls nest more than 400 levels deep", line)
  }
  # The text a macro call generates gets the line of the call, the last
  # program line read (NOTE places, the "Line generated by the invoked macro"
  # of an ERROR); a call in a macro body (no line map) keeps the line of the
  # outer call
  call_line <- src_line(src, src$i - 1L)
  if (!is.null(call_line)) {
    ses$line <- call_line
  }
  # (`call_id`: the source of the text the call generates, code_sink())
  ses$call_seq <- (ses$call_seq %||% 0L) + 1L
  body <- mp_src(def$body)
  # the macro-place text and the labels are kept in the definition (see
  # mp_define()); only the reported columns and pieces depend on the call's
  # base column: cached per (macro, base), so a macro called in a %DO loop
  # computes them once
  if (is.null(ad$mp_tab)) {
    ad$mp_tab <- list()
  }
  tab_cache <- ad$mp_tab[[def$name]]
  if (is.null(tab_cache)) {
    tab_cache <- new.env(parent = emptyenv())
    ad$mp_tab[[def$name]] <- tab_cache
  }
  tab_key <- as.character(mbase)
  ptab <- tab_cache[[tab_key]]
  if (is.null(ptab)) {
    ptab <- mp_place_table(def$mpt$T, mbase)
    tab_cache[[tab_key]] <- ptab
  }
  piece0 <- ses$mp_piece %||% 1L
  ses$mp_piece <- piece0 + ptab$n_piece
  frame <- list(
    name = def$name,
    vars = new.env(parent = emptyenv()),
    call_id = ses$call_seq,
    lead = def$lead %||% 0L,
    minop = def$minop,
    mindelim = def$mindelim %||% " ",
    mline = mline,
    inv_col = mcol,
    mTmap = def$mTmap,
    mCol = ptab$col,
    mPiece = ptab$piece,
    mPiece0 = piece0,
    mTcp = def$mTcp,
    computed_goto = isTRUE(def$computed_goto)
  )
  for (nm in names(vals)) {
    assign(nm, vals[[nm]], envir = frame$vars)
  }
  if (def$parmbuff) {
    assign("syspbuff", buff, envir = frame$vars)
  }
  ses$frames[[length(ses$frames) + 1L]] <- frame
  body$mframe <- frame
  old_name <- get("sysmacroname", envir = ses$globals)
  assign(
    "sysindex",
    as.character(as.integer(get("sysindex", envir = ses$globals)) + 1L),
    envir = ses$globals
  )
  assign("sysmacroname", toupper(def$name), envir = ses$globals)
  depth <- length(ses$frames)
  on.exit({
    ses$frames <- ses$frames[seq_len(depth - 1L)]
    assign("sysmacroname", old_name, envir = ses$globals)
  })
  if (mac_mlogic_on(ses)) {
    if (def$parmbuff) {
      abort_unsupported("OPTIONS MLOGIC with a PARMBUFF macro", line)
    }
    mac_mlogic(ses, "Beginning execution.")
    for (p in def$params) {
      pv <- vals[[p$name]]
      # (the trace line of a quoted value holds its quoting delimiter bytes)
      if (!identical(mq_unmask(pv), pv)) {
        abort_unsupported(
          "OPTIONS MLOGIC with a macro parameter value that holds macro quoting",
          line
        )
      }
      mac_mlogic(ses, chr_rtrim(paste("Parameter", toupper(p$name), "has value", pv)))
    }
  }
  # %GOTO / %RETURN / %ABORT stop the scanning of this body from wherever they
  # occur (a nested %DO block or %IF action included) and are caught here: a
  # jump to a label continues after `%label:`, a return or an abort ends the
  # macro.
  labels <- def$labels
  repeat {
    jump <- tryCatch(
      {
        mp_scan(body, ses, sink, mode = "code")
        NULL
      },
      sasonr_macro_jump = function(e) e
    )
    if (is.null(jump) || !inherits(jump, "sasonr_macro_goto")) {
      break
    }
    pos <- labels[[jump$label]]
    if (is.null(pos)) {
      # the macro stops after these two ERRORs
      mac_error_note(paste0(
        "In macro ",
        toupper(def$name),
        ", the target of the statement %GOTO ",
        toupper(jump$label),
        ", resolved into the label ",
        toupper(jump$label),
        ", which was not found."
      ))
      mac_error_note(paste0("The macro ", toupper(def$name), " will stop executing."))
      break
    }
    body$i <- pos
  }
  # OPTIONS MPRINT: the text the macro generated after its last semicolon
  if (is.function(sink$mprint_end)) {
    sink$mprint_end(depth)
  }
  mac_mlogic(ses, "Ending execution.")
  invisible()
}

# OPTIONS MLOGIC: the trace lines of a macro's execution, `MLOGIC(NAME):  text`
# (MLOGICNEST: the names of the nested macros joined by dots), wrapped at
# LINESIZE at blanks with continuation lines indented by 6.  Only inside a
# macro; the statements traced are those of mp_call(), %LET, %PUT, %LOCAL,
# %GLOBAL, %IF and %DO; any other macro statement under MLOGIC fails loud.
mac_mlogic_on <- function(ses) isTRUE(mac_opt_get("mlogic")) && length(ses$frames) > 0L

mac_mlogic <- function(ses, msg) {
  if (!mac_mlogic_on(ses)) {
    return(invisible())
  }
  names <- toupper(vapply(ses$frames, `[[`, "", "name"))
  nm <- if (isTRUE(mac_opt_get("mlogicnest"))) {
    paste(names, collapse = ".")
  } else {
    names[length(names)]
  }
  cb <- mac_ctx()$on_mlogic
  if (is.function(cb)) {
    cb(paste0("MLOGIC(", nm, "):  ", msg))
  }
  invisible()
}

# The source text of a traced statement (blanks at its ends removed).
mac_raw <- function(src, a, b) {
  trimws(chartr("\n\t", "  ", if (b >= a) src_text(src, a, b) else ""))
}

# OPTIONS SYMBOLGEN: `SYMBOLGEN:  Macro variable NAME resolves to value` for
# each macro variable reference resolved (open code and macros).  An empty or
# quoted value, a line longer than LINESIZE, && and &= references are not
# implemented (they fail loud).
mac_symbolgen <- function(ses, name, v) {
  if (!isTRUE(mac_opt_get("symbolgen"))) {
    return(invisible())
  }
  txt <- paste0("SYMBOLGEN:  Macro variable ", toupper(name), " resolves to ", v)
  if (
    !nzchar(trimws(v)) ||
      !identical(mq_unmask(v), v) ||
      grepl("[\n\t]", v) ||
      nchar(txt) > rt_linesize()
  ) {
    abort_unsupported(
      paste0("OPTIONS SYMBOLGEN for the value of ", toupper(name), " (empty, quoted or long)")
    )
  }
  cb <- mac_ctx()$on_mlogic
  if (is.function(cb)) {
    cb(chr_rtrim(txt))
  }
  invisible()
}

# The macro options of OPTIONS statement `g` (engine_global(),
# engine_step_options()).
macro_apply_options <- function(session, g) {
  for (opt in g$opts) {
    pair <- switch(
      opt,
      symbolgen = list("symbolgen", TRUE),
      nosymbolgen = list("symbolgen", FALSE),
      mlogic = list("mlogic", TRUE),
      nomlogic = list("mlogic", FALSE),
      mlogicnest = list("mlogicnest", TRUE),
      nomlogicnest = list("mlogicnest", FALSE),
      minoperator = list("minoperator", TRUE),
      nominoperator = list("minoperator", FALSE),
      mautosource = list("mautosource", TRUE),
      nomautosource = list("mautosource", FALSE),
      mrecall = list("mrecall", TRUE),
      nomrecall = list("mrecall", FALSE),
      NULL
    )
    if (!is.null(pair)) {
      mac_option_set(session, pair[[1L]], pair[[2L]])
    }
  }
  if (!is.null(g$vals$mindelimiter)) {
    mac_option_set(session, "mindelimiter", g$vals$mindelimiter)
  }
  if (!is.null(g$vals$sasautos)) {
    mac_option_set(session, "sasautos", g$vals$sasautos)
  }
  invisible()
}

# The IN operator of macro expressions (MINOPERATOR): NULL when it is off,
# else list(delim).  Inside a macro its %MACRO option MINOPERATOR /
# NOMINOPERATOR wins over the system option (read when the macro runs); the
# delimiter of a macro is fixed when it is compiled (mp_define()).
mac_in_opts <- function(ses) {
  if (is.null(ses)) {
    return(NULL)
  }
  k <- length(ses$frames)
  fr <- if (k > 0L) ses$frames[[k]] else NULL
  on <- if (!is.null(fr$minop)) fr$minop else isTRUE(mac_opt_get("minoperator"))
  if (!on) {
    return(NULL)
  }
  list(delim = if (k > 0L) fr$mindelim %||% " " else mac_opt_get("mindelimiter") %||% " ")
}

# The SAS autocall macros sasonr implements itself: under NOMAUTOSOURCE or a
# SASAUTOS= without the SAS library (the fileref SASAUTOS) the autocall search
# does not find them.
mac_autocall_builtin <- c(
  "left",
  "qleft",
  "trim",
  "qtrim",
  "lowcase",
  "qlowcase",
  "cmpres",
  "qcmpres",
  "datatyp",
  "verify"
)

mac_autocall_check <- function(ses, nm, line) {
  if (!nm %in% mac_autocall_builtin) {
    return(invisible())
  }
  sa <- mac_opt_get("sasautos")
  if (identical(mac_opt_get("mautosource"), FALSE) || (!is.null(sa) && !"sasautos" %in% sa)) {
    abort_unsupported(
      paste0(
        "the autocall macro %",
        toupper(nm),
        " under NOMAUTOSOURCE or SASAUTOS= without SASAUTOS"
      ),
      line
    )
  }
  invisible()
}

# A call of a macro that is not defined, under a SASAUTOS= that names other
# libraries: SAS searches them for the member <name>.sas, compiles every
# macro in the member, runs its open code once, and then calls the macro.
# A library named by a fileref and statements outside a macro definition in
# the member still fail loud; the directory search and compilation are the
# implemented part.
mac_autocall_search <- function(ses, nm, line) {
  sa <- mac_opt_get("sasautos")
  if (identical(mac_opt_get("mautosource"), FALSE) || is.null(sa)) {
    return(invisible())
  }
  cc <- mac_cache()
  other <- setdiff(sa, "sasautos")
  paths <- substring(other[startsWith(other, "'")], 2L)
  if (length(paths) < length(other)) {
    abort_unsupported(
      paste0(
        "a call of the undefined macro %",
        toupper(nm),
        " under SASAUTOS= (autocall libraries)"
      ),
      line
    )
  }
  if (is.null(cc$autocall_tried)) {
    cc$autocall_tried <- new.env(parent = emptyenv())
  }
  if (
    !isTRUE(mac_opt_get("mrecall")) &&
      exists(nm, envir = cc$autocall_tried, inherits = FALSE)
  ) {
    return(invisible())
  }
  if (!isTRUE(mac_opt_get("mrecall"))) {
    assign(nm, TRUE, envir = cc$autocall_tried)
  }
  if (is.null(cc$autocall_loaded)) {
    cc$autocall_loaded <- new.env(parent = emptyenv())
  }
  for (p in paths) {
    f <- file.path(p, paste0(nm, ".sas"))
    if (!file.exists(f)) {
      next
    }
    key <- normalizePath(f, winslash = "/", mustWork = FALSE)
    if (!exists(key, envir = cc$autocall_loaded, inherits = FALSE)) {
      txt <- paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
      msink <- str_sink()
      old_line <- ses$line
      ses$line <- line
      on.exit(ses$line <- old_line, add = TRUE)
      mp_scan(mp_src(txt), ses, msink, mode = "code")
      if (nzchar(trimws(sink_text(msink)))) {
        abort_unsupported(
          "statements outside a macro definition in an autocall library member",
          line
        )
      }
      assign(key, TRUE, envir = cc$autocall_loaded)
    }
    return(invisible())
  }
  # A SASAUTOS path that cannot be opened suspends autocall once, until
  # MAUTOSOURCE is set again.
  if (!any(dir.exists(paths))) {
    mac_error_note("No file referenced by SASAUTOS OPTION can be opened.")
    mac_warn(
      paste0(
        "Source level autocall is not found or cannot be opened. ",
        "Autocall has been suspended and OPTION NOMAUTOSOURCE has been set.\n",
        "          To use the autocall facility again, set OPTION MAUTOSOURCE."
      )
    )
    mac_option_set(sas_rt_active(), "mautosource", FALSE)
  }
  invisible()
}
