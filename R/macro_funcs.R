# Macro functions (%EVAL, quoting functions, character functions, %SYSFUNC).

# Read `( ... )` after a macro function name: returns the resolved argument
# text (macro mode) and leaves the cursor after `)`.
mp_paren_text <- function(src, ses, nm, strip = TRUE, ...) {
  line <- src_line(src)
  j <- src_skip_ws(src)
  if (src_at(src, j) != 40L) {
    abort_syntax(paste0("%", toupper(nm), " requires a parenthesised argument"), line)
  }
  # a quotation mark marked with % (%' %") in the argument is not supported
  # here (%STR and %NRSTR have their own scanner)
  e <- raw_match_paren(src, j)
  if (!is.na(e) && e > j + 1L && grepl("%['\"]", src_text(src, j + 1L, e - 1L))) {
    abort_unsupported(paste0("a %' or %\" in the argument of %", toupper(nm)), line)
  }
  src$i <- j + 1L
  r <- mp_scan_text(src, ses, stop = list(chars = 41L), ...)
  if (r$reason != "char") {
    abort_syntax(paste0("unclosed argument list for %", toupper(nm)), line)
  }
  src$i <- src$i + 1L
  if (strip) mq_strip(r$text) else r$text
}

mp_args <- function(src, ses, nm, min, max) {
  txt <- mp_paren_text(src, ses, nm)
  args <- vapply(mq_split_commas(txt), mq_strip, "", USE.NAMES = FALSE)
  if (length(args) == 1 && !nzchar(args) && min == 0) {
    args <- character()
  }
  if (length(args) < min || length(args) > max) {
    abort_syntax(paste0("wrong number of arguments for %", toupper(nm)), src_line(src))
  }
  args
}

mac_scan_word <- function(text, n, dlm = NULL) {
  # the default delimiter of the macro %SCAN is a blank (the DATA step SCAN
  # default, blanks and punctuation, is sas_fn_scan())
  dlm_cp <- if (is.null(dlm)) utf8ToInt(" \t") else utf8ToInt(dlm)
  cp <- utf8ToInt(text)
  is_d <- cp %in% dlm_cp
  runs <- rle(!is_d)
  ends <- cumsum(runs$lengths)
  starts <- ends - runs$lengths + 1L
  words <- character()
  for (k in which(runs$values)) {
    words <- c(words, intToUtf8(cp[starts[k]:ends[k]]))
  }
  if (is.na(n) || n == 0) {
    return("")
  }
  idx <- if (n > 0) n else length(words) + n + 1
  if (idx < 1 || idx > length(words)) "" else words[idx]
}

mp_function <- function(nm, src, ses, mode) {
  line <- src_line(src)
  q <- startsWith(nm, "q") && !nm %in% c("quote")
  requote <- function(x) if (q) mq_mask(x) else x
  switch(
    nm,
    eval = {
      txt <- mp_paren_text(src, ses, nm)
      v <- mac_eval_catch(mac_eval(txt, float = FALSE, ses = ses), ses)
      if (is.null(v)) {
        ""
      } else if (v$kind != "num") {
        mac_eval_catch(
          mac_eval_abort(
            "A character operand was found in the %EVAL function or %IF condition where a numeric operand is required. The condition was:",
            mq_unmask(txt)
          ),
          ses
        )
        ""
      } else {
        mac_num_text(v$value)
      }
    },
    sysevalf = {
      a <- mp_args(src, ses, nm, 1, 2)
      v <- mac_eval_catch(
        mac_sysevalf(a[1], if (length(a) == 2) trimws(mq_unmask(a[2])) else NULL, ses),
        ses
      )
      if (is.null(v)) "" else v
    },
    str = ,
    nrstr = {
      j <- src_skip_ws(src)
      if (src_at(src, j) != 40L) {
        abort_syntax(paste0("%", toupper(nm), " requires a parenthesised argument"), line)
      }
      src$i <- j + 1L
      s <- str_sink()
      r <- mp_scan(
        src,
        ses,
        s,
        mode = "macro",
        stop = list(chars = 41L),
        mask_lit = TRUE,
        triggers = nm == "str"
      )
      if (r != "char") {
        abort_syntax(paste0("unclosed argument list for %", toupper(nm)), line)
      }
      src$i <- src$i + 1L
      sink_text(s)
    },
    quote = ,
    bquote = mq_mask(
      mp_paren_text(
        src,
        ses,
        nm,
        strip = FALSE,
        mode = if (nm == "bquote") "macro_bq" else "macro"
      ),
      triggers = FALSE
    ),
    nrquote = ,
    nrbquote = mq_mask(
      mp_paren_text(
        src,
        ses,
        nm,
        strip = FALSE,
        mode = if (nm == "nrbquote") "macro_bq" else "macro"
      ),
      triggers = TRUE
    ),
    superq = {
      name <- trimws(mq_unmask(mp_paren_text(src, ses, nm)))
      v <- mv_get(ses, name)
      if (is.null(v)) {
        mac_warn(paste0("Apparent symbolic reference ", toupper(name), " not resolved."))
        v <- ""
      }
      mq_mask(v, triggers = TRUE)
    },
    unquote = mq_unmask(mp_paren_text(src, ses, nm, strip = FALSE)),
    upcase = ,
    qupcase = requote(toupper(mq_unmask(mp_paren_text(src, ses, nm)))),
    lowcase = ,
    qlowcase = requote(tolower(mq_unmask(mp_paren_text(src, ses, nm)))),
    left = ,
    qleft = requote(sub("^[ \t\n]+", "", mq_unmask(mp_paren_text(src, ses, nm)))),
    trim = ,
    qtrim = requote(sub("[ \t\n]+$", "", mq_unmask(mp_paren_text(src, ses, nm)))),
    cmpres = ,
    qcmpres = requote(trimws(gsub("[ \t\n]+", " ", mq_unmask(mp_paren_text(src, ses, nm))))),
    length = as.character(nchar(mq_unmask(mp_paren_text(src, ses, nm)))),
    index = {
      a <- mq_unmask(mp_args(src, ses, nm, 2, 2))
      if (!nzchar(a[2])) {
        # an empty search string gives 0
        "0"
      } else {
        as.character(regexpr(a[2], a[1], fixed = TRUE) |> pmax(0L))
      }
    },
    scan = ,
    qscan = {
      a <- mp_args(src, ses, nm, 2, 3)
      n <- mac_eval_int(a[2], paste0("%", toupper(nm)), ses)
      requote(mac_scan_word(mq_unmask(a[1]), n, if (length(a) == 3) mq_unmask(a[3]) else NULL))
    },
    substr = ,
    qsubstr = {
      a <- mp_args(src, ses, nm, 2, 3)
      x <- mq_unmask(a[1])
      pos <- mac_eval_int(a[2], paste0("%", toupper(nm)), ses)
      len <- if (length(a) == 3) {
        mac_eval_int(a[3], paste0("%", toupper(nm)), ses)
      } else {
        nchar(x) - pos + 1
      }
      # out-of-range arguments: a WARNING and the empty value; the
      # SAS messages end with a period
      if (is.na(pos) || pos < 1 || pos > nchar(x)) {
        mac_warn(paste0("Argument 2 to macro function %", toupper(nm), " is out of range."))
        requote("")
      } else if (is.na(len) || len < 1) {
        mac_warn(paste0("Argument 3 to macro function %", toupper(nm), " is out of range."))
        requote("")
      } else {
        if (pos + len - 1 > nchar(x)) {
          # a WARNING is written and the rest of the value is returned
          mac_warn(paste0("Argument 3 to macro function %", toupper(nm), " is out of range."))
          len <- nchar(x) - pos + 1
        }
        requote(substr(x, pos, pos + len - 1))
      }
    },
    symexist = {
      v <- tolower(trimws(mq_unmask(mp_paren_text(src, ses, nm))))
      mac_auto_read(ses, v)
      if (!is.null(mv_find(ses, v))) "1" else "0"
    },
    symglobl = {
      v <- tolower(trimws(mq_unmask(mp_paren_text(src, ses, nm))))
      mac_auto_read(ses, v)
      if (exists(v, envir = ses$globals, inherits = FALSE)) "1" else "0"
    },
    symlocal = {
      v <- tolower(trimws(mq_unmask(mp_paren_text(src, ses, nm))))
      mac_auto_read(ses, v)
      e <- mv_find(ses, v)
      if (!is.null(e) && !identical(e, ses$globals)) "1" else "0"
    },
    sysmacexist = if (
      exists(
        tolower(trimws(mq_unmask(mp_paren_text(src, ses, nm)))),
        envir = ses$macros,
        inherits = FALSE
      )
    ) {
      "1"
    } else {
      "0"
    },
    datatyp = {
      x <- trimws(mq_unmask(mp_paren_text(src, ses, nm)))
      if (nzchar(x) && !is.na(suppressWarnings(as.numeric(x)))) "NUMERIC" else "CHAR"
    },
    sysfunc = ,
    qsysfunc = requote(mac_sysfunc(mp_paren_text(src, ses, nm), line, ses)),
    verify = {
      a <- mp_args(src, ses, nm, 2, 2)
      s <- mq_unmask(a[1L])
      e <- mq_unmask(a[2L])
      # the autocall macro's own test: an empty argument is an ERROR and the
      # value is empty
      if (!nzchar(s) || !nzchar(e)) {
        abort_runtime("ARGUMENT TO VERIFY FUNCTION MISSING.", line)
      }
      cp <- utf8ToInt(s)
      ep <- utf8ToInt(e)
      if (any(cp > 127L) || any(ep > 127L)) {
        abort_unsupported(
          "the macro function %VERIFY with a non-ASCII character",
          line
        )
      }
      hit <- which(!(cp %in% ep))
      if (length(hit)) as.character(hit[1L]) else "0"
    },
    sysget = {
      v <- Sys.getenv(trimws(mq_unmask(mp_paren_text(src, ses, nm))), unset = NA_character_)
      if (is.na(v)) {
        mac_warn("The argument to macro function %SYSGET is not defined as a system variable.")
        v <- ""
      }
      v
    },
    sysmexecdepth = as.character(length(ses$frames)),
    sysmexecname = {
      a <- mp_args(src, ses, nm, 1, 1)
      n <- mac_eval_int(a[1L], "%SYSMEXECNAME", ses)
      d <- length(ses$frames)
      if (is.na(n) || n < 0 || n > d) {
        mac_warn("Argument 1 to %SYSMEXECNAME function is out of range.")
        ""
      } else if (n == 0) {
        "OPEN CODE"
      } else {
        toupper(ses$frames[[n]]$name)
      }
    },
    abort_unsupported(paste0("macro function %", toupper(nm)), line)
  )
}

# %SYSFUNC --------------------------------------------------------------------------

# name = c(arg types: n numeric, c character), result type
sysfunc_table <- list(
  compress = list(args = c("c", "c", "c"), min = 1),
  upcase = list(args = "c", min = 1),
  lowcase = list(args = "c", min = 1),
  strip = list(args = "c", min = 1),
  trim = list(args = "c", min = 1),
  left = list(args = "c", min = 1),
  cats = list(args = "c*", min = 1),
  catx = list(args = "c*", min = 2),
  today = list(args = character(), min = 0),
  date = list(args = character(), min = 0),
  datetime = list(args = character(), min = 0),
  time = list(args = character(), min = 0),
  putn = list(args = c("n", "f"), min = 2),
  putc = list(args = c("c", "f"), min = 2),
  sum = list(args = "n*", min = 1),
  min = list(args = "n*", min = 1),
  max = list(args = "n*", min = 1),
  int = list(args = "n", min = 1),
  abs = list(args = "n", min = 1),
  round = list(args = c("n", "n"), min = 1),
  mod = list(args = c("n", "n"), min = 2),
  mdy = list(args = c("n", "n", "n"), min = 3),
  year = list(args = "n", min = 1),
  month = list(args = "n", min = 1),
  day = list(args = "n", min = 1),
  index = list(args = c("c", "c"), min = 2),
  length = list(args = "c", min = 1),
  substr = list(args = c("c", "n", "n"), min = 2),
  scan = list(args = c("c", "n", "c", "c"), min = 2),
  tranwrd = list(args = c("c", "c", "c"), min = 3),
  intck = list(args = c("c", "n", "n", "c"), min = 3),
  intnx = list(args = c("c", "n", "n", "c"), min = 3)
)

sysfunc_ws_significant <- c("cats", "catx")

# Other DATA step functions: argument types from the SAS 9.4 inventory kept in
# the feature registry (num -> n, char -> c; "any" arguments are not supported).
sysfunc_spec_from_registry <- function(fname) {
  spec <- fn_table[[fname]]
  if (is.null(spec) || fname %in% c(var_info_fns, "put", "input", "symget", construct_fns)) {
    return(NULL)
  }
  reg <- sas_feature_registry("functions")
  r <- reg[reg$name == toupper(fname), , drop = FALSE]
  if (!nrow(r) || !nzchar(r$sas_arg_types[1] %||% "")) {
    return(NULL)
  }
  ty <- strsplit(r$sas_arg_types[1], " ", fixed = TRUE)[[1]]
  if (any(!ty %in% c("num", "char"))) {
    return(NULL)
  }
  ty <- c(num = "n", char = "c")[ty]
  if (is.infinite(spec$max)) {
    if (length(unique(ty)) != 1L) {
      return(NULL)
    }
    return(list(args = paste0(ty[1], "*"), min = spec$min))
  }
  n <- spec$max
  list(
    args = unname(c(ty, rep(ty[length(ty)], max(0, n - length(ty))))[seq_len(n)]),
    min = spec$min
  )
}

mac_parse_format <- function(text, line = NULL) {
  p <- new_parser(sas_lex(text))
  if (!is_format_ahead(p)) {
    abort_syntax(paste0("invalid format ", text), line)
  }
  f <- parse_format(p)
  if (!at_eof(p)) {
    abort_syntax(paste0("invalid format ", text), line)
  }
  check_format(f, line)
  f
}

mac_sysfunc <- function(text, line = NULL, ses = NULL) {
  # (it may read WORK: mac_sql_flush())
  mac_sql_flush(ses)
  rt <- rt_diag()
  cp <- utf8ToInt(text)
  lp <- match(40L, cp)
  if (is.na(lp)) {
    abort_syntax("%SYSFUNC requires a function call", line)
  }
  fname <- tolower(trimws(intToUtf8(cp[seq_len(lp - 1L)])))
  src <- mp_src(text)
  rp <- raw_match_paren(src, lp)
  if (is.na(rp)) {
    abort_syntax("unbalanced parentheses in %SYSFUNC", line)
  }
  inner <- src_text(src, lp + 1L, rp - 1L)
  rest <- trimws(src_text(src, rp + 1L, src$n))
  fmt <- NULL
  if (nzchar(rest)) {
    if (!startsWith(rest, ",")) {
      abort_syntax("invalid %SYSFUNC argument", line)
    }
    fmt <- mac_parse_format(trimws(substring(rest, 2L)), line)
  }
  # functions that cannot be used in %SYSFUNC
  if (fname %in% c("missing")) {
    abort_runtime(
      paste0(
        "The function ",
        toupper(fname),
        " referenced by %SYSFUNC, %QSYSFUNC, or %SYSCALL cannot be used ",
        "within the MACRO function/call-routine interfaces."
      ),
      line
    )
  }
  # GETOPTION(ENCODING): the session encoding, UTF-8 (fixed, as PROC
  # CONTENTS reports it); other options are not supported
  if (fname == "getoption") {
    opt <- toupper(trimws(mq_unmask(inner)))
    if (!identical(opt, "ENCODING") || !is.null(fmt)) {
      abort_unsupported(paste0("%SYSFUNC(GETOPTION(", opt, "))"), line)
    }
    return("UTF-8")
  }
  spec <- sysfunc_table[[fname]] %||% sysfunc_spec_from_registry(fname)
  if (is.null(spec)) {
    abort_unsupported(paste0("%SYSFUNC(", toupper(fname), ")"), line)
  }
  feature_check("function", fname, line, "sysfunc")
  args <- if (nzchar(trimws(inner))) mq_split_commas(inner) else character()
  # unquoted leading/trailing blanks are dropped; blanks quoted with %STR()
  # are data (trim before unmasking)
  if (!fname %in% sysfunc_ws_significant) {
    args <- trimws(args)
  }
  args <- mq_unmask(args)
  variadic <- length(spec$args) == 1 && endsWith(spec$args, "*")
  if (length(args) < spec$min || (!variadic && length(args) > length(spec$args))) {
    abort_runtime(
      paste0(
        "The function ",
        toupper(fname),
        " referenced by %SYSFUNC has the wrong number of arguments"
      ),
      line
    )
  }
  types <- if (variadic) rep(substr(spec$args, 1, 1), length(args)) else spec$args[seq_along(args)]
  # the CAT functions accept numbers: an empty argument goes through %SYSEVALF,
  # which reports an ERROR; processing continues and the argument is skipped
  if (fname %in% c("cats", "catx") && any(!nzchar(args[if (fname == "catx") -1L else TRUE]))) {
    mac_error_note("%SYSEVALF function has no expression to evaluate.")
  }
  vals <- lapply(seq_along(args), function(k) {
    switch(
      types[k],
      n = {
        v <- if (args[k] == ".") NA_real_ else suppressWarnings(as.numeric(args[k]))
        if (is.na(v) && args[k] != ".") {
          v <- mac_dt_literal(args[k]) %||% NA_real_
        }
        if (is.na(v) && args[k] != ".") {
          abort_runtime(
            paste0(
              "Argument ",
              k,
              " to function ",
              toupper(fname),
              " referenced by %SYSFUNC is not a number"
            ),
            line
          )
        }
        v
      },
      f = mac_parse_format(args[k], line),
      args[k]
    )
  })
  # character arguments with bytes outside ASCII: as in a DATA step (sas_rt_chr_arg())
  if (
    !fname %in% setdiff(chr_wide_ok_fns, chr_wide_data_fns) &&
      any(vapply(vals, function(v) is.character(v) && any(chr_wide(v)), TRUE))
  ) {
    chr_wide_gate(fname, line, context = "sysfunc")
  }
  f <- get(paste0("sas_fn_", fname), envir = asNamespace("sasonr"))
  res <- switch(
    fname,
    putn = sas_format(vals[[1]], vals[[2]]),
    putc = sas_format(vals[[1]], vals[[2]]),
    # LENGTH inside %SYSFUNC counts the whole argument text including the
    # trailing blanks (the same as LENGTHC: %sysfunc(length(%str(abc  ))) =
    # 5); the DATA step LENGTH strips trailing blanks: length("abc  ") = 3).
    # The other %SYSFUNC arguments reach their functions as the
    # resolved text: LENGTHN, LENGTHC, TRIM and CATS agree with the DATA step
    length = sas_fn_lengthc(vals[[1]]),
    # EXIST: the members of WORK when the macro processor gets there (the
    # steps before have run); a translation does not run them
    exist = {
      if (length(vals) > 2L) {
        abort_unsupported("%SYSFUNC(EXIST) with a generation argument", line)
      }
      if (!isTRUE(ses$executes)) {
        abort_runtime("%SYSFUNC(EXIST) needs the steps before it to have run", line)
      }
      sas_fn_exist(vals[[1]], if (length(vals) > 1L) vals[[2]], .work = sas_rt_active()$work)
    },
    if (fname %in% names(fn_policy)) {
      # invalid arguments: one NOTE for the %SYSFUNC call, not the DATA step NOTEs
      old <- list(err = rt$err, notes = rt$notes, places = log_places_save(rt))
      r <- rlang::exec(sas_rt_fcall, fname, f, !!!vals)
      bad <- isTRUE(rt$err) && !isTRUE(old$err)
      rt$err <- old$err
      rt$notes <- old$notes
      log_places_restore(rt, old$places)
      if (bad && is.function(rt$on_note)) {
        # sasonr writes this NOTE; the WARNING that goes with it is not
        # written.
        # The NOTE is wrapped at the LINESIZE in effect and suppressed under
        # NONOTES: the session's options, or those of an OPTIONS statement
        # compiled earlier in the current step (`step_opts`,
        # engine_step_options()).
        so <- ses$step_opts
        if (isTRUE(so$unknown)) {
          abort_unsupported(
            paste0(
              "the log of an invalid %SYSFUNC argument (",
              toupper(fname),
              ") after an OPTIONS ",
              "statement inside the step (line ",
              so$line,
              ") whose effect before the step runs ",
              "is not supported (supported: LINESIZE=MAX, NONOTES)"
            ),
            line
          )
        }
        if (if (is.null(so)) rt_notes_on() else isTRUE(so$notes)) {
          rt$on_note(log_render("sysfunc.math", ls = so$linesize %||% rt_linesize()))
        }
      }
      r
    } else {
      rlang::exec(f, !!!vals)
    }
  )
  if (is.numeric(res)) {
    if (!is.null(fmt)) {
      return(sas_format(res, fmt))
    }
    # numeric results without a format: BEST32. without blanks (15 significant digits)
    return(trimws(sas_fmt_best(res, 32L)))
  }
  if (!is.null(fmt)) {
    return(sas_format(res, fmt))
  }
  res
}
