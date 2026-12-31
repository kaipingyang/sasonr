# PROC steps (SORT, PRINT) and global statements (TITLE, OPTIONS).
#
# PROC IR: list(type = "proc", name, line, options = named list, stmts = list)
# Every other PROC, option or statement fails loud.

# System options OPTIONS accepts.  LINESIZE, NOTES, SYNTAXCHECK and the
# listing layout options (CENTER, DATE, NUMBER, PAGESIZE, FORMDLIM) are kept in
# the session (engine_global()); procedure output written under CENTER, DATE
# or NUMBER, under a FORMDLIM= of more than one character or longer than one
# page of a finite PAGESIZE= fails loud
# (engine_add_listing(), run.R).
# PAGENO= only changes the page numbers, which are written only under NUMBER.
# SOURCE / NOSOURCE turn the source echo of the rich log views on and off
# (sas_log()); MPRINT writes the statements macros generate (log_mprint());
# the others do not change what sasonr writes (timing ...).
options_ignorable <- c(
  "center",
  "nocenter",
  "date",
  "nodate",
  "number",
  "nonumber",
  "ls",
  "linesize",
  "ps",
  "pagesize",
  "notes",
  "nonotes",
  "source",
  "nosource",
  "nosource2",
  "mprint",
  "nomprint",
  "nomlogic",
  "nosymbolgen",
  "nomprintnest",
  "nomlogicnest",
  "formdlim",
  "pageno",
  "stimer",
  "nostimer",
  "fullstimer",
  "nofullstimer",
  "msglevel",
  "errors",
  # NOSYNTAXCHECK: after an ERROR the following steps still run (sas_run(on_error = "sas"))
  "nosyntaxcheck",
  "syntaxcheck",
  # NOSQLREMERGE: PROC SQL queries that need remerging are an ERROR unless
  # PROC SQL or RESET sets REMERGE (sql_noremerge())
  "sqlremerge",
  "nosqlremerge",
  # MLOGIC traces macro execution in the log (mac_mlogic(), macro_stmt.R);
  # MLOGICNEST names the nested macros in its lines
  "mlogic",
  "mlogicnest",
  # SYMBOLGEN writes the values macro variable references resolve to
  # (mac_symbolgen(), macro_stmt.R)
  "symbolgen",
  # MINOPERATOR and MINDELIMITER= turn on the macro IN operator (mac_eval())
  "minoperator",
  "nominoperator",
  "mindelimiter",
  # MISSING= is the character written for the ordinary missing value
  # (miss_text(), runtime.R); procedures whose output under it is not
  # implemented fail loud (engine_add_listing())
  "missing",
  # the page setup of printed destinations: no effect on the LISTING
  # destination; an ODS RTF document written under it fails loud
  "orientation",
  "topmargin",
  "bottommargin",
  "leftmargin",
  "rightmargin",
  # autocall: MAUTOSOURCE and MRECALL are the defaults; under NOMAUTOSOURCE or
  # a SASAUTOS= without the SAS library the SAS autocall macros fail loud, and a
  # call of an undefined macro under SASAUTOS= with other libraries fails loud
  # (the autocall search is not implemented)
  "mautosource",
  "nomautosource",
  "mrecall",
  "nomrecall",
  "sasautos",
  # NOQUOTELENMAX: no WARNING about a quoted string longer than 262
  # characters (a WARNING sasonr does not write under QUOTELENMAX either)
  "noquotelenmax",
  # MERGENOBY=NOWARN is the default (other values fail loud)
  "mergenoby",
  # BYLINE is the default; NOBYLINE: BY-group procedure output fails loud
  "byline",
  "nobyline"
)

options_margins <- c("topmargin", "bottommargin", "leftmargin", "rightmargin")

# `open_code`: the statement stands outside a step (sas_parse()); its SAS
# ERRORs are raised with abort_global() for the error model (errors.R).
parse_global_stmt <- function(p, open_code = FALSE) {
  line <- tk_line(p)
  low <- tk_low(p)
  g_err <- function(msg, what = "syntax") abort_global(msg, line, what, open_code)
  sp <- split_trailing_digits(low)
  if (sp$base %in% c("title", "footnote") && (is.na(sp$width) || sp$width <= 10)) {
    if (!is.na(sp$width) && sp$width < 1) {
      abort_unsupported(paste0(toupper(low), " statement"), line)
    }
    return(parse_title_stmt(p, sp$base, if (is.na(sp$width)) 1L else sp$width, line))
  }
  # DM statement: a batch session has no windowing environment; the program
  # runs as if the statement were not there (no log line, the log and
  # the listing are not cleared)
  if (low == "dm") {
    advance(p)
    while (tk_type(p) != "semi") {
      if (at_eof(p) || !tk_type(p) %in% c("name", "str", "str_macro")) {
        abort_unsupported("this form of the DM statement", line)
      }
      advance(p)
    }
    advance(p)
    return(list(type = "global", kind = "dm", line = line))
  }
  if (low == "ods") {
    # `ODS HTML;` and `ODS HTML CLOSE;` open and close the HTML destination of
    # the result (sas_ods_html()); file options and other destinations fail loud
    if (is_kw(p, "html", 1L) && tk_type(p, 2L) == "semi") {
      advance(p, 3L)
      return(list(type = "global", kind = "ods_html", open = TRUE, line = line))
    }
    if (is_kw(p, "html", 1L) && is_kw(p, "close", 2L) && tk_type(p, 3L) == "semi") {
      advance(p, 4L)
      return(list(type = "global", kind = "ods_html", open = FALSE, line = line))
    }
    if (is_kw(p, "output", 1L)) {
      return(parse_ods_output(p, line))
    }
    # `ODS RTF FILE="path";` and `ODS RTF CLOSE;` (default style only)
    if (is_kw(p, "rtf", 1L) && is_kw(p, "close", 2L) && tk_type(p, 3L) == "semi") {
      advance(p, 4L)
      return(list(type = "global", kind = "ods_rtf", open = FALSE, line = line))
    }
    # `ODS RTF FILE="path" <BODYTITLE>;`: titles and footnotes in the body
    # instead of the page header and footer
    if (
      is_kw(p, "rtf", 1L) &&
        is_kw(p, "file", 2L) &&
        is_op(p, "=", 3L) &&
        tk_type(p, 4L) %in% c("str", "str_macro") &&
        (tk_type(p, 5L) == "semi" || (is_kw(p, "bodytitle", 5L) && tk_type(p, 6L) == "semi"))
    ) {
      file <- tk_val(p, 4L)
      bodytitle <- tk_type(p, 5L) != "semi"
      advance(p, if (bodytitle) 7L else 6L)
      return(list(
        type = "global",
        kind = "ods_rtf",
        open = TRUE,
        file = file,
        bodytitle = bodytitle,
        line = line
      ))
    }
    # `ODS ESCAPECHAR='c';`: the character that starts inline formatting
    # functions such as c{thispage} in ODS output
    if (
      is_kw(p, "escapechar", 1L) &&
        is_op(p, "=", 2L) &&
        tk_type(p, 3L) %in% c("str", "str_macro") &&
        tk_type(p, 4L) == "semi"
    ) {
      ch <- tk_val(p, 3L)
      if (nchar(ch) != 1L) {
        abort_unsupported("ODS ESCAPECHAR= with other than one character", line)
      }
      advance(p, 5L)
      return(list(type = "global", kind = "ods_escapechar", char = ch, line = line))
    }
    # `ODS HTML FILE="path" <STYLE=HTMLBlue>;`: the document of the outputs
    # until ODS HTML CLOSE; written to that file
    if (
      is_kw(p, "html", 1L) &&
        (is_kw(p, c("file", "body"), 2L)) &&
        is_op(p, "=", 3L) &&
        tk_type(p, 4L) %in% c("str", "str_macro")
    ) {
      file <- tk_val(p, 4L)
      advance(p, 5L)
      style <- NULL
      if (is_kw(p, "style") && is_op(p, "=", 1L) && tk_type(p, 2L) == "name") {
        style <- "HTMLBlue"
        if (tk_low(p, 2L) != "htmlblue") {
          abort_unsupported(
            paste0("ODS HTML STYLE=", toupper(tk_val(p, 2L)), " (supported: HTMLBlue)"),
            line
          )
        }
        advance(p, 3L)
      }
      if (tk_type(p) != "semi") {
        abort_unsupported("ODS HTML options other than FILE= and STYLE=HTMLBlue", line)
      }
      advance(p)
      return(list(
        type = "global",
        kind = "ods_html",
        open = TRUE,
        file = file,
        style = style,
        line = line
      ))
    }
    if (is_kw(p, "html", 1L)) {
      abort_unsupported("ODS HTML options other than FILE= and STYLE=HTMLBlue", line)
    }
    # `ODS RESULTS ON|OFF;`, `ODS RESULTS=ON|OFF;`, `ODS RESULTS;` and
    # `ODS NORESULTS;` decide whether output links go to the Results window
    # of the windowing environment: no output, no log line (a no-op)
    if (is_kw(p, "noresults", 1L) && tk_type(p, 2L) == "semi") {
      advance(p, 3L)
      return(list(type = "global", kind = "ods_results", on = FALSE, line = line))
    }
    if (is_kw(p, "results", 1L)) {
      k <- if (is_op(p, "=", 2L)) 3L else 2L
      if (tk_type(p, 2L) == "semi") {
        advance(p, 3L)
        return(list(type = "global", kind = "ods_results", on = TRUE, line = line))
      }
      if (is_kw(p, c("on", "off"), k) && tk_type(p, k + 1L) == "semi") {
        on <- tk_low(p, k) == "on"
        advance(p, k + 2L)
        return(list(type = "global", kind = "ods_results", on = on, line = line))
      }
      abort_unsupported("this form of the ODS RESULTS statement", line)
    }
    # `ODS PROCLABEL 'text';`: the label of the next procedure step in the
    # contents (the results page); the listing and the ODS files do not show it
    if (
      is_kw(p, "proclabel", 1L) &&
        tk_type(p, 2L) %in% c("str", "str_macro") &&
        tk_type(p, 3L) == "semi"
    ) {
      label <- tk_val(p, 2L)
      advance(p, 4L)
      return(list(type = "global", kind = "ods_proclabel", label = label, line = line))
    }
    if (is_kw(p, "proclabel", 1L)) {
      abort_unsupported("ODS PROCLABEL without one quoted string", line)
    }
    # ODS TRACE ON; / ODS TRACE OFF;
    if (is_kw(p, "trace", 1L) && is_kw(p, c("on", "off"), 2L) && tk_type(p, 3L) == "semi") {
      on <- tk_low(p, 2L) == "on"
      advance(p, 4L)
      return(list(type = "global", kind = "ods_trace", on = on, line = line))
    }
    # `ODS LISTING;` opens the LISTING destination (a batch program starts
    # with it open), `ODS LISTING CLOSE;` closes it; `ODS _ALL_ CLOSE;`
    # closes every open destination.  Other options fail loud below.
    if (is_kw(p, "listing", 1L) && tk_type(p, 2L) == "semi") {
      advance(p, 3L)
      return(list(type = "global", kind = "ods_listing", open = TRUE, line = line))
    }
    if (is_kw(p, "listing", 1L) && is_kw(p, "close", 2L) && tk_type(p, 3L) == "semi") {
      advance(p, 4L)
      return(list(type = "global", kind = "ods_listing", open = FALSE, line = line))
    }
    if (is_kw(p, "_all_", 1L) && is_kw(p, "close", 2L) && tk_type(p, 3L) == "semi") {
      advance(p, 4L)
      return(list(type = "global", kind = "ods_all_close", line = line))
    }
    abort_unsupported(paste0("ODS ", toupper(tk_val(p, 1L)), " statement"), line)
  }
  if (low == "filename") {
    advance(p)
    # `FILENAME 'text';` is not an ERROR: the log gets "WARNING: No logical
    # assign for filename 'text'." (with the quotes written, "..." for a
    # double-quoted name) and SYSFILRC is set to -20004; `col` locates the
    # quote (engine_quote_at())
    if (
      tk_type(p) %in%
        c("str", "str_macro") &&
        tk_type(p, 1L) == "semi" &&
        !grepl("['\"]", tk_val(p))
    ) {
      text <- tk_val(p)
      col <- tk_col(p)
      advance(p, 2L)
      return(list(type = "global", kind = "filename_noref", text = text, col = col, line = line))
    }
    if (tk_type(p) != "name") {
      g_err("expected a fileref after FILENAME")
    }
    ref <- tk_low(p)
    advance(p)
    if (!tk_type(p) %in% c("str", "str_macro")) {
      abort_unsupported("FILENAME without a quoted physical path", line)
    }
    path <- tk_val(p)
    # SYSFILRC is supported for paths of an existing or missing file or directory
    if (!nzchar(path) || grepl("[*?]", path)) {
      abort_unsupported("FILENAME with an empty or wildcard physical path", line)
    }
    advance(p)
    while (tk_type(p) == "name" && tk_low(p) %in% c("encoding", "lrecl", "recfm", "termstr")) {
      advance(p)
      if (is_op(p, "=")) advance(p, 2L)
    }
    if (tk_type(p) != "semi") {
      abort_unsupported("FILENAME options", line)
    }
    advance(p)
    return(list(type = "global", kind = "filename", ref = ref, path = path, line = line))
  }
  if (low == "options" || low == "option") {
    advance(p)
    opts <- character()
    ls <- NULL
    ps <- NULL
    formdlim <- NULL
    vals <- list()
    while (tk_type(p) != "semi") {
      if (at_eof(p)) {
        g_err("missing semicolon after OPTIONS")
      }
      if (tk_type(p) != "name") {
        g_err(paste("unexpected", tok_desc(p), "in OPTIONS"))
      }
      opt <- tk_low(p)
      opts <- c(opts, opt)
      if (!opt %in% options_ignorable) {
        abort_unsupported(paste0("system option ", toupper(opt)), line)
      }
      advance(p)
      if (is_op(p, "=")) {
        advance(p)
        if (opt %in% c("linesize", "ls")) {
          v <- tk_low(p)
          ls <- if (identical(v, "max")) 256L else suppressWarnings(as.integer(v))
          if (is.na(ls) || ls < 64L || ls > 256L) {
            # sasonr models LINESIZE= as follows: a name other than
            # MAX (LINESIZE=ABC) is ERROR 18-12; other invalid values (a
            # number outside 64-256 ...) fail loud (engine_global_error())
            if (tk_type(p) == "name") {
              g_err(
                "Option value for SAS option LINESIZE must be between 64 and 256. (ERROR 18-12)",
                "linesize"
              )
            }
            g_err("invalid LINESIZE= value")
          }
        }
        if (opt %in% c("pagesize", "ps")) {
          v <- tk_low(p)
          ps <- if (identical(v, "max")) Inf else suppressWarnings(as.numeric(v))
          if (is.na(ps) || ps != round(ps) || ps < 15) {
            abort_unsupported(paste0("OPTIONS ", toupper(opt), "=", toupper(tk_val(p))), line)
          }
        }
        if (opt == "formdlim") {
          if (!tk_type(p) %in% c("str", "str_macro")) {
            abort_unsupported("OPTIONS FORMDLIM= without a quoted value", line)
          }
          formdlim <- tk_val(p)
        }
        # the data-error dump limit is fixed at the SAS default ERRORS=20
        if (opt == "errors" && !identical(tk_low(p), "20")) {
          abort_unsupported(
            paste0(
              "OPTIONS ERRORS=",
              toupper(tk_val(p)),
              " (only the default ERRORS=20 is implemented)"
            ),
            line
          )
        }
        if (opt == "missing") {
          v <- tk_val(p)
          if (
            !tk_type(p) %in% c("str", "str_macro") ||
              nchar(v, "bytes") > 1L ||
              grepl("[A-Za-z0-9_]", v)
          ) {
            abort_unsupported(
              "OPTIONS MISSING= other than one quoted character or ''",
              line
            )
          }
          vals$missing <- if (nzchar(v)) v else " "
        }
        if (opt == "mindelimiter") {
          v <- tk_val(p)
          if (
            !tk_type(p) %in% c("str", "str_macro") ||
              nchar(v, "bytes") != 1L ||
              grepl("[-#+*/<>=()^~|&]", v)
          ) {
            abort_unsupported("OPTIONS MINDELIMITER= other than one quoted character", line)
          }
          vals$mindelimiter <- v
        }
        if (opt == "orientation") {
          if (!tk_low(p) %in% c("portrait", "landscape", "reverseportrait", "reverselandscape")) {
            abort_unsupported(paste0("OPTIONS ORIENTATION=", toupper(tk_val(p))), line)
          }
          vals$orientation <- tk_low(p)
        }
        if (opt == "mergenoby" && !identical(tk_low(p), "nowarn")) {
          abort_unsupported(
            paste0("OPTIONS MERGENOBY=", toupper(tk_val(p)), " (supported: the default NOWARN)"),
            line
          )
        }
        if (opt == "msglevel" && !identical(tk_low(p), "n")) {
          abort_unsupported(paste0("OPTIONS MSGLEVEL=", toupper(tk_val(p))), line)
        }
        # a margin: a number and an optional unit (IN, CM)
        if (opt %in% options_margins) {
          if (!tk_type(p) %in% c("num", "str", "str_macro")) {
            g_err("invalid OPTIONS value")
          }
          advance(p)
          if (is_kw(p, c("in", "cm"))) {
            advance(p)
          }
          vals$margins <- TRUE
          next
        }
        # SASAUTOS=: a fileref or a quoted path, or a list of them in
        # parentheses; `sasautos` names the library of the SAS autocall macros
        if (opt == "sasautos") {
          items <- character()
          if (tk_type(p) == "lparen") {
            advance(p)
            while (tk_type(p) %in% c("name", "str", "str_macro") || is_op(p, ",")) {
              if (!is_op(p, ",")) {
                items <- c(items, if (tk_type(p) == "name") tk_low(p) else paste0("'", tk_val(p)))
              }
              advance(p)
            }
            if (tk_type(p) != "rparen") {
              abort_unsupported("this form of OPTIONS SASAUTOS=", line)
            }
            advance(p)
          } else if (tk_type(p) %in% c("name", "str", "str_macro")) {
            items <- if (tk_type(p) == "name") tk_low(p) else paste0("'", tk_val(p))
            advance(p)
          } else {
            abort_unsupported("this form of OPTIONS SASAUTOS=", line)
          }
          vals$sasautos <- items
          next
        }
        if (tk_type(p) %in% c("name", "num", "str", "str_macro")) {
          advance(p)
        } else {
          g_err("invalid OPTIONS value")
        }
      }
    }
    # the options take effect after the statement (its last line: the source echo)
    end_line <- tk_line(p)
    advance(p)
    return(list(
      type = "global",
      kind = "options",
      opts = opts,
      ls = ls,
      ps = ps,
      formdlim = formdlim,
      vals = vals,
      line = line,
      end_line = end_line
    ))
  }
  # LIBNAME ref <XPORT|BASE|V9> 'path' <ACCESS=READONLY>; and LIBNAME ref CLEAR;
  # (read-only libraries, spec 01 P0-9)
  if (low == "libname") {
    advance(p)
    if (tk_type(p) != "name") {
      abort_unsupported("LIBNAME without a libref", line)
    }
    ref <- tk_low(p)
    advance(p)
    if (is_kw(p, "clear") && tk_type(p, 1L) == "semi") {
      advance(p, 2L)
      return(list(type = "global", kind = "libname_clear", ref = ref, line = line))
    }
    engine <- "V9"
    if (tk_type(p) == "name") {
      if (!tk_low(p) %in% c("xport", "base", "v9")) {
        abort_unsupported(paste0("the LIBNAME engine ", toupper(tk_val(p))), line)
      }
      engine <- if (tk_low(p) == "xport") "XPORT" else "V9"
      advance(p)
    }
    if (!tk_type(p) %in% c("str", "str_macro")) {
      abort_unsupported("LIBNAME without a quoted physical path", line)
    }
    path <- tk_val(p)
    advance(p)
    readonly <- FALSE
    if (is_kw(p, "access") && is_op(p, "=", 1L) && is_kw(p, "readonly", 2L)) {
      advance(p, 3L)
      readonly <- TRUE
    }
    if (tk_type(p) != "semi") {
      abort_unsupported("LIBNAME options other than ACCESS=READONLY", line)
    }
    advance(p)
    if (ref %in% c("work", "sashelp", "sasuser", "dictionary")) {
      abort_unsupported(paste0("LIBNAME ", toupper(ref)), line)
    }
    # a libref has at most 8 characters (a longer one is an ERROR of the statement)
    if (nchar(ref) > 8L) {
      abort_unsupported(
        paste0("the ERROR of LIBNAME ", toupper(ref), " (a libref longer than 8 characters)"),
        line
      )
    }
    return(list(
      type = "global",
      kind = "libname",
      ref = ref,
      engine = engine,
      path = path,
      readonly = readonly,
      line = line
    ))
  }
  # a word that starts no statement SAS knows (in open code)
  if (
    open_code &&
      !low %in% global_stmt_known &&
      !split_trailing_digits(low)$base %in% global_stmt_known
  ) {
    abort_global(
      "Statement is not valid or it is used out of proper order. (ERROR 180-322)",
      line,
      "unknown_stmt",
      open_code,
      col = tk_col(p),
      token = tk_val(p)
    )
  }
  abort_unsupported(paste0("global statement ", toupper(tk_val(p))), line)
}

# TITLE<n> / FOOTNOTE<n> with quoted text and the ODS format options.  The
# quoted strings are joined without a blank (also around options).  In the
# LISTING destination the options have no effect (J=L and J=R included, under
# CENTER and NOCENTER); `styled` marks a statement with options, whose HTML
# and RTF rendering is not implemented (render_html_output()).
parse_title_stmt <- function(p, base, level, line) {
  what <- toupper(base)
  advance(p)
  parts <- character()
  styled <- FALSE
  # the J= segments: one justification (NA: none given) and the text of the
  # strings that follow it; `other` marks options other than J=, BOLD and
  # ITALIC
  seg_just <- NA_character_
  seg_text <- ""
  other <- FALSE
  while (tk_type(p) != "semi") {
    if (tk_type(p) %in% c("str", "str_macro")) {
      parts <- c(parts, tk_val(p))
      seg_text[length(seg_text)] <- paste0(seg_text[length(seg_text)], tk_val(p))
      advance(p)
      next
    }
    if (is_kw(p, title_flag_opts) && !is_op(p, "=", 1L)) {
      styled <- TRUE
      advance(p)
      next
    }
    if (is_kw(p, title_value_opts) && is_op(p, "=", 1L)) {
      o <- tk_low(p)
      advance(p, 2L)
      if (o %in% c("j", "justify")) {
        if (!is_kw(p, c("l", "r", "c", "left", "right", "center"))) {
          abort_unsupported(paste0(what, " option J=", toupper(tk_val(p))), line)
        }
        j <- substr(tk_low(p), 1L, 1L)
        if (is.na(seg_just[length(seg_just)]) && !nzchar(seg_text[length(seg_text)])) {
          seg_just[length(seg_just)] <- j
        } else {
          seg_just <- c(seg_just, j)
          seg_text <- c(seg_text, "")
        }
        advance(p)
      } else if (tk_type(p) == "num") {
        advance(p)
        if (is_kw(p, title_units)) advance(p)
      } else if (tk_type(p) %in% c("name", "str", "str_macro")) {
        advance(p)
      } else {
        abort_unsupported(paste0(what, " option ", toupper(o), "= with this value"), line)
      }
      other <- other || !o %in% c("j", "justify")
      styled <- TRUE
      next
    }
    abort_unsupported(
      paste0(what, " text without quotes or the ", what, " option ", toupper(tk_val(p))),
      line
    )
  }
  advance(p)
  list(
    type = "global",
    kind = base,
    level = level,
    text = paste(parts, collapse = ""),
    quoted = length(parts) > 0L,
    styled = styled,
    segs = list(just = seg_just, text = seg_text, other = other),
    line = line
  )
}

title_flag_opts <- c("bold", "italic")
# fmt: skip
title_value_opts <- c(
  "j", "justify", "h", "height", "f", "font", "c", "color", "bcolor", "u", "underlin", "link"
)
title_units <- c("pt", "in", "cm", "mm", "pct", "em", "ex", "px")

# Global statements of SAS that sasonr does not implement (they fail loud;
# any other word in open code is ERROR 180-322).
# fmt: skip
global_stmt_known <- c(
  "ods", "dm", "endsas", "goptions", "axis", "symbol", "legend", "pattern", "catname", "lock",
  "skip", "page", "resetline", "sasfile", "x", "systask", "waitfor", "missing", "%include",
  "include", "sysecho", "datalines", "cards", "run", "quit", "data", "proc", "abort", "comment",
  "endrsubmit", "rsubmit", "signon", "signoff", "killtask", "listtask", "ods", "title", "footnote",
  "options", "libname", "filename", "%let", "infile", "file"
)

proc_end_reached <- function(p) {
  at_eof(p) || (is_kw(p, c("data", "proc")) && !is_op(p, c("=", "+"), 1L))
}

parse_proc_step <- function(p, dd_open = NULL) {
  line <- tk_line(p)
  # a RUN group of an active PROC DATASETS: no PROC statement (parse_program())
  if (!is.null(dd_open)) {
    return(parse_datasets_group(p, line, dd_open))
  }
  advance(p)
  if (tk_type(p) != "name") {
    abort_syntax("expected a procedure name after PROC", line)
  }
  name <- tk_low(p)
  if (name == "format") {
    return(parse_proc_format(p, line))
  }
  if (name %in% c("means", "summary")) {
    return(parse_proc_means(p, line, name))
  }
  if (name == "tabulate") {
    return(parse_proc_tabulate(p, line))
  }
  if (name == "univariate") {
    return(parse_proc_univariate(p, line))
  }
  if (name == "freq") {
    return(parse_proc_freq(p, line))
  }
  if (name == "transpose") {
    return(parse_proc_transpose(p, line))
  }
  if (name == "rank") {
    return(parse_proc_rank(p, line))
  }
  if (name == "print") {
    return(parse_proc_print(p, line))
  }
  if (name == "report") {
    return(parse_proc_report(p, line))
  }
  if (name == "contents") {
    return(parse_proc_contents(p, line))
  }
  if (name == "datasets") {
    return(parse_proc_datasets(p, line))
  }
  if (name == "copy") {
    return(parse_proc_copy(p, line))
  }
  if (name == "append") {
    return(parse_proc_append(p, line))
  }
  if (name == "delete") {
    return(parse_proc_delete(p, line))
  }
  if (name == "compare") {
    return(parse_proc_compare(p, line))
  }
  if (name != "sort") {
    abort_unsupported(paste0("PROC ", toupper(tk_val(p))), line)
  }
  advance(p)
  opts <- list()
  while (tk_type(p) != "semi") {
    if (at_eof(p)) {
      abort_syntax("missing semicolon after PROC statement", line)
    }
    if (tk_type(p) != "name") {
      abort_syntax(paste("unexpected", tok_desc(p), "in PROC", toupper(name)), line)
    }
    opt <- tk_low(p)
    oline <- tk_line(p)
    if (is_op(p, "=", 1L)) {
      advance(p, 2L)
      start <- p$pos
      if (opt == "data") {
        opts$data <- parse_ds_ref(p, "input")
        # the text of a reference with options (the R call of a PROC SORT step names it so)
        if (length(opts$data$options)) {
          opts$data$text <- tok_render(p, start, p$pos - 1L)
        }
      } else if (opt == "out" && name == "sort") {
        opts$out <- parse_ds_ref(p, "output")
        if (length(opts$out$options)) opts$out$text <- tok_render(p, start, p$pos - 1L)
      } else if (opt %in% c("sortsize")) {
        advance(p)
      } else {
        abort_unsupported(paste0("PROC ", toupper(name), " option ", toupper(opt), "="), oline)
      }
      next
    }
    ok <- opt %in%
      c(
        "nodupkey",
        "nodupkeys",
        "noduprecs",
        "noduprec",
        "nodup",
        "force",
        "tagsort",
        "threads",
        "nothreads",
        "equals",
        "noequals",
        "overwrite"
      )
    if (!ok) {
      proc_option_error(name, p)
      abort_unsupported(paste0("PROC ", toupper(name), " option ", toupper(opt)), oline)
    }
    # the aliases of PROC SORT options under one name
    opt <- switch(opt, nodupkeys = "nodupkey", noduprec = , nodup = "noduprecs", opt)
    opts[[opt]] <- TRUE
    advance(p)
  }
  advance(p)
  stmts <- list()
  titles <- list()
  repeat {
    if (proc_end_reached(p)) {
      break
    }
    if (tk_type(p) == "semi") {
      advance(p)
      next
    }
    if (is_kw(p, c("run", "quit")) && tk_type(p, 1L) == "semi") {
      advance(p, 2L)
      break
    }
    sline <- tk_line(p)
    low <- tk_low(p)
    if (tk_type(p) != "name") {
      abort_syntax(paste("unexpected", tok_desc(p), "in PROC", toupper(name)), sline)
    }
    if (startsWith(low, "title") || grepl("^footnote[0-9]*$", low)) {
      titles <- c(titles, list(parse_global_stmt(p)))
      next
    }
    s <- parse_proc_stmt(p, name)
    stmts <- c(stmts, list(s))
  }
  list(type = "proc", name = name, line = line, options = opts, stmts = stmts, titles = titles)
}

# One statement of a PROC SORT step at the parser position (`name` the
# procedure): its node, with the text of the statement after the keyword
# (`text`, tok_render()) for the R call of the step (proc_api.R).
parse_proc_stmt <- function(p, name) {
  sline <- tk_line(p)
  low <- tk_low(p)
  start <- p$pos
  s <- switch(
    paste(name, low),
    "sort by" = parse_by(p),
    "sort where" = parse_where(p),
    abort_unsupported(paste0("PROC ", toupper(name), " statement ", toupper(tk_val(p))), sline)
  )
  # the tokens between the keyword and the semicolon
  if (p$pos - 2L > start) {
    s$text <- tok_render(p, start + 1L, p$pos - 2L)
  }
  s
}

# Translation -----------------------------------------------------------------

# The argument of the main input data set of procedure `name`: the first
# registered input role (proc_api_spec `ds_in`: COMPARE `base`), else `data`.
proc_input_role <- function(name) {
  sp <- if (rlang::is_string(name)) proc_api_spec[[tolower(name)]]
  sp$ds_in[1] %||% "data"
}

# Analyse the main input reference of a PROC (DATA=, or the first registered
# input role, proc_input_role()): PDV of the input data set plus WHERE.
# Without a reference the step reads _LAST_.
proc_input <- function(step, meta, last) {
  meta <- lapply(meta, meta_list)
  ref <- step$options[[proc_input_role(step$name)]]
  if (is.null(ref)) {
    if (is.null(last)) {
      abort_runtime("There is no default input data set (_LAST_ is _NULL_)", step$line)
    }
    ref <- list(name = last, options = list(), line = step$line)
  }
  if (!is.null(ref$options$in_var)) {
    if (step$name == "print") {
      abort_syntax("Invalid option name IN. (ERROR 22-7)", step$line)
    }
    abort_unsupported(paste0("IN= on PROC ", toupper(step$name), " DATA="), step$line)
  }
  st <- new_state(meta)
  rd <- an_reader(list(stmt = "set", datasets = list(ref), line = step$line), st)
  known <- st$order
  w <- slot_where_effective(Filter(function(s) s$stmt == "where", step$stmts))
  cond <- NULL
  if (!is.null(w)) {
    cond <- an_where(w$cond, st)
    extra <- setdiff(st$order, known)
    if (length(extra) > 0) {
      abort_runtime(
        paste0("Variable ", extra[1], " is not on file WORK.", toupper(ref$name)),
        w$line
      )
    }
  }
  list(ds = rd$datasets[[1]], st = st, where = cond)
}

proc_meta <- function(st, vars, out_names = vars) {
  type <- vapply(vars, function(v) st$info[[v]]$type %||% "num", "")
  len <- vapply(
    vars,
    function(v) {
      if (identical(st$info[[v]]$type, "char")) {
        vctrs::vec_cast(st$info[[v]]$len %||% 8L, integer())
      } else {
        vctrs::vec_cast(st$numlen[[v]] %||% 8L, integer())
      }
    },
    1L
  )
  fmts <- lapply(vars, function(v) st$formats[[v]])
  infs <- lapply(vars, function(v) st$informats[[v]])
  labs <- lapply(vars, function(v) if (v %in% names(st$labels)) st$labels[[v]] else NULL)
  disp <- vapply(
    seq_along(vars),
    function(i) {
      v <- vars[[i]]
      on <- out_names[[i]]
      if (on == v) st$info[[v]]$disp %||% v else on
    },
    ""
  )
  m <- new_descriptor(
    names = out_names,
    disp = disp,
    types = unname(type),
    lengths = unname(len),
    formats = fmts,
    informats = infs,
    labels = labs
  )
  # (the field order of the metadata lists this function used to return)
  attr(m, "sasonr_meta_order") <- c(
    "vars",
    "type",
    "len",
    "formats",
    "disp",
    "labels",
    "informats"
  )
  m
}

# The code that reads the main input `inp` (proc_input()); `obs_col`: with
# the `.obs` column (the observation numbers PROC PRINT shows), by default
# when the reading asks for it (`inp$obs_col`).
proc_source_code <- function(inp, obs_col = isTRUE(inp$obs_col)) {
  cgi_text(proc_source_item(inp, obs_col))
}
proc_source_item <- function(inp, obs_col = isTRUE(inp$obs_col)) {
  ds_code(inp$ds, list(arrays = list()), obs_col = obs_col, where = inp$where)
}

# `.df <- <the reading of the main input>`, as a display item (a pipeline or
# a call) of the step's `disp`
proc_source_assign <- function(inp, obs_col = isTRUE(inp$obs_col), name = ".df") {
  cgi_disp(cgi_assign(name, proc_source_item(inp, obs_col)))
}

# (its reads: cg_reads_collect(), ds_options.R)
translate_proc <- function(step, meta, last = NULL) {
  cg_reads_collect(translate_proc_code(step, meta, last))
}

translate_proc_code <- function(step, meta, last = NULL) {
  if (step$name == "format") {
    return(translate_proc_format(step))
  }
  # a procedure with its procedure form (`form` in its PROC registry entry):
  # the generic translation
  if (proc_has_form(step$name)) {
    return(translate_proc_form(step, meta, last))
  }
  inp <- proc_input(step, meta, last)
  vars <- inp$ds$out_names
  header <- sprintf("# ---- PROC %s (SAS line %d)", toupper(step$name), as.integer(step$line))
  if (step$name == "sort") {
    by <- Filter(function(s) s$stmt == "by", step$stmts)
    if (length(by) != 1) {
      abort_syntax("PROC SORT requires exactly one BY statement", step$line)
    }
    by <- by[[1]]
    if (identical(by$vars, "_all_")) {
      by$vars <- vars
      by$descending <- rep(by$descending, length(vars))
    }
    miss <- setdiff(by$vars, vars)
    # SYSERR and SYSCC 3000 (not the 1012 of other stopped steps)
    # (one ERROR per variable not found)
    if (length(miss) > 0) {
      sasonr_abort(
        paste0("Runtime error: Variable ", toupper(miss[1]), " not found."),
        "sasonr_runtime_error",
        by$line,
        sas_syserr = 3000,
        sas_also = if (length(miss) > 1L) {
          paste0("ERROR: Variable ", toupper(miss[-1]), " not found.")
        }
      )
    }
    proc_sort_check_lib_input(inp$ds$name, meta, by, step$line)
    out <- step$options$out %||% list(name = inp$ds$name, options = list())
    plan <- ds_out_plan(vars, out$options, out$name, step$line)
    out_vars <- plan$vars
    out_names <- plan$names
    sel <- select_lang(list(vars = out_vars, out_names = out_names))
    nodupkey <- isTRUE(step$options[["nodupkey"]]) || isTRUE(step$options[["nodupkeys"]])
    noduprecs <- isTRUE(step$options[["noduprecs"]]) ||
      isTRUE(step$options[["noduprec"]]) ||
      isTRUE(step$options[["nodup"]])
    # NOEQUALS: the order of observations of equal BY values is that of the
    # sort (sort_heap.R), for one record width: the stored lengths of the
    # variables read
    noeq <- ""
    if (isTRUE(step$options[["noequals"]]) && !isTRUE(step$options[["equals"]])) {
      if (nodupkey || noduprecs || length(inp$where) || length(inp$ds$options)) {
        abort_unsupported(
          "PROC SORT NOEQUALS with NODUPKEY, NODUPRECS, WHERE or data set options",
          step$line
        )
      }
      lens <- proc_meta(inp$st, vars)@lengths
      noeq <- sum(vapply(lens, as.double, 1))
    }
    # the arguments that differ from their defaults
    sort_call <- rlang::call2(
      "sas_rt_sort",
      quote(.df),
      by$vars,
      !!!c(
        if (any(by$descending)) list(by$descending),
        if (nodupkey) list(nodupkey = TRUE),
        if (noduprecs) list(noduprecs = TRUE),
        if (!identical(noeq, "")) list(noequals = noeq)
      )
    )
    disp <- list(
      proc_source_assign(inp),
      cg_pipe(sort_call, list(sel), target = rlang::call2("$", quote(work), rlang::sym(out$name)))
    )
    m <- proc_meta(inp$st, out_vars, out_names)
    if (all(by$vars %in% out_vars)) {
      m@sortedby <- list(
        vars = out_names[match(by$vars, out_vars)],
        descending = by$descending,
        nodupkey = isTRUE(step$options[["nodupkey"]]) || isTRUE(step$options[["nodupkeys"]]),
        noduprec = isTRUE(step$options[["noduprecs"]]) ||
          isTRUE(step$options[["noduprec"]]) ||
          isTRUE(step$options[["nodup"]])
      )
      # sort information sasonr wrote itself (sql_order_input_sorted())
      m@sort_validated <- TRUE
      attr(m, "sasonr_meta_order") <- c(
        attr(m, "sasonr_meta_order", exact = TRUE),
        "sortedby",
        "sort_trust"
      )
    }
    res_meta <- stats::setNames(list(m), out$name)
    return(list(
      exprs = lapply(disp, cg_lang),
      disp = disp,
      header = header,
      level = "PROC",
      reasons = "PROC SORT",
      line = step$line,
      outputs = out$name,
      meta = res_meta,
      compile_notes = plan$warnings
    ))
  }
  abort_unsupported(paste0("PROC ", toupper(step$name)), step$line)
}

# Runtime -------------------------------------------------------------------------

#' Sort a data frame as PROC SORT does (run-time helper)
#'
#' The sort of a translated PROC SORT step ([sas_proc_sort()] is the
#' procedure form): a stable sort by the BY variables, missing values before
#' every number, character values in the SAS collating sequence.
#' @param df A data frame.
#' @param by Names of the BY variables.
#' @param descending One logical per BY variable: sort it in descending
#'   order.
#' @param nodupkey Keep the first observation of each BY group.
#' @param noduprecs Delete an observation identical to the one before.
#' @param noequals `NULL` (the default: observations of equal BY values keep
#'   their order, as with the EQUALS option), or the record width in bytes of
#'   the data set (the NOEQUALS option): observations of equal BY values are
#'   then ordered as the sort leaves them.
#' @return The sorted data frame (a tibble).
#' @export
#' @keywords internal
sas_rt_sort <- function(
  df,
  by,
  descending = rep(FALSE, length(by)),
  nodupkey = FALSE,
  noduprecs = FALSE,
  noequals = NULL
) {
  rt <- rt_diag()
  o <- sas_order(df, by, descending)
  if (!is.null(noequals) && length(o) > 1L) {
    kc <- sql_key_cols(unname(as.list(df[by])), nrow(df))
    if (sort_has_ties(kc)) {
      # the order of equal BY values follows the sort for small data only
      if (as.double(noequals) * nrow(df) > sort_heap_small_max) {
        abort_unsupported(
          "PROC SORT NOEQUALS of observations of equal BY values in data of more than 100000 bytes"
        )
      }
      o <- sort_heap_perm(o, kc)
    }
  }
  df <- df[o, , drop = FALSE]
  if (nodupkey && nrow(df) > 0) {
    n0 <- nrow(df)
    df <- df[rlang::exec(key_change, !!!unname(as.list(df[by]))), , drop = FALSE]
    rt$proc_notes <- c(
      rt$proc_notes,
      sprintf("NOTE: %d observations with duplicate key values were deleted.", n0 - nrow(df))
    )
  }
  if (noduprecs && nrow(df) > 1) {
    n0 <- nrow(df)
    same <- Reduce(`&`, lapply(df, function(v) c(FALSE, same_value(v[-1L], v[-nrow(df)]))))
    df <- df[!same, , drop = FALSE]
    rt$proc_notes <- c(
      rt$proc_notes,
      sprintf("NOTE: %d duplicate observations were deleted.", n0 - nrow(df))
    )
  }
  tibble::as_tibble(df)
}

#' Apply FIRSTOBS= / OBS= to a data frame (after WHERE)
#' @export
#' @keywords internal
sas_rt_obs_window <- function(df, firstobs = NULL, obs = NULL) {
  from <- firstobs %||% 1
  to <- min(obs %||% nrow(df), nrow(df))
  df <- df[seq_len(max(0, to - from + 1)) + from - 1, , drop = FALSE]
  # the observations read (notes.R, rt_read_open())
  rt <- rt_diag()
  rt_read_count(rt, nrow(df))
  rt_read_stage(rt, df, "obs")
}

# Default PROC PRINT rendering of an unformatted numeric column: BEST7. of the
# magnitude (one position is kept for the sign), with the decimals aligned to
# the largest number of decimals in the column.
print_num_column <- function(x) {
  out <- character(length(x))
  code <- sas_miss_code(x)
  miss <- !is.na(code)
  out[miss] <- miss_text(code[miss])
  v <- x[!miss]
  if (length(v) == 0) {
    return(out)
  }
  # the field: the widest value without its sign, one position more when a
  # value is negative (proc_print.R places the heading)
  lay <- function(out, txt) {
    attr(out, "sfw") <- max(nchar(sub("^-", "", txt))) + any(startsWith(txt, "-"))
    attr(out, "hdec") <- any(grepl(".", txt, fixed = TRUE))
    out
  }
  if (all(v == trunc(v) & abs(v) < 1e12)) {
    out[!miss] <- sprintf("%.0f", v)
    return(lay(out, out[!miss]))
  }
  # ordinary magnitudes: a common number of decimals, as many as the values
  # need but no more than 6 minus the widest integer part, and at least 2
  # when that is less (1253 / 11350.7 / 3098.63 -> 1253.00; 42 / 3.14159 /
  # 123456789012 -> 42.00)
  ip <- nchar(sprintf("%.0f", trunc(abs(v))))
  if (max(ip) <= 15L) {
    dmax <- max(2L, 6L - max(ip))
    # the fewest decimals (0 .. dmax) that hold each value: whole column per
    # number of decimals, the smallest that fits kept
    need <- rep.int(dmax, length(v))
    for (dd in dmax:0) {
      need[abs(v - round(v, dd)) <= 1e-9 * pmax(1, abs(v))] <- dd
    }
    d <- max(need)
    # a value too small for the column's decimals: zero is written when the
    # decimals are held at 2 by a wide integer part (0.000123 next to
    # 123456789012 -> 0.00); a narrower column is not implemented
    if (max(ip) < 4L && any(v != 0 & abs(v) < 0.5 * 10^-d)) {
      abort_unsupported(paste0(
        "PROC PRINT of an unformatted numeric column with a value too small for ",
        d,
        " decimals (",
        format(v[v != 0 & abs(v) < 0.5 * 10^-d][1L], digits = 17),
        ")"
      ))
    }
    # a column whose values are all below 0.01 in magnitude and need more
    # decimals is written with more significant digits (0.0092616967 as
    # .009261697) by a rule not implemented
    if (max(abs(v)) < 0.01 && any(abs(v - round(v, d)) > 1e-9 * pmax(1, abs(v)))) {
      abort_unsupported(paste0(
        "PROC PRINT of an unformatted numeric column of values below 0.01 that need more than ",
        d,
        " decimals (",
        format(v[abs(v - round(v, d)) > 1e-9 * pmax(1, abs(v))][1L], digits = 17),
        ")"
      ))
    }
    out[!miss] <- display_fixed(v, d)
    # the decimals held at 2 (more than 4 integer digits) and a value rounded
    # to them: the heading is laid out as over a formatted column
    # (listing_base_print())
    return(lay(
      structure(
        out,
        rounded = 6L - max(ip) < 2L && any(abs(v - round(v, d)) > 1e-9 * pmax(1, abs(v))),
        dec = d
      ),
      out[!miss]
    ))
  }
  s <- trimws(sas_fmt_apply(abs(v), 7L))
  has_e <- grepl("E", s, fixed = TRUE)
  dec <- ifelse(grepl(".", s, fixed = TRUE) & !has_e, nchar(sub("^[^.]*\\.", "", s)), 0L)
  d <- max(dec)
  if (d > 0 && !any(has_e)) {
    s <- display_fixed(abs(v), d)
  }
  out[!miss] <- paste0(ifelse(v < 0, "-", ""), s)
  # (not supported: the layout of a rounded column of large magnitudes)
  structure(out, rounded = NA, dec = d)
}

# PROC PRINT splits a mixed-case variable name that is wider than its data at
# a lower-to-upper case boundary into two lines (ToadName -> Toad / Name,
# MeanDaysRain -> Mean / DaysRain: the shortest widest line, the earliest
# split on ties); other names follow sql_header_lines().
print_header_lines <- function(h, dw) {
  n <- nchar(h)
  ch <- strsplit(h, "")[[1]]
  cut <- which(ch[-n] %in% letters & ch[-1] %in% LETTERS)
  # (x_SumWgt over a narrow column is written x_ / Sum / Wgt)
  if (n > dw && length(cut) > 0 && grepl("_", h, fixed = TRUE)) {
    abort_unsupported(paste0(
      "the heading of the variable ",
      h,
      " (an underscore and a lowercase-uppercase change, wider than its values)"
    ))
  }
  # one lowercase-uppercase change: split there when the name is longer than
  # the values and than 4 (AbCd stays whole); more changes split at places
  # not yet known
  if (n > max(dw, 4L) && length(cut) > 1L && !grepl("_", h, fixed = TRUE)) {
    abort_unsupported(paste0(
      "the heading of the variable ",
      h,
      " (several lowercase-uppercase changes, wider than its values)"
    ))
  }
  if (n > max(dw, 4L) && length(cut) > 0 && !grepl("_", h, fixed = TRUE)) {
    m <- vapply(cut, function(i) max(i, n - i), 1L)
    i <- cut[which.min(m)]
    return(list(lines = c(substr(h, 1L, i), substr(h, i + 1L, n)), width = max(dw, min(m))))
  }
  w <- max(dw, 8L)
  lines <- print_split_underscore(h, w)
  if (length(lines) <= 2L) {
    return(sql_header_lines(h, w))
  }
  if (dw > 8L) {
    abort_unsupported(paste0(
      "the heading of the variable ",
      h,
      " (more than two lines over a column wider than 8)"
    ))
  }
  list(lines = lines, width = max(w, nchar(lines)))
}

# A name without a lowercase-uppercase change splits like a PROC SQL header
# (sql_header_lines), and each piece longer than the column without its
# trailing underscore splits again (abcd_efgh_ijkl: abcd_ / efgh_ / ijkl).
print_split_underscore <- function(h, w) {
  if (nchar(sub("_+$", "", h)) <= w) {
    return(h)
  }
  r <- sql_header_lines(h, 0L)
  if (length(r$lines) < 2L) {
    return(h)
  }
  c(print_split_underscore(r$lines[1], w), print_split_underscore(r$lines[2], w))
}

# PROC FORMAT ------------------------------------------------------------------------

proc_format_options <- c(
  "library",
  "lib",
  "fmtlib",
  "nofmtlib",
  "maxlablen",
  "maxselen",
  "mxlablen"
)

parse_proc_format <- function(p, line) {
  advance(p)
  start <- p$pos
  o <- parse_format_options(p, line, "format")
  opt_text <- if (p$pos > start) tok_render(p, start, p$pos - 1L)
  advance(p)
  defs <- list()
  repeat {
    if (proc_end_reached(p)) {
      break
    }
    if (tk_type(p) == "semi") {
      advance(p)
      next
    }
    if (is_kw(p, c("run", "quit")) && tk_type(p, 1L) == "semi") {
      advance(p, 2L)
      break
    }
    sline <- tk_line(p)
    start <- p$pos
    d <- parse_proc_format_stmt(p, tk_low(p), sline)
    # the text after the keyword (the R call of the step, proc_api.R)
    if (p$pos - 2L > start && identical(p$type[p$pos - 1L], "semi")) {
      d$text <- tok_render(p, start + 1L, p$pos - 2L)
    }
    # the line of its semicolon: the "has been output" NOTE follows it
    d$end_line <- p$line[p$pos - 1L]
    defs <- c(defs, list(d))
  }
  ir <- format_ir(o, line, defs)
  ir$opt_text <- opt_text
  ir
}

# The options of the PROC FORMAT statement (up to the semicolon, which it
# leaves); FMTLIB is kept for format_ir().
parse_format_options <- function(p, line, pname) {
  o <- list()
  while (tk_type(p) != "semi") {
    if (tk_type(p) != "name") {
      abort_syntax(paste("unexpected", tok_desc(p), "in PROC FORMAT"), line)
    }
    k <- tk_low(p)
    if (k %in% c("cntlin", "cntlout")) {
      abort_unsupported(paste0("PROC FORMAT ", toupper(k), "="), line)
    }
    if (!k %in% proc_format_options) {
      abort_syntax(paste0("Unrecognized PROC FORMAT option ", toupper(k)), line)
    }
    if (k %in% c("library", "lib") && is_op(p, "=", 1L) && !tk_low(p, 2L) %in% c("work")) {
      abort_unsupported(paste0("PROC FORMAT LIBRARY=", toupper(tk_val(p, 2L))), line)
    }
    if (k == "fmtlib") {
      o$fmtlib <- TRUE
    }
    advance(p)
    if (is_op(p, "=")) advance(p, 2L)
  }
  o
}

# A VALUE, INVALUE or PICTURE statement of PROC FORMAT.
parse_proc_format_stmt <- function(p, kw, sline) {
  if (!kw %in% c("value", "invalue", "picture")) {
    abort_unsupported(paste0("PROC FORMAT statement ", toupper(tk_val(p))), sline)
  }
  d <- parse_format_def(p, kw, sline)
  d$stmt <- kw
  d
}

# The PROC FORMAT step of its options and definitions.
format_ir <- function(o, line, defs) {
  if (
    isTRUE(o$fmtlib) &&
      length(defs) == 0 &&
      length(ls(sas_rt_active()$formats %||% emptyenv())) == 0
  ) {
    abort_runtime("Catalog WORK.FORMATS does not exist", line)
  }
  if (isTRUE(o$fmtlib)) {
    abort_unsupported("PROC FORMAT FMTLIB listing", line)
  }
  list(
    type = "proc",
    name = "format",
    line = line,
    options = list(),
    stmts = list(),
    titles = list(),
    defs = defs
  )
}

# One range endpoint: number, string, `.`/`.A`, LOW, HIGH, OTHER.
parse_fmt_point <- function(p, line) {
  t <- tk_type(p)
  if (t == "name" && tk_low(p) %in% c("low", "high", "other")) {
    v <- tk_low(p)
    advance(p)
    return(list(kind = v))
  }
  if (t %in% c("str", "str_macro")) {
    v <- tk_val(p)
    advance(p)
    return(list(kind = "str", value = v))
  }
  sign <- 1
  if (is_op(p, "-") && tk_type(p, 1L) == "num") {
    sign <- -1
    advance(p)
    t <- tk_type(p)
  }
  if (t == "num") {
    v <- sign * as.numeric(tk_val(p))
    advance(p)
    return(list(kind = "num", value = v))
  }
  # after a name or a label the lexer gives `.A` and `._` as a dot and a
  # one-character name written next to it
  if (
    t == "dot" &&
      tk_type(p, 1L) == "name" &&
      tk_adjacent(p, 0L, 1L) &&
      grepl("^[A-Za-z_]$", tk_val(p, 1L))
  ) {
    code <- paste0(".", toupper(tk_val(p, 1L)))
    advance(p, 2L)
    return(list(kind = "miss", code = code))
  }
  if (t %in% c("missing", "dot")) {
    code <- if (t == "dot") "." else tk_val(p)
    advance(p)
    return(list(kind = "miss", code = code))
  }
  abort_syntax(paste("expected a value or range in PROC FORMAT but found", tok_desc(p)), line)
}

parse_format_def <- function(p, kind, line) {
  advance(p)
  char <- FALSE
  if (is_op(p, "$")) {
    char <- TRUE
    advance(p)
  }
  if (tk_type(p) != "name") {
    abort_syntax(paste("expected a format name after", toupper(kind)), line)
  }
  name <- tk_low(p)
  builtin <- if (kind == "invalue") {
    (if (char) name %in% char_informats else name %in% c(num_informats, "f"))
  } else {
    (if (char) {
      name %in% c(char_fmt_names, "char")
    } else {
      (name == "f" || !is.null(fmt_base_name(name)))
    })
  }
  if (builtin) {
    abort_syntax(
      paste0(
        "Format ",
        toupper(name),
        " could not be written because it has the same name as a SAS-supplied format"
      ),
      line
    )
  }
  if (grepl("[0-9]$", name)) {
    abort_syntax(
      paste0("The format name ", toupper(name), " ends in a number, which is invalid"),
      line
    )
  }
  advance(p)
  opts <- list()
  if (tk_type(p) == "lparen") {
    advance(p)
    while (tk_type(p) != "rparen") {
      if (tk_type(p) != "name") {
        abort_syntax(paste("unexpected", tok_desc(p), "in format options"), line)
      }
      o <- tk_low(p)
      advance(p)
      if (is_op(p, "=")) {
        advance(p)
        if (o == "default" && !tk_type(p) %in% c("num", "op")) {
          abort_syntax(
            "expecting one of the following: a numeric constant, a datetime constant.",
            line
          )
        }
        opts[[o]] <- tk_val(p)
        advance(p)
      } else {
        opts[[o]] <- TRUE
      }
    }
    advance(p)
    # only DEFAULT= is implemented; MIN=, MAX=, FUZZ=, JUST, UPCASE and
    # NOTSORTED would change the width, the matching or the order
    bad <- setdiff(names(opts), "default")
    if (length(bad) > 0) abort_unsupported(paste0("format option ", toupper(bad[1])), line)
  }
  entries <- list()
  while (tk_type(p) != "semi") {
    if (at_eof(p)) {
      abort_syntax(paste("missing semicolon after", toupper(kind)), line)
    }
    keys <- list()
    repeat {
      lo <- parse_fmt_point(p, line)
      key <- list(lo = lo, hi = NULL, lo_excl = FALSE, hi_excl = FALSE)
      if (is_op(p, "<") && is_op(p, "-", 1L)) {
        key$lo_excl <- TRUE
        advance(p, 2L)
        if (is_op(p, "<")) {
          key$hi_excl <- TRUE
          advance(p)
        }
        key$hi <- parse_fmt_point(p, line)
      } else if (is_op(p, "-")) {
        advance(p)
        if (is_op(p, "<")) {
          key$hi_excl <- TRUE
          advance(p)
        }
        key$hi <- parse_fmt_point(p, line)
      }
      keys <- c(keys, list(key))
      if (tk_type(p) == "comma") {
        advance(p)
        next
      }
      break
    }
    if (!is_op(p, "=")) {
      abort_syntax(paste("expected '=' in", toupper(kind), "but found", tok_desc(p)), line)
    }
    advance(p)
    lab <- list()
    if (tk_type(p) %in% c("str", "str_macro")) {
      lab$label <- tk_val(p)
      advance(p)
    } else if (tk_type(p) == "lbrace") {
      advance(p)
      p$fmt_no_period <- TRUE
      lab$nested <- parse_format(p)
      p$fmt_no_period <- FALSE
      lab$label <- ""
      if (!tk_type(p) %in% c("rbrace")) {
        abort_syntax("expected ']' after a nested format", line)
      }
      advance(p)
    } else if (kind == "invalue" && tk_type(p) == "name" && tk_low(p) %in% c("_same_", "_error_")) {
      lab$action <- tk_low(p)
      advance(p)
    } else if (tk_type(p) == "num" || (is_op(p, "-") && tk_type(p, 1L) == "num")) {
      neg <- is_op(p, "-")
      if (neg) {
        advance(p)
      }
      lab$label <- tk_val(p)
      lab$num <- (if (neg) -1 else 1) * as.numeric(tk_val(p))
      if (neg) {
        lab$label <- paste0("-", lab$label)
      }
      advance(p)
    } else if (tk_type(p) %in% c("missing", "dot")) {
      lab$label <- if (tk_type(p) == "dot") "." else tk_val(p)
      lab$num <- if (tk_type(p) == "dot") NA_real_ else sas_na(tk_val(p))
      advance(p)
    } else {
      abort_syntax(paste("expected a label in", toupper(kind), "but found", tok_desc(p)), line)
    }
    # a PICTURE label: the template and its options in parentheses
    if (kind == "picture" && is.null(lab$nested)) {
      po <- list()
      if (tk_type(p) == "lparen") {
        advance(p)
        while (tk_type(p) != "rparen") {
          if (tk_type(p) != "name") {
            abort_syntax(paste("unexpected", tok_desc(p), "in picture options"), line)
          }
          o <- tk_low(p)
          advance(p)
          if (is_op(p, "=")) {
            advance(p)
            neg <- is_op(p, "-")
            if (neg) {
              advance(p)
            }
            po[[o]] <- if (tk_type(p) == "num") {
              (if (neg) -1 else 1) * as.numeric(tk_val(p))
            } else {
              tk_val(p)
            }
            advance(p)
          } else {
            po[[o]] <- TRUE
          }
        }
        advance(p)
      }
      if (!is.null(po$multiplier)) {
        po$mult <- po$multiplier
      }
      po$multiplier <- NULL
      bad <- setdiff(names(po), c("prefix", "mult", "noedit"))
      if (length(bad)) {
        abort_unsupported(paste0("the PICTURE option ", toupper(bad[1])), line)
      }
      lab$picture <- po
    }
    for (k in keys) {
      entries <- c(entries, list(c(k, lab)))
    }
  }
  advance(p)
  if (kind == "picture") {
    if (char) {
      abort_syntax(paste0("a PICTURE format is numeric (", toupper(name), ")"), line)
    }
    if (length(setdiff(names(opts), "default"))) {
      abort_unsupported(
        paste0("the PICTURE format option ", toupper(setdiff(names(opts), "default")[1])),
        line
      )
    }
  }
  list(kind = kind, name = name, char = char, opts = opts, entries = entries, line = line)
}

# Turn a parsed VALUE/INVALUE into the run-time catalogue entry.
format_def_value <- function(d) {
  ents <- lapply(d$entries, function(e) {
    out <- list(other = identical(e$lo$kind, "other"), lo_excl = e$lo_excl, hi_excl = e$hi_excl)
    pt <- function(x) switch(x$kind, num = x$value, str = x$value, miss = NA_real_, NULL)
    if (!out$other) {
      if (identical(e$lo$kind, "miss")) {
        out$miss <- sas_miss_code(if (e$lo$code == ".") NA_real_ else sas_na(e$lo$code))
        # a missing-value key is matched by its code: one code or a range of
        # special missing values (.A-.C); the other forms are not established
        if (d$kind != "value" || d$char) {
          if (e$lo$code != "." || !is.null(e$hi)) {
            abort_unsupported(
              paste0("a missing-value range in the ", toupper(d$kind), " statement"),
              d$line
            )
          }
        } else if (!is.null(e$hi)) {
          if (!identical(e$hi$kind, "miss") || e$lo_excl || e$hi_excl) {
            abort_unsupported("a format range between a missing value and a number", d$line)
          }
          out$miss_hi <- sas_miss_code(
            if (e$hi$code == ".") NA_real_ else sas_na(e$hi$code)
          )
          if (out$miss_hi < out$miss) {
            abort_unsupported("a missing-value range whose end is below its start", d$line)
          }
        }
      } else if (identical(e$hi$kind, "miss")) {
        abort_unsupported("a format range between a missing value and a number", d$line)
      }
      out$lo_low <- identical(e$lo$kind, "low")
      out$lo <- pt(e$lo)
      if (is.null(e$hi)) {
        if (identical(e$lo$kind, "high")) {
          out$lo_low <- FALSE
          out$hi_high <- TRUE
          out$lo <- Inf
          out$hi <- Inf
        } else if (!d$char && !out$lo_low) {
          out$hi <- out$lo
        } else if (out$lo_low) {
          out$hi <- -Inf
        }
      } else {
        out$hi_high <- identical(e$hi$kind, "high")
        out$hi <- pt(e$hi)
        if (out$lo_low && !d$char) out$lo <- -Inf
      }
      out$num_key <- identical(e$lo$kind, "num") || identical(e$hi$kind, "num")
      if (d$kind == "value" && !d$char && identical(e$lo$kind, "str")) {
        abort_syntax(paste0("Character range for numeric format ", toupper(d$name)), d$line)
      }
    }
    if (!is.null(e$action)) {
      out$action <- e$action
    }
    if (!is.null(e$nested)) {
      out$nested <- e$nested
    }
    if (!is.null(e$picture)) {
      out$picture <- e$picture
    }
    if (d$kind == "invalue") {
      out$value <- if (d$char) {
        e$label
      } else if (!is.null(e$num)) {
        e$num
      } else {
        r <- read_std_num(e$label %||% "", NA_integer_)
        r$v
      }
      # a special missing value read by the informat is kept as its letter:
      # the catalogue is written into the translated code, where a NaN
      # loses the code it carries
      if (!d$char) {
        code <- sas_miss_code(out$value)
        if (!is.na(code) && code != 1L) {
          out$value_miss <- paste0(".", miss_label(code))
        }
      }
    }
    out$label <- e$label %||% ""
    out
  })
  labs <- vapply(
    ents,
    function(e) {
      if (!is.null(e$nested)) fmt_width(e$nested) %|NA|% nchar(e$label) else nchar(e$label)
    },
    1L
  )
  dw <- if (!is.null(d$opts$default)) as.integer(d$opts$default) else max(c(1L, labs))
  if (d$kind == "value") {
    dw <- min(dw, 40L)
  }
  # a PICTURE is a numeric format of the catalogue's VALUE kind
  kind <- if (d$kind == "picture") "value" else d$kind
  out <- list(
    kind = kind,
    name = d$name,
    char = d$char,
    entries = ents,
    default_w = dw,
    upcase = isTRUE(d$opts$upcase)
  )
  # (a PICTURE format, for the summary of a catalog)
  if (d$kind == "picture") {
    out$picture <- TRUE
  }
  out
}

translate_proc_format <- function(step) {
  defs <- lapply(step$defs, format_def_value)
  for (d in defs) {
    sas_rt_define_format(d)
  }
  disp <- lapply(defs, function(d) rlang::call2("sas_rt_define_format", d))
  list(
    exprs = disp,
    disp = disp,
    header = sprintf("# ---- PROC FORMAT (SAS line %d)", as.integer(step$line)),
    level = "PROC",
    reasons = "PROC FORMAT",
    line = step$line,
    outputs = character(),
    meta = list()
  )
}

# The syntax ERROR of an unknown option word in the PROC SORT, PRINT and
# MEANS statements: 22-322 with the procedure's expecting list, then 202-322,
# both at the word; SYSERR and SYSCC 3000.  The expecting lists name the
# options; a word in the list, or one of the documented short forms that the
# lists leave out, is a valid option that sasonr does not implement (fail
# loud, the caller).
proc_option_expecting <- list(
  sort = paste(
    "Syntax error, expecting one of the following: ;, (, ASCII, BUFFNO, DANISH, DATA, DATECOPY, DETAILS, DIAG,",
    "DUPOUT, EBCDIC, EQUALS, FINNISH, FORCE, IN, ISA, L, LEAVE, LIST, MESSAGE, MSG, NATIONAL, NODUP, NODUPKEY,",
    "NODUPKEYS, NODUPLICATE, NODUPLICATES, NODUPREC, NODUPRECS, NODUPS, NOEQUALS, NORWEGIAN, NOTHREADS,",
    "NOUNIKEY, NOUNIKEYS, NOUNIQUEKEY, NOUNIQUEKEYS, NOUNIQUEREC, NOUNIQUERECS, NOUNIREC, NOUNIRECS, OSA, OUT,",
    "OVERWRITE, PAGESIZE, PRESORTED, PSIZE, REVERSE, SIZE, SORTSEQ, SORTSIZE, SORTWKNO, SWEDISH, T, TAGSORT,",
    "TECH, TECHNIQUE, TESTHSI, THREADS, UNIOUT, UNIQUEOUT, WKNO, WORKNO."
  ),
  print = paste(
    "Syntax error, expecting one of the following: ;, (, BLANKLINE, CONTENTS, DATA, DOUBLE, GRANDTOTAL_LABEL,",
    "GRANDTOT_LABEL, GRAND_LABEL, GTOTAL_LABEL, GTOT_LABEL, HEADING, LABEL, N, NOOBS, NOSUMLABEL, OBS, ROUND,",
    "ROWS, SPLIT, STYLE, SUMLABEL, UNIFORM, WIDTH."
  ),
  means = paste(
    "Syntax error, expecting one of the following: ;, (, ALPHA, CHARTYPE, CLASSDATA, CLM, COMPLETETYPES, CSS,",
    "CV, DATA, DESCEND, DESCENDING, DESCENDTYPES, EXCLNPWGT, EXCLNPWGTS, EXCLUSIVE, FW, IDMIN, INCAS, KURTOSIS,",
    "LCLM, MAX, MAXDEC, MEAN, MEDIAN, MIN, MISSING, MODE, N, NDEC, NMISS, NOLABELS, NONOBS, NOPRINT, NOTHREADS,",
    "NOTRAP, NWAY, ORDER, P1, P10, P20, P25, P30, P40, P5, P50, P60, P70, P75, P80, P90, P95, P99, PCTLDEF,",
    "PRINT, PRINTALL, PRINTALLTYPES, PRINTIDS, PRINTIDVARS, PROBT, Q1, Q3, QMARKERS, QMETHOD, QNTLDEF, QRANGE,",
    "RANGE, SKEWNESS, STACKODS, STACKODSOUTPUT, STDDEV, STDERR, SUM, SUMSIZE, SUMWGT, T, THREADS, UCLM, USS,",
    "VAR, VARDEF."
  )
)

proc_option_aliases <- list(
  sort = character(),
  print = c("l", "r", "d", "u", "h"),
  means = c("std", "stdmean", "prt", "skew", "kurt")
)

proc_option_error <- function(proc, p) {
  w <- tk_low(p)
  known <- tolower(trimws(strsplit(
    sub(
      "^Syntax error, expecting one of the following: ",
      "",
      sub("\\.$", "", proc_option_expecting[[proc]])
    ),
    ","
  )[[1]]))
  if (w %in% c(known, proc_option_aliases[[proc]])) {
    return(invisible())
  }
  abort_syntax_numbered(
    paste0(proc_option_expecting[[proc]], " (ERROR 22-322)"),
    tk_line(p),
    tk_col(p),
    tk_val(p),
    also = "ERROR 202-322: The option or parameter is not recognized and will be ignored.",
    syserr = 3000
  )
}
