# Global statements as R arguments (spec 20 §0, owner 2026-12-17):
# OPTIONS, TITLE, FOOTNOTE and LIBNAME as verbs with R arguments.
#
# A verb builds the SAS statement from its arguments.  With `.sas_src` (the
# script with the log) the statement of `.sas_src` runs, as before, so that
# the source echo and the NOTE places stay those of the program; the
# arguments must then mean the same statement (the two parsed statements are
# compared), otherwise the verb stops instead of ignoring them.  Without
# `.sas_src` the built statement runs.

# ---- OPTIONS -------------------------------------------------------------------

# The system options that sasonr implements, by full lower-case name: "flag"
# options take TRUE / FALSE (FALSE writes the NO form), the others a value.
# `options_ignorable` (proc.R) is the parser's list; the two must agree.
# fmt: skip
gs_option_flags <- c(
  "center", "date", "number", "notes", "source", "source2", "mprint",
  "mlogic", "symbolgen", "mprintnest", "mlogicnest", "stimer", "fullstimer",
  "syntaxcheck", "sqlremerge", "minoperator", "mautosource", "mrecall",
  "quotelenmax", "byline"
)
# fmt: skip
gs_option_values <- c(
  "linesize", "pagesize", "formdlim", "pageno", "msglevel", "errors",
  "mindelimiter", "missing", "orientation", "topmargin", "bottommargin",
  "leftmargin", "rightmargin", "sasautos", "mergenoby"
)
# options whose value is a quoted string
gs_option_quoted <- c("formdlim", "mindelimiter", "missing")
# abbreviations of option names
gs_option_alias <- c(ls = "linesize", ps = "pagesize")

#' Set system options, titles, footnotes and librefs in a session
#'
#' The global statements OPTIONS, TITLE, FOOTNOTE and LIBNAME as R calls.
#' Each takes a session from [sas_session()], changes it as the statement
#' does in [sas_run()], and returns the session invisibly.
#'
#' * `sas_options()` takes the system options by their full lower-case SAS
#'   names. An option that is on or off takes `TRUE` or `FALSE` (`FALSE` is
#'   the `NO` form: `center = FALSE` is NOCENTER). An option with a value
#'   takes a number or a string (`linesize = 100`, `missing = "-"`,
#'   `orientation = "landscape"`, `linesize = "max"`).
#' * `sas_title()` and `sas_footnote()` set line `n` (1 to 10) to `text`;
#'   without `text` they clear line `n` and the lines after it. A named
#'   vector gives the justification of each piece (`c(left = "A", right =
#'   "B")` is `J=LEFT "A" J=RIGHT "B"`). Macro references in `text` are
#'   resolved when the call runs, as in a double-quoted SAS string;
#'   `.resolve = FALSE` keeps the text as written (a single-quoted string).
#' * `sas_libname()` assigns libref `libref` to directory `path`;
#'   `engine = "xport"` reads a transport file, `access = "readonly"`
#'   protects the library.
#'
#' @param session A session from [sas_session()].
#' @param ... System options as `name = value` (full lower-case SAS names).
#' @param text The title or footnote text: a string, or a named character
#'   vector (names `left`, `right`, `center`; `""` for no justification).
#'   `NULL` clears the line.
#' @param n The line number, 1 to 10.
#' @param .resolve Whether macro references in `text` are resolved.
#' @param libref,path The libref and the directory (or transport file).
#' @param engine `NULL` (the default engine) or `"xport"`, `"base"`, `"v9"`.
#' @param access `NULL` or `"readonly"`.
#' @param .sas_src The SAS text of the statement in the program (from a
#'   translated script): it gives the source echo of the log.
#' @param .echo Whether the statement is echoed to the log.
#' @return `session`, invisibly.
#' @name sas_global_verbs
#' @examples
#' s <- sas_session()
#' s |> sas_options(center = FALSE, linesize = 100)
#' s |> sas_title("Demographics", n = 2)
#' s |> sas_footnote(c(left = "Program: adsl.sas", right = "Page 1"))
#' sas_session_close(s)
NULL

#' @rdname sas_global_verbs
#' @export
sas_options <- function(session, ..., .sas_src = NULL) {
  text <- paste0("options ", gs_options_text(rlang::list2(...)), ";")
  gs_submit(session, text, .sas_src, "sas_options")
}

# The text of the options `opts` (named list) of an OPTIONS statement.
gs_options_text <- function(opts) {
  nm <- names(opts) %||% rep("", length(opts))
  if (!length(opts) || any(!nzchar(nm))) {
    rlang::abort(
      "`sas_options()` takes one or more named options (`center = FALSE`).",
      class = "sasonr_error"
    )
  }
  vapply(
    seq_along(opts),
    function(k) gs_option_text(nm[k], opts[[k]]),
    ""
  ) |>
    paste(collapse = " ")
}

gs_option_text <- function(name, v) {
  bad <- function(why) {
    rlang::abort(
      paste0("`", name, "` ", why, "."),
      class = "sasonr_error"
    )
  }
  if (name %in% gs_option_flags) {
    if (!rlang::is_bool(v)) {
      bad("must be TRUE or FALSE")
    }
    return(if (v) name else paste0("no", name))
  }
  if (!name %in% gs_option_values) {
    rlang::abort(
      c(
        paste0("`", name, "` is not a system option `sas_options()` takes."),
        i = "Use the full lower-case name of an option sasonr implements."
      ),
      class = "sasonr_error"
    )
  }
  if (name == "sasautos") {
    if (!is.character(v) || !length(v) || anyNA(v)) {
      bad("must be a character vector of filerefs and paths")
    }
    items <- ifelse(
      grepl("^[A-Za-z_][A-Za-z0-9_]{0,7}$", v),
      v,
      gs_quote(v, single = TRUE)
    )
    val <- if (length(items) == 1L) items else paste0("(", paste(items, collapse = " "), ")")
    return(paste0(name, "=", val))
  }
  if (
    !(rlang::is_string(v) ||
      (rlang::is_scalar_double(v) || rlang::is_scalar_integer(v)) && !is.na(v))
  ) {
    bad("must be one number or one string")
  }
  val <- if (is.character(v)) {
    if (name %in% gs_option_quoted) {
      gs_quote(v, single = TRUE)
    } else if (grepl("^[0-9.]+[A-Za-z]+$", v)) {
      # a margin with its unit (`1in`)
      sub("^([0-9.]+)([A-Za-z]+)$", "\\1 \\2", v)
    } else {
      v
    }
  } else {
    format(v, scientific = FALSE, digits = 15)
  }
  paste0(name, "=", val)
}

# The arguments of OPTIONS statement `stext` (one statement, as written), in
# source order: a list of runs, each list(known = TRUE, args) or
# list(known = FALSE, names): options outside the whitelist are kept as SAS
# text.  NULL when the statement cannot be read token by token.
gs_options_args <- function(stext) {
  tok <- tryCatch(sas_lex(stext), error = function(e) NULL)
  if (is.null(tok) || nrow(tok) < 2L || tok$type[nrow(tok)] != "semi") {
    return(NULL)
  }
  i <- 2L
  n <- nrow(tok) - 1L
  args <- list()
  # (one slot per token: no vector grows in the loop)
  unknown <- rep(NA_character_, n)
  repeated <- rep(NA_character_, n)
  seen <- function(nm) {
    if (nm %in% names(args)) {
      repeated[i] <<- nm
    }
  }
  while (i <= n) {
    if (tok$type[i] != "name") {
      return(NULL)
    }
    o <- tolower(tok$value[i])
    i <- i + 1L
    has_val <- i <= n && tok$type[i] == "op" && tok$value[i] == "="
    full <- if (o %in% names(gs_option_alias)) gs_option_alias[[o]] else o
    if (has_val) {
      i <- i + 1L
      if (i > n) {
        return(NULL)
      }
      if (full == "sasautos" && tok$type[i] == "lparen") {
        j <- i + match("rparen", tok$type[(i + 1L):n], nomatch = NA_integer_)
        if (is.na(j)) {
          return(NULL)
        }
        k <- seq.int(i + 1L, length.out = j - i - 1L)
        val <- tok$value[k][!(tok$type[k] == "op" & tok$value[k] == ",")]
        i <- j + 1L
      } else {
        val <- switch(
          tok$type[i],
          num = as.numeric(tok$value[i]),
          name = tolower(tok$value[i]),
          str = ,
          str_macro = tok$value[i],
          return(NULL)
        )
        i <- i + 1L
        # a margin with its unit
        if (
          full %in%
            options_margins &&
            i <= n &&
            tok$type[i] == "name" &&
            tolower(tok$value[i]) %in% c("in", "cm")
        ) {
          val <- paste0(format(val), tolower(tok$value[i]))
          i <- i + 1L
        }
      }
      if (!full %in% gs_option_values) {
        unknown[i] <- o
        next
      }
      seen(full)
      args[[full]] <- val
    } else {
      base <- if (startsWith(o, "no") && substring(o, 3L) %in% gs_option_flags) substring(o, 3L)
      if (!is.null(base)) {
        seen(base)
        args[[base]] <- FALSE
      } else if (o %in% gs_option_flags) {
        seen(o)
        args[[o]] <- TRUE
      } else {
        unknown[i] <- o
      }
    }
  }
  list(
    args = args,
    unknown = unknown[!is.na(unknown)],
    repeated = repeated[!is.na(repeated)]
  )
}

# ---- TITLE / FOOTNOTE ----------------------------------------------------------

#' @rdname sas_global_verbs
#' @export
sas_title <- function(
  session,
  text = NULL,
  n = 1L,
  .resolve = TRUE,
  .sas_src = NULL,
  .echo = TRUE
) {
  gs_titled(session, "title", text, n, .resolve, .sas_src, .echo)
}

#' @rdname sas_global_verbs
#' @export
sas_footnote <- function(
  session,
  text = NULL,
  n = 1L,
  .resolve = TRUE,
  .sas_src = NULL,
  .echo = TRUE
) {
  gs_titled(session, "footnote", text, n, .resolve, .sas_src, .echo)
}

gs_titled <- function(session, what, text, n, .resolve, .sas_src, .echo = TRUE) {
  stmt <- gs_titled_stmt(what, text, n, .resolve)
  gs_submit(session, stmt, .sas_src, paste0("sas_", what), macro = TRUE, .echo = .echo)
}

# The TITLE / FOOTNOTE statement of the arguments.
gs_titled_stmt <- function(what, text, n, .resolve) {
  fn <- paste0("sas_", what)
  key <- paste0(what, if (n != 1L) as.integer(n))
  if (!rlang::is_scalar_integerish(n) || is.na(n) || n < 1 || n > 10) {
    rlang::abort(
      paste0("`n` of `", fn, "()` must be a whole number from 1 to 10."),
      class = "sasonr_error"
    )
  }
  if (!rlang::is_bool(.resolve)) {
    rlang::abort("`.resolve` must be TRUE or FALSE.", class = "sasonr_error")
  }
  text <- if (!is.null(text)) unclass(text)
  if (!is.null(text) && (!is.character(text) || !length(text) || anyNA(text))) {
    rlang::abort(
      paste0("`text` of `", fn, "()` must be a character vector or NULL."),
      class = "sasonr_error"
    )
  }
  if (is.null(text)) {
    # no quoted string: TITLE; / FOOTNOTE; cancels the line
    return(paste0(key, ";"))
  }
  just <- names(text) %||% rep("", length(text))
  just[is.na(just)] <- ""
  ok <- tolower(just) %in% c("", "left", "right", "center", "l", "r", "c")
  if (!all(ok)) {
    rlang::abort(
      paste0("The names of `text` of `", fn, "()` must be `left`, `right`, `center` or empty."),
      class = "sasonr_error"
    )
  }
  pieces <- paste0(
    ifelse(nzchar(just), paste0("j=", tolower(just), " "), ""),
    gs_quote(text, single = !.resolve)
  )
  paste0(key, if (length(text)) " ", paste(pieces, collapse = " "), ";")
}

# The arguments of TITLE / FOOTNOTE statement `stext` (resolved text, one
# statement): list(what, n, text, resolve), or NULL when the statement has
# options other than J= (kept as SAS text).
gs_title_args <- function(stext) {
  st <- tryCatch(sas_parse(stext)$steps, error = function(e) NULL)
  if (length(st) != 1L || !st[[1]]$kind %in% c("title", "footnote")) {
    return(NULL)
  }
  st <- st[[1]]
  tok <- sas_lex(stext)
  names_in <- tolower(tok$value[tok$type == "name"][-1L])
  if (any(names_in %in% c(title_flag_opts, title_value_opts) & !names_in %in% c("j", "justify"))) {
    return(NULL)
  }
  if (isTRUE(st$segs$other)) {
    return(NULL)
  }
  strs <- tok$type %in% c("str", "str_macro")
  text <- if (any(strs)) {
    just <- st$segs$just
    if (all(is.na(just)) && length(just) == 1L) {
      st$segs$text
    } else {
      nm <- c(l = "left", r = "right", c = "center")[just]
      nm[is.na(nm)] <- ""
      stats::setNames(st$segs$text, unname(nm))
    }
  }
  # single-quoted text, and text that would resolve again (it was resolved
  # when the program was translated), is kept as written
  lines <- strsplit(stext, "\n", fixed = TRUE)[[1]]
  q <- substr(lines[tok$line[strs]], tok$col[strs], tok$col[strs])
  resolve <- !any(q == "'") && !any(grepl("[&%]", text))
  list(what = st$kind, n = st$level, text = text, resolve = resolve)
}

# ---- LIBNAME -------------------------------------------------------------------

#' @rdname sas_global_verbs
#' @export
sas_libname <- function(session, libref, path, engine = NULL, access = NULL, .sas_src = NULL) {
  stmt <- gs_libname_stmt(libref, path, engine, access)
  gs_submit(session, stmt, .sas_src, "sas_libname")
}

gs_libname_stmt <- function(libref, path, engine, access) {
  if (!rlang::is_string(libref) || !rlang::is_string(path)) {
    rlang::abort("`libref` and `path` must be strings.", class = "sasonr_error")
  }
  if (
    !is.null(engine) && !(rlang::is_string(engine) && tolower(engine) %in% c("xport", "base", "v9"))
  ) {
    rlang::abort("`engine` must be NULL, \"xport\", \"base\" or \"v9\".", class = "sasonr_error")
  }
  if (!is.null(access) && !identical(tolower(access), "readonly")) {
    rlang::abort("`access` must be NULL or \"readonly\".", class = "sasonr_error")
  }
  paste0(
    "libname ",
    libref,
    if (!is.null(engine)) paste0(" ", tolower(engine)),
    " ",
    gs_quote(path, single = TRUE),
    if (!is.null(access)) " access=readonly",
    ";"
  )
}

# The arguments of LIBNAME statement `stext`: list(libref, path, engine,
# access), or NULL for other forms (CLEAR, other options: SAS text).
gs_libname_args <- function(stext) {
  tok <- tryCatch(sas_lex(stext), error = function(e) NULL)
  if (is.null(tok)) {
    return(NULL)
  }
  ty <- tok$type
  low <- tolower(tok$value)
  k <- 3L
  if (length(ty) < 4L || ty[2] != "name") {
    return(NULL)
  }
  engine <- NULL
  if (ty[k] == "name") {
    if (!low[k] %in% c("xport", "base", "v9")) {
      return(NULL)
    }
    engine <- low[k]
    k <- k + 1L
  }
  if (!ty[k] %in% c("str", "str_macro")) {
    return(NULL)
  }
  path <- tok$value[k]
  k <- k + 1L
  access <- NULL
  if (
    k + 2L <= length(ty) && low[k] == "access" && low[k + 1L] == "=" && low[k + 2L] == "readonly"
  ) {
    access <- "readonly"
    k <- k + 3L
  }
  if (k != length(ty) || ty[k] != "semi") {
    return(NULL)
  }
  list(libref = low[2], path = path, engine = engine, access = access)
}

# ---- shared --------------------------------------------------------------------

# `x` as SAS quoted strings (quotes doubled).
gs_quote <- function(x, single) {
  q <- if (single) "'" else "\""
  paste0(q, gsub(q, strrep(q, 2L), x, fixed = TRUE), q)
}

# Run statement `stmt` built from the arguments of verb `fn`, or the
# statement of `.sas_src` when given (its text gives the source echo); the
# two must parse to the same statement.
gs_submit <- function(session, stmt, .sas_src, fn, macro = FALSE, .echo = TRUE) {
  if (is.null(.sas_src)) {
    return(script_submit(session, stmt, 1L, macro = macro, echo = .echo))
  }
  .sas_src <- script_src_checked(.sas_src)
  if (!isTRUE(.sas_src$macro) && !identical(gs_norm(stmt), gs_norm(.sas_src$text))) {
    rlang::abort(
      c(
        paste0(
          "The arguments of `",
          fn,
          "()` differ from its `.sas_src` (line ",
          .sas_src$lines[1],
          ")."
        ),
        i = "Change both, or drop `.sas_src` to run the arguments."
      ),
      class = "sasonr_error"
    )
  }
  script_submit(
    session,
    .sas_src$text,
    .sas_src$lines[1],
    macro = isTRUE(.sas_src$macro),
    echo = .echo,
    src = .sas_src
  )
}

# The parsed statement of `text` without its places, the option names in
# full: what two texts of the same statement share.
gs_norm <- function(text) {
  st <- tryCatch(sas_parse(text)$steps, error = function(e) e)
  if (inherits(st, "error")) {
    return(conditionMessage(st))
  }
  lapply(st, function(s) {
    s$line <- NULL
    s$end_line <- NULL
    s$span <- NULL
    s$col <- NULL
    if (!is.null(s$opts)) {
      o <- s$opts
      hit <- o %in% names(gs_option_alias)
      o[hit] <- gs_option_alias[o[hit]]
      s$opts <- unname(o)
    }
    s
  })
}

# ---- the translator ------------------------------------------------------------

# The verb call of global statement `st` (script_stmts()) of a script node,
# or NULL (the statement stays SAS text: sas_global()).  `src`: the
# `.sas_src` call (NULL without the log).
gs_call <- function(st, stext, src) {
  r <- gs_call_of(st, stext, src)
  # admitted only when the arguments give the same statement as the text
  if (is.null(r) || !identical(gs_norm(r$stmt), gs_norm(stext))) {
    return(NULL)
  }
  r$lang
}

gs_call_of <- function(st, stext, src) {
  key <- st$key
  if (key %in% c("options", "option")) {
    a <- gs_options_args(stext)
    if (is.null(a) || length(a$unknown) || length(a$repeated) || !length(a$args)) {
      return(NULL)
    }
    stmt <- tryCatch(paste0("options ", gs_options_text(a$args), ";"), error = function(e) NULL)
    lang <- rlang::call2("sas_options", quote(s), !!!lapply(a$args, gs_lit), .sas_src = src)
    return(if (!is.null(stmt)) list(lang = lang, stmt = stmt))
  }
  if (grepl("^(title|footnote)([1-9]|10)?$", key)) {
    a <- gs_title_args(stext)
    if (is.null(a)) {
      return(NULL)
    }
    args <- list()
    if (!is.null(a$text)) {
      args$text <- gs_lit(a$text)
    }
    if (a$n != 1L) {
      args$n <- as.integer(a$n)
    }
    if (!a$resolve) {
      args$.resolve <- FALSE
    }
    stmt <- tryCatch(gs_titled_stmt(a$what, a$text, a$n, a$resolve), error = function(e) NULL)
    lang <- rlang::call2(paste0("sas_", a$what), quote(s), !!!unname_first(args), .sas_src = src)
    return(if (!is.null(stmt)) list(lang = lang, stmt = stmt))
  }
  if (key == "libname") {
    a <- gs_libname_args(stext)
    if (is.null(a)) {
      return(NULL)
    }
    stmt <- tryCatch(gs_libname_stmt(a$libref, a$path, a$engine, a$access), error = function(e) {
      NULL
    })
    lang <- rlang::call2(
      "sas_libname",
      quote(s),
      a$libref,
      gs_lit(a$path),
      !!!Filter(Negate(is.null), list(engine = a$engine, access = a$access)),
      .sas_src = src
    )
    return(if (!is.null(stmt)) list(lang = lang, stmt = stmt))
  }
  NULL
}

# `text = ` is written as the first, unnamed argument
unname_first <- function(args) {
  if (length(args) && identical(names(args)[1], "text")) {
    names(args)[1] <- ""
  }
  args
}

# An R literal for value `v` of a call: strings with `"` or `\` as raw
# strings, a named vector as a c() call.
gs_lit <- function(v) {
  if (!is.character(v)) {
    return(v)
  }
  one <- function(x) if (grepl("[\"\\\\]", x)) structure(x, class = "cg_raw") else x
  if (length(v) == 1L && is.null(names(v))) {
    return(one(v))
  }
  rlang::call2("c", !!!stats::setNames(lapply(unname(v), one), names(v) %||% rep("", length(v))))
}

# The gap record of a node kept as SAS text: list(kind, name).
gs_gap_of_global <- function(st, stext) {
  key <- if (length(st)) st[[1]]$key else ""
  if (length(st) != 1L) {
    return(list(kind = "statement", name = "several statements"))
  }
  if (key %in% c("options", "option")) {
    a <- gs_options_args(stext)
    if (!is.null(a) && length(a$unknown)) {
      return(list(kind = "option", name = toupper(a$unknown[1])))
    }
    if (!is.null(a) && length(a$repeated)) {
      return(list(kind = "option", name = "an option given twice"))
    }
    return(list(kind = "statement", name = "OPTIONS"))
  }
  if (grepl("^(title|footnote)([1-9]|10)?$", key)) {
    return(list(
      kind = "statement option",
      name = paste(toupper(sub("[0-9]+$", "", key)), "options")
    ))
  }
  if (key == "libname") {
    return(list(kind = "statement option", name = "LIBNAME options"))
  }
  list(kind = "statement", name = toupper(key))
}

# The gap table of script `x` (script_ir()): one row per node whose code is
# SAS text: kind, name and first SAS line.
script_gaps <- function(x) {
  rows <- lapply(x, function(nd) {
    g <- script_node_gap(nd)
    if (is.null(g)) {
      return(NULL)
    }
    list(kind = g$kind, name = g$name, line = min(nd$sas_lines))
  })
  rows <- Filter(Negate(is.null), rows)
  data.frame(
    kind = vapply(rows, `[[`, "", "kind"),
    name = vapply(rows, `[[`, "", "name"),
    line = vapply(rows, function(r) as.integer(r$line), 1L),
    stringsAsFactors = FALSE
  )
}

# The gap record of script node `node` when its
# code is SAS text (sas_global(), sas_deferred()): list(kind, name), else NULL.
script_node_gap <- function(node) {
  lang <- node$lang
  if (!is.call(lang)) {
    return(NULL)
  }
  fn <- as.character(lang[[1]])
  if (identical(fn, "sas_global")) {
    return(gs_gap_of_global(script_stmts(node$sas), node$sas))
  }
  if (!identical(fn, "sas_deferred")) {
    return(NULL)
  }
  if (identical(node$verb, "proc")) {
    return(list(kind = "proc", name = sub(" runs in the session$", "", node$why %||% "PROC")))
  }
  if (identical(node$verb, "sas_proc_sql")) {
    return(list(kind = "proc", name = "PROC SQL options"))
  }
  if (identical(node$why, "macro statements in open code")) {
    w <- regmatches(node$sas, regexpr("%[A-Za-z_]+", node$sas))
    return(list(kind = "macro", name = if (length(w)) toupper(w) else "macro code"))
  }
  list(kind = "deferred", name = node$why %||% "deferred")
}
