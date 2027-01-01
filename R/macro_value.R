# Values of macro variables read by the R code of a script (spec 20, D12/Q3).
#
# sas_translate() cannot resolve a reference to a macro variable whose value
# is set while the program runs (SELECT ... INTO :).  Where the reference is a
# value of an ARRAY initial value list or of an IN list, the script reads the
# value when the step runs (script_rt_probe.R).

#' Read the value of a macro variable as numbers
#'
#' In a script written by [sas_script()] for [sas_translate()], a DATA step
#' that uses a macro variable set by `SELECT ... INTO :` in an earlier step
#' reads its value when the step runs. `sas_macro_symget_num()` gives the numeric
#' constants the value resolves to, as the step's SAS text reads them in an
#' ARRAY initial value list or an IN list.
#'
#' * The value is read from the session of the running step.
#' * It must be a list of numeric constants, separated by blanks or commas,
#'   each with an optional sign. Anything else stops with an
#'   "unsupported" error: the translated step assumed numbers.
#' * `n` is the number of constants the translated step assumed for the
#'   reference (one per element of an ARRAY initial value list); another
#'   number of constants stops with an "unsupported" error.
#'
#' @param name The name of the macro variable.
#' @param n The number of constants the value must hold, or `NULL` for any
#'   number (an IN list).
#' @return A double vector.
#' @examples
#' s <- sas_session()
#' s |> sas_deferred(.sas_src = sas_src(1L, "%let bign = 86, 84;"))
#' s |>
#'   sas_data_step(
#'     "a",
#'     \(work) {
#'       work$a <- data.frame(x = sas_macro_symget_num("bign"))
#'     },
#'     .sas_src = sas_src(2L, "data a; do x = &bign; output; end; run;", macro = TRUE)
#'   )
#' sas_work(s)$a$x
#' # 86 84
#' @export
sas_macro_symget_num <- function(name, n = NULL) {
  txt <- mv_value_text(name)
  tok <- tryCatch(sas_lex(txt), error = function(e) NULL)
  bad <- function() {
    abort_unsupported(paste0(
      "the value of macro variable ",
      toupper(name),
      " read as numbers by a translated step (",
      encodeString(txt, quote = "\""),
      ") is not ",
      if (is.null(n)) {
        "a list of numeric constants"
      } else if (n == 1L) {
        "one numeric constant"
      } else {
        paste(n, "numeric constants")
      }
    ))
  }
  if (is.null(tok)) {
    bad()
  }
  type <- tok$type
  val <- tok$value
  m <- nrow(tok)
  out <- double(m)
  j <- 0L
  k <- 1L
  while (k <= m) {
    if (type[k] == "comma") {
      k <- k + 1L
      next
    }
    sign <- 1
    if (type[k] == "op" && val[k] %in% c("+", "-") && k < m && type[k + 1L] == "num") {
      sign <- if (val[k] == "-") -1 else 1
      k <- k + 1L
    }
    v <- if (type[k] == "num") suppressWarnings(as.numeric(val[k])) else NA_real_
    if (is.na(v) || !is.finite(v)) {
      bad()
    }
    j <- j + 1L
    out[j] <- sign * v
    k <- k + 1L
  }
  if (!j || (!is.null(n) && j != n)) {
    bad()
  }
  out[seq_len(j)]
}

#' Read the value of a macro variable as text
#'
#' In a script written by [sas_script()] for [sas_translate()], a DATA step
#' whose double-quoted string holds a reference to a macro variable set by
#' `SELECT ... INTO :` in an earlier step builds the string when the step
#' runs: `paste0("Placebo (N=", sas_macro_symget("n1"), ")")` for
#' `"Placebo (N=&n1)"`.
#'
#' * The value is read from the session of the running step, as the macro
#'   processor puts it into the string: with its leading and trailing blanks,
#'   without macro quoting.
#' * A value with a double quotation mark or a macro reference or call in it
#'   stops with an "unsupported" error.
#'
#' @param name The name of the macro variable.
#' @return A string.
#' @examples
#' s <- sas_session()
#' s |> sas_deferred(.sas_src = sas_src(1L, "%let n1 = 86;"))
#' s |>
#'   sas_data_step(
#'     "a",
#'     \(work) {
#'       work$a <- data.frame(label = paste0("Placebo (N=", sas_macro_symget("n1"), ")"))
#'     },
#'     .sas_src = sas_src(2L, "data a; label = \"Placebo (N=&n1)\"; run;", macro = TRUE)
#'   )
#' sas_work(s)$a$label
#' # Placebo (N=86)
#' @export
sas_macro_symget <- function(name) {
  txt <- mv_value_text(name, "sas_macro_symget")
  if (grepl("\"", txt, fixed = TRUE)) {
    abort_unsupported(paste0(
      "a translated step whose string reads macro variable ",
      toupper(name),
      " with a double quotation mark in its value"
    ))
  }
  txt
}

# The text that a reference to macro variable `name` resolves to in the
# running session: its value without macro quoting; a value that the macro
# processor would scan again (a macro trigger in it) fails loud.
mv_value_text <- function(name, fn = "sas_macro_symget_num") {
  if (!rlang::is_string(name) || !mv_valid_name(name)) {
    rlang::abort("`name` must be the name of a macro variable.", class = "sasonr_error")
  }
  s <- sas_rt_active()
  if (is.null(s)) {
    rlang::abort(
      paste0("`", fn, "()` reads a macro variable of the session of a running step."),
      class = "sasonr_error"
    )
  }
  ms <- mac_session_live(s)
  if (is.null(ms)) {
    tmp_mp <- MacroProcessor$new(symtab = s$symtab, macros = s$macros)
    ms <- tmp_mp$live
  }
  v <- mv_get(ms, tolower(name))
  if (is.null(v)) {
    abort_unsupported(paste0(
      "a translated step that reads macro variable ",
      toupper(name),
      ", which does not exist"
    ))
  }
  if (grepl("[&%][A-Za-z_&]", v)) {
    abort_unsupported(paste0(
      "a translated step that reads macro variable ",
      toupper(name),
      " whose value holds a macro reference or call"
    ))
  }
  mq_unmask(v)
}

# `src` (sas_src()) with its text as the macro processor resolves it now
# (sas_src(macro = TRUE)): for the checks of the step's text; the step itself
# is resolved again when it is submitted (script_submit()).
sas_src_resolved <- function(session, src) {
  if (!isTRUE(src$macro)) {
    return(src)
  }
  ms <- mac_session_live(session)
  tmp_mp <- NULL
  if (is.null(ms)) {
    tmp_mp <- MacroProcessor$new(symtab = session$symtab, macros = session$macros)
    ms <- tmp_mp$live
  }
  old <- options(sasonr.symbolgen = FALSE)
  on.exit(options(old), add = TRUE)
  sink <- str_sink()
  mp_scan(mp_src(src$text), ms, sink, mode = "code")
  src$text <- mq_unmask(sink_text(sink))
  if (!is.null(tmp_mp)) {
    vals <- tmp_mp$sync()
    session$symtab <- vals$symtab
    session$macros <- vals$macros
  }
  src
}

# Whether `src` (sas_src(macro = TRUE)) holds macro code other than
# references to macro variables (a macro call, a macro statement): resolving
# it runs that code, so it is resolved only once, when the step runs.
sas_src_calls_macro <- function(src) {
  if (!isTRUE(src$macro) || !grepl("%", src$text, fixed = TRUE)) {
    return(FALSE)
  }
  toks <- tryCatch(lex_tokens(src$text), error = function(e) NULL)
  is.null(toks) || any(toks$type == "macro")
}

# A `.sas_src` without `macro = TRUE` is the text after macro resolution: a
# macro reference or call left in it outside quoted strings (and, in a
# double-quoted string, a reference to a macro variable or a call of a macro
# the session defines, which the macro processor would resolve) says the text
# needs `macro = TRUE`.  Without this check the step would run the unresolved
# text: a syntax ERROR, syntax-check mode and an empty output data set, while
# the function of the step is never used.  A text the lexer rejects is left to
# the step's own messages; sas_step_error() is not checked (its text errors).
sas_src_check_unresolved <- function(session, src) {
  if (is.null(src) || isTRUE(src$macro) || !grepl("[&%]", src$text)) {
    return(invisible())
  }
  toks <- tryCatch(lex_tokens(src$text), error = function(e) NULL)
  if (is.null(toks)) {
    return(invisible())
  }
  bad <- toks$value[toks$type %in% c("macro_var", "macro")]
  quoted <- toks$value[toks$type == "str_macro"]
  if (length(quoted)) {
    st <- session$symtab
    def_names <- names(session$macros@defs)
    refs <- unlist(regmatches(quoted, gregexpr("&+[A-Za-z_][A-Za-z0-9_]*", quoted)))
    known <- vapply(
      sub("^&+", "", refs),
      function(nm) symtab_find(st, tolower(nm)) >= 0L,
      logical(1)
    )
    calls <- unlist(regmatches(quoted, gregexpr("%[A-Za-z_][A-Za-z0-9_]*", quoted)))
    defined <- vapply(
      sub("^%", "", calls),
      function(nm) tolower(nm) %in% def_names,
      logical(1)
    )
    bad <- c(bad, refs[known], calls[defined])
  }
  if (!length(bad)) {
    return(invisible())
  }
  rlang::abort(
    c(
      paste0(
        "The text of `.sas_src` (line ",
        src$lines[1],
        ") holds the unresolved macro reference ",
        paste(unique(bad), collapse = ", "),
        "."
      ),
      i = "Use `sas_src(..., macro = TRUE)` when the macro processor resolves the text when the step runs."
    ),
    class = "sasonr_error"
  )
}
