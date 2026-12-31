# The procedure form of PROC FORMAT (spec 12 section 4, step 4): the VALUE,
# INVALUE and PICTURE statements in, a format catalog out, no session.  The
# definitions are those of the program path: the statements are parsed by
# the parser of PROC FORMAT (parse_proc_format_stmt()) and turned into
# catalog entries by format_def_value(), the entries a session holds after
# the step.  The step form `sas_proc_step(s, sas_proc_format(...))` runs the
# step of the program in the session (sas_proc_step(), proc_step_submit()).

#' Options of the PROC FORMAT statement
#'
#' Builds the `options` argument of [sas_proc_format()]: one argument per
#' option of the PROC FORMAT statement that sasonr accepts. A plain list
#' (`options = list(library = "work")`) is accepted too and checked by the
#' same rules. CNTLIN= and CNTLOUT= are not implemented: given to
#' [sas_proc_format()] they stop with an "unsupported" error.
#'
#' @param library The catalog the formats are written to: only `"work"`
#'   (the default); any other library stops with an "unsupported" error.
#' @param maxlablen,maxselen The longest label and the longest range value
#'   that the FMTLIB listing prints. They change nothing else.
#' @param nofmtlib No FMTLIB listing (the default).
#' @param fmtlib The FMTLIB listing of the catalog: not implemented, it stops
#'   with an "unsupported" error.
#' @return A `sasonr_proc_options` object: the options given, in the order
#'   given (switches that are `FALSE` and values that are `NULL` left out).
#' @examples
#' sas_format_options(library = "work")
#' sas_proc_format(
#'   options = sas_format_options(library = "work"),
#'   value = "yn 1 = 'Yes' 0 = 'No'"
#' )
#' @export
sas_format_options <- function(
  library = NULL,
  maxlablen = NULL,
  maxselen = NULL,
  nofmtlib = FALSE,
  fmtlib = FALSE
) {
  nms <- proc_options_names(sys.call(), names(formals(sys.function())))
  proc_options_new("format", mget(nms, envir = environment()))
}

#' PROC FORMAT
#'
#' The procedure form of PROC FORMAT: user formats and informats defined
#' without a session. The result is a format catalog (a
#' `sasonr_format_catalog`) that the other procedures read through their
#' settings: `.settings = sas_settings(formats = catalog)`.
#'
#' Each VALUE, INVALUE or PICTURE statement is one argument, named by its
#' keyword, with the text of the statement after the keyword:
#'
#' * `value = "$sexf 'F' = 'Female' 'M' = 'Male'"`;
#' * `invalue = "yn 'Y' = 1 'N' = 0"`;
#' * `picture = "pct low - high = '009.9%'"`.
#'
#' The statements come in the order of the step; a keyword may be given
#' several times. A format defined twice keeps its last definition.
#'
#' In a session the same call runs as a step inside [sas_proc_step()]: the
#' formats go into the format catalog of the session, as with a PROC FORMAT
#' step of a program, and the later steps of the session use them. Inside
#' `sas_proc_step()` the call is not run as written, and it takes no
#' `.settings`.
#'
#' Not implemented, so they stop with an "unsupported" error: the FMTLIB
#' listing, a library other than WORK, CNTLIN= and CNTLOUT=, the SELECT and
#' EXCLUDE statements (an unknown argument), and the format options other
#' than DEFAULT= (MULTILABEL, NOTSORTED, MIN=, MAX=, FUZZ=, JUST, UPCASE).
#'
#' @param ... The statements: arguments named `value`, `invalue` or
#'   `picture`, each one string with the text of the statement after its
#'   keyword. A text held in a variable is injected with `!!`
#'   (`value = !!txt`); a variable name alone is an error. The text is not
#'   given to the macro processor: a macro reference (`&name`, `%name`)
#'   outside single-quoted strings stops with an "unsupported" error.
#' @param options The options of the PROC FORMAT statement:
#'   [sas_format_options()], or a list of them.
#' @param .settings The settings the definitions read: a nested format with
#'   no width takes its default width from a format of
#'   `sas_settings(formats = )`.
#' @return A `sasonr_format_catalog`: a named list of format definitions,
#'   keyed `"value:name"`, `"value:$name"` (character formats; PICTURE
#'   formats are numeric VALUE formats) and `"invalue:name"`. Printing it
#'   lists the formats with their type and number of ranges. Catalogs combine
#'   with `c()`, a later definition of a format replacing an earlier one;
#'   the formats of a session join with `c(sas_proc_format(),
#'   session_settings(s)@formats, catalog)` (a catalog first).
#' @seealso [sas_settings()] to give the catalog to a procedure,
#'   [sas_proc_step()] for the step in a session.
#' @examples
#' fmts <- sas_proc_format(
#'   value = "agegrp low -< 18 = 'Child' 18 -< 65 = 'Adult' 65 - high = 'Senior'",
#'   value = "$sexf 'F' = 'Female' 'M' = 'Male'"
#' )
#' fmts
#' # the catalog in the settings of a procedure
#' pts <- data.frame(sex = c("F", "M"), age = c(12, 40))
#' pts |>
#'   sas_proc_print(
#'     options = sas_print_options(noobs = TRUE),
#'     format = c(sex = "$sexf.", age = "agegrp."),
#'     .settings = sas_settings(formats = fmts)
#'   )
#' # the step in a session
#' s <- sas_session()
#' s |> sas_proc_step(sas_proc_format(value = "yn 1 = 'Yes' 0 = 'No'"))
#' invisible(sas_run("data a; length t $ 3; t = put(1, yn.); run;", session = s))
#' sas_work(s)$a
#' sas_session_close(s)
#' @export
sas_proc_format <- function(..., options = NULL, .settings = sas_settings()) {
  stmts <- rlang::enexprs(...)
  format_form_check(stmts, parent.frame())
  if (!S7::S7_inherits(.settings, sas_settings)) {
    rlang::abort("`.settings` must come from `sas_settings()`.", class = "sasonr_error")
  }
  step <- format_form_ir(stmts, options, 1L)
  defs <- with_fmt_catalog(.settings@formats, lapply(step$defs, format_def_value))
  out <- list()
  for (d in defs) {
    out <- format_catalog_put(out, d)
  }
  new_sasonr_format_catalog(out)
}

# The arguments of a call of sas_proc_format() other than `options` and
# `.settings` (expressions): only named statements.  CNTLIN= and CNTLOUT=
# fail loud as in the PROC statement (parse_format_options()); a session as
# the first argument is the step form of before.
format_form_check <- function(stmts, env) {
  nms <- names(stmts) %||% rep("", length(stmts))
  if (any(!nzchar(nms))) {
    first <- tryCatch(
      rlang::eval_tidy(stmts[[which(!nzchar(nms))[1]]], env = env),
      error = function(e) NULL
    )
    if (inherits(first, "SasSession")) {
      rlang::abort(
        c(
          "`sas_proc_format()` takes no session.",
          i = "For the step in a session use `s |> sas_proc_step(sas_proc_format(...))`."
        ),
        class = "sasonr_error"
      )
    }
    rlang::abort(
      "Every argument of `sas_proc_format()` must be named (`value`, `invalue`, `picture`).",
      class = "sasonr_error"
    )
  }
  for (k in intersect(nms, c("cntlin", "cntlout"))) {
    abort_unsupported(paste0("PROC FORMAT ", toupper(k), "="), 1L)
  }
  if (".sas_src" %in% nms) {
    rlang::abort(
      "`.sas_src` is an argument of `sas_proc_step()`, not of `sas_proc_format()`.",
      class = "sasonr_error"
    )
  }
  opt <- intersect(nms, names(proc_option_types$format))
  if (length(opt)) {
    rlang::abort(
      c(
        paste0(
          "`",
          opt[1],
          "` is an option of the PROC statement, not an argument of `sas_proc_format()`."
        ),
        i = paste0("Give it in `options = sas_format_options(", opt[1], " = ...)`.")
      ),
      class = "sasonr_error"
    )
  }
  bad <- setdiff(nms, proc_api_spec$format$stmts)
  if (length(bad)) {
    rlang::abort(
      paste0("Unknown argument of `sas_proc_format()`: `", bad[1], "`."),
      class = "sasonr_error"
    )
  }
  # each statement is one string (a symbol would be read as the format name)
  for (i in seq_along(stmts)) {
    e <- stmts[[i]]
    if (!rlang::is_string(e) || is.na(e)) {
      hint <- if (is.symbol(e)) {
        paste0("For a text held in a variable use `", nms[i], " = !!", as.character(e), "`.")
      } else {
        paste0("Build the text first and inject it: `", nms[i], " = !!txt`.")
      }
      rlang::abort(
        c(
          paste0(
            "`",
            nms[i],
            "` of `sas_proc_format()` takes the text of the statement as one string."
          ),
          i = hint
        ),
        class = "sasonr_error"
      )
    }
    if (format_text_has_macro(e)) {
      abort_unsupported(
        paste0(
          "a macro reference in `",
          nms[i],
          "` of `sas_proc_format()` (the procedure form does not resolve macro references)"
        ),
        1L
      )
    }
  }
  invisible()
}

# Whether the text of a statement holds a macro trigger (`&name`, `%name`)
# outside single-quoted strings: the lexer marks them (macro variable and
# macro tokens, double-quoted strings with a trigger).
format_text_has_macro <- function(text) {
  tok <- tryCatch(sas_lex(text), error = function(e) NULL)
  !is.null(tok) && any(tok$type %in% c("str_macro", "macro_var", "macro"))
}

# The step IR of a call of sas_proc_format(): `stmts` the statements
# (expressions), `options` the options argument (evaluated).
format_form_ir <- function(stmts, options, line) {
  ir <- proc_ir_of_args("format", proc_options_list("format", options), stmts, line)
  # the text of each statement (the source echo of a step without `.sas_src`,
  # proc_step_text())
  for (i in seq_along(ir$defs)) {
    ir$defs[[i]]$text <- proc_stmt_arg_text(stmts[[i]], names(stmts)[i])
  }
  ir
}

# The step form: the step IR of a PROC FORMAT call inside sas_proc_step(),
# which runs it in the session as the step of a program.
format_form_step_ir <- function(expr, env, line) {
  args <- rlang::call_args(expr)
  nms <- names(args) %||% rep("", length(args))
  if (".settings" %in% nms) {
    rlang::abort(
      "`.settings` of `sas_proc_format()` is given by `sas_proc_step()` (the settings of the session).",
      class = "sasonr_error"
    )
  }
  if (sum(nms == "options") > 1L) {
    rlang::abort("`options` is given twice.", class = "sasonr_error")
  }
  stmts <- args[nms != "options"]
  format_form_check(stmts, env)
  options <- if ("options" %in% nms) rlang::eval_tidy(args$options, env = env)
  format_form_ir(stmts, options, line)
}

# The IR of the inner call of `sas_proc_step(s, sas_proc_format(...))` as
# sas_script() writes it (proc_ir_of_call()).
format_form_ir_of_call <- function(inner, line) {
  args <- rlang::call_args(inner)
  nms <- names(args) %||% rep("", length(args))
  options <- if ("options" %in% nms) eval(args$options, asNamespace("sasonr"))
  format_form_ir(args[nms != "options"], options, line)
}

# A catalog with definition `d` (format_def_value()) put in, replacing a
# definition of the same key.
format_catalog_put <- function(cat, d) {
  key <- paste0(d$kind, ":", if (d$char) "$", d$name)
  cat[[key]] <- NULL
  cat[key] <- list(d)
  cat
}

new_sasonr_format_catalog <- function(x = list()) {
  validate_sasonr_format_catalog(structure(x, class = c("sasonr_format_catalog", "list")))
}

validate_sasonr_format_catalog <- function(x) {
  v <- unclass(x)
  if (length(v) && (is.null(names(v)) || any(!nzchar(names(v))) || anyDuplicated(names(v)))) {
    rlang::abort(
      "A format catalog is a list of definitions with unique names.",
      class = "sasonr_internal_error"
    )
  }
  if (!all(grepl("^(value|invalue):", names(v))) || !all(vapply(v, is.list, NA))) {
    rlang::abort(
      "A format catalog holds definitions keyed value: or invalue:.",
      class = "sasonr_internal_error"
    )
  }
  x
}

#' @export
c.sasonr_format_catalog <- function(...) {
  out <- list()
  for (x in list(...)) {
    if (is.null(x)) {
      next
    }
    # a catalog, or the formats of a settings object (session_settings(s)@formats)
    if (!inherits(x, "sasonr_format_catalog") && !format_defs_ok(x)) {
      rlang::abort(
        c(
          "`c()` combines format catalogs of `sas_proc_format()` and the formats of `sas_settings()`.",
          i = "Start with a catalog: `c(sas_proc_format(), session_settings(s)@formats, catalog)`."
        ),
        class = "sasonr_error"
      )
    }
    for (d in unclass(x)) {
      out <- format_catalog_put(out, d)
    }
  }
  new_sasonr_format_catalog(out)
}

# Whether `x` is a plain list of format definitions keyed as a catalog.
format_defs_ok <- function(x) {
  if (!is.list(x) || is.object(x)) {
    return(FALSE)
  }
  if (!length(x)) {
    return(TRUE)
  }
  nms <- names(x)
  !is.null(nms) &&
    all(grepl("^(value|invalue):", nms)) &&
    all(vapply(
      seq_along(x),
      function(i) {
        d <- x[[i]]
        is.list(d) &&
          rlang::is_string(d$kind) &&
          rlang::is_string(d$name) &&
          rlang::is_bool(d$char) &&
          identical(nms[i], paste0(d$kind, ":", if (d$char) "$", d$name))
      },
      NA
    ))
}

#' @export
format.sasonr_format_catalog <- function(x, ...) {
  v <- unclass(x)
  n <- length(v)
  head <- paste0(
    "<sasonr format catalog: ",
    if (n == 0L) "no formats" else paste0(n, if (n == 1L) " format" else " formats"),
    ">"
  )
  if (n == 0L) {
    return(head)
  }
  name <- vapply(v, function(d) toupper(paste0(if (d$char) "$", d$name)), "")
  kind <- vapply(
    v,
    function(d) {
      pic <- isTRUE(d$picture) || any(vapply(d$entries, function(e) !is.null(e$picture), NA))
      if (pic) "PICTURE" else toupper(d$kind)
    },
    ""
  )
  type <- ifelse(vapply(v, function(d) isTRUE(d$char), NA), "character", "numeric")
  nr <- vapply(v, function(d) length(d$entries), 1L)
  ranges <- paste(nr, ifelse(nr == 1L, "range", "ranges"))
  c(
    head,
    paste0(
      "  ",
      formatC(name, width = -max(nchar(name)), flag = "-"),
      "  ",
      formatC(kind, width = -7L, flag = "-"),
      "  ",
      formatC(type, width = -9L, flag = "-"),
      "  ",
      ranges
    )
  )
}

#' @export
print.sasonr_format_catalog <- function(x, ...) {
  cat(format(x, ...), sep = "\n")
  invisible(x)
}
