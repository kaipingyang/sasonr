# Generated code as R language objects (plans/p0_1_slots_cfg.md block 1b-4).
#
# The emitters build language objects; they are executed as they are and
# deparsed once, by cg_render(), for display (sas_translate()). Deparsing
# keeps every value exact (15 digits where they suffice, else 17; keepNA,
# keepInteger), so the displayed
# code parses back to the executed objects. A vectorised pipeline is kept as
# a cg_pipe (its source and stages) and displayed with `|>`; it runs as the
# nested call.

cg_deparse_opts15 <- c("keepNA", "keepInteger", "niceNames", "showAttributes")
cg_deparse_opts <- c(cg_deparse_opts15, "digits17")

#' A pipeline: `target <- src |> stage1 |> stage2 ...`
#'
#' @param src The source expression.
#' @param stages Calls without their first argument: the previous value is
#'   inserted as the first argument.
#' @param target Name of the variable assigned, or NULL.
#' @noRd
cg_pipe <- function(src, stages = list(), target = NULL) {
  structure(list(src = src, stages = stages, target = target), class = "cg_pipe")
}

# The executable form of one element: a cg_pipe becomes the nested call.
cg_lang <- function(x) {
  if (!inherits(x, "cg_pipe")) {
    return(x)
  }
  val <- Reduce(function(acc, st) rlang::call2(st[[1]], acc, !!!as.list(st)[-1]), x$stages, x$src)
  if (is.null(x$target)) val else rlang::call2("<-", cg_target(x$target), val)
}

#' The expression vector that runs the elements
#' @noRd
cg_exec <- function(exprs) as.expression(lapply(exprs, cg_lang))

# 15 significant digits where they give the same object back (readable
# literals), else 17
# deparse() indents by 4 spaces; the generated text uses 2 (a string never
# spans lines: deparse() writes its newlines as \n).
cg_deparse <- function(x, width = 80L, collapse = "\n") {
  # a single string or integer deparses the same with 15 or 17 digits; on one
  # line, without leading blanks, the layout fixes below do not change it, so
  # the parse-back check is skipped (a c() of thousands of DATALINES lines
  # formats each element)
  lines <- deparse(x, width.cutoff = width, backtick = TRUE, control = cg_deparse_opts15)
  if (
    (is.character(x) || is.integer(x)) &&
      length(x) == 1L &&
      is.null(attributes(x)) &&
      length(lines) == 1L &&
      !startsWith(lines, " ")
  ) {
    return(paste(lines, collapse = collapse))
  }
  # the 17-digit text is the same (no constant whose digits differ): nothing
  # to choose, no parse-back check (a deparse() costs less than a parse)
  lines17 <- deparse(x, width.cutoff = width, backtick = TRUE, control = cg_deparse_opts)
  if (!identical(lines17, lines)) {
    back <- tryCatch(rlang::parse_exprs(paste(lines, collapse = "\n")), error = function(e) NULL)
    if (!(length(back) == 1L && identical(back[[1]], x, num.eq = FALSE))) {
      lines <- lines17
    }
  }
  # `}` and `else` on one line
  k <- which(grepl("^ *\\}$", lines[-length(lines)]) & grepl("^ *else\\b", lines[-1L]))
  for (i in rev(k)) {
    lines[i] <- paste0(lines[i], " ", sub("^ +", "", lines[i + 1L]))
    lines <- lines[-(i + 1L)]
  }
  # `if (c) stmt` without braces: deparse() puts stmt on the next line
  k <- which(grepl("^ *(\\} )?(if \\(.*\\)|else) $", lines))
  for (i in rev(k)) {
    if (i < length(lines)) {
      lines[i] <- paste0(lines[i], sub("^ +", "", lines[i + 1L]))
      lines <- lines[-(i + 1L)]
    }
  }
  lead <- nchar(lines) - nchar(sub("^ +", "", lines))
  lines <- paste0(strrep(" ", lead %/% 2L), substring(lines, lead + 1L))
  paste(lines, collapse = collapse)
}

#' The display text of the elements, after the header comment lines
#' @noRd
cg_render <- function(exprs, header = character()) {
  body <- vapply(
    exprs,
    function(x) {
      if (!inherits(x, "cg_pipe")) {
        return(cg_deparse(x))
      }
      parts <- c(cg_deparse(x$src), vapply(x$stages, cg_deparse, ""))
      txt <- paste(parts, collapse = " |>\n  ")
      if (is.null(x$target)) txt else paste(cg_deparse(rlang::sym(x$target)), "<-", txt)
    },
    ""
  )
  paste(c(header, body), collapse = "\n")
}

# Values as language ------------------------------------------------------
#
# A constant embedded in a language object must deparse to text that parses
# back to the same object: a negative number becomes the call -(x), Inf and
# NaN the symbols, a vector a c() call, a list a list() call.

cg_num <- function(x) {
  if (is.na(x) && !is.nan(x)) {
    return(if (is.integer(x)) NA_integer_ else NA_real_)
  }
  if (is.nan(x)) {
    return(rlang::sym("NaN"))
  }
  if (x < 0 || (x == 0 && 1 / x < 0)) {
    return(rlang::call2("-", cg_num(-x)))
  }
  if (is.infinite(x)) {
    return(rlang::sym("Inf"))
  }
  x
}

cg_val <- function(x) {
  if (is.null(x)) {
    return(NULL)
  }
  if (is.list(x)) {
    return(rlang::call2("list", !!!lapply(x, function(v) cg_val(v) %||% quote(NULL))))
  }
  x <- unname(x)
  if (length(x) == 1) {
    return(if (is.numeric(x)) cg_num(x) else x)
  }
  if (length(x) == 0) {
    return(rlang::call2(switch(
      typeof(x),
      character = "character",
      double = "numeric",
      integer = "integer",
      logical = "logical"
    )))
  }
  rlang::call2("c", !!!lapply(x, cg_val))
}

# A call of `fun` ("f" or "pkg::f") with the arguments in `args` (a list,
# names kept; a NULL element is a NULL argument).
cg_call <- function(fun, args = list()) {
  f <- if (grepl("::", fun, fixed = TRUE)) {
    p <- strsplit(fun, "::", fixed = TRUE)[[1]]
    rlang::call2("::", rlang::sym(p[1]), rlang::sym(p[2]))
  } else {
    rlang::sym(fun)
  }
  rlang::call2(f, !!!args)
}

# `.at = c(line, col)`
cg_at <- function(line, col) {
  list(.at = rlang::call2("c", as.integer(line), as.integer(col %||% NA_integer_)))
}

# The text of an expression on one line (the display layouts of the generated code).
# A call longer than deparse()'s widest line is joined without the line
# break's indentation.
cg_text <- function(x) paste(cg_trim(cg_deparse(x, width = 500L, collapse = NULL)), collapse = " ")

# trimws() in linear time: its trailing pattern `[ \t\r\n]+$` is tried at every
# blank, which is quadratic in a line with a long run of blanks (a string
# literal of thousands of blanks); the leading pattern is anchored, and the
# trailing blanks are removed by position.
cg_trim <- function(lines) {
  lines <- sub("^[ \t\r\n]+", "", lines)
  for (i in which(grepl("[ \t\r\n]$", lines))) {
    ch <- strsplit(lines[i], "", fixed = TRUE)[[1]]
    keep <- which(!ch %in% c(" ", "\t", "\r", "\n"))
    lines[i] <- if (length(keep)) paste(ch[seq_len(max(keep))], collapse = "") else ""
  }
  lines
}

# A function literal as parse() gives it (the fourth element, the source
# reference, is NULL).
cg_fn <- function(args, body) rlang::call2("function", as.pairlist(args), body, NULL)

# A piece of generated code: the language object that runs and its display
# text (built from the deparsed parts in the generated layout).
# `lang` runs; `disp` (a cg_pipe, or NULL for `lang` itself) is what the
# display shows, laid out by cg_format() (codegen_format.R).
cgi <- function(lang, text = NULL, disp = NULL) list(lang = lang, disp = disp)

# The display lines of an item, and the code that runs (the same object).
cgi_disp <- function(x) cg_normalize(x$disp %||% x$lang)
cgi_text <- function(x, backend = cg_backend()) {
  cg_raw_expand(paste(cg_emit(backend, x$disp %||% x$lang), collapse = "\n"))
}
cgi_run <- function(x) cg_lang(cgi_disp(x))

# The display text of a translated step is laid out when the step leaves the
# engine for a reader (sas_translate(), the `translation` of a result: see
# result_translation()), never on the path that runs the code: laying out the
# generated code took a third of the time of a small step. Inside the engine a
# step holds `disp` and `header` but no `code` and `items`; step_lay_out()
# adds `code` (first, the header and the items) and `items` (after `header`,
# the text of each element of `disp`), and the `items` of its declared-input
# form: a plain list, as the translation always gave it.
step_lay_out <- function(tr) {
  if (!is.list(tr) || !is.null(tr$items) || is.null(tr$disp) || is.null(tr$header)) {
    return(tr)
  }
  items <- disp_items(tr$disp)
  tr <- list_insert_after(tr, "header", list(items = items))
  if (!is.null(tr$dsform) && is.null(tr$dsform$items)) {
    tr$dsform <- list_insert_after(
      tr$dsform,
      "header",
      list(items = as.list(disp_items(tr$dsform$disp)))
    )
  }
  c(list(code = paste(c(tr$header, items), collapse = "\n")), tr)
}

# The text of each element of a step's `disp` (line width 80, from column 0).
disp_items <- function(disp) {
  be <- cg_backend()
  vapply(disp, function(d) cg_raw_expand(paste(cg_emit(be, d), collapse = "\n")), "")
}

list_insert_after <- function(x, name, new) {
  k <- match(name, names(x))
  c(x[seq_len(k)], new, x[-seq_len(k)])
}

# The translation of a run as its reader gets it: every step laid out
# (step_lay_out()), in the list of steps and in the nodes of the script.
translation_lay_out <- function(tr) {
  raw <- tr$steps
  tr$steps <- lapply(raw, step_lay_out)
  if (!is.null(tr$script$nodes)) {
    # a node holds the same step object as the list of steps (in the same
    # order): it takes that step's layout instead of laying it out again
    j <- 1L
    tr$script$nodes <- lapply(tr$script$nodes, function(nd) {
      if (is.null(nd[["tr"]])) {
        return(nd)
      }
      k <- j
      while (k <= length(raw) && !rlang::is_reference(raw[[k]], nd$tr)) {
        k <- k + 1L
      }
      if (k <= length(raw)) {
        nd$tr <- tr$steps[[k]]
        j <<- k + 1L
      } else {
        nd$tr <- step_lay_out(nd$tr)
      }
      nd
    })
  }
  tr
}

# `x |> stage`: the stage call gets `x` as its first argument.
cgi_pipe <- function(x, stage, sep = NULL) {
  src <- x$disp %||% x$lang
  disp <- if (inherits(src, "cg_pipe") && is.null(src$target)) {
    cg_pipe(src$src, c(src$stages, list(stage)))
  } else {
    cg_pipe(src, list(stage))
  }
  cgi(rlang::call2(stage[[1]], x$lang, !!!as.list(stage)[-1]), disp = disp)
}

# `name <- x`
cgi_assign <- function(name, x) {
  src <- x$disp
  disp <- if (inherits(src, "cg_pipe") && is.null(src$target)) {
    cg_pipe(src$src, src$stages, target = name)
  } else {
    NULL
  }
  cgi(rlang::call2("<-", cg_target(name), x$lang), disp = disp)
}

# ---- NOTE places (a script without the log, script.R) ---------------------

# Is `v` a NOTE place, `c(line, col)` (a PRXPARSE call site, three numbers,
# identifies the call and stays)?
cg_is_place <- function(v) {
  is.call(v) && identical(v[[1]], as.name("c")) && length(v) == 3L
}

# `e` (a call, or a cg_pipe of the display) without its NOTE places.
cg_strip_at <- function(e) {
  if (inherits(e, "cg_pipe")) {
    e$src <- cg_strip_at(e$src)
    e$stages <- lapply(e$stages, cg_strip_at)
    return(e)
  }
  if (!is.call(e)) {
    return(e)
  }
  parts <- as.list(e)
  nm <- names(parts)
  drop <- if (is.null(nm)) {
    logical(length(parts))
  } else {
    nm == ".at" & vapply(parts, cg_is_place, NA)
  }
  sub <- which(vapply(parts, function(p) is.call(p) || inherits(p, "cg_pipe"), NA))
  sub <- sub[sub > 1L]
  changed <- any(drop)
  for (k in sub) {
    new <- cg_strip_at(parts[[k]])
    if (!identical(new, parts[[k]])) {
      parts[[k]] <- new
      changed <- TRUE
    }
  }
  if (!changed) {
    return(e)
  }
  as.call(parts[!drop])
}
