# Layout of the generated R code (spec 09 L6a): one renderer from the language
# objects (and cg_pipe pipelines) to the display text, with the rules of the
# air formatter (line width 80, indent 2):
# - an expression that fits in the rest of the line stays on one line;
# - otherwise a call puts each argument on a line of its own, indented, with
#   the closing parenthesis on a line of its own; a chain of one binary
#   operator (`&`, `+`, `|>` ...) breaks after each operator, the operands after
#   the first indented once;
# - braces always span lines (`{`, one statement per line, `}`), as do the
#   bodies of `if`, `repeat` and `function` written with braces.
# The tests check the text against air where it is installed (test-codegen-format.R);
# the text parses back to the object it shows.

# The backend of the display (spec 09 L6c): an object that carries the layout
# choices; cg_emit() dispatches on its class. One backend today, the layout of
# the air formatter (`cg_backend()`, line width 80).
cg_backend <- function(name = "air", width = 80L) {
  structure(
    list(name = name, width = as.integer(width)),
    class = c(paste0("cg_backend_", name), "cg_backend")
  )
}

#' The display lines of an item for a backend
#' @noRd
cg_emit <- function(backend, x) UseMethod("cg_emit")

#' @export
cg_emit.cg_backend_air <- function(backend, x) {
  old <- cg_state$width
  old_scipen <- cg_state$scipen
  old_digits <- cg_state$same_digits
  cg_state$width <- backend$width
  cg_state$scipen <- getOption("scipen", 0)
  on.exit({
    cg_state$width <- old
    cg_state$scipen <- old_scipen
    cg_state$same_digits <- old_digits
  })
  x <- cg_normalize(x)
  # (checked only for an item that cannot fit on one line: its parts are
  # deparsed, the item itself is not)
  cg_state$same_digits <- cg_too_wide(x, backend$width) && cg_same_digits(x)
  cg_format(x)
}

# Whether `x` deparses the same with 15 and with 17 digits: then so does each
# part of it (deparse() writes each constant on its own), and cg_flat() needs
# only the 15-digit text of a part.
cg_same_digits <- function(x) {
  if (inherits(x, "cg_pipe")) {
    parts <- c(list(x$src), x$stages)
    return(all(vapply(parts, cg_same_digits, NA)))
  }
  if (inherits(x, "cg_raw")) {
    return(FALSE)
  }
  identical(
    deparse(x, width.cutoff = 500L, backtick = TRUE, control = cg_deparse_opts15),
    deparse(x, width.cutoff = 500L, backtick = TRUE, control = cg_deparse_opts)
  )
}

cg_state <- new.env(parent = emptyenv())
cg_state$width <- 80L
# (the scipen option of the session while a backend lays out: deparse() follows it)
cg_state$scipen <- NULL
# (TRUE while the item laid out deparses the same with 15 and 17 digits,
# cg_same_digits())
cg_state$same_digits <- FALSE

# The text of each name met while laying out (cg_leaf_text()): the name, or NA
# when deparse() writes it otherwise (backticks).
cg_sym_text <- new.env(hash = TRUE, parent = emptyenv())

# A mutate() of two or more columns puts one column per line, like the SAS
# statements it comes from (air keeps a call broken after its opening
# parenthesis, so the layout is stable under air).
cg_force_break <- function(e) {
  if (!is.call(e)) {
    return(FALSE)
  }
  f <- e[[1]]
  is_mut <- identical(f, as.name("mutate")) || (cg_is_ns(f) && identical(f[[3]], as.name("mutate")))
  is_mut && sum(nzchar(names(e)[-1] %||% character())) >= 2L
}

# One line of `e`, or NA when it does not fit on one line by construction (braces).
cg_flat <- function(e) {
  if (is.object(e)) {
    if (inherits(e, "cg_raw")) {
      return(NA_character_)
    }
    if (inherits(e, "cg_pipe")) {
      parts <- c(cg_flat(e$src), vapply(e$stages, cg_flat, ""))
      if (anyNA(parts)) {
        return(NA_character_)
      }
      txt <- paste(parts, collapse = " |> ")
      return(if (is.null(e$target)) txt else paste(cg_flat(cg_target(e$target)), "<-", txt))
    }
  }
  if (is.call(e)) {
    # (all.names() in C first: most calls have neither braces nor a mutate();
    # a raw string spans lines or is written by cg_format() only)
    nm <- all.names(e)
    if (
      ("sas_rt_infile_open" %in% nm && cg_has_infile_raw(e)) ||
        ("{" %in% nm && cg_has_brace(e)) ||
        ("mutate" %in% nm && cg_has_forced(e))
    ) {
      return(NA_character_)
    }
  } else {
    leaf <- cg_leaf_text(e)
    if (!is.na(leaf)) {
      return(leaf)
    }
  }
  # one line whose 15- and 17-digit texts agree: that line (cg_deparse()'s
  # fixes only join lines)
  t15 <- deparse(e, width.cutoff = 500L, backtick = TRUE, control = cg_deparse_opts15)
  if (length(t15) == 1L) {
    if (cg_state$same_digits) {
      return(t15)
    }
    t17 <- deparse(e, width.cutoff = 500L, backtick = TRUE, control = cg_deparse_opts)
    if (identical(t15, t17)) {
      return(t15)
    }
  }
  txt <- cg_deparse(e, width = 500L, collapse = NULL)
  if (length(txt) != 1L) NA_character_ else txt
}

# The text deparse() writes for a plain leaf, without calling it (most of the
# leaves laid out are names and short constants): a syntactic ASCII name; a
# string of printable ASCII without `"` or `\\`; a non-missing integer; TRUE or
# FALSE; a whole double below 1e5; all without attributes. NA for any other
# value (deparse() writes it).
cg_leaf_text <- function(x) {
  if (is.symbol(x)) {
    s <- as.character(x)
    if (!nzchar(s)) {
      return(NA_character_)
    }
    txt <- cg_sym_text[[s]]
    if (is.null(txt)) {
      syntactic <- grepl("^[A-Za-z.][A-Za-z0-9._]*$", s) && make.names(s) == s
      txt <- if (syntactic) s else NA_character_
      cg_sym_text[[s]] <- txt
    }
    return(txt)
  }
  if (length(x) != 1L || !is.null(attributes(x))) {
    return(NA_character_)
  }
  if (is.character(x)) {
    # (bytes: no regular expression compiled per string)
    b <- if (is.na(x)) NULL else as.integer(charToRaw(x))
    if (!is.null(b) && all(b >= 32L & b <= 126L & b != 34L & b != 92L)) {
      return(paste0("\"", x, "\""))
    }
  } else if (is.integer(x)) {
    if (!is.na(x)) {
      return(paste0(x, "L"))
    }
  } else if (is.logical(x)) {
    if (!is.na(x)) {
      return(if (x) "TRUE" else "FALSE")
    }
  } else if (is.double(x)) {
    # a whole number below 1e5 is written in fixed notation, the same with 15
    # or 17 digits, when the session keeps the default scipen
    if (!is.na(x) && x >= 0 && x < 1e5 && x == trunc(x) && isTRUE(cg_state$scipen == 0)) {
      return(as.character(as.integer(x)))
    }
  }
  NA_character_
}

# Whether the one-line text of `e` is certainly wider than `limit`, from a
# lower bound of its width: every function name and symbol of a call appears
# in its text at least once (all.names(), one pass in C), and the arguments
# of a call of five or more elements are separated by commas. The bound only
# saves cg_flat() for expressions that cannot fit (a deeply nested expression
# is not deparsed at every level, time depth^2; a c() of thousands of
# DATALINES lines is not deparsed at all); the layout itself does not depend
# on it, because cg_format() compares the width of the flat text.
cg_too_wide <- function(e, limit) {
  limit < 0 || cg_width_bound(e) > limit
}

cg_width_bound <- function(x) {
  if (is.object(x)) {
    if (inherits(x, "cg_pipe")) {
      parts <- c(list(x$src), x$stages)
      return(sum(vapply(parts, cg_width_bound, 0)))
    }
    if (inherits(x, "cg_raw")) {
      return(Inf)
    }
  }
  if (!is.call(x)) {
    return(0)
  }
  n <- length(x)
  sum(nchar(all.names(x), type = "chars", allowNA = TRUE), na.rm = TRUE) +
    if (n >= 5L) n - 2L else 0L
}

cg_has_forced <- function(e) {
  if (!is.call(e)) {
    return(FALSE)
  }
  if (cg_force_break(e)) {
    return(TRUE)
  }
  for (a in as.list(e)) {
    if (!missing(a) && cg_has_forced(a)) return(TRUE)
  }
  FALSE
}

cg_has_brace <- function(e) {
  if (!is.call(e)) {
    return(FALSE)
  }
  if (identical(e[[1]], as.name("{"))) {
    return(TRUE)
  }
  for (a in as.list(e)) {
    if (!missing(a) && cg_has_brace(a)) return(TRUE)
  }
  FALSE
}

cg_binary_ops <- c(
  "|>",
  "&",
  "|",
  "&&",
  "||",
  "+",
  "-",
  "*",
  "/",
  "==",
  "!=",
  "<",
  ">",
  "<=",
  ">=",
  "%in%",
  "%%",
  "%/%",
  "~"
)

# The operands of a left-nested chain of one operator: a & b & c -> a, b, c.
cg_chain <- function(e, op) {
  if (is.call(e) && length(e) == 3L && identical(e[[1]], as.name(op))) {
    c(cg_chain(e[[2]], op), list(e[[3]]))
  } else {
    list(e)
  }
}

#' The display lines of an expression or a cg_pipe
#' @param e A language object or a cg_pipe.
#' @param col The column where it starts.
#' @param tail Characters that follow it on its last line (a comma, a `|>`).
#' @param base The indentation of the line it starts on; its other lines are
#'   returned relative to it (the caller indents them).
#' @noRd
cg_format <- function(e, col = 0L, tail = 0L, base = 0L) {
  room <- cg_state$width - col - tail
  flat <- if (cg_force_break(e) || cg_too_wide(e, room)) NA_character_ else cg_flat(e)
  if (!is.na(flat) && col + nchar(flat) + tail <= cg_state$width) {
    return(flat)
  }
  pad <- function(lines) c(lines[1], if (length(lines) > 1L) paste0("  ", lines[-1]))
  if (inherits(e, "cg_pipe") && !is.null(e$target)) {
    lhs <- paste0(cg_flat(cg_target(e$target)), " <- ")
    return(cg_prefix(lhs, cg_format(cg_pipe(e$src, e$stages), col + nchar(lhs), tail, base)))
  }
  if (inherits(e, "cg_pipe")) {
    steps <- c(list(e$src), e$stages)
    body <- character()
    for (k in seq_along(steps)) {
      last <- k == length(steps)
      lines <- if (k == 1L) {
        cg_format(steps[[k]], col, if (last) tail else 3L, base)
      } else {
        cg_format(steps[[k]], base + 2L, if (last) tail else 3L, base + 2L)
      }
      if (!last) {
        lines[length(lines)] <- paste0(lines[length(lines)], " |>")
      }
      body <- c(body, if (k == 1L) lines else paste0("  ", lines))
    }
    return(body)
  }
  if (inherits(e, "cg_raw")) {
    return(cg_raw_text(e))
  }
  if (!is.call(e)) {
    # a constant written by a constructor call (a vector, a list): that call,
    # laid out as code; a name or a single value on its line
    txt <- paste(cg_deparse(e, width = 500L, collapse = NULL), collapse = " ")
    if (!is.symbol(e) && (is.list(e) || length(e) > 1L || !is.null(attributes(e)))) {
      lang <- tryCatch(str2lang(txt), error = function(err) NULL)
      if (is.call(lang)) {
        return(cg_format(lang, col, tail, base))
      }
    }
    return(txt)
  }
  f <- e[[1]]
  fn <- if (is.name(f)) as.character(f) else ""
  if (fn %in% c("<-", "=") && length(e) == 3L) {
    lhs <- paste0(cg_flat(e[[2]]), " ", fn, " ")
    rhs <- cg_format(e[[3]], col + nchar(lhs), tail, base)
    # Keep a generated assignment within the width even when its left side is
    # long: air alone leaves an assignment whose first RHS token is a long
    # name at 81 columns.
    if (col + nchar(lhs) + nchar(rhs[1L]) > cg_state$width) {
      return(c(
        sub(" +$", "", lhs),
        paste0("  ", cg_format(e[[3]], base + 2L, tail, base + 2L))
      ))
    }
    return(cg_prefix(lhs, rhs))
  }
  if (fn == "{") {
    stmts <- as.list(e)[-1]
    return(c(
      "{",
      unlist(lapply(stmts, function(s) paste0("  ", cg_format(s, base + 2L, 0L, base + 2L)))),
      "}"
    ))
  }
  if (fn == "if") {
    # an `if` that spans lines has its branches in braces, as air writes it
    # (an `else if` stays a chain; the branches without braces are the same
    # code, cg_unbrace_fn())
    brace <- function(x) if (is.call(x) && identical(x[[1]], as.name("{"))) x else call("{", x)
    e[[3]] <- brace(e[[3]])
    if (length(e) == 4L && !(is.call(e[[4]]) && identical(e[[4]][[1]], as.name("if")))) {
      e[[4]] <- brace(e[[4]])
    }
    cond <- cg_cond_head("if", e[[2]], col, base)
    out <- cg_join(cond, cg_format(e[[3]], cg_end_col(cond, col, base), 0L, base))
    if (length(e) == 4L) {
      at <- if (length(out) > 1L) base + nchar(out[length(out)]) else col + nchar(out)
      els <- cg_format(e[[4]], at + 6L, tail, base)
      out[length(out)] <- paste0(out[length(out)], " else ", els[1])
      out <- c(out, els[-1])
    }
    return(out)
  }
  if (fn == "repeat") {
    return(cg_prefix("repeat ", cg_format(e[[2]], col + 7L, tail, base)))
  }
  if (fn == "while" && length(e) == 3L) {
    head <- cg_cond_head("while", e[[2]], col, base)
    return(cg_join(head, cg_format(e[[3]], cg_end_col(head, col, base), tail, base)))
  }
  if (fn == "for" && length(e) == 4L) {
    head <- paste0("for (", cg_flat(e[[2]]), " in ", cg_flat(e[[3]]), ") ")
    return(cg_prefix(head, cg_format(e[[4]], col + nchar(head), tail, base)))
  }
  if (fn %in% cg_binary_ops && length(e) == 3L) {
    ops <- cg_chain(e, fn)
    out <- character()
    for (k in seq_along(ops)) {
      last <- k == length(ops)
      tl <- if (last) tail else nchar(fn) + 1L
      lines <- if (k == 1L) {
        cg_format(ops[[k]], col, tl, base)
      } else {
        cg_format(ops[[k]], base + 2L, tl, base + 2L)
      }
      if (!last) {
        lines[length(lines)] <- paste0(lines[length(lines)], " ", fn)
      }
      out <- c(out, if (k == 1L) lines else pad(c("", lines))[-1])
    }
    return(out)
  }
  # an index with one argument too wide: the argument broken in place, the
  # bracket after its last line (`x[c(` ... `)]`); a base that does not fit
  # flat is itself laid out as a long call, its closing line holding `[x]`
  if (fn %in% c("[", "[[") && length(e) == 3L && is.null(names(e))) {
    close <- if (fn == "[") "]" else "]]"
    fbase <- cg_flat(e[[2]])
    if (!is.na(fbase) && col + nchar(fbase) + 1L <= cg_state$width) {
      open <- paste0(fbase, fn)
      lines <- cg_prefix(open, cg_format(e[[3]], col + nchar(open), tail + nchar(close), base))
      lines[length(lines)] <- paste0(lines[length(lines)], close)
      return(lines)
    }
    bl <- cg_format(e[[2]], col, 0L, base)
    last_col <- cg_end_col(bl, col, base)
    fsub <- cg_flat(e[[3]])
    if (!is.na(fsub) && last_col + 1L + nchar(fsub) + nchar(close) <= cg_state$width) {
      bl[length(bl)] <- paste0(bl[length(bl)], "[", fsub, close)
      return(bl)
    }
  }
  if (fn == "function") {
    return(cg_format_function(e, col, tail, base))
  }
  # `(x)`: the inner expression broken in place, the parenthesis after its
  # last line
  if (fn == "(" && length(e) == 2L) {
    return(cg_wrap("(", cg_format(e[[2]], col + 1L, tail + 1L, base), ")"))
  }
  # a unary `-`, `+`, `!` or `~`: the operator before its operand
  if (fn %in% c("-", "+", "!", "~") && length(e) == 2L) {
    return(cg_prefix(fn, cg_format(e[[2]], col + nchar(fn), tail, base)))
  }
  # `x$name`, `x@name`, `pkg::name`: the left side broken, the name after it
  if (fn %in% c("$", "@", "::", ":::") && length(e) == 3L) {
    rhs <- paste0(fn, cg_flat(e[[3]]))
    return(cg_wrap("", cg_format(e[[2]], col, tail + nchar(rhs), base), rhs))
  }
  # a call: one argument per line (an index `x[a, b]` the same, in brackets)
  close <- ")"
  if (fn %in% c("[", "[[")) {
    close <- if (fn == "[") "]" else "]]"
    e <- as.call(c(list(e[[2]]), as.list(e)[-c(1L, 2L)]))
    f <- e[[1]]
  }
  open <- if (close == ")") {
    "("
  } else if (close == "]") {
    "["
  } else {
    "[["
  }
  fhead <- cg_flat(f)
  if (is.na(fhead) || col + nchar(fhead) + 1L > cg_state$width) {
    # a head that is itself broken (a function literal called at once)
    hl <- cg_format(f, col, 1L, base)
    head_lines <- hl[-length(hl)]
    head <- paste0(hl[length(hl)], open)
  } else {
    head_lines <- character()
    head <- paste0(fhead, open)
  }
  args <- as.list(e)[-1]
  nm <- names(args) %||% rep("", length(args))
  if (identical(e[[1L]], quote(sas_rt_infile_open)) && cg_infile_raw(e)) {
    args[[1]] <- structure(args[[1]], class = "cg_raw")
  }
  if (!length(args)) {
    return(c(head_lines, paste0(head, close)))
  }
  # a last argument in braces hugs the call when the arguments before it fit
  # on the line: `f(a, {` ... `})`
  last <- args[[length(args)]]
  if (is.call(last) && identical(last[[1]], as.name("{")) && !nzchar(nm[length(args)])) {
    before <- vapply(
      seq_len(length(args) - 1L),
      function(k) {
        fl <- cg_flat(args[[k]])
        if (is.na(fl)) {
          NA_character_
        } else {
          paste0(if (nzchar(nm[k])) paste0(cg_name(nm[k]), " = ") else "", fl, ", ")
        }
      },
      ""
    )
    open <- paste0(head, paste(before, collapse = ""))
    if (!anyNA(before) && !length(head_lines) && col + nchar(open) + 1L <= cg_state$width) {
      lines <- cg_format(last, base, 0L, base)
      lines[1] <- paste0(open, lines[1])
      lines[length(lines)] <- paste0(lines[length(lines)], close)
      return(c(head_lines, lines))
    }
  }
  # a long call of plain constants (the DATALINES lines and their line
  # numbers): each argument on its line, its text written at once
  if (length(args) >= 16L && !any(nzchar(nm))) {
    txt <- cg_const_texts(args)
    if (!anyNA(txt)) {
      body <- paste0("  ", txt, c(rep(",", length(txt) - 1L), ""))
      return(c(head_lines, head, body, close))
    }
  }
  body <- vector("list", length(args))
  for (k in seq_along(args)) {
    pre <- if (nzchar(nm[k])) paste0(cg_name(nm[k]), " = ") else ""
    lines <- if (identical(args[[k]], quote(expr = ))) {
      sub(" $", "", pre)
    } else if (nzchar(pre)) {
      rhs <- cg_format(
        args[[k]],
        base + 2L + nchar(pre),
        if (k < length(args)) 1L else 0L,
        base + 2L
      )
      if (base + 2L + nchar(pre) + nchar(rhs[1L]) > cg_state$width) {
        c(
          sub(" +$", "", pre),
          paste0(
            "  ",
            cg_format(
              args[[k]],
              base + 4L,
              if (k < length(args)) 1L else 0L,
              base + 4L
            )
          )
        )
      } else {
        cg_prefix(pre, rhs)
      }
    } else {
      cg_prefix(
        pre,
        cg_format(args[[k]], base + 2L + nchar(pre), if (k < length(args)) 1L else 0L, base + 2L)
      )
    }
    if (k < length(args)) {
      lines[length(lines)] <- paste0(lines[length(lines)], ",")
    }
    body[[k]] <- paste0("  ", lines)
  }
  c(head_lines, head, unlist(body, use.names = FALSE), close)
}

# The head of an `if` or `while`: `if (cond) ` on one line when the condition
# fits with room for the `{` after it, else the condition broken between
# `if (` and `) ` as air writes it.
cg_cond_head <- function(kw, cond, col, base) {
  head <- paste0(kw, " (")
  fl <- if (cg_too_wide(cond, cg_state$width - col)) NA_character_ else cg_flat(cond)
  if (!is.na(fl) && col + nchar(head) + nchar(fl) + 3L <= cg_state$width) {
    return(paste0(head, fl, ") "))
  }
  c(head, paste0("  ", cg_format(cond, base + 2L, 0L, base + 2L)), ") ")
}

# The column after the last line of `lines` (the first starts at `col`, the
# others are relative to `base`).
cg_end_col <- function(lines, col, base) {
  if (length(lines) == 1L) col + nchar(lines) else base + nchar(lines[length(lines)])
}

# `a` followed by `b` on its last line.
cg_join <- function(a, b) {
  n <- length(a)
  c(a[-n], paste0(a[n], b[1]), b[-1])
}

# `pre` before the first line and `post` after the last.
cg_wrap <- function(pre, lines, post) {
  lines[1] <- paste0(pre, lines[1])
  lines[length(lines)] <- paste0(lines[length(lines)], post)
  lines
}

# A function literal too wide for its line: its body in braces, one statement
# per line, as air writes it (air adds the braces to a body that spans lines;
# the body without them is the same function).
cg_format_function <- function(e, col, tail, base) {
  fm <- as.list(e[[2]])
  args <- vapply(
    seq_along(fm),
    function(k) {
      nm <- cg_name(names(fm)[k])
      if (identical(fm[[k]], quote(expr = ))) nm else paste0(nm, " = ", cg_flat(fm[[k]]))
    },
    ""
  )
  head <- paste0("function(", paste(args, collapse = ", "), ") ")
  body <- e[[3]]
  if (is.call(body) && identical(body[[1]], as.name("{"))) {
    return(cg_prefix(head, cg_format(body, col + nchar(head), tail, base)))
  }
  c(paste0(head, "{"), paste0("  ", cg_format(body, base + 2L, 0L, base + 2L)), "}")
}

# The text of each argument that is a plain constant, NA for the others: a
# string of printable ASCII without `"` or `\\`, or a non-missing integer,
# without attributes. These are the texts deparse() writes for them, on one
# line whatever its width (cg_format() of such a constant returns that text).
cg_const_texts <- function(args) {
  txt <- rep(NA_character_, length(args))
  # (primitives only: no closure call per argument)
  is_chr <- vapply(args, is.character, NA)
  is_int <- vapply(args, is.integer, NA)
  plain <- (is_chr | is_int) & lengths(args) == 1L
  if (!any(plain)) {
    return(txt)
  }
  plain[plain] <- lengths(lapply(args[plain], attributes)) == 0L
  chr <- plain & is_chr
  if (any(chr)) {
    x <- unlist(args[chr], use.names = FALSE)
    ok <- !is.na(x) & !grepl("[^ -~]|[\"\\\\]", x, useBytes = TRUE)
    txt[chr] <- ifelse(ok, paste0("\"", x, "\""), NA_character_)
  }
  int <- plain & is_int
  if (any(int)) {
    x <- unlist(args[int], use.names = FALSE)
    txt[int] <- ifelse(is.na(x), NA_character_, paste0(x, "L"))
  }
  txt
}

# Records that a raw string can hold as they are: no control character other
# than a tab (a newline separates records), and text that reads back the same
# from a UTF-8 script.
cg_raw_ok <- function(lines) {
  !anyNA(lines) &&
    !any(grepl("[\\x01-\\x08\\x0B-\\x1F\\x7F]", lines, useBytes = TRUE, perl = TRUE)) &&
    (!any(chr_wide(lines)) ||
      (isTRUE(l10n_info()[["UTF-8"]]) &&
        all(validUTF8(lines)) &&
        all(Encoding(lines) %in% c("unknown", "UTF-8"))))
}

# Is `e` a call of sas_rt_infile_open() whose records (its first argument, one
# string) are written as a raw string: several records, or one with a `"` or
# `\\` (a plain string would escape them)?
cg_infile_raw <- function(e) {
  if (!is.call(e) || !identical(e[[1]], as.name("sas_rt_infile_open")) || length(e) < 2L) {
    return(FALSE)
  }
  x <- e[[2]]
  is.character(x) &&
    length(x) == 1L &&
    is.null(attributes(x)) &&
    !is.na(x) &&
    grepl("[\n\"\\\\]", x) &&
    cg_raw_ok(strsplit(x, "\n", fixed = TRUE)[[1L]])
}

cg_has_infile_raw <- function(e) {
  if (cg_infile_raw(e)) {
    return(TRUE)
  }
  if (!is.call(e)) {
    return(FALSE)
  }
  xs <- as.list(e)[-1L]
  for (k in seq_along(xs)) {
    a <- xs[[k]]
    if (!missing(a) && is.call(a) && cg_has_infile_raw(a)) {
      return(TRUE)
    }
  }
  FALSE
}

# A string of several lines (the DATALINES records, `cg_raw`) as a raw string
# whose delimiter does not occur in it (r_raw()). Its newlines are written as
# cg_raw_nl, so that the text stays one line while it is laid out and
# indented; cg_raw_expand() puts the newlines back in the final text.
cg_raw_text <- function(x) {
  r_raw(gsub("\n", cg_raw_nl, as.vector(x), fixed = TRUE))
}

# A raw string of `x`: `r"(...)"`, with dashes until its end does not occur in `x`.
r_raw <- function(x) {
  # dash counts of every `)-...-"` in x; the fewest dashes not among them
  used <- nchar(unlist(regmatches(x, gregexpr(')-*"', x)))) - 2L
  n <- setdiff(seq.int(0L, length(used)), used)[1L]
  d <- strrep("-", n)
  paste0("r\"", d, "(", x, ")", d, "\"")
}

cg_raw_nl <- "\001"

# The text with the newlines of its raw strings back in place.
cg_raw_expand <- function(x) {
  if (any(grepl(cg_raw_nl, x, fixed = TRUE))) gsub(cg_raw_nl, "\n", x, fixed = TRUE) else x
}

cg_is_ns <- function(f) {
  is.call(f) &&
    length(f) == 3L &&
    (identical(f[[1]], as.name("::")) || identical(f[[1]], as.name(":::")))
}

cg_name <- function(x) {
  txt <- if (nzchar(x)) cg_name_text[[x]]
  if (is.null(txt)) {
    txt <- if (make.names(x) == x || x == "...") x else paste0("`", x, "`")
    if (nzchar(x)) cg_name_text[[x]] <- txt
  }
  txt
}

# (the text of each argument name met, cg_name())
cg_name_text <- new.env(hash = TRUE, parent = emptyenv())

cg_prefix <- function(pre, lines) {
  lines[1] <- paste0(pre, lines[1])
  lines
}

# The code as air writes it (cg_format()): inside braces, an `if` without
# braces and without `else` that is not the last statement gets braces
# (`if (c) {` / body / `}`); the last one keeps its one-line form. The object
# changes the same way, so the text parses back to the code that runs.
cg_normalize <- function(e) {
  if (inherits(e, "cg_pipe")) {
    e$src <- cg_normalize(e$src)
    e$stages <- lapply(e$stages, cg_normalize)
    return(e)
  }
  if (!is.call(e)) {
    return(e)
  }
  # the only rewrite wraps an `if` inside a `{` block: a call that names
  # neither is returned as it is (one pass in C instead of the rebuild)
  nm <- all.names(e)
  if (!("if" %in% nm && "{" %in% nm)) {
    return(e)
  }
  cg_normalize_call(e)
}

cg_normalize_call <- function(e) {
  if (!is.call(e)) {
    return(e)
  }
  # Only the arguments that are calls can change. They are rewritten in a
  # list and the call is rebuilt once: assigning into the call element by
  # element is quadratic in its length (a c() of thousands of DATALINES lines).
  parts <- as.list(e)
  sub <- which(vapply(parts, is.call, NA))
  sub <- sub[sub > 1L]
  if (!length(sub)) {
    return(e)
  }
  for (k in sub) {
    parts[[k]] <- cg_normalize_call(parts[[k]])
  }
  if (identical(parts[[1]], as.name("{")) && length(parts) > 2L) {
    for (k in sub[sub < length(parts)]) {
      s <- parts[[k]]
      if (
        identical(s[[1]], as.name("if")) &&
          length(s) == 3L &&
          !(is.call(s[[3]]) && identical(s[[3]][[1]], as.name("{")))
      ) {
        s[[3]] <- call("{", s[[3]])
        parts[[k]] <- s
      }
    }
  }
  out <- as.call(parts)
  if (!is.null(attributes(e))) {
    attributes(out) <- attributes(e)
  }
  out
}

# The target of a pipeline: a name, or an expression such as work$ex.
cg_target <- function(t) if (is.character(t)) rlang::sym(t) else t

# `e` with the body of each function literal and each branch of an `if` of
# one statement in braces written without them: the code as it runs, whichever way its text shows it
# (cg_format_function() writes the braces air writes for a body that spans
# lines). Used where the text a user runs is compared with the translation.
cg_unbrace_fn <- function(e) {
  if (!is.call(e) || !any(c("function", "if") %in% all.names(e))) {
    return(e)
  }
  parts <- as.list(e)
  for (k in seq_along(parts)) {
    if (is.call(parts[[k]])) parts[[k]] <- cg_unbrace_fn(parts[[k]])
  }
  unb <- function(b) {
    if (is.call(b) && identical(b[[1]], as.name("{")) && length(b) == 2L) b[[2]] else b
  }
  if (identical(parts[[1]], as.name("function"))) {
    parts[[3]] <- unb(parts[[3]])
  }
  if (identical(parts[[1]], as.name("if"))) {
    parts[[3]] <- unb(parts[[3]])
    if (length(parts) == 4L) parts[[4]] <- unb(parts[[4]])
  }
  out <- as.call(parts)
  if (!is.null(attributes(e))) {
    attributes(out) <- attributes(e)
  }
  out
}
