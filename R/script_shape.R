# Shapes that a run supports but a script cannot express yet.  The
# translation and the script fail loud for them, naming the shape; the run
# itself does not pay for this check.
#
# The coverage check: a script line that has no script node (or a whole-line
# node and another node) is a gap; NULL when the script covers them right,
# else list(lines = line, why = text).  script_raw() records it; sas_script()
# fails loud with it (a run never fails because of its script).
# A source line holds code when the program's tokens put a statement on it
# (sas_lex() drops comments); a line of nothing but a terminator (run; quit; ;)
# is the end of a step whose node holds the step's text.  A macro call's
# lines count at the call's line.
script_coverage_check <- function(src, sc, chunk_lines) {
  lines <- unique(as.integer(unlist(chunk_lines %||% integer())))
  n <- length(src)
  if (!length(lines) || is.null(sc) || !length(sc)) {
    return(NULL)
  }
  if (any(vapply(sc, function(nd) identical(nd$type, "unscriptable"), TRUE))) {
    return(NULL)
  }
  lines <- lines[lines >= 1L & lines <= n]
  if (!length(lines)) {
    return(NULL)
  }
  tok <- tryCatch(sas_lex(paste(src, collapse = "\n")), error = function(e) e)
  if (inherits(tok, "condition")) {
    # Macro quoting (for example %STR(%')) is not R lexer syntax: the
    # coverage check cannot classify the lines, but the script itself is
    # still valid.  A step that is genuinely unscriptable is recorded by the
    # engine as `unscriptable` above; do not fail the script here.
    return(list(
      lines = 1L,
      why = "the program could not be lexed for the script coverage check",
      not_checked = conditionMessage(tok)
    ))
  }
  if (!nrow(tok)) {
    return(NULL)
  }
  term <- tok$type == "semi" |
    (tok$type == "name" & tolower(tok$value) %in% c("run", "quit"))
  code <- logical(n)
  cl <- unique(as.integer(tok$line[!term]))
  cl <- cl[cl >= 1L & cl <= n]
  code[cl] <- TRUE
  lines <- lines[code[lines]]
  if (!length(lines)) {
    return(NULL)
  }
  cnt <- integer(n)
  whole <- logical(n)
  for (nd in sc) {
    if (is.null(nd$line) || identical(nd$type, "macro_set")) {
      next
    }
    sp <- if (length(nd$macro_stack)) {
      as.integer(nd$line)
    } else {
      seq.int(as.integer(nd$line), length.out = mp_count_nl(nd$sas %||% "") + 1L)
    }
    sp <- sp[sp >= 1L & sp <= n]
    cnt[sp] <- cnt[sp] + 1L
    whole[sp] <- whole[sp] | identical(nd$type, "deferred") | isTRUE(nd$macro_src)
  }
  none <- lines[cnt[lines] == 0L]
  if (length(none)) {
    return(list(
      lines = as.integer(none[1]),
      why = "a program line has no script node (the script would not run it again)"
    ))
  }
  dup <- lines[cnt[lines] > 1L & whole[lines]]
  if (length(dup)) {
    return(list(
      lines = as.integer(dup[1]),
      why = "a program line is covered by a whole-line node and another node (the line would run twice)"
    ))
  }
  NULL
}

script_node_has_datalines <- function(x) {
  stack <- vector("list", 64L)
  top <- 1L
  stack[[1L]] <- x
  while (top > 0L) {
    cur <- stack[[top]]
    stack[top] <- list(NULL)
    top <- top - 1L
    if (is.call(cur)) {
      if (identical(cur[[1L]], as.name("sas_rt_infile_open"))) {
        opts <- cur[["opts"]]
        if (!is.null(opts) && is.call(opts) && any(names(opts) == "lines")) {
          return(TRUE)
        }
      }
      children <- as.list(cur)[-1L]
    } else if (is.list(cur)) {
      children <- cur
    } else {
      next
    }
    n <- length(children)
    if (!n) {
      next
    }
    need <- top + n
    if (need > length(stack)) {
      length(stack) <- max(need, 2L * length(stack))
    }
    stack[(top + 1L):need] <- children
    top <- need
  }
  FALSE
}

script_token_shape <- function(src) {
  tok <- sas_lex(paste(src, collapse = "\n"))
  if (!nrow(tok)) {
    return(NULL)
  }
  n <- nrow(tok)
  val <- tolower(tok$value)
  is_macro_kw <- tok$type == "macro"
  starts <- which(is_macro_kw & val == "%macro")
  ends <- which(is_macro_kw & val == "%mend")
  in_macro <- logical(n)
  for (s in starts) {
    e <- ends[ends > s]
    e <- if (length(e)) e[[1L]] else n
    in_macro[s:e] <- TRUE
    idx <- if (e > s) seq.int(s + 1L, e) else integer()
    goto <- idx[is_macro_kw[idx] & val[idx] == "%goto"]
    computed <- FALSE
    for (k in goto) {
      if (k < e && tok$type[k + 1L] == "macro_var") {
        computed <- TRUE
        break
      }
    }
    if (!computed) {
      next
    }
    call <- idx[tok$type[idx] == "name" & val[idx] == "call"]
    for (k in call) {
      if (k + 2L <= e && val[k + 1L] == "symput" && tok$type[k + 2L] == "lparen") {
        return(list(kind = "goto_symput", line = tok$line[k]))
      }
    }
  }
  ev <- which(is_macro_kw & val == "%eval" & !in_macro)
  for (i in ev) {
    if (i >= n || tok$type[i + 1L] != "lparen") {
      next
    }
    depth <- 1L
    j <- i + 2L
    while (j <= n) {
      if (tok$type[j] == "lparen") {
        depth <- depth + 1L
      } else if (tok$type[j] == "rparen") {
        depth <- depth - 1L
        if (depth == 0L) {
          break
        }
      }
      j <- j + 1L
    }
    if (j > n || depth != 0L || j <= i + 2L) {
      next
    }
    last <- j - 1L
    tail <- val[last]
    is_op <- tok$type[last] == "op" ||
      (tok$type[last] == "name" &&
        tail %in% c("and", "or", "not", "eq", "ne", "gt", "lt", "ge", "le", "in"))
    if (is_op) {
      return(list(kind = "eval_missing", line = tok$line[i]))
    }
  }
  NULL
}

script_shape_check <- function(src, nodes, events = NULL, tokens = TRUE) {
  if (!is.null(events) && nrow(events)) {
    place_lines <- unique(unlist(
      lapply(events$places, function(p) {
        if (is.data.frame(p) && "line" %in% names(p)) as.integer(p$line) else NULL
      }),
      use.names = FALSE
    ))
    macro_lines <- vapply(
      nodes,
      function(nd) {
        if (identical(nd$type, "data") && length(nd$macro_stack) > 0L) {
          as.integer(nd$line)
        } else {
          NA_integer_
        }
      },
      NA_integer_
    )
    hit <- !is.na(macro_lines) & macro_lines %in% place_lines
    if (any(hit)) {
      nd <- nodes[[which(hit)[1L]]]
      abort_unsupported(
        "a NOTE place on a line with macro references in a DATA step generated by a macro",
        nd$line
      )
    }
  }
  datalines_node <- vapply(
    nodes,
    function(nd) {
      identical(nd$type, "data") &&
        length(nd$macro_stack) > 0L &&
        !is.null(nd$tr) &&
        script_node_has_datalines(nd$tr$exprs)
    },
    NA
  )
  if (any(datalines_node)) {
    nd <- nodes[[which(datalines_node)[1L]]]
    abort_unsupported(
      "DATALINES in a DATA step generated by a macro (its line and column)",
      nd$line
    )
  }
  if (tokens) {
    token_shape <- script_token_shape(src)
    if (!is.null(token_shape) && identical(token_shape$kind, "goto_symput")) {
      abort_unsupported(
        "a macro with a computed %GOTO and CALL SYMPUT (the script cannot place its log lines yet)",
        token_shape$line
      )
    }
    if (!is.null(token_shape) && identical(token_shape$kind, "eval_missing")) {
      abort_unsupported(
        "an open-code %EVAL expression with a missing operand (the script cannot express the syntax-check mode yet)",
        token_shape$line
      )
    }
  }
  invisible(TRUE)
}
