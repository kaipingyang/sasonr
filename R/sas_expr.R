# sas_expr(): a SAS expression in R code (spec 20 section 0, "sas_expr()
# stays the fallback and becomes the SAS->R translator" and "sas_expr()
# inside dplyr verbs").  One direction only: SAS text to R.
#
# Outside a data mask the call gives the object (the text, checked; the
# argument of `where =` of the step verbs and of sas_dataset()).  Inside a
# dplyr verb, or a branch of sas_if_else() / sas_select(), it evaluates the
# text on the current data (the rows of the group, or of the branch): the
# columns it names, found in the data mask (case_scope()), as the WHERE
# evaluator of the engine does: the text is parsed and analysed with the
# WHERE rules and generated to the helper code (gen_lang()), whose R form
# (cg_plain_cond()) is used where it is proven equal.  In dplyr::filter() the
# value is the SAS truth (a logical without NA); anywhere else the SAS value
# (1 / 0 for a comparison).
#
# The text is parsed once (sx_entry(), cached by text); the code is generated
# once per combination of column types (sx_code(), cached in the entry), never
# per call or per group.
#
# The translator (sx_cond_form()) writes a condition as `sas_expr("...")`
# when its code needs two or more nested helpers and the text, generated
# again with the same types, gives exactly the same code.

.sx_cache <- new.env(parent = emptyenv())
sx_cache_max <- 2000L

sx_key <- function(text) {
  if (nchar(text, type = "bytes") > 9000L) paste0(".h:", rlang::hash(text)) else text
}

# The parsed text (`ast`), its variables (`vars`, as the AST names them) and
# the code generated for each signature of column types (`codes`).
sx_entry <- function(text) {
  key <- sx_key(text)
  ent <- get0(key, envir = .sx_cache, inherits = FALSE)
  if (!is.null(ent)) {
    return(ent)
  }
  p <- new_parser(sas_lex(text))
  ast <- parse_where_expr(p)
  if (!at_eof(p)) {
    abort_syntax(paste0("unexpected ", tok_desc(p), " after the expression in `sas_expr()`"))
  }
  if (length(.sx_cache) >= sx_cache_max) {
    rm(list = ls(.sx_cache, all.names = TRUE), envir = .sx_cache)
  }
  ent <- new.env(parent = emptyenv())
  ent$text <- text
  ent$ast <- ast
  ent$vars <- expr_var_names(ast)
  # (lengths of character columns matter only to character results:
  # concatenation and functions)
  ent$need_len <- sx_needs_len(ast)
  ent$codes <- new.env(parent = emptyenv())
  assign(key, ent, envir = .sx_cache)
  ent
}

sx_needs_len <- function(e) {
  if (!is.list(e)) {
    return(FALSE)
  }
  if (identical(e$node, "call") || (identical(e$node, "binary") && identical(e$op, "||"))) {
    return(TRUE)
  }
  for (x in e) {
    if (is.list(x) && sx_needs_len(x)) {
      return(TRUE)
    }
  }
  FALSE
}

# The code of entry `ent` for the variable types `types` (named "num" /
# "char", in the order of ent$vars) and lengths `lens`: `val` (the SAS
# value) and `flt` (the SAS truth: the R form or sas_true(<val>)).  The
# analysis and generation leave the state of a running translation as it
# was.
sx_code <- function(ent, types, lens = NULL) {
  sig <- paste0(types, if (!is.null(lens)) lens, collapse = ",")
  hit <- get0(sig, envir = ent$codes, inherits = FALSE)
  if (!is.null(hit)) {
    return(hit)
  }
  facts <- .an_cache$facts
  snap <- ct_snapshot()
  on.exit(
    {
      .an_cache$facts <- facts
      ct_restore(snap)
    },
    add = TRUE
  )
  st <- new_state(list())
  for (j in seq_along(ent$vars)) {
    len <- if (types[[j]] == "char") lens[[j]] %||% 200L else 8L
    reg_var(st, ent$vars[[j]], types[[j]], vctrs::vec_cast(len, integer()))
  }
  a <- an_where(ent$ast, st)
  cx <- new_cx("vec", st)
  cx$where <- TRUE
  val <- gen_lang(a, cx)
  out <- list(val = val, flt = cg_plain_cond(rlang::call2("sas_true", val), cx))
  assign(sig, out, envir = ent$codes)
  out
}

# Evaluation -------------------------------------------------------------------

# The scope of the data `env` sees (case_scope()), or NULL outside a data
# mask and a branch.
sx_scope <- function(env) {
  cs <- case_scope(env)
  if (is.null(cs$envs) && !isTRUE(cs$mask)) NULL else cs
}

# The column `v` of the scope: by name, else by name in any case (SAS names
# are case-insensitive); inside a branch whose own columns do not have it,
# the rows of the branch of the outer scope's column.
sx_col <- function(v, env, cs) {
  x <- case_col(v, env, cs)
  if (!is.null(x)) {
    return(x)
  }
  for (ce in cs$envs) {
    nm <- ls(ce, all.names = TRUE)
    k <- match(tolower(v), tolower(nm))
    if (!is.na(k)) {
      return(get(nm[[k]], envir = ce, inherits = FALSE))
    }
  }
  if (!is.null(cs$outer)) {
    x <- sx_col(v, cs$outer_env, cs$outer)
    if (!is.null(x)) {
      return(x[cs$rows])
    }
  }
  NULL
}

sx_eval <- function(ent, env, cs) {
  vars <- ent$vars
  cols <- vector("list", length(vars))
  types <- character(length(vars))
  for (j in seq_along(vars)) {
    x <- sx_col(vars[[j]], env, cs)
    if (is.null(x)) {
      rlang::abort(
        paste0("Variable ", vars[[j]], " is not on file (in `sas_expr(\"", ent$text, "\")`)."),
        class = "sasonr_error"
      )
    }
    types[[j]] <- if (is.character(x)) {
      "char"
    } else if (is.double(x) || is.integer(x)) {
      "num"
    } else {
      rlang::abort(
        paste0(
          "Variable ",
          vars[[j]],
          " of `sas_expr()` must be a character or numeric column, not ",
          class(x)[[1L]],
          "."
        ),
        class = "sasonr_error"
      )
    }
    cols[[j]] <- if (is.integer(x)) as.double(x) else x
  }
  lens <- if (ent$need_len) {
    vapply(cols, function(x) if (is.character(x)) meta_default(x) else 8L, 1L)
  }
  code <- sx_code(ent, types, lens)
  ev <- new.env(parent = asNamespace("sasonr"))
  for (j in seq_along(vars)) {
    assign(vars[[j]], cols[[j]], envir = ev)
  }
  symtab <- tryCatch(get(".symtab", envir = env, inherits = TRUE), error = function(e) NULL)
  if (!is.null(symtab)) {
    assign(".symtab", symtab, envir = ev)
  }
  eval(if (sx_in_filter()) code$flt else code$val, ev)
}

# TRUE when the nearest dplyr verb on the call stack is dplyr::filter(): the
# value is then the SAS truth.
sx_in_filter <- function() {
  ns <- asNamespace("dplyr")
  flt <- dplyr::filter
  n <- sys.nframe()
  while (n > 1L) {
    n <- n - 1L
    f <- sys.function(n)
    if (!identical(environment(f), ns)) {
      next
    }
    if (identical(f, flt)) {
      return(TRUE)
    }
    if (
      identical(f, dplyr::mutate) ||
        identical(f, dplyr::summarise) ||
        identical(f, dplyr::reframe) ||
        identical(f, dplyr::transmute) ||
        identical(f, dplyr::arrange)
    ) {
      return(FALSE)
    }
  }
  FALSE
}

#' @rdname sas_syntax
#' @export
sas_expr <- function(text) {
  if (inherits(text, "sas_expr")) {
    text <- as.character(unclass(text))
  }
  if (!rlang::is_string(text) || !nzchar(trimws(text))) {
    rlang::abort("`text` must be an expression (a string).", class = "sasonr_error")
  }
  ent <- sx_entry(text)
  cs <- sx_scope(parent.frame())
  if (is.null(cs)) {
    return(structure(text, class = c("sas_expr", "sas_stmt_text")))
  }
  sx_eval(ent, parent.frame(), cs)
}

# The R form of a sas_expr when it is proven equal (no helper left), with
# the types the text implies: a variable compared with a string is
# character, any other numeric (a WHERE comparison needs operands of one
# type).  NULL otherwise.
sx_r_form <- function(text) {
  ent <- sx_entry(text)
  chr <- sx_char_vars(ent$ast)
  types <- ifelse(ent$vars %in% chr, "char", "num")
  code <- tryCatch(sx_code(ent, types), error = function(e) NULL)
  f <- code$flt
  if (is.null(f) || sx_helper_depth(f) > 0L) NULL else f
}

sx_char_vars <- function(e) {
  if (!is.list(e)) {
    return(character())
  }
  out <- character()
  if (identical(e$node, "compare")) {
    sides <- list(e$lhs, e$rhs)
    for (k in 1:2) {
      a <- sides[[k]]
      b <- sides[[3L - k]]
      if (identical(a$node, "var") && identical(b$node, "str")) out <- c(out, a$name)
    }
  }
  if (identical(e$node, "in") && identical(e$lhs$node, "var")) {
    if (any(vapply(e$items, function(it) identical(it$node, "str"), NA))) {
      out <- c(out, e$lhs$name)
    }
  }
  unique(c(out, unlist(lapply(e, sx_char_vars))))
}

#' @export
print.sas_expr <- function(x, ...) {
  text <- as.character(unclass(x))
  cat("<sas_expr> ", text, "\n", sep = "")
  r <- sx_r_form(text)
  if (!is.null(r)) {
    cat("R form: ", paste(deparse(r, width.cutoff = 500L), collapse = " "), "\n", sep = "")
  }
  invisible(x)
}

# The translator --------------------------------------------------------------

# The number of nested sasonr helper calls (sas_*) of generated code.
sx_helper_depth <- function(e) {
  if (!is.call(e)) {
    return(0L)
  }
  h <- e[[1L]]
  # (a special missing value, sas_missing(".A"), is a constant)
  if (identical(h, as.name("sas_missing")) && length(e) == 2L && is.character(e[[2L]])) {
    return(0L)
  }
  own <- is.symbol(h) && startsWith(as.character(h), "sas_")
  d <- 0L
  args <- as.list(e)[-1L]
  for (a in args) {
    if (!missing(a)) d <- max(d, sx_helper_depth(a))
  }
  d + own
}

sx_sas_ops <- c(
  sas_eq = "=",
  sas_ne = "ne",
  sas_lt = "<",
  sas_le = "<=",
  sas_gt = ">",
  sas_ge = ">="
)
sx_r_ops <- c("==" = "=", "!=" = "ne", "<" = "<", "<=" = "<=", ">" = ">", ">=" = ">=")

# The SAS text of generated condition code (comparisons of variables and
# constants, IN with constants, AND, OR, NOT; their R forms) as
# list(text, kind), or NULL for anything else.  The text is checked by
# generating it again (sx_cond_form()), so this function needs only to be
# right where it says yes.
sx_unparse <- function(e) {
  leaf <- function(t) list(text = t, kind = "leaf")
  if (is.symbol(e)) {
    nm <- as.character(e)
    if (!grepl("^[A-Za-z_][A-Za-z0-9_]{0,31}$", nm)) {
      return(NULL)
    }
    return(leaf(nm))
  }
  if (is.character(e) && length(e) == 1L && !is.na(e) && is.null(attributes(e))) {
    return(leaf(paste0("'", gsub("'", "''", e, fixed = TRUE), "'")))
  }
  if (is.double(e) && length(e) == 1L && is.null(attributes(e))) {
    if (is.na(e) && !is.nan(e)) {
      return(leaf("."))
    }
    t <- sx_num_text(e)
    return(if (!is.null(t)) leaf(t))
  }
  if (!is.call(e) || !is.symbol(e[[1L]]) || !is.null(names(e))) {
    return(NULL)
  }
  h <- as.character(e[[1L]])
  n <- length(e) - 1L
  if (h == "-" && n == 1L && is.double(e[[2L]])) {
    t <- sx_num_text(e[[2L]])
    return(if (!is.null(t)) leaf(paste0("-", t)))
  }
  if (h == "sas_missing" && n == 1L && rlang::is_string(e[[2L]])) {
    code <- e[[2L]]
    return(leaf(if (startsWith(code, ".")) toupper(code) else paste0(".", toupper(code))))
  }
  if (h %in% c("sas_true", "(") && n == 1L) {
    return(sx_unparse(e[[2L]]))
  }
  if (h %in% names(sx_sas_ops) && n == 2L) {
    return(sx_cmp_text(sx_sas_ops[[h]], e[[2L]], e[[3L]]))
  }
  if (h %in% names(sx_r_ops) && n == 2L) {
    return(sx_cmp_text(sx_r_ops[[h]], e[[2L]], e[[3L]]))
  }
  if (h == "|" && n == 2L) {
    # `x < c | is.na(x)`: the R form of x < c (cg_plain_cond())
    a <- e[[2L]]
    b <- e[[3L]]
    if (
      is.call(a) &&
        is.symbol(a[[1L]]) &&
        as.character(a[[1L]]) %in% c("<", "<=", "!=") &&
        is.call(b) &&
        identical(b[[1L]], as.name("is.na")) &&
        length(b) == 2L &&
        identical(b[[2L]], a[[2L]])
    ) {
      return(sx_unparse(a))
    }
  }
  if (h == "sas_in" && n == 2L) {
    x <- sx_unparse(e[[2L]])
    s <- e[[3L]]
    if (is.null(x) || x$kind != "leaf" || !is.call(s) || !identical(s[[1L]], as.name("c"))) {
      return(NULL)
    }
    its <- lapply(as.list(s)[-1L], sx_unparse)
    if (!length(its) || any(vapply(its, function(i) is.null(i) || i$kind != "leaf", NA))) {
      return(NULL)
    }
    t <- paste0(x$text, " in (", paste(vapply(its, `[[`, "", "text"), collapse = ", "), ")")
    return(list(text = t, kind = "cmp"))
  }
  if (h %in% c("sas_and", "&", "sas_or", "|") && n == 2L) {
    op <- if (h %in% c("sas_and", "&")) "and" else "or"
    a <- sx_unparse(e[[2L]])
    b <- sx_unparse(e[[3L]])
    if (is.null(a) || is.null(b)) {
      return(NULL)
    }
    wrap <- function(y, right) {
      par <- if (op == "or") {
        y$kind == "or" && right
      } else {
        y$kind == "or" || (y$kind == "and" && right)
      }
      if (par) paste0("(", y$text, ")") else y$text
    }
    return(list(text = paste(wrap(a, FALSE), op, wrap(b, TRUE)), kind = op))
  }
  if (h == "sas_not" && n == 1L) {
    a <- sx_unparse(e[[2L]])
    if (is.null(a)) {
      return(NULL)
    }
    t <- if (a$kind == "leaf") a$text else paste0("(", a$text, ")")
    return(list(text = paste0("not ", t), kind = "not"))
  }
  NULL
}

sx_cmp_text <- function(op, a, b) {
  x <- sx_unparse(a)
  y <- sx_unparse(b)
  if (is.null(x) || is.null(y) || x$kind != "leaf" || y$kind != "leaf") {
    return(NULL)
  }
  list(text = paste(x$text, op, y$text), kind = "cmp")
}

# A positive finite number as the shortest text that reads back as the same
# double, or NULL.
sx_num_text <- function(x) {
  if (!is.finite(x) || x < 0 || (x == 0 && 1 / x < 0)) {
    return(NULL)
  }
  # (whole numbers without an exponent; else R's 15 digits, else 17)
  t <- if (x == trunc(x) && x < 1e15) sprintf("%.0f", x) else as.character(x)
  if (identical(as.numeric(t), x)) {
    return(t)
  }
  t <- sprintf("%.17g", x)
  if (identical(as.numeric(t), x)) t else NULL
}

# The form the translator writes for the condition `code` (generated code:
# the SAS truth for `filter = TRUE`, else the SAS value), whose variables
# have the types `type_of(v)` ("num" / "char", NULL: unknown): `sas_expr(
# "...")` when the code needs two or more nested helpers and the text gives
# exactly the same code again; else `code`.
sx_cond_form <- function(code, type_of, filter = TRUE) {
  if (sx_helper_depth(code) < 2L) {
    return(code)
  }
  u <- sx_unparse(code)
  if (is.null(u)) {
    return(code)
  }
  got <- tryCatch(
    {
      ent <- sx_entry(u$text)
      types <- vapply(ent$vars, function(v) type_of(v) %||% NA_character_, "")
      if (anyNA(types) || !all(types %in% c("num", "char"))) {
        NULL
      } else {
        sx_code(ent, types)
      }
    },
    error = function(e) NULL
  )
  if (is.null(got)) {
    return(code)
  }
  same <- if (filter) {
    identical(got$flt, code)
  } else {
    identical(rlang::call2("sas_true", got$val), code)
  }
  if (!same) {
    return(code)
  }
  rlang::call2("sas_expr", u$text)
}

sx_pass_on <- function() "cond_expr" %in% codegen_passes_on()

# The pass (codegen_passes.R): filter conditions and the conditions of
# sas_if_else() / sas_select() (condition form) in mutate stages.
pass_cond_expr <- function(stages, facts) {
  info <- facts$an$info
  type_of <- function(v) info[[v]]$type
  # (the R form of cg_plain_cond(): the stages are vectorised code, the
  # variables those of the step)
  pcx <- list(mode = "vec", an = facts$an)
  plain <- function(code) cg_plain_cond(code, pcx)
  for (k in seq_along(stages)) {
    s <- stages[[k]]
    if (identical(s$kind, "filter")) {
      stages[[k]]$code <- sx_cond_form(s$code, type_of, filter = TRUE)
    } else if (identical(s$kind, "mutate") && is.list(s$code)) {
      code <- s$code
      nms <- names(code) %||% rep("", length(code))
      for (j in seq_along(code)) {
        e <- code[[j]]
        if (is.call(e) && any(cond_helper_names %in% all.names(e))) {
          code[[j]] <- sx_rewrite_helpers(e, type_of, plain)
        } else if (nzchar(nms[[j]]) && !startsWith(nms[[j]], ".")) {
          code[[j]] <- sx_value_form(e, type_of)
        }
      }
      stages[[k]]$code <- code
    }
  }
  stages
}

# Calls whose value is a comparison or a logical operation (0 / 1).
sx_logic_calls <- c(names(plain_ops), "sas_and", "sas_or", "sas_not", "sas_in", "sas_between")

# The value `e` of an assignment in a mutate stage (a variable of the step,
# not a temporary): `sas_expr("...")` when it is a comparison or logical
# operation that needs two or more nested helpers and the text gives exactly
# the same code again (sx_cond_form()); else `e`.
sx_value_form <- function(e, type_of) {
  if (
    !is.call(e) ||
      !is.symbol(e[[1L]]) ||
      !(as.character(e[[1L]]) %in% sx_logic_calls) ||
      sx_helper_depth(e) < 2L
  ) {
    return(e)
  }
  code <- rlang::call2("sas_true", e)
  sx <- sx_cond_form(code, type_of, filter = FALSE)
  if (identical(sx, code)) e else sx
}

# The condition `code` (generated: sas_true(<value>)) of a branch of
# sas_if_else() / sas_select(), which take the SAS truth of a condition
# themselves (truth(), the function of sas_true()), in the form of the
# emission rule (spec 20 section 0): the R form when every comparison has one
# (`plain`: cg_plain_cond()); else the value without sas_true() when it needs
# at most one helper; else `sas_expr("...")` when the text gives the same code
# again; else the R form with the helpers left in it, or the value.
sx_arm_cond <- function(code, type_of, plain = identity) {
  if (!is.call(code) || !identical(code[[1L]], as.name("sas_true")) || length(code) != 2L) {
    return(code)
  }
  p <- plain(code)
  if (!identical(p, code) && sx_helper_depth(p) == 0L) {
    return(p)
  }
  val <- code[[2L]]
  if (sx_helper_depth(val) < 2L) {
    return(val)
  }
  sx <- sx_cond_form(code, type_of, filter = FALSE)
  if (!identical(sx, code)) {
    return(sx)
  }
  if (!identical(p, code)) p else val
}

# The conditions of the sas_if_else() / sas_select() calls in `e` (also
# nested in their values) in the translator's form; `e` contains such a
# call.
sx_rewrite_helpers <- function(e, type_of, plain = identity) {
  if (!is.call(e)) {
    return(e)
  }
  args <- as.list(e)
  h <- args[[1L]]
  hn <- if (is.symbol(h)) as.character(h) else ""
  nms <- names(args) %||% rep("", length(args))
  helper <- hn %in% cond_helper_names
  value_form <- helper && hn == "sas_select" && ".x" %in% nms
  for (k in seq_along(args)[-1L]) {
    a <- args[[k]]
    if (identical(a, quote(expr = )) || !is.call(a)) {
      next
    }
    if (helper && !nzchar(nms[[k]]) && identical(a[[1L]], as.name("~")) && length(a) == 3L) {
      if (!value_form) {
        a[[2L]] <- sx_arm_cond(a[[2L]], type_of, plain)
      }
      a[[3L]] <- sx_rewrite_helpers(a[[3L]], type_of, plain)
    } else {
      # (the caller checked that the code has a helper call; each node is
      # walked once)
      a <- sx_rewrite_helpers(a, type_of, plain)
    }
    e[[k]] <- a
  }
  e
}
