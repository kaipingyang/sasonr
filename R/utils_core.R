# Core-only helpers: these stay in sasonr; the shared helpers live in sasonr.functions.

# A numbered syntax ERROR (`msg` ends in "(ERROR nn-322)"): `also`, further
# numbered ERROR lines at the same token; `syserr`, the SYSERR and SYSCC value
# the stopped step sets when it differs from the default of its kind
# (engine_step_error()).
# `also_at`: for each element of `also`, NULL (the same token) or
# list(offset, token), the token `offset` columns after `col` the ERROR is
# drawn under; `extra_marks`: list(offset, token, code), an error number
# drawn under another token whose message is not written again;
# `unresolved_ref`: the error is at an unresolved macro variable reference
# (`&name`, left as written), whose column is that in the program line.
abort_syntax_numbered <- function(
  msg,
  line,
  col,
  token,
  also = NULL,
  syserr = NULL,
  also_at = NULL,
  extra_marks = NULL,
  unresolved_ref = NULL,
  before = NULL
) {
  msg_head <- paste("Syntax error:", msg)
  msg_out <- if (!is.null(line) && length(line) == 1 && !is.na(line)) {
    paste0(msg_head, " (SAS line ", line, ")")
  } else {
    msg_head
  }
  rlang::abort(
    msg_out,
    class = c("sasonr_syntax_error", "sasonr_error"),
    sas_line = line,
    sas_col = col,
    sas_token = token,
    sas_also = also,
    sas_syserr = syserr,
    sas_wrap = TRUE,
    sas_also_at = also_at,
    sas_extra_marks = extra_marks,
    sas_unresolved_ref = unresolved_ref,
    sas_before = before
  )
}

# A WHERE expression with an OF list: the OF operator is not part of the
# WHERE grammar.  The ERROR line carries the WHERE-clause message; the two
# numbered ERRORs draw the marker under the name after OF, where the parser
# stops.
abort_where_of_syntax <- function(line, col, token) {
  msg <- if (!is.null(line) && length(line) == 1L && !is.na(line)) {
    paste0("Syntax error while parsing WHERE clause. (SAS line ", line, ")")
  } else {
    "Syntax error while parsing WHERE clause."
  }
  rlang::abort(
    msg,
    class = c("sasonr_syntax_error", "sasonr_error"),
    sas_line = line,
    sas_col = col,
    sas_token = "",
    sas_also = c(
      "ERROR 22-322: Syntax error, expecting one of the following: !, !!, &, (, *, **, +, ',', -, /, <, <=, <>, =, >, >=, ?, AND, BETWEEN, CONTAINS, EQ, GE, GT, LE, LIKE, LT, NE, OR, ^=, |, ||, ~=.",
      "ERROR 76-322: Syntax error, statement will be ignored."
    ),
    sas_also_at = list(
      list(offset = 0L, token = token),
      list(offset = 0L, token = token)
    ),
    sas_wrap = TRUE,
    sas_where_of = TRUE
  )
}

# An ERROR in a global statement (OPTIONS, FILENAME ...).  `what` names the
# error and `open_code` says whether the statement stands outside a step: the
# error model (engine_global_error(), errors.R) handles only the cases it
# supports, everything else fails loud.
abort_global <- function(msg, line, what, open_code = FALSE, col = NULL, token = NULL) {
  msg_out <- if (!is.null(line) && length(line) == 1 && !is.na(line)) {
    paste0(msg, " (SAS line ", line, ")")
  } else {
    msg
  }
  rlang::abort(
    paste("Syntax error:", msg_out),
    class = c("sasonr_global_error", "sasonr_syntax_error", "sasonr_error"),
    sas_line = line,
    what = what,
    open_code = open_code,
    sas_col = col,
    sas_token = token,
    sas_wrap = !is.null(col)
  )
}

# Expand a numbered variable range such as x1-x3.
expand_numbered_range <- function(from, to, line = NULL) {
  a <- split_trailing_digits(from)
  b <- split_trailing_digits(to)
  if (is.na(a$width) || is.na(b$width) || a$base != b$base || a$width > b$width) {
    abort_syntax(paste0("invalid variable range ", from, "-", to), line)
  }
  paste0(a$base, seq(a$width, b$width))
}

r_name <- function(x) {
  ifelse(make.names(x) == x, x, paste0("`", x, "`"))
}

r_num <- function(x) {
  if (is.na(x)) {
    return("NA_real_")
  }
  if (is.infinite(x)) {
    return(if (x > 0) "Inf" else "-Inf")
  }
  s <- format(x, digits = 15)
  if (as.numeric(s) != x) {
    s <- sprintf("%.17g", x)
  }
  s
}

r_lit <- function(x) paste(deparse(x, width.cutoff = 500L), collapse = " ")

# Appends the elements of the atomic vector `value` to `env[[name]]`, in
# place as env_append() does (not `env$x <- c(env$x, value)`).
env_append_vec <- function(env, name, value) {
  x <- env[[name]]
  env[[name]] <- NULL
  n <- length(x)
  if (is.null(x)) {
    x <- value
  } else {
    x[n + seq_along(value)] <- value
  }
  env[[name]] <- x
  invisible()
}

# `lst[[k]]` for every name `k` of `keys` (NULL where `lst` has no element of
# that name): one hashed match() instead of a scan of the list per name, which
# made per-variable lookups in step metadata quadratic in the number of
# variables.
list_lookup <- function(lst, keys) {
  out <- vector("list", length(keys))
  if (length(lst) && length(keys)) {
    i <- match(keys, names(lst))
    i[is.na(keys) | !nzchar(keys)] <- NA_integer_
    ok <- !is.na(i)
    out[ok] <- lst[i[ok]]
  }
  out
}

has_sas_line <- function(e) {
  ln <- e$sas_line
  length(ln) == 1L && !is.na(ln)
}

# `e` with the SAS line `line` (its message ends in "(SAS line N)", as
# sasonr_abort() writes it); `e` itself when `line` is NULL.
cnd_at_line <- function(e, line) {
  if (is.null(line)) {
    return(e)
  }
  e$sas_line <- line
  msg <- paste0(e$message, " (SAS line ", line, ")")
  e$message <- msg
  e
}

# The text of the ERROR for a data set that does not exist: a one-level name
# is a member of WORK, a two-level name (libref.member) names its library.
ds_missing_text <- function(name) {
  full <- ifelse(grepl(".", name, fixed = TRUE), toupper(name), paste0("WORK.", toupper(name)))
  paste0("File ", full, ".DATA does not exist.")
}
