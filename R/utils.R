# Internal utilities: classed conditions and small code-generation helpers.

# `col`, `token`: the column and text of the token the condition is about
# (fields `sas_col`, `sas_token`; the ERROR marker of the source echo).
# Fail-loud conditions are signalled without a backtrace: rlang::abort() walks
# and stores the whole call stack for every condition, which costs about
# 25 ms per call and grows with the depth of a generated pipeline.  The
# condition keeps the classes and fields of an rlang error ("rlang_error").
signal_error <- function(msg, class, ...) {
  stop(rlang::error_cnd(class, ..., message = msg, call = NULL, use_cli_format = FALSE))
}

# Signal a caught condition again.  A sasonr condition without a backtrace
# (signal_error()) goes through stop() as when it was first signalled:
# rlang::cnd_signal() would walk the call stack to record the backtrace
# that signal_error() leaves out (about 5 ms per fail-loud run, more in a
# deep pipeline).  Any other condition goes through rlang::cnd_signal().
resignal <- function(cnd) {
  if (inherits(cnd, "sasonr_error") && is.null(cnd$trace)) {
    stop(cnd)
  }
  rlang::cnd_signal(cnd)
}

sasonr_abort <- function(msg, class, line = NULL, col = NULL, token = NULL, ...) {
  if (!is.null(line) && length(line) == 1 && !is.na(line)) {
    msg <- paste0(msg, " (SAS line ", line, ")")
  }
  signal_error(
    msg,
    class = c(class, "sasonr_error"),
    sas_line = line,
    sas_col = col,
    sas_token = token,
    ...
  )
}

abort_unsupported <- function(msg, line = NULL) {
  sasonr_abort(paste("Unsupported:", msg), "sasonr_unsupported", line)
}

# Unsupported whatever the values (a type mismatch found at run time): the
# engine does not re-run a vectorised step row by row for it (run.R).
abort_unsupported_construct <- function(msg, line = NULL) {
  sasonr_abort(
    paste("Unsupported:", msg),
    c("sasonr_unsupported_construct", "sasonr_unsupported"),
    line
  )
}

abort_syntax <- function(msg, line = NULL, col = NULL, token = NULL) {
  sasonr_abort(paste("Syntax error:", msg), "sasonr_syntax_error", line, col, token)
}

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
  msg <- paste("Syntax error:", msg)
  if (!is.null(line) && length(line) == 1 && !is.na(line)) {
    msg <- paste0(msg, " (SAS line ", line, ")")
  }
  rlang::abort(
    msg,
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

# `syserr`: the SYSERR and SYSCC value of the stopped step when it differs
# from the default of its kind (engine_step_error()).
abort_runtime <- function(msg, line = NULL, syserr = NULL) {
  sasonr_abort(paste("Runtime error:", msg), "sasonr_runtime_error", line, sas_syserr = syserr)
}

# An ERROR in a global statement (OPTIONS, FILENAME ...).  `what` names the
# error and `open_code` says whether the statement stands outside a step: the
# error model (engine_global_error(), errors.R) handles only the cases it
# supports, everything else fails loud.
abort_global <- function(msg, line, what, open_code = FALSE, col = NULL, token = NULL) {
  if (!is.null(line) && length(line) == 1 && !is.na(line)) {
    msg <- paste0(msg, " (SAS line ", line, ")")
  }
  rlang::abort(
    paste("Syntax error:", msg),
    class = c("sasonr_global_error", "sasonr_syntax_error", "sasonr_error"),
    sas_line = line,
    what = what,
    open_code = open_code,
    sas_col = col,
    sas_token = token,
    sas_wrap = !is.null(col)
  )
}

`%||%` <- function(x, y) if (is.null(x)) y else x

# Split "date9" into list(base = "date", width = 9L); no regex needed.
split_trailing_digits <- function(s) {
  cp <- utf8ToInt(s)
  is_digit <- cp >= 48L & cp <= 57L
  k <- length(cp)
  while (k > 0 && is_digit[k]) {
    k <- k - 1L
  }
  base <- if (k > 0) intToUtf8(cp[seq_len(k)]) else ""
  digits <- if (k < length(cp)) intToUtf8(cp[(k + 1L):length(cp)]) else ""
  list(base = base, width = if (nzchar(digits)) as.integer(digits) else NA_integer_)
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

# R code helpers ----------------------------------------------------------

r_name <- function(x) {
  ifelse(make.names(x) == x, x, paste0("`", x, "`"))
}

r_str <- function(x) {
  vapply(x, function(s) encodeString(s, quote = "\""), character(1), USE.NAMES = FALSE)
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

r_chr_vec <- function(x) {
  if (length(x) == 0) {
    return("character()")
  }
  if (length(x) == 1) {
    return(r_str(x))
  }
  paste0("c(", paste(r_str(x), collapse = ", "), ")")
}

r_lit <- function(x) paste(deparse(x, width.cutoff = 500L), collapse = " ")

indent_lines <- function(x, n = 1L) {
  if (length(x) == 0) {
    return(x)
  }
  pad <- strrep("  ", n)
  ifelse(nzchar(x), paste0(pad, x), x)
}

`%|NA|%` <- function(x, y) if (length(x) == 0 || is.na(x)) y else unname(x)

# Whether package `pkg` is installed (its namespace is then loaded, as
# rlang::is_installed() loads it).  Called per column and per submission:
# requireNamespace() answers in microseconds once the namespace is loaded,
# rlang::is_installed() took about 7 ms per call.
pkg_installed <- function(pkg) requireNamespace(pkg, quietly = TRUE)

# Appends `value` to the list `env[[name]]`.  `env$x[[n + 1]] <- value` from a
# function copies the whole list every time (time n^2 in its length: the log
# events of a submission, the reads of a step); taking the list out of the
# environment first leaves it unshared, so it grows in place.
env_append <- function(env, name, value) {
  x <- env[[name]]
  env[[name]] <- NULL
  x[length(x) + 1L] <- list(value)
  env[[name]] <- x
  invisible()
}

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
  e$message <- paste0(e$message, " (SAS line ", line, ")")
  e
}

# The text of the ERROR for a data set that does not exist: a one-level name
# is a member of WORK, a two-level name (libref.member) names its library.
ds_missing_text <- function(name) {
  full <- ifelse(grepl(".", name, fixed = TRUE), toupper(name), paste0("WORK.", toupper(name)))
  paste0("File ", full, ".DATA does not exist.")
}
