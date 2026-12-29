# Diagnostics of the function layer: message ids, severities and the bodies
# rendered for the sink.  A template has no severity prefix; `{at}` is the
# place (empty when there is none), `{argn_word}` is the word form of an
# integer `argn`, and every other `{field}` is a field passed to event().

fn_messages <- data.frame(
  id = c(
    "fn.invalid_arg",
    "fn.invalid_argn",
    "fn.invalid_what",
    "macro.blank_name",
    "macro.name_too_long",
    "fn.prxchange_arg2",
    "fn.constant_exactint_arg2",
    "fn.constant_name",
    "fn.dist_first_arg",
    "data.invalid_numeric",
    "data.invalid_numeric_value",
    "fmt.input_invalid",
    "cat.truncated",
    "cat.warning_suppressed",
    "fn.ksubstr_arg3",
    "op.div_zero",
    "op.pow_invalid",
    "num.too_large",
    "math.failed.summary",
    "data.select_unmatched"
  ),
  severity = c(
    "NOTE",
    "NOTE",
    "NOTE",
    "ERROR",
    "ERROR",
    "ERROR",
    "ERROR",
    "ERROR",
    "ERROR",
    "NOTE",
    "NOTE",
    "NOTE",
    "WARNING",
    "NOTE",
    "ERROR",
    "NOTE",
    "NOTE",
    "NOTE",
    "NOTE",
    "ERROR"
  ),
  sets_error = c(
    TRUE,
    TRUE,
    TRUE,
    TRUE,
    TRUE,
    TRUE,
    TRUE,
    TRUE,
    TRUE,
    TRUE,
    TRUE,
    TRUE,
    FALSE,
    FALSE,
    TRUE,
    TRUE,
    TRUE,
    TRUE,
    FALSE,
    TRUE
  ),
  template = c(
    "Invalid argument to function {call}{at}.",
    "Argument {argn} to function {call}{at} is invalid.",
    "Invalid {argn_word} argument to function {call}{at}.",
    "The macro variable name is either all blank or missing.",
    "Symbolic variable name {name} must be 32 or fewer characters long.",
    paste0(
      "Argument 2 to the routine PRXCHANGE, the maximum number of replacements, ",
      "must be nonnegative but the value is {value}."
    ),
    paste0(
      "The second argument to the CONSTANT function with first argument of EXACTINT ",
      "must be between 2 and 8."
    ),
    paste0(
      "The first argument of the CONSTANT function must be one of the following: BIG, ",
      "BIGRECIP, E, EULER, EXACTINT, GOLDEN, LOGBIG, LOGBIGRECIP, LOGMACEPS, LOGSMALL, ",
      "LOGSMALLRECIP, MACEPS, PI, SMALL, SMALLRECIP, SQRTBIG, SQRTMACEPS, or SQRTSMALL."
    ),
    paste0(
      "The first argument of the {fn} function must be a character string with a value of ",
      "BERNOULLI, BETA, BINOMIAL, CAUCHY, CHISQUARE, EXPONENTIAL, F, GAMMA, GAUSSIAN, ",
      "GEOMETRIC, GENPOISSON, HYPERGEOMETRIC, IGAUSS, LAPLACE, LOGISTIC, LOGNORMAL, NEGB, ",
      "NORMAL, PARETO, POISSON, T, TWEEDIE, UNIFORM, WALD, or WEIBULL."
    ),
    "Invalid numeric data, {name}='{value}' ,{at}.",
    "Invalid numeric data, '{value}' ,{at}.",
    "Invalid argument to function INPUT{at}.",
    paste0(
      "In a call to the {fn} function, the buffer allocated for the result was not long ",
      "enough to contain the concatenation of all the arguments. The correct result would ",
      "contain {n_correct} characters, but the actual result might either be truncated to ",
      "{len} character(s) or be completely blank, depending on the calling environment. ",
      "The following note indicates the left-most argument that caused truncation."
    ),
    "Further warning from this call to {fn} will be suppressed.",
    "Argument three to KSUBSTR is invalid. The value must be greater than zero.",
    "Division by zero detected{at}.",
    "Invalid argument(s) to the exponential operator \"**\"{at}.",
    "A number has become too large{at}. The number is >1.80E+308 or <-1.80E+308.",
    paste0(
      "Mathematical operations could not be performed. The result of the operation has ",
      "been set to a missing value."
    ),
    "Unsatisfied WHEN clause and no OTHERWISE clause{at}."
  ),
  wrap_indent = c(
    NA_integer_,
    NA_integer_,
    NA_integer_,
    NA_integer_,
    NA_integer_,
    NA_integer_,
    NA_integer_,
    NA_integer_,
    7L,
    NA_integer_,
    NA_integer_,
    NA_integer_,
    NA_integer_,
    NA_integer_,
    NA_integer_,
    NA_integer_,
    NA_integer_,
    NA_integer_,
    NA_integer_,
    NA_integer_
  ),
  needs_at = c(
    FALSE,
    FALSE,
    FALSE,
    FALSE,
    FALSE,
    FALSE,
    FALSE,
    FALSE,
    FALSE,
    TRUE,
    TRUE,
    FALSE,
    FALSE,
    FALSE,
    FALSE,
    FALSE,
    FALSE,
    FALSE,
    FALSE,
    TRUE
  ),
  stringsAsFactors = FALSE
)

fn_messages_info <- stats::setNames(
  lapply(seq_len(nrow(fn_messages)), function(i) as.list(fn_messages[i, , drop = FALSE])),
  fn_messages$id
)

fn_message_info <- function(id) {
  if (!is.character(id) || length(id) != 1L || is.na(id)) {
    rlang::abort("a function-layer message id must be one string", class = "sasonr_error")
  }
  info <- fn_messages_info[[id]]
  if (is.null(info)) {
    rlang::abort(
      paste0("unknown function-layer message id: ", id),
      class = "sasonr_error"
    )
  }
  info
}

# The word form of an integer field (argn): first, second, ... fifth.  Other
# values have no word form here (as in the callers before the templates).
fn_message_word <- function(x) {
  if (is.null(x) || length(x) != 1L || is.na(x)) {
    return(NA_character_)
  }
  n <- suppressWarnings(as.integer(x))
  if (is.na(n) || n < 1L || n > length(arg_ord)) {
    return(NA_character_)
  }
  arg_ord[[n]]
}

fn_message_at <- function(at) {
  if (is.null(at) || length(at) < 2L || anyNA(at[seq_len(2L)])) {
    return("")
  }
  at <- .fn_sink$place_check(at)
  if (is.null(at) || length(at) < 2L || anyNA(at[seq_len(2L)])) {
    return("")
  }
  sprintf(" at line %d column %d", as.integer(at[[1L]]), as.integer(at[[2L]]))
}

# A message that reports a data error may need its source place; only the
# engine sink requires it, because a standalone call has no program place.
fn_message_require_at <- function(rec) {
  if (!isTRUE(rec$info$needs_at)) {
    return(invisible())
  }
  at <- rec$at
  if (is.null(at) || length(at) < 2L || anyNA(at[seq_len(2L)])) {
    rlang::abort(
      paste0("function-layer message ", rec$info$id, " needs a source place"),
      class = "sasonr_error"
    )
  }
  if (!nzchar(fn_message_at(at))) {
    rlang::abort(
      paste0("function-layer message ", rec$info$id, " needs a source place"),
      class = "sasonr_error"
    )
  }
  invisible()
}

# Validate an event and keep its raw record; rendering is done at the sink.
fn_message_record <- function(id, at = NULL, fields = list()) {
  info <- fn_message_info(id)
  nm <- names(fields)
  if (length(fields) && (is.null(nm) || any(!nzchar(nm)))) {
    rlang::abort(
      paste0("the fields of function-layer message ", id, " must be named"),
      class = "sasonr_error"
    )
  }
  list(info = info, at = at, fields = fields)
}

# Render the body of a recorded event: no severity prefix and no layout.  The
# engine adds the prefix and wraps by wrap_indent; the default sink does not.
fn_message_body <- function(rec) {
  info <- rec$info
  tpl <- info$template
  at <- rec$at
  fields <- rec$fields
  at_text <- fn_message_at(at)
  # A message that reports a data error ends ` ,{at}.`; without a place
  # (a standalone call) the separator and the empty place are dropped.
  if (isTRUE(info$needs_at) && !nzchar(at_text)) {
    tpl <- sub(" ,\\{at\\}\\.$", ".", tpl)
  }
  m <- gregexpr("\\{[A-Za-z0-9_]+\\}", tpl, perl = TRUE)
  if (m[[1L]][[1L]] == -1L) {
    return(tpl)
  }
  ph <- regmatches(tpl, m)[[1L]]
  vals <- vapply(
    ph,
    function(p) {
      key <- substr(p, 2L, nchar(p) - 1L)
      if (identical(key, "at")) {
        return(at_text)
      }
      if (endsWith(key, "_word")) {
        base <- substr(key, 1L, nchar(key) - 5L)
        if (!base %in% names(fields)) {
          rlang::abort(
            paste0("function-layer message ", info$id, " has no field ", base),
            class = "sasonr_error"
          )
        }
        return(fn_message_word(fields[[base]]))
      }
      if (!key %in% names(fields)) {
        rlang::abort(
          paste0("function-layer message ", info$id, " has no field ", key),
          class = "sasonr_error"
        )
      }
      v <- fields[[key]]
      if (is.null(v) || length(v) != 1L) {
        rlang::abort(
          paste0("field ", key, " of function-layer message ", info$id, " must be one value"),
          class = "sasonr_error"
        )
      }
      as.character(v)
    },
    ""
  )
  parts <- regmatches(tpl, m, invert = TRUE)[[1L]]
  out <- character(length(parts) + length(vals))
  out[seq.int(1L, length.out = length(parts), by = 2L)] <- parts
  out[seq.int(2L, length.out = length(vals), by = 2L)] <- vals
  paste0(out, collapse = "")
}
