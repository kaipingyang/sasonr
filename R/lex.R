# Lexer: a hand-written state machine over code points, in C++ (src/lex.cpp).
#
# Regular expressions are never used to recognise statements; the lexer only
# classifies characters to build single tokens. Keywords are not reserved: every
# word is emitted as a `name` token and the parser decides its role by context.
# One C++ core gives both token tables: lex_tokens() (the parser's tokens) and,
# in its lossless mode, sas_tokens() (R/lex_lossless.R).

#' Tokenize SAS source code
#'
#' @param text SAS source (character; multiple elements are joined by newlines).
#' @param lossless If `TRUE`, return the lossless token table instead: every
#'   character of the source belongs to one row, comments, whitespace and line
#'   feeds included, so `paste0(tok$text, collapse = "")` gives the source back.
#'   `sas_lex(text, lossless = TRUE)` returns this token table directly; it is
#'   the public way to get it.
#' @return A tibble with columns `type`, `value`, `line`, `col`; with
#'   `lossless = TRUE`, a tibble with columns `id`, `kind`, `text`, `value`,
#'   `line`, `col`, `end_line`, `end_col`, where `kind` is a token type or one
#'   of `ws`, `newline`, `comment` (and `error` for characters that do not form
#'   a token).
#' @examples
#' sas_lex("x = substr(name, 1, 3); /* comment */")
#' sas_lex("x = 1; /* comment */", lossless = TRUE)
#' @export
sas_lex <- function(text, lossless = FALSE) {
  if (isTRUE(lossless)) {
    return(sas_tokens(text))
  }
  lex_tokens(text)
}

# The tokens of `text` whose first line is program line `first_line`: the
# tokens (and the line numbers of the messages) of `text` after
# `first_line - 1` line feeds, without scanning those line feeds.
lex_tokens <- function(text, first_line = 1L) {
  text <- src_utf8(paste(text, collapse = "\n"))
  r <- lex_cpp(text, as.integer(first_line), FALSE)
  lex_signal(r)
  if (r$err_kind == 1L) {
    abort_syntax(r$err_msg, r$err_line)
  } else if (r$err_kind == 2L) {
    abort_unsupported(r$err_msg, r$err_line)
  }
  value <- r$value
  if (length(r$hex)) {
    value[r$hex] <- lex_hex_values(value[r$hex])
  }
  # tibble::new_tibble(): the same object as tibble::tibble(), without its
  # per-call column checks (the lexer runs once per statement chunk)
  tibble::new_tibble(
    list(type = r$type, value = value, line = r$line, col = r$col),
    nrow = length(r$type)
  )
}

# The conditions of a lex_cpp() result other than its error: invalid UTF-8
# (the error R's own code-point decoding gives) and the warnings about an
# unmatched quote inside a comment.
lex_signal <- function(r) {
  if (isTRUE(r$invalid)) {
    stop(gettext("missing value where TRUE/FALSE needed", domain = "R"), call. = FALSE)
  }
  for (k in seq_along(r$warn_line)) {
    what <- c("%* macro comment", "* comment statement")[r$warn_what[k] + 1L]
    wl <- r$warn_line[k]
    cli::cli_warn(
      c(
        "Unmatched quote inside a {what} (line {wl}).",
        "i" = "The rest of the program is swallowed."
      ),
      class = "sasonr_unmatched_quote_in_comment"
    )
  }
}

# The values of hexadecimal numeric constants (0FX = 15) from their digits.
lex_hex_values <- function(hx) {
  vapply(
    hx,
    function(h) {
      v <- Reduce(function(a, d) a * 16 + d, strtoi(strsplit(h, "")[[1]], 16L), 0)
      format(v, scientific = FALSE)
    },
    "",
    USE.NAMES = FALSE
  )
}
