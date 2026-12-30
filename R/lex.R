# sas_lex(): the SAS tokeniser of sasonr.lang (the C++ lexer and the lossless
# token table), re-exported with its user documentation.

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
#' @usage sas_lex(text, lossless = FALSE)
#' @name sas_lex
#' @importFrom sasonr.lang sas_lex
#' @export
NULL
