# Lossless lexer: the token table behind sas_lex(lossless = TRUE).
#
# The lossless mode of the C++ lexer behind sas_lex() (src/lex.cpp), with
# the characters sas_lex() skips kept as rows of their own: `ws` (a run of
# blanks, tabs and other spaces), `newline` (one line feed, with the carriage
# return before it) and `comment` (`/* ... */`, `%* ... ;` and statement `* ... ;` comments, the
# semicolon included). Every other row is the sas_lex() token with the same
# kind, value, line and column; tokens_semantic() gives that stream back.
#
# Contract: paste0(tok$text, collapse = "") is the source exactly, where the
# source is `paste(code, collapse = "\n")` converted with src_utf8() (a latin1
# string comes back as the same characters in UTF-8).
#
# Positions. `line` and `col` count characters with carriage returns removed,
# as sas_lex() does; `end_line`/`end_col` are the position of the last
# character (for a zero-width row, the column before `col`). A carriage return
# belongs to the row that follows it, so `\r\n` is one `newline` row; one at the
# very end of the source joins the last row.
#
# Inputs sas_lex() rejects still give a complete table; the first such error is
# kept in the attribute "lex_error" and tokens_semantic() signals it:
# - an unterminated `/*` comment: a `comment` row up to the end;
# - an unterminated quoted string: an `error` row up to the end;
# - an unexpected character, a hexadecimal constant with too many digits: an
#   `error` row for those characters;
# - a semicolon inside DATALINES data: the line stays a `datalines` row.
# The text after `DATALINES;` on the statement line is a `ws` row when blank and
# a `comment` row when it holds only blanks and closed `/* */` comments. Other
# text there (sas_lex() fails loud on it) is lexed as ordinary tokens and the
# lines that follow are not read as data.

trivia_kinds <- c("ws", "newline", "comment")

sas_tokens <- function(code) {
  code <- src_utf8(paste(code, collapse = "\n"))
  r <- lex_cpp(code, 1L, TRUE)
  lex_signal(r)
  ntok <- length(r$kind)
  if (ntok == 0L && r$norig > 0L) {
    # only carriage returns
    return(tibble::new_tibble(
      list(
        id = 1L,
        kind = "ws",
        text = code,
        value = "",
        line = 1L,
        col = 1L,
        end_line = 1L,
        end_col = 0L
      ),
      nrow = 1L
    ))
  }
  value <- r$value
  if (length(r$hex)) {
    value[r$hex] <- lex_hex_values(value[r$hex])
  }
  out <- tibble::new_tibble(
    list(
      id = seq_len(ntok),
      kind = r$kind,
      text = r$text,
      value = value,
      line = r$line,
      col = r$col,
      end_line = r$end_line,
      end_col = r$end_col
    ),
    nrow = ntok
  )
  # the first error sas_lex() would raise, kept for tokens_semantic()
  if (r$err_kind > 0L) {
    abort <- if (r$err_kind == 1L) abort_syntax else abort_unsupported
    attr(out, "lex_error") <- tryCatch(abort(r$err_msg, r$err_line), error = identity)
  }
  out
}

# The sas_lex() token stream of a lossless table: the rows that are not
# whitespace, line feeds or comments, as columns `type`, `value`, `line`, `col`.
# A table holding an input sas_lex() rejects signals the same error.
tokens_semantic <- function(tok) {
  err <- attr(tok, "lex_error")
  if (!is.null(err)) {
    stop(err)
  }
  k <- !tok$kind %in% trivia_kinds
  tibble::new_tibble(
    list(
      type = tok$kind[k],
      value = tok$value[k],
      line = tok$line[k],
      col = tok$col[k]
    ),
    nrow = sum(k)
  )
}
