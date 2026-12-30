# Text helpers of the ODS package.

# Lines as the text log shows them: each element split at "\n".  An element
# of PUT output (`put`) is always written: an empty element is an empty line
# and a trailing "\n" ends with an empty line (a PUT line whose values are
# blank).  An empty element of a message is no line (an empty line inside an
# element is kept).  No element is NA (an internal error).
log_split_lines <- function(x, put = rep(FALSE, length(x))) {
  x <- as.character(x)
  if (anyNA(x)) {
    rlang::abort("log_split_lines(): an NA log line.", .internal = TRUE)
  }
  x[put] <- paste0(x[put], "\n")
  parts <- strsplit(x, "\n", fixed = TRUE)
  list(lines = unlist(parts) %||% character(), put = rep(put, lengths(parts)))
}

log_html_escape <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  gsub(">", "&gt;", x, fixed = TRUE)
}
