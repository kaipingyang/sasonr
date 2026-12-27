# The text of a script (or of one step of it) with every call on one line:
# sas_script() breaks a call that is longer than the line into one argument
# per line, and the tests match parts of a call.
script_flat <- function(x) {
  txt <- paste(as.character(x), collapse = "\n")
  txt <- gsub("[|]>\n *", "|> ", txt)
  txt <- gsub("[(]\n *", "(", txt)
  txt <- gsub(",\n *", ", ", txt)
  txt <- gsub("=\n *", "= ", txt)
  txt <- gsub("\n *[)]", ")", txt)
  strsplit(txt, "\n", fixed = TRUE)[[1]]
}
