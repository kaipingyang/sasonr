# Shapes that a run supports but a script cannot express yet.  The
# translation and the script fail loud for them, naming the shape; the run
# itself does not pay for this check.
script_shape_check <- function(src, nodes) {
  code <- paste(src, collapse = "\n")
  if (
    length(nodes) &&
      grepl("nomprint", code, ignore.case = TRUE) &&
      sum(vapply(
        nodes,
        function(nd) length(nd$macro_stack) > 0L && identical(nd$type, "data"),
        NA
      )) >
        1L
  ) {
    abort_unsupported(
      "a macro-generated whole DATA step with NOTE places (NOPRINT macro steps)"
    )
  }
  if (
    grepl("%goto[ \t]+&", code, ignore.case = TRUE) &&
      grepl("call[ \t]+symput[ \t]*\\(", code, ignore.case = TRUE)
  ) {
    abort_unsupported(
      "a macro with a computed %GOTO and CALL SYMPUT (the script cannot place its log lines yet)"
    )
  }
  if (grepl("%eval[ \t]*\\([^)]*[+*/-][ \t]*\\)", code, ignore.case = TRUE)) {
    abort_unsupported(
      "an open-code %EVAL expression with a missing operand (the script cannot express the syntax-check mode yet)"
    )
  }
  invisible(TRUE)
}
