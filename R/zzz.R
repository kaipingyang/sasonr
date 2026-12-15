# Loading the package: the IDE layer subscribes to the session events
# (ide_hooks.R). The compiled code (src/) is the lexer (src/lex.cpp).

#' @useDynLib sasonr, .registration = TRUE
#' @noRd
NULL

.onLoad <- function(libname, pkgname) {
  # the methods of plan() and execute() (layout.R)
  S7::methods_register()
  ide_hooks_subscribe()
  invisible()
}
