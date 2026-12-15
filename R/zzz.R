# Loading the package: the IDE layer subscribes to the session events
# (ide_hooks.R). The compiled code (src/) is the lexer (src/lex.cpp).

#' @useDynLib sasonr, .registration = TRUE
#' @noRd
NULL

.onLoad <- function(libname, pkgname) {
  # the S7 classes and methods (layout.R)
  S7::S7_on_load()
  ide_hooks_subscribe()
  invisible()
}

.onUnload <- function(libpath) {
  S7::S7_on_unload()
  invisible()
}

# (S7: the methods of generics of other packages, resolved when the package is built)
S7::S7_on_build()
