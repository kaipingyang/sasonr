# Loading the package: the IDE layer subscribes to the session events
# (ide_hooks.R). The compiled code (src/) is the lexer (src/lex.cpp).

#' @useDynLib sasonr, .registration = TRUE
#' @import sasonr.functions
#' @noRd
NULL

.onLoad <- function(libname, pkgname) {
  # the S7 classes and methods (layout.R)
  S7::S7_on_load()
  ide_hooks_subscribe()
  # providers of the function layer (WP-14): settings of the active session,
  # macro lookup/quoting and the SASHELP membership test
  fn_register(
    settings = function() .active$session,
    macro_lookup = function(symtab, name) {
      if (inherits(symtab, "sasonr_macro_session")) {
        mv_get(symtab, name)
      } else {
        get0(name, envir = symtab, inherits = FALSE)
      }
    },
    macro_unmask = function(x) mq_unmask(x),
    sashelp_has = sashelp_has
  )
  invisible()
}

.onUnload <- function(libpath) {
  S7::S7_on_unload()
  invisible()
}

# (S7: the methods of generics of other packages, resolved when the package is built)
S7::S7_on_build()
