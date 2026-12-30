# Loading the package: the IDE layer subscribes to the session events
# (ide_hooks.R). The lexer is in sasonr.lang.

#' @useDynLib sasonr, .registration = TRUE
#' @import sasonr.functions
#' @import sasonr.lang
#' @import sasonr.ods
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
  # providers of the ODS layer: the HTML table renderers and PROC labels
  ods_register("html_template", "print", html_base_print)
  ods_register("html_template", "tabulate", html_base_tabulate)
  ods_register("html_template", "sql", html_base_sql)
  ods_register("proc_label", "lookup", proc_label)
  invisible()
}

.onUnload <- function(libpath) {
  S7::S7_on_unload()
  invisible()
}

# (S7: the methods of generics of other packages, resolved when the package is built)
S7::S7_on_build()
