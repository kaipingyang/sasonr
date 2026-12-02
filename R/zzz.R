# Loading the package: the IDE layer subscribes to the session events
# (ide_hooks.R).

.onLoad <- function(libname, pkgname) {
  ide_hooks_subscribe()
  invisible()
}
