# Providers of the function layer (WP-14): the engine registers these in
# `.onLoad`; translated scripts and the function layer call `sas_fn_*` with
# no settings arguments.  The accessors only read registered functions or the
# cached environment they return; no engine file is called from here.

.fn_prov <- new.env(parent = emptyenv())

fn_register <- function(
  settings = NULL,
  macro_lookup = NULL,
  macro_unmask = NULL,
  sashelp_has = NULL
) {
  if (!is.null(settings)) {
    .fn_prov$settings <- settings
  }
  if (!is.null(macro_lookup)) {
    .fn_prov$macro_lookup <- macro_lookup
  }
  if (!is.null(macro_unmask)) {
    .fn_prov$macro_unmask <- macro_unmask
  }
  if (!is.null(sashelp_has)) {
    .fn_prov$sashelp_has <- sashelp_has
  }
  invisible()
}

fn_cfg <- function() {
  p <- .fn_prov$settings
  if (is.null(p)) {
    return(fn_cfg_default())
  }
  cfg <- p()
  if (is.null(cfg)) fn_cfg_default() else cfg
}

fn_in_session <- function() {
  p <- .fn_prov$settings
  !is.null(p) && !is.null(p())
}

fn_cfg_default <- function() {
  fn_cfg_default_env
}

fn_cfg_default_env <- local({
  e <- new.env(parent = emptyenv())
  e$options <- list(missing = ".")
  e$formats <- NULL
  e$busy <- FALSE
  e$rt <- NULL
  e
})

fn_macro_lookup <- function(symtab, name) {
  p <- .fn_prov$macro_lookup
  if (!is.null(p)) {
    return(p(symtab, name))
  }
  if (inherits(symtab, "sasonr_macro_session")) {
    return(NULL)
  }
  get0(tolower(name), envir = symtab, inherits = FALSE)
}

fn_macro_unmask <- function(x) {
  p <- .fn_prov$macro_unmask
  if (is.null(p)) x else p(x)
}

fn_sashelp_has <- function(name) {
  p <- .fn_prov$sashelp_has
  if (is.null(p)) FALSE else p(name)
}
