# Macro symbol table value and boundary helpers (spec 30 Phase A1).
#
# Live macro expansion mutates environment-backed scopes on the macro session
# in place; sas_symtab is an immutable boundary value built at boundaries or
# handed to callers. Never construct one per macro write.

# Check one named character vector of macro values or reasons: names present,
# non-empty, unique, lower-cased and valid, and no missing values.
# Returns NULL when valid, else a message string.
#' @noRd
symtab_check_named_chr <- function(v, what) {
  if (!is.character(v)) {
    return(paste0("Invalid sas_symtab: ", what, " must be a character vector"))
  }
  if (anyNA(v)) {
    return(paste0("Invalid sas_symtab: ", what, " must not contain NA values"))
  }
  if (length(v) == 0L) {
    return(NULL)
  }
  nm <- names(v)
  if (is.null(nm) || length(nm) != length(v) || anyNA(nm) || any(!nzchar(nm))) {
    return(paste0("Invalid sas_symtab: ", what, " must have non-empty names for every element"))
  }
  if (anyDuplicated(nm)) {
    return(paste0("Invalid sas_symtab: ", what, " names must be unique"))
  }
  if (!identical(nm, tolower(nm))) {
    return(paste0("Invalid sas_symtab: ", what, " names must be lower-cased"))
  }
  if (!all(vapply(nm, mv_valid_name, logical(1)))) {
    return(paste0("Invalid sas_symtab: ", what, " names must be valid macro variable names"))
  }
  NULL
}

#' @noRd
sas_symtab <- S7::new_class(
  "sas_symtab",
  package = "sasonr",
  properties = list(
    globals = S7::class_character,
    locals = S7::class_list,
    local_names = S7::class_character,
    computed_goto = S7::class_logical,
    auto_unknown = S7::class_character
  ),
  validator = function(self) {
    msg <- symtab_check_named_chr(self@globals, "globals")
    if (!is.null(msg)) {
      return(msg)
    }
    for (k in seq_along(self@locals)) {
      msg <- symtab_check_named_chr(self@locals[[k]], paste0("locals[[", k, "]]"))
      if (!is.null(msg)) {
        return(msg)
      }
    }
    n <- length(self@locals)
    if (length(self@local_names) != n || length(self@computed_goto) != n) {
      return(
        "Invalid sas_symtab: local_names and computed_goto must have parallel length to locals"
      )
    }
    if (anyNA(self@local_names) || any(!nzchar(self@local_names))) {
      return("Invalid sas_symtab: local_names must be non-empty strings without NA")
    }
    if (!identical(self@local_names, tolower(self@local_names))) {
      return("Invalid sas_symtab: local_names must be lower-cased")
    }
    if (anyNA(self@computed_goto)) {
      return("Invalid sas_symtab: computed_goto must not contain NA")
    }
    symtab_check_named_chr(self@auto_unknown, "auto_unknown")
  },
  constructor = function(
    globals = character(),
    locals = list(),
    local_names = character(),
    computed_goto = logical(),
    auto_unknown = character()
  ) {
    S7::new_object(
      S7::S7_object(),
      globals = globals,
      locals = locals,
      local_names = local_names,
      computed_goto = computed_goto,
      auto_unknown = auto_unknown
    )
  }
)

# Validate arguments of a pure write transition and return lower-cased name.
#' @noRd
symtab_write_name <- function(name, value) {
  name <- tolower(as.character(name)[1L])
  if (!mv_valid_name(name)) {
    rlang::abort(paste0("Invalid symbolic variable name ", toupper(name)), class = "sasonr_error")
  }
  if (!rlang::is_string(value)) {
    rlang::abort("Macro variable value must be one non-missing string.", class = "sasonr_error")
  }
  name
}

# Replace or insert one named value in a named character vector.
#' @noRd
symtab_vec_set <- function(v, name, value) {
  v[[name]] <- value
  v
}

# Scope index for `name` in a sas_symtab: 0L global, k index into locals
# (innermost last), -1L when absent.
#' @noRd
symtab_find <- function(st, name) {
  name <- tolower(name)
  for (k in rev(seq_along(st@locals))) {
    if (name %in% names(st@locals[[k]])) {
      return(as.integer(k))
    }
  }
  if (name %in% names(st@globals)) 0L else -1L
}

# Value of `name` in a sas_symtab (string or NULL when absent).
#' @noRd
symtab_get <- function(st, name) {
  k <- symtab_find(st, name)
  if (k < 0L) {
    return(NULL)
  }
  vec <- if (k == 0L) st@globals else st@locals[[k]]
  unname(vec[[tolower(name)]])
}

# Pure %LET transition on a sas_symtab value: update existing scope (innermost
# first) else closest scope (innermost local, or global with no locals).
#' @noRd
symtab_let <- function(st, name, value) {
  name <- symtab_write_name(name, value)
  k <- symtab_find(st, name)
  if (k == 0L) {
    g <- st@globals
    g <- symtab_vec_set(g, name, value)
    return(S7::set_props(st, globals = g))
  }
  locs <- st@locals
  target <- if (k > 0L) k else length(locs)
  if (target > 0L) {
    v <- locs[[target]]
    v <- symtab_vec_set(v, name, value)
    locs[[target]] <- v
    return(S7::set_props(st, locals = locs))
  }
  g <- st@globals
  g <- symtab_vec_set(g, name, value)
  S7::set_props(st, globals = g)
}

# Pure CALL SYMPUT transition on a sas_symtab value: 'G' global, 'L' closest
# local (global with no locals), else existing scope or closest non-empty
# local (computed %GOTO frames count as non-empty), else global.
#' @noRd
symtab_symput <- function(st, name, value, scope = NULL) {
  name <- symtab_write_name(name, value)
  scope <- toupper(if (is.null(scope)) "" else as.character(scope[1L]))
  if (identical(scope, "G")) {
    return(symtab_global_set(st, name, value))
  }
  if (identical(scope, "L")) {
    k <- length(st@locals)
    if (k == 0L) {
      return(symtab_global_set(st, name, value))
    }
  } else {
    k0 <- symtab_find(st, name)
    if (k0 == 0L) {
      return(symtab_global_set(st, name, value))
    }
    if (k0 > 0L) {
      locs <- st@locals
      v <- locs[[k0]]
      v <- symtab_vec_set(v, name, value)
      locs[[k0]] <- v
      return(S7::set_props(st, locals = locs))
    }
    k <- 0L
    for (j in rev(seq_along(st@locals))) {
      if (length(st@locals[[j]]) > 0L || isTRUE(st@computed_goto[j])) {
        k <- j
        break
      }
    }
    if (k == 0L) {
      return(symtab_global_set(st, name, value))
    }
  }
  locs <- st@locals
  v <- locs[[k]]
  v <- symtab_vec_set(v, name, value)
  locs[[k]] <- v
  S7::set_props(st, locals = locs)
}

# Pure global set transition on a sas_symtab value (no touch hook).
#' @noRd
symtab_global_set <- function(st, name, value) {
  name <- symtab_write_name(name, value)
  g <- symtab_vec_set(st@globals, name, value)
  S7::set_props(st, globals = g)
}

# Pure global delete transition on a sas_symtab value (no touch hook).
#' @noRd
symtab_global_del <- function(st, name) {
  name <- tolower(as.character(name)[1L])
  g <- st@globals
  if (name %in% names(g)) {
    g <- g[setdiff(names(g), name)]
  }
  S7::set_props(st, globals = g)
}

# Pure auto_unknown update on a sas_symtab value: why NULL clears `names`,
# otherwise records reason string `why` for each name.
#' @noRd
symtab_auto_unknown_set <- function(st, names, why = NULL) {
  au <- st@auto_unknown
  nms <- tolower(names)
  if (is.null(why)) {
    au <- au[setdiff(names(au), nms)]
    if (!length(au)) {
      au <- character()
    }
  } else {
    for (nm in nms) {
      au <- symtab_vec_set(au, nm, as.character(why)[1L])
    }
  }
  S7::set_props(st, auto_unknown = au)
}

# Named character vector of string bindings in env, sorted by name (radix).
#' @noRd
symtab_env_chr <- function(env) {
  nms <- sort(ls(env, all.names = TRUE), method = "radix")
  if (!length(nms)) {
    return(character())
  }
  vals <- vapply(nms, function(x) as.character(get(x, envir = env, inherits = FALSE)), character(1))
  stats::setNames(unname(vals), nms)
}

# Apply named character vector `values` to `env` in place: remove absent
# bindings and write current bindings without replacing the environment.
#' @noRd
symtab_env_apply <- function(env, values) {
  nms <- names(values)
  drop <- setdiff(ls(env, all.names = TRUE), nms)
  if (length(drop)) {
    rm(list = drop, envir = env)
  }
  if (length(nms)) {
    list2env(as.list(values), envir = env)
  }
  invisible()
}

# Named list of the five sas_symtab property values from a live environment.
#' @noRd
symtab_snapshot_props <- function(ses) {
  nfr <- length(ses$frames)
  locs <- vector("list", nfr)
  if (nfr > 0L) {
    for (k in seq_len(nfr)) {
      locs[[k]] <- symtab_env_chr(ses$frames[[k]]$vars)
    }
  }
  local_names <- if (nfr > 0L) {
    vapply(ses$frames, function(fr) as.character(fr$name), character(1))
  } else {
    character()
  }
  computed_goto <- if (nfr > 0L) {
    vapply(ses$frames, function(fr) isTRUE(fr$computed_goto), logical(1))
  } else {
    logical()
  }
  au <- ses$auto_unknown
  au_nm <- if (length(au)) sort(names(au), method = "radix") else character()
  auto_unknown <- if (length(au_nm)) {
    vals <- vapply(au_nm, function(x) as.character(au[[x]]), character(1))
    stats::setNames(unname(vals), au_nm)
  } else {
    character()
  }
  list(
    globals = symtab_env_chr(ses$globals),
    locals = locs,
    local_names = unname(local_names),
    computed_goto = unname(computed_goto),
    auto_unknown = auto_unknown
  )
}

# Boundary snapshot of the live environment-backed symbol table as one
# sas_symtab value (innermost local frame last). Reads only; never per %LET.
#' @noRd
mv_symtab_snapshot <- function(ses) {
  p <- symtab_snapshot_props(ses)
  sas_symtab(
    globals = p$globals,
    locals = p$locals,
    local_names = p$local_names,
    computed_goto = p$computed_goto,
    auto_unknown = p$auto_unknown
  )
}

# Boundary apply of `st` to the live macro session IN PLACE. Local scopes must
# match existing frames in count: frame lists and their `vars` environments
# (and ses$globals) are never replaced, so frame identity and env references
# held by callers or SQL undo records stay valid.
#' @noRd
mv_symtab_restore <- function(ses, st) {
  if (!S7::S7_inherits(st, sas_symtab)) {
    rlang::abort("`st` must be a sas_symtab value.", class = "sasonr_error")
  }
  if (length(st@locals) != length(ses$frames)) {
    rlang::abort(
      "sas_symtab local scope count must match live frame count",
      class = "sasonr_error"
    )
  }
  symtab_env_apply(ses$globals, st@globals)
  for (k in seq_along(st@locals)) {
    symtab_env_apply(ses$frames[[k]]$vars, st@locals[[k]])
  }
  ses$auto_unknown <- if (length(st@auto_unknown)) as.list(st@auto_unknown) else list()
  invisible(ses)
}
