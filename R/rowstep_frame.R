# The loop's helpers written for the step ------------------------------------------
#
# In a rewritten loop the variable names of an array (`.arr_<name>`, which the
# loop does not assign) are constants of the code: a reference does not look the
# name up in the step's frame, which holds one name per array.  The calls
# sas_rt_iter_begin(.st) and sas_rt_set_next(<reader>, pdv) of a SET reader call
# functions written for the step instead (frame_begin(), frame_reader()): the
# same statements, with its readers, the values each iteration resets and the
# columns it reads written out.

frame_specialize <- function(code, env, st) {
  assigned <- frame_assigned(code)
  arrs <- unique(Filter(
    function(nm) {
      startsWith(nm, ".arr_") &&
        !nm %in% assigned &&
        is.character(get0(nm, envir = env, inherits = FALSE))
    },
    all.names(code)
  ))
  fx <- new.env(parent = emptyenv())
  fx$env <- env
  fx$st <- st
  fx$arrs <- arrs
  fx$k <- 0L
  frame_subst(code, fx)
}

# The symbols that the code assigns (the roots of the targets).
frame_assigned <- function(e) {
  if (!is.call(e)) {
    return(character())
  }
  out <- character()
  f <- e[[1]]
  if (identical(f, quote(`<-`)) || identical(f, quote(`=`)) || identical(f, quote(`<<-`))) {
    root <- e[[2]]
    while (is.call(root)) {
      root <- root[[2]]
    }
    if (is.name(root)) out <- as.character(root)
  }
  for (a in as.list(e)) {
    out <- c(out, frame_assigned(a))
  }
  out
}

frame_subst <- function(e, fx) {
  if (is.name(e)) {
    nm <- as.character(e)
    if (nzchar(nm) && nm %in% fx$arrs) {
      return(get(nm, envir = fx$env, inherits = FALSE))
    }
    return(e)
  }
  if (!is.call(e)) {
    return(e)
  }
  bound <- function(s) {
    is.name(s) &&
      nzchar(as.character(s)) &&
      exists(as.character(s), envir = fx$env, inherits = FALSE)
  }
  if (
    identical(e[[1]], quote(sas_rt_iter_begin)) &&
      length(e) == 2L &&
      bound(e[[2]]) &&
      identical(get(as.character(e[[2]]), envir = fx$env), fx$st)
  ) {
    if (is.null(fx$begin)) {
      fx$begin <- frame_begin(fx$st)
      assign(".frame_begin", fx$begin, envir = fx$env)
    }
    return(quote(.frame_begin()))
  }
  if (
    identical(e[[1]], quote(sas_rt_set_next)) &&
      length(e) == 3L &&
      identical(e[[3]], quote(pdv)) &&
      bound(e[[2]])
  ) {
    r <- get(as.character(e[[2]]), envir = fx$env)
    known <- any(vapply(fx$st$readers, identical, NA, r))
    if (known && identical(r$kind, "set") && is.null(r$rows) && is.environment(r)) {
      fx$k <- fx$k + 1L
      nm <- paste0(".frame_read", fx$k)
      assign(nm, frame_reader(r, fx$st$pdv), envir = fx$env)
      return(rlang::call2(nm))
    }
  }
  for (i in seq_along(e)) {
    a <- e[[i]]
    if (!is.null(a) && !identical(a, quote(expr = ))) {
      e[[i]] <- frame_subst(a, fx)
    }
  }
  e
}

# sas_rt_iter_begin() for the step state `st`.
frame_begin <- function(st) {
  rd <- sprintf(".rd%d", seq_along(st$readers))
  body <- c(
    list(quote(n <- st$n + 1L), quote(st$n <- n)),
    lapply(rd, function(s) rlang::call2("<-", rlang::call2("$", as.name(s), quote(read)), FALSE)),
    lapply(names(st$reset), function(v) rlang::call2("<-", pdv_sym(v), st$reset[[v]])),
    list(quote(pdv$`_n_` <- n), quote(pdv$`_error_` <- 0), "ok")
  )
  vals <- c(list(st = st, pdv = st$pdv), stats::setNames(st$readers, rd))
  env <- list2env(vals, envir = new.env(parent = asNamespace("sasonr")))
  compiler::cmpfun(rlang::new_function(NULL, rlang::call2("{", !!!body), env = env))
}

# sas_rt_set_next() for the SET reader `r` and the PDV `pdv`.
frame_reader <- function(r, pdv) {
  syms <- sprintf(".c%d", seq_along(r$vars))
  reads <- lapply(seq_along(r$vars), function(j) {
    rlang::call2("<-", pdv_sym(r$vars[[j]]), rlang::call2("[[", as.name(syms[[j]]), quote(p)))
  })
  body <- c(
    list(
      quote(p <- r$p + 1L),
      quote(r$p <- p),
      rlang::call2("if", rlang::call2(">", quote(p), r$n), quote(sas_rt_stop_step()))
    ),
    reads,
    list(quote(r$read <- TRUE), quote(invisible(pdv)))
  )
  vals <- c(list(r = r, pdv = pdv), stats::setNames(r$cols, syms))
  env <- list2env(vals, envir = new.env(parent = asNamespace("sasonr")))
  compiler::cmpfun(rlang::new_function(NULL, rlang::call2("{", !!!body), env = env))
}
