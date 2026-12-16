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
  # one hashed %in% for all the names (not one per occurrence of a name)
  nms <- unique(all.names(code))
  nms <- nms[startsWith(nms, ".arr_")]
  nms <- nms[!nms %in% assigned]
  arrs <- nms[vapply(nms, function(nm) is.character(get0(nm, envir = env, inherits = FALSE)), NA)]
  fx <- new.env(parent = emptyenv())
  fx$env <- env
  fx$st <- st
  fx$arrs <- arrs
  # a hashed set: a name is checked in constant time, not against every array
  fx$arr_set <- list2env(stats::setNames(as.list(arrs), arrs), parent = emptyenv())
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
  # the names of the parts gathered and combined once (appending them part by
  # part copied the names found so far: time n^2 in the statements)
  c(out, unlist(lapply(as.list(e), frame_assigned), use.names = FALSE))
}

frame_subst <- function(e, fx) {
  if (is.name(e)) {
    nm <- as.character(e)
    if (nzchar(nm) && !is.null(fx$arr_set[[nm]])) {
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
  if (
    identical(e[[1]], quote(sas_as_char)) &&
      length(e) == 3L &&
      is.character(e[[2]]) &&
      length(e[[2]]) == 1L &&
      is.numeric(e[[3]]) &&
      length(e[[3]]) == 1L
  ) {
    # a character literal at the length of its variable: the same value on
    # every row (sas_as_char() writes nothing), computed once
    v <- tryCatch(sas_as_char(e[[2]], e[[3]]), error = function(err) NULL)
    if (is.character(v) && length(v) == 1L) {
      return(v)
    }
  }
  if (identical(e[[1]], quote(sas_fn_missing)) && length(e) == 2L && is.null(names(e))) {
    # MISSING() of one value: one number without the function layer
    # (frame_missing1())
    return(as.call(list(frame_missing1, frame_subst(e[[2]], fx))))
  }
  for (i in seq_along(e)) {
    a <- e[[i]]
    if (!is.null(a) && !identical(a, quote(expr = ))) {
      e[[i]] <- frame_subst(a, fx)
    }
  }
  e
}

# sas_fn_missing() in the rewritten loop: one number that is missing, 0 or
# normal is answered here (the function layer's checks pass for it and MISSING
# records nothing); any other value goes through sas_fn_missing().
frame_missing1 <- function(x) {
  if (
    is.double(x) &&
      length(x) == 1L &&
      !is.object(x) &&
      (is.na(x) || x == 0 || abs(x) >= sas_double_min)
  ) {
    return(as.numeric(is.na(x)))
  }
  sas_fn_missing(x)
}

# sas_rt_iter_begin() for the step state `st`.
frame_begin <- function(st) {
  rd <- sprintf(".rd%d", seq_along(st$readers))
  pre <- c(
    list(quote(n <- st$n + 1L), quote(st$n <- n)),
    lapply(rd, function(s) rlang::call2("<-", rlang::call2("$", as.name(s), quote(read)), FALSE))
  )
  resets <- Map(function(v, x) rlang::call2("<-", pdv_sym(v), x), names(st$reset), st$reset)
  post <- list(quote(pdv$`_n_` <- n), quote(pdv$`_error_` <- 0), "ok")
  vals <- c(list(st = st, pdv = st$pdv), stats::setNames(st$readers, rd))
  env <- list2env(vals, envir = new.env(parent = asNamespace("sasonr")))
  cmp_items_fn(NULL, unname(resets), env, pre, post, list(), list(), character())
}

# sas_rt_set_next() for the SET reader `r` and the PDV `pdv`.
frame_reader <- function(r, pdv) {
  syms <- sprintf(".c%d", seq_along(r$vars))
  reads <- lapply(seq_along(r$vars), function(j) {
    rlang::call2("<-", pdv_sym(r$vars[[j]]), rlang::call2("[[", as.name(syms[[j]]), quote(p)))
  })
  pre <- list(
    quote(p <- r$p + 1L),
    quote(r$p <- p),
    rlang::call2("if", rlang::call2(">", quote(p), r$n), quote(sas_rt_stop_step()))
  )
  post <- list(quote(r$read <- TRUE), quote(invisible(pdv)))
  vals <- c(list(r = r, pdv = pdv), stats::setNames(r$cols, syms))
  env <- list2env(vals, envir = new.env(parent = asNamespace("sasonr")))
  cmp_items_fn(NULL, reads, env, pre, post, list(), list(), "p")
}
