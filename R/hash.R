# DATA step hash objects (spec 01 §4.4): DECLARE HASH and its methods in a
# row-by-row step. A hash object is an environment: the key and data
# variables, the entries (key code -> the key and data values, see
# hash_put()) and the return code of the last method call.
#
# Return codes: 0 success; 160038 a key that is not in the hash
# object (FIND, CHECK); 160036 ADD of a key that is there already; 160032
# REMOVE of a key that is not there. REPLACE of a key that is not there adds
# it (0). A DECLARE that runs again makes a new, empty object. What is not
# supported fails loud: a failing method call used as a statement (an ERROR
# whose effect on the step is not known), OUTPUT and iterators, SUMINC:
# and the methods not listed here.
#
# MULTIDATA: 'Y' keeps every item of a key, in insertion order (a DATASET:
# loads every observation). ADD appends an item; REPLACE gives every item of
# the key the new data; REMOVE removes the key and all its items; NUM_ITEMS
# counts the items. The object has a current item (`h$cur`: the key code, its
# entry and the item's place): a successful FIND or CHECK makes the key's
# first item current, FIND_NEXT and FIND_PREV move it; a failing FIND, CHECK,
# FIND_NEXT or FIND_PREV and REMOVEDUP leave no current item. ADD, REPLACE
# and REMOVE of another key keep it; after REMOVE of its own key FIND_NEXT and
# HAS_NEXT still walk the removed items. HAS_NEXT and HAS_PREV set their RESULT:
# variable to 1 or 0 (0 without a current item) and return 0. REMOVEDUP
# removes the current item, whatever the key in the PDV (the key goes with its
# last item), and does nothing (0) without one. ORDERED: 'a' or 'd' orders the
# keys; the items of a key stay in insertion order for iterators and OUTPUT.

hash_rc_missing_key <- 160038
hash_rc_duplicate <- 160036
hash_rc_remove_missing <- 160032

#' Create a hash object (DECLARE HASH)
#'
#' `...`: the constructor arguments by tag (`dataset`, `ordered`, `hashexp`,
#' `multidata`);
#' `.work`: WORK (for DATASET:); `.lengths`: the lengths of the character
#' variables of that data set; `.load`: with data set options on DATASET:, a
#' function that reads the data set with them applied; `.vars`: its variables
#' then; `.line`: the program line.
#' @export
#' @keywords internal
sas_rt_hash_new <- function(
  ...,
  .work = NULL,
  .lengths = NULL,
  .load = NULL,
  .vars = NULL,
  .line = NULL
) {
  args <- list(...)
  line <- .line
  known <- c("dataset", "ordered", "hashexp", "multidata")
  bad <- setdiff(names(args), known)
  if (length(bad)) {
    abort_unsupported(paste0("the DECLARE HASH argument ", toupper(bad[1]), ":"), line)
  }
  h <- new.env(parent = emptyenv())
  h$keys <- character()
  h$data <- character()
  h$done <- FALSE
  h$entries <- new.env(hash = TRUE, parent = emptyenv())
  h$n_seq <- 0
  h$rc <- 0
  h$line <- line
  ord <- tolower(trimws(args$ordered %||% "no"))
  h$ordered <- switch(
    ord,
    a = ,
    ascending = ,
    y = ,
    yes = "a",
    d = ,
    descending = "d",
    n = ,
    no = "no",
    abort_unsupported(paste0("ORDERED: '", args$ordered, "'"), line)
  )
  md <- tolower(trimws(args$multidata %||% "no"))
  h$multi <- switch(
    md,
    y = ,
    yes = TRUE,
    n = ,
    no = FALSE,
    abort_unsupported(paste0("MULTIDATA: '", args$multidata, "'"), line)
  )
  h$n_items <- 0
  h$cur <- NULL
  h$dataset <- args$dataset
  h$work <- .work
  h$lengths <- .lengths
  h$load <- .load
  h$vars <- .vars
  h
}

# The entries are a hashed environment (key code -> list of the key values,
# the data values and the entry's place in the insertion order, `seq`): adding
# and finding an entry take the same time however many entries there are.  A
# key code longer than a name of an environment may be (`hash_code_max`
# bytes: a long character key) is kept in the named list `h$long` instead.

hash_code_max <- 9999L

hash_long <- function(code) nchar(code, "bytes") > hash_code_max

# The entry of key code `code`, NULL when there is none.
hash_get <- function(h, code) {
  if (hash_long(code)) h$long[[code]] else h$entries[[code]]
}

# Add the entry of key code `code` or replace its values (it keeps its place).
hash_put <- function(h, code, kv, dv) {
  old <- hash_get(h, code)
  if (is.null(old)) {
    seq <- h$n_seq <- h$n_seq + 1
    # the order of the iterators changes with the set of keys
    h$ord_codes <- NULL
  } else {
    seq <- old$seq
  }
  e <- list(key = kv, data = dv, seq = seq)
  if (hash_long(code)) {
    h$long[[code]] <- e
  } else {
    assign(code, e, envir = h$entries)
  }
  invisible()
}

# Remove the entry of key code `code`.
hash_del <- function(h, code) {
  if (hash_long(code)) {
    h$long[[code]] <- NULL
  } else {
    rm(list = code, envir = h$entries)
  }
  h$ord_codes <- NULL
  invisible()
}

# The number of entries.
hash_size <- function(h) length(h$entries) + length(h$long)

# MULTIDATA: 'Y': an entry is an environment (`key`, `items`: the data values
# of the key's items in insertion order, `seq`), so that an item is appended in
# place (env_append()), not by copying the list of items.
hash_add_item <- function(h, code, kv, dv) {
  e <- hash_get(h, code)
  if (is.null(e)) {
    e <- new.env(parent = emptyenv())
    e$key <- kv
    e$items <- list(dv)
    e$seq <- h$n_seq <- h$n_seq + 1
    if (hash_long(code)) {
      h$long[[code]] <- e
    } else {
      assign(code, e, envir = h$entries)
    }
  } else {
    env_append(e, "items", dv)
  }
  h$n_items <- h$n_items + 1
  # the order of the iterators changes with the set of items
  h$ord_codes <- NULL
  invisible()
}

# The current item of a MULTIDATA: object (NULL when there is none). After
# REMOVE of its key, FIND_NEXT and HAS_NEXT still walk the removed items; what
# the other methods do then, or after the key was added again, is not known.
hash_cur <- function(h, method, line) {
  cur <- h$cur
  if (
    !is.null(cur) &&
      isTRUE(cur$gone) &&
      (!method %in% c("find_next", "has_next") || !is.null(hash_get(h, cur$code)))
  ) {
    abort_unsupported(
      paste0("the ", toupper(method), " method after REMOVE of the key of the current item"),
      line
    )
  }
  cur
}

# Whether an iterator of hash object `h` is on an entry.
hash_iter_on <- function(h) any(vapply(h$iters, function(it) !is.null(it$cur), NA))

# The entries in insertion order, named by their key codes.
hash_entries <- function(h) {
  ents <- c(as.list(h$entries, all.names = TRUE), h$long)
  ents[order(vapply(ents, function(e) e$seq, 0, USE.NAMES = FALSE))]
}

# The key values of the entries `ents` as a data frame, one row per entry
# (column names made syntactic and unique, as as.data.frame() makes them).
hash_key_frame <- function(ents) {
  nms <- names(ents[[1]]$key)
  cols <- lapply(seq_along(nms), function(j) {
    unlist(lapply(ents, function(e) e$key[[j]]), use.names = FALSE)
  })
  names(cols) <- make.names(nms, unique = TRUE)
  structure(cols, class = "data.frame", row.names = c(NA_integer_, -length(ents)))
}

hash_key_code <- function(vals) {
  if (length(vals) == 1L) {
    return(hash_val_code(vals[[1L]]))
  }
  paste(vapply(vals, hash_val_code, "", USE.NAMES = FALSE), collapse = "\x1f")
}

# The code of one key value.
hash_val_code <- function(v) {
  if (is.character(v)) {
    return(paste0("c", sub(" +$", "", v)))
  }
  if (is.na(v)) {
    return(paste0("m", sas_miss_code(v)))
  }
  if (v == 0) {
    v <- 0
  }
  paste0("n", sprintf("%a", v))
}

hash_names <- function(args, what, line) {
  if (any(!vapply(args, function(a) is.null(a$tag), NA))) {
    abort_unsupported(paste0("tagged arguments of ", toupper(what)), line)
  }
  v <- vapply(
    args,
    function(a) {
      if (is.character(a$value) && length(a$value) == 1L) {
        tolower(trimws(a$value))
      } else {
        NA_character_
      }
    },
    ""
  )
  if (any(v %in% c("_all_"))) {
    abort_unsupported(paste0("ALL: of ", toupper(what)), line)
  }
  if (anyNA(v)) {
    abort_unsupported(paste0("arguments of ", toupper(what), " other than variable names"), line)
  }
  v
}

#' Call a method of a hash object: the PDV after the call (the return code
#' in `h$rc`, sas_rt_hash_rc())
#'
#' `...`: the arguments, named by their tags (`key = `); `.stmt`: the call is
#' a statement (a failing call is an ERROR there).
#' @export
#' @keywords internal
sas_rt_hash_call <- function(h, method, pdv, ..., .stmt = FALSE, .at = NULL) {
  if (!is.environment(h)) {
    hash_uninit(h, .at)
  }
  args <- list(...)
  stmt <- .stmt
  line <- h$line
  if (identical(h$kind, "hiter")) {
    pdv <- hiter_call(h, method, pdv, args)
    if (stmt && h$rc != 0) {
      abort_unsupported(
        paste0("a ", toupper(method), " method call statement that fails (an ERROR)"),
        line
      )
    }
    return(pdv)
  }
  # the arguments as `list(tag, value)`
  if (length(args)) {
    tags <- names(args) %||% rep("", length(args))
    args <- lapply(seq_along(args), function(k) {
      list(tag = if (nzchar(tags[k])) tags[k], value = args[[k]])
    })
  }
  h$rc <- 0
  defined <- function() {
    if (!h$done) {
      abort_unsupported(paste0("the ", toupper(method), " method before DEFINEDONE"), line)
    }
  }
  key_vals <- function() {
    if (!length(args)) {
      return(pdv_get(pdv, h$keys))
    }
    tagged <- Filter(function(a) identical(a$tag, "key"), args)
    if (length(args) && length(tagged) != length(args)) {
      abort_unsupported(paste0("arguments of the ", toupper(method), " method"), line)
    }
    if (length(tagged)) {
      if (length(tagged) != length(h$keys)) {
        abort_unsupported(paste0("KEY: arguments of the ", toupper(method), " method"), line)
      }
      return(lapply(tagged, `[[`, "value"))
    }
    pdv_get(pdv, h$keys)
  }
  # the methods of keys with several items
  multi_only <- function() {
    defined()
    if (!isTRUE(h$multi)) {
      abort_unsupported(
        paste0("the ", toupper(method), " method of a hash object without MULTIDATA: 'Y'"),
        line
      )
    }
  }
  # a change to a MULTIDATA: object while an iterator is on one of its items
  multi_unlocked <- function() {
    if (isTRUE(h$multi) && hash_iter_on(h)) {
      abort_unsupported(
        paste0(
          "the ",
          toupper(method),
          " method of a MULTIDATA: hash object while an iterator is on an item"
        ),
        line
      )
    }
  }
  switch(
    method,
    definekey = {
      h$keys <- c(h$keys, hash_names(args, method, line))
    },
    definedata = {
      if (length(args) == 1L && identical(args[[1]]$tag, "all")) {
        # ALL: 'YES': the variables of the DATASET: data set, in its order
        if (!tolower(trimws(args[[1]]$value)) %in% c("y", "yes") || is.null(h$dataset)) {
          abort_unsupported("DEFINEDATA(ALL:) without DATASET: or other than 'YES'", line)
        }
        h$data <- c(h$data, h$vars %||% tolower(names(h$work[[tolower(trimws(h$dataset))]])))
      } else {
        h$data <- c(h$data, hash_names(args, method, line))
      }
    },
    definedone = {
      if (!length(h$keys)) {
        abort_unsupported("DEFINEDONE without DEFINEKEY", line)
      }
      miss <- setdiff(c(h$keys, h$data), names(pdv))
      if (length(miss)) {
        abort_unsupported(
          paste0("the hash variable ", toupper(miss[1]), " that is not in the PDV"),
          line
        )
      }
      # without DEFINEDATA the keys are the data
      if (!length(h$data)) {
        h$data <- h$keys
      }
      h$done <- TRUE
      if (!is.null(h$dataset)) hash_load(h, pdv, line)
    },
    add = ,
    replace = {
      defined()
      # KEY: and DATA: give the values in the order of DEFINEKEY and
      # DEFINEDATA instead of the PDV's (all of them)
      kv <- pdv_get(pdv, h$keys)
      dv <- pdv_get(pdv, h$data)
      if (length(args)) {
        tags <- vapply(args, function(a) a$tag %||% "", "")
        if (
          !all(tags %in% c("key", "data")) ||
            sum(tags == "key") != length(h$keys) ||
            sum(tags == "data") != length(h$data)
        ) {
          abort_unsupported(
            paste0(
              "arguments of the ",
              toupper(method),
              " method other than all KEY: and DATA: values"
            ),
            line
          )
        }
        kv[] <- lapply(args[tags == "key"], `[[`, "value")
        dv[] <- lapply(args[tags == "data"], `[[`, "value")
        types_ok <- vapply(
          c(h$keys, h$data),
          function(v) is.character(c(kv, dv)[[v]]) == is.character(pdv[[v]]),
          NA
        )
        if (!all(types_ok)) {
          abort_unsupported(
            paste0(
              "a KEY: or DATA: value of another type than its variable (",
              toupper(method),
              ")"
            ),
            line
          )
        }
      }
      code <- hash_key_code(kv)
      have <- !is.null(hash_get(h, code))
      multi_unlocked()
      if (method == "add" && have && !isTRUE(h$multi)) {
        h$rc <- hash_rc_duplicate
      } else {
        # character values take the length of their variable
        for (v in names(dv)) {
          if (is.character(dv[[v]])) dv[[v]] <- sas_as_char(dv[[v]], nchar(pdv[[v]], "bytes"))
        }
        for (v in names(kv)) {
          if (is.character(kv[[v]])) kv[[v]] <- sas_as_char(kv[[v]], nchar(pdv[[v]], "bytes"))
        }
        if (!isTRUE(h$multi)) {
          hash_put(h, code, kv, dv)
        } else if (method == "replace" && have) {
          # every item of the key takes the new data
          e <- hash_get(h, code)
          e$items <- rep(list(dv), length(e$items))
        } else {
          hash_add_item(h, code, kv, dv)
        }
      }
    },
    find = ,
    check = {
      defined()
      code <- hash_key_code(key_vals())
      e <- hash_get(h, code)
      if (is.null(e)) {
        h$rc <- hash_rc_missing_key
        h$cur <- NULL
      } else if (isTRUE(h$multi)) {
        # the key's first item becomes the current item
        h$cur <- list(code = code, e = e, idx = 1L)
        if (method == "find") pdv <- pdv_set(pdv, e$items[[1L]][h$data])
      } else if (method == "find") {
        pdv <- pdv_set(pdv, e$data[h$data])
      }
    },
    find_next = ,
    find_prev = {
      multi_only()
      if (length(args)) {
        abort_unsupported(paste0("arguments of the ", toupper(method), " method"), line)
      }
      cur <- hash_cur(h, method, line)
      k <- if (!is.null(cur)) cur$idx + if (method == "find_next") 1L else -1L
      if (is.null(cur) || k < 1L || k > length(cur$e$items)) {
        h$rc <- hash_rc_missing_key
        h$cur <- NULL
      } else {
        h$cur$idx <- k
        pdv <- pdv_set(pdv, cur$e$items[[k]][h$data])
      }
    },
    has_next = ,
    has_prev = {
      multi_only()
      # RESULT: the name of the variable (codegen passes it as a string)
      res <- if (length(args) == 1L && identical(args[[1]]$tag, "result")) args[[1]]$value
      if (!is.character(res) || length(res) != 1L || !res %in% names(pdv)) {
        abort_unsupported(
          paste0("the ", toupper(method), " method other than with one RESULT: variable"),
          line
        )
      }
      cur <- hash_cur(h, method, line)
      r <- !is.null(cur) &&
        if (method == "has_next") cur$idx < length(cur$e$items) else cur$idx > 1L
      pdv <- pdv_set(pdv, stats::setNames(list(as.numeric(r)), res))
    },
    removedup = {
      multi_only()
      cur <- hash_cur(h, method, line)
      if (length(args)) {
        # KEY: is measured only without a current item (nothing removed)
        if (!is.null(cur)) {
          abort_unsupported("REMOVEDUP with KEY: arguments while there is a current item", line)
        }
        key_vals()
      }
      if (!is.null(cur)) {
        if (hash_iter_on(h)) {
          abort_unsupported(
            "REMOVEDUP from a hash object that an iterator has locked (an ERROR)",
            line
          )
        }
        e <- cur$e
        if (length(e$items) == 1L) {
          hash_del(h, cur$code)
        } else {
          e$items[[cur$idx]] <- NULL
          h$ord_codes <- NULL
        }
        h$n_items <- h$n_items - 1
        h$cur <- NULL
      }
    },
    output = {
      defined()
      if (length(args) != 1L || !identical(args[[1]]$tag, "dataset")) {
        abort_unsupported("OUTPUT without one DATASET: argument", line)
      }
      ds <- tolower(trimws(args[[1]]$value))
      if (h$ordered == "no") {
        abort_unsupported(
          "OUTPUT of a hash object without ORDERED: (the internal order of its entries)",
          line
        )
      }
      ents <- unname(hash_entries(h))
      keys <- if (length(ents)) hash_key_frame(ents)
      ord <- if (length(ents)) {
        sas_order(keys, names(keys), rep(h$ordered == "d", ncol(keys)))
      } else {
        integer()
      }
      # MULTIDATA: the items of a key in insertion order
      rows <- if (isTRUE(h$multi)) {
        unlist(lapply(ents[ord], function(e) e$items), recursive = FALSE, use.names = FALSE)
      } else {
        lapply(ents[ord], `[[`, "data")
      }
      h$written[[ds]] <- list(rows = rows, proto = pdv_get(pdv, h$data))
    },
    remove = {
      defined()
      code <- hash_key_code(key_vals())
      # an iterator on an entry locks the object: an ERROR
      if (any(vapply(h$iters, function(it) !is.null(it$cur), NA))) {
        abort_unsupported("REMOVE from a hash object that an iterator has locked (an ERROR)", line)
      }
      e <- hash_get(h, code)
      if (is.null(e)) {
        h$rc <- hash_rc_remove_missing
      } else {
        if (isTRUE(h$multi)) {
          h$n_items <- h$n_items - length(e$items)
          # the current item's key is gone (hash_cur())
          if (!is.null(h$cur) && identical(h$cur$code, code)) h$cur$gone <- TRUE
        }
        hash_del(h, code)
      }
    },
    abort_unsupported(paste0("the hash object method ", toupper(method)), line)
  )
  if (stmt && h$rc != 0) {
    abort_unsupported(
      paste0("a ", toupper(method), " method call statement that fails (an ERROR)"),
      line
    )
  }
  pdv
}

# DATASET: the observations of a WORK data set as entries (the first of
# several with one key; with MULTIDATA: 'Y' all of them, in their order); the values of a character variable take the length
# it has in the PDV (no WARNING).
hash_load <- function(h, pdv, line) {
  ds <- trimws(h$dataset)
  # with data set options: read with them applied (and its read NOTE)
  d <- if (!is.null(h$load)) {
    h$load()
  } else if (!grepl("^[A-Za-z_][A-Za-z0-9_]*$", ds)) {
    abort_unsupported(paste0("DATASET: '", ds, "' (a libref or data set options)"), line)
  } else {
    h$work[[tolower(ds)]]
  }
  if (is.null(d)) {
    abort_unsupported(
      paste0("DATASET: of a data set that does not exist (", toupper(ds), ")"),
      line
    )
  }
  vars <- unique(c(h$keys, h$data))
  nms <- tolower(names(d))
  miss <- setdiff(vars, nms)
  if (length(miss)) {
    abort_unsupported(paste0("DATASET: without the variable ", toupper(miss[1])), line)
  }
  cols <- lapply(stats::setNames(vars, vars), function(v) d[[match(v, nms)]])
  for (v in vars) {
    pv <- pdv[[v]]
    if (is.character(pv) != is.character(cols[[v]])) {
      abort_unsupported(
        paste0("DATASET: variable ", toupper(v), " of another type than in the PDV"),
        line
      )
    }
    if (is.character(pv)) {
      lp <- nchar(pv, "bytes")
      ld <- h$lengths[[v]]
      if (!identical(as.integer(ld), as.integer(lp))) cols[[v]] <- sas_as_char(cols[[v]], lp)
    }
  }
  multi <- isTRUE(h$multi)
  for (i in seq_len(nrow(d))) {
    kv <- lapply(h$keys, function(v) cols[[v]][[i]])
    names(kv) <- h$keys
    code <- hash_key_code(kv)
    if (multi) {
      dv <- lapply(h$data, function(v) cols[[v]][[i]])
      names(dv) <- h$data
      hash_add_item(h, code, kv, dv)
      next
    }
    if (!is.null(hash_get(h, code))) {
      next
    }
    dv <- lapply(h$data, function(v) cols[[v]][[i]])
    names(dv) <- h$data
    hash_put(h, code, kv, dv)
  }
  # its read NOTE comes before those of the step's SET and MERGE data sets
  # (the readers' counts skip it)
  if (is.null(h$load)) {
    sas_rt_note_read(d, tolower(ds))
  }
  rt <- rt_diag()
  rt$reads[[length(rt$reads)]]$hash <- TRUE
  invisible()
}

# A method call or attribute of a hash object whose DECLARE statement did not
# run (or ran without creating it): an execution-time ERROR at the object's
# position that stops the step at once (the observation is not written, no
# PDV dump).  `h`: NULL for a hash object, FALSE for a hash iterator (not
# known; fails loud).
hash_uninit <- function(h, .at) {
  if (!is.null(h) || length(.at) < 2L || anyNA(.at)) {
    abort_unsupported(
      if (is.null(h)) {
        "a method call of an uninitialized hash object without its position"
      } else {
        "a method call of a hash iterator whose DECLARE statement did not run"
      },
      .at[1L]
    )
  }
  rt <- .fn_sink$state()
  at <- .fn_sink$place_check(.at)
  rt$notes <- c(
    rt$notes,
    sprintf(
      "ERROR: Uninitialized object at line %d column %d.",
      as.integer(at[1L]),
      as.integer(at[2L])
    ),
    "ERROR: DATA STEP Component Object failure.  Aborted during the EXECUTION phase."
  )
  rt$stop_step <- TRUE
  sas_rt_stop_step()
}

#' Create a hash iterator object (DECLARE HITER) over hash object `h`
#' @export
#' @keywords internal
sas_rt_hiter_new <- function(h, .line = NULL) {
  if (!is.environment(h)) {
    abort_unsupported("DECLARE HITER of a hash object whose DECLARE statement did not run", .line)
  }
  it <- new.env(parent = emptyenv())
  it$kind <- "hiter"
  it$hash <- h
  it$cur <- NULL
  it$pos <- NULL
  it$rc <- 0
  it$line <- .line
  h$iters <- c(h$iters, list(it))
  it
}

# The entries of a hash object in its order (ORDERED: 'a' or 'd'): the key
# codes.
hash_ordered_codes <- function(h, line) {
  if (h$ordered == "no") {
    abort_unsupported(
      "a hash iterator over a hash object without ORDERED: (the internal order of its entries)",
      line
    )
  }
  # the order is kept until the set of keys changes (hash_put(), hash_del()):
  # an iterator that walks the entries sorts them once
  if (!is.null(h$ord_codes)) {
    return(h$ord_codes)
  }
  ents <- hash_entries(h)
  if (!length(ents)) {
    return(character())
  }
  keys <- hash_key_frame(ents)
  ord <- sas_order(keys, names(keys), rep(h$ordered == "d", ncol(keys)))
  codes <- names(ents)[ord]
  if (isTRUE(h$multi)) {
    # one code per item: the key code and the item's place, the items of a
    # key in insertion order (for ORDERED: 'd' too)
    n <- vapply(ents[ord], function(e) length(e$items), 0L, USE.NAMES = FALSE)
    codes <- paste0(rep(codes, n), "\x1e", sequence(n))
  }
  h$ord_codes <- codes
  h$ord_codes
}

# The data values of the entry (MULTIDATA: the item) of iterator code `code`.
hash_iter_data <- function(h, code) {
  if (!isTRUE(h$multi)) {
    return(hash_get(h, code)$data)
  }
  k <- regexpr("\x1e[0-9]+$", code)
  e <- hash_get(h, substr(code, 1L, k - 1L))
  e$items[[as.integer(substring(code, k + 1L))]]
}

# FIRST, LAST, NEXT and PREV of a hash iterator: the data variables of the
# entry into the PDV. NEXT before FIRST is FIRST, PREV before LAST
# is LAST; past the last (first) entry the call returns 160038, leaves the
# PDV and starts over (the next NEXT is FIRST); an empty hash object returns
# 160038.
hiter_call <- function(it, method, pdv, args) {
  line <- it$line
  if (length(args)) {
    abort_unsupported(paste0("arguments of the hash iterator method ", toupper(method)), line)
  }
  if (!method %in% c("first", "last", "next", "prev")) {
    abort_unsupported(paste0("the hash iterator method ", toupper(method)), line)
  }
  h <- it$hash
  if (!h$done) {
    abort_unsupported(
      paste0(
        "the ",
        toupper(method),
        " method of an iterator before DEFINEDONE of its hash object"
      ),
      line
    )
  }
  codes <- hash_ordered_codes(h, line)
  it$rc <- 0
  if (is.null(it$cur) && method == "next") {
    method <- "first"
  }
  if (is.null(it$cur) && method == "prev") {
    method <- "last"
  }
  # the place of the current entry: the place kept from the last call while
  # the entry is still there (key codes are unique, so codes[pos] == cur is
  # the place match() finds); a search only after the set of keys changed
  k <- if (is.null(it$cur)) {
    NA_integer_
  } else if (hiter_pos_valid(it, codes)) {
    it$pos
  } else {
    hiter_search(it, codes)
  }
  if (!is.null(it$cur) && is.na(k)) {
    abort_unsupported("a hash iterator whose current entry is no longer in its hash object", line)
  }
  pos <- switch(method, first = 1L, last = length(codes), "next" = k + 1L, prev = k - 1L)
  if (!length(codes) || pos < 1L || pos > length(codes)) {
    it$rc <- hash_rc_missing_key
    it$cur <- NULL
    it$pos <- NULL
    return(pdv)
  }
  it$cur <- codes[pos]
  it$pos <- pos
  pdv <- pdv_set(pdv, hash_iter_data(h, it$cur)[h$data])
  pdv
}

# The place of the current entry of iterator `it` in `codes` (a search).
hiter_search <- function(it, codes) match(it$cur, codes)

# Whether the place kept in iterator `it` still holds its current entry in
# `codes` (constant time).
hiter_pos_valid <- function(it, codes) {
  pos <- it$pos
  !is.null(pos) && pos <= length(codes) && identical(codes[[pos]], it$cur)
}

#' The data set a hash object's OUTPUT method wrote (`name`), as a tibble
#'
#' The entries at the time of the last OUTPUT to that data set.
#' @export
#' @keywords internal
sas_rt_hash_written <- function(h, name) {
  w <- if (is.environment(h)) h$written[[name]]
  if (is.null(w)) {
    abort_unsupported(paste0("a hash object OUTPUT to WORK.", toupper(name), " that did not run"))
  }
  sas_rt_rows_to_tibble(w$rows, w$proto)
}

#' The return code of the last method call of a hash object
#' @export
#' @keywords internal
sas_rt_hash_rc <- function(h) h$rc

#' The number of entries of a hash object (NUM_ITEMS)
#' @export
#' @keywords internal
sas_rt_hash_num_items <- function(h, .at = NULL) {
  if (!is.environment(h)) {
    hash_uninit(h, .at)
  }
  as.numeric(if (isTRUE(h$multi)) h$n_items else hash_size(h))
}

# Read-only look-ups of vectorised steps (hash_lookup_form()) --------------

# The code of each key: character values without trailing blanks, numbers
# exactly (-0 as 0), missing values by their kind (`.` and `.A` differ);
# several keys joined (hash_val_code() of the row-by-row objects, vectorised).
hash_codes <- function(cols) {
  one <- function(x) {
    if (is.character(x)) {
      return(paste0("c", sub(" +$", "", x)))
    }
    x <- as.double(x)
    out <- character(length(x))
    na <- is.na(x)
    out[na] <- paste0("m", sas_miss_code(x[na]))
    v <- x[!na]
    v[v == 0] <- 0
    out[!na] <- paste0("n", sprintf("%a", v))
    out
  }
  codes <- lapply(cols, one)
  if (length(codes) == 1L) codes[[1L]] else do.call(paste, c(codes, sep = "\x1f"))
}

#' A hash object's table for vectorised look-ups (DECLARE HASH with DATASET:)
#'
#' `work`: WORK; `dataset`: the data set; `keys`, `data`: the key and data
#' variables; `types`: their PDV types (`"char"`, `"num"`), by name; `lens`:
#' the PDV lengths of the character ones; `ds_lens`: the lengths of the
#' character variables in the data set; `always`: the DECLARE runs before the
#' step's first read (the table is loaded also when the step reads no row);
#' `load`: with data set options on DATASET:, a function that reads the data
#' set with them applied (and writes its read NOTE); `multi`: MULTIDATA: 'Y'
#' (a walk visits every item of a key, sas_rt_hash_walk()).
#' Loaded by sas_rt_hash_ready().
#' @export
#' @keywords internal
sas_rt_hash_table <- function(
  work,
  dataset,
  keys,
  data,
  types,
  lens = NULL,
  ds_lens = NULL,
  always = FALSE,
  load = NULL,
  multi = FALSE,
  .line = NULL
) {
  h <- new.env(parent = emptyenv())
  h$work <- work
  h$dataset <- dataset
  h$keys <- keys
  h$data <- data
  h$types <- types
  h$lens <- lens
  h$ds_lens <- ds_lens
  h$always <- always
  h$load <- load
  h$multi <- multi
  h$line <- .line
  h$loaded <- FALSE
  h$code <- character()
  h$cols <- list()
  h
}

#' Load hash table `h` (the DECLARE block of the first row) and return `df`
#'
#' `df`: the rows the step reads; a table whose DECLARE comes after the read
#' is not loaded when there is none.  `first`: the column of the iteration
#' numbers, when the DECLARE stands after other statements (it runs only when
#' the first iteration reaches it).
#' @export
#' @keywords internal
sas_rt_hash_ready <- function(df, h, first = NULL) {
  # loaded once (the DECLARE of the first row): no second load or read NOTE
  if (h$loaded || (!h$always && nrow(df) == 0L)) {
    return(df)
  }
  line <- h$line
  if (!is.null(first) && !identical(df[[first]][[1L]], 1L)) {
    # the first iteration left the step before the DECLARE: the object does
    # not exist when a later iteration calls it
    abort_unsupported("a hash object whose DECLARE the first iteration does not reach", line)
  }
  d <- if (!is.null(h$load)) h$load() else h$work[[h$dataset]]
  if (is.null(d)) {
    abort_unsupported(
      paste0("DATASET: of a data set that does not exist (", toupper(h$dataset), ")"),
      line
    )
  }
  vars <- unique(c(h$keys, h$data))
  nms <- tolower(names(d))
  miss <- setdiff(vars, nms)
  if (length(miss)) {
    abort_unsupported(paste0("DATASET: without the variable ", toupper(miss[1])), line)
  }
  cols <- lapply(stats::setNames(vars, vars), function(v) d[[match(v, nms)]])
  for (v in vars) {
    char <- identical(h$types[[v]], "char")
    if (char != is.character(cols[[v]])) {
      abort_unsupported(
        paste0("DATASET: variable ", toupper(v), " of another type than in the PDV"),
        line
      )
    }
    if (char) {
      lp <- h$lens[[v]]
      ld <- h$ds_lens[[v]]
      if (!identical(as.integer(ld), as.integer(lp))) cols[[v]] <- sas_as_char(cols[[v]], lp)
    }
  }
  h$code <- hash_codes(cols[h$keys])
  h$cols <- cols[h$data]
  h$loaded <- TRUE
  # (a load with data set options writes its own read NOTE)
  if (is.null(h$load)) {
    sas_rt_note_read(d, h$dataset)
  }
  rt <- rt_diag()
  rt$reads[[length(rt$reads)]]$hash <- TRUE
  df
}

#' Look the rows up in hash table `h`: the row of the table of each key (NA
#' where it is not there)
#'
#' `keys`: the values of the key variables, in the order of DEFINEKEY.
#' @export
#' @keywords internal
sas_rt_hash_lookup <- function(h, keys) {
  if (!h$loaded) {
    if (!length(keys[[1L]])) {
      return(integer())
    }
    abort_unsupported("a hash object look-up before its DECLARE ran", h$line)
  }
  match(hash_codes(keys), h$code)
}

#' The return code of FIND or CHECK for the rows of a look-up
#' @export
#' @keywords internal
sas_rt_hash_found_rc <- function(at) ifelse(is.na(at), hash_rc_missing_key, 0)

#' The value of data variable `var` after FIND: the table's value where the
#' key was found, `prior` elsewhere (missing without it)
#' @export
#' @keywords internal
sas_rt_hash_value <- function(h, var, at, prior = NULL) {
  if (!h$loaded) {
    # (no row was read)
    return(prior %||% if (identical(h$types[[var]], "char")) character() else numeric())
  }
  x <- h$cols[[var]][at]
  miss <- is.na(at)
  if (is.null(prior)) {
    if (identical(h$types[[var]], "char")) {
      x[miss] <- strrep(" ", h$lens[[var]])
    } else {
      x[miss] <- NA_real_
    }
    return(x)
  }
  x[miss] <- prior[miss]
  x
}

#' The FIND / FIND_NEXT walk over the items of each row's key (hash_lookup.R
#' walk_form())
#'
#' Rows whose key has a j-th item run `body` (the loop's statements, a
#' function of the data of those rows) with the data variables of that item,
#' for j = 1, 2, ...: the rows in turn hold the values the loop leaves after
#' iteration j.  Afterwards the data variables hold the last item's values
#' where the key has items (unchanged elsewhere) and `rc` is the return code
#' of the failed FIND or FIND_NEXT.  `cols`: the variables the statements
#' read or assign; `assigned`: those they assign.
#' @export
#' @keywords internal
sas_rt_hash_walk <- function(df, h, keys, rc, cols, assigned, body) {
  n <- nrow(df)
  df[[rc]] <- rep(hash_rc_missing_key, n)
  if (!n) {
    return(df)
  }
  at <- sas_rt_hash_lookup(h, lapply(keys, function(k) df[[k]]))
  # the items of a key: the table rows with its code, in table order
  code <- h$code
  grp <- match(code, code)
  ord <- order(grp, method = "radix")
  start <- match(at, grp[ord])
  cnt <- tabulate(grp, length(code))
  m <- ifelse(is.na(at), 0L, cnt[at])
  if (!isTRUE(h$multi)) {
    m <- pmin(m, 1L)
  }
  data <- h$data
  cur <- lapply(stats::setNames(assigned, assigned), function(v) df[[v]])
  other <- setdiff(cols, c(assigned, data))
  last <- rep(NA_integer_, n)
  for (j in seq_len(max(m))) {
    act <- which(m >= j)
    item <- ord[start[act] + j - 1L]
    last[act] <- item
    sub <- c(
      lapply(stats::setNames(other, other), function(v) df[[v]][act]),
      lapply(stats::setNames(data, data), function(v) h$cols[[v]][item]),
      lapply(cur, `[`, act)
    )
    res <- body(tibble::new_tibble(sub, nrow = length(act)))
    for (v in assigned) {
      cur[[v]][act] <- res[[v]]
    }
  }
  for (v in assigned) {
    df[[v]] <- cur[[v]]
  }
  hit <- which(!is.na(last))
  for (v in data) {
    x <- df[[v]]
    x[hit] <- h$cols[[v]][last[hit]]
    df[[v]] <- x
  }
  df
}
