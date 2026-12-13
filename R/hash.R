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

hash_rc_missing_key <- 160038
hash_rc_duplicate <- 160036
hash_rc_remove_missing <- 160032

#' Create a hash object (DECLARE HASH)
#'
#' `...`: the constructor arguments by tag (`dataset`, `ordered`, `hashexp`);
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
  known <- c("dataset", "ordered", "hashexp")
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
sas_rt_hash_call <- function(h, method, pdv, ..., .stmt = FALSE) {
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
      if (method == "add" && have) {
        h$rc <- hash_rc_duplicate
      } else {
        # character values take the length of their variable
        for (v in names(dv)) {
          if (is.character(dv[[v]])) dv[[v]] <- sas_as_char(dv[[v]], nchar(pdv[[v]], "bytes"))
        }
        for (v in names(kv)) {
          if (is.character(kv[[v]])) kv[[v]] <- sas_as_char(kv[[v]], nchar(pdv[[v]], "bytes"))
        }
        hash_put(h, code, kv, dv)
      }
    },
    find = ,
    check = {
      defined()
      code <- hash_key_code(key_vals())
      e <- hash_get(h, code)
      if (is.null(e)) {
        h$rc <- hash_rc_missing_key
      } else if (method == "find") {
        pdv <- pdv_set(pdv, e$data[h$data])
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
      h$written[[ds]] <- list(rows = lapply(ents[ord], `[[`, "data"), proto = pdv_get(pdv, h$data))
    },
    remove = {
      defined()
      code <- hash_key_code(key_vals())
      # an iterator on an entry locks the object: an ERROR
      if (any(vapply(h$iters, function(it) !is.null(it$cur), NA))) {
        abort_unsupported("REMOVE from a hash object that an iterator has locked (an ERROR)", line)
      }
      if (is.null(hash_get(h, code))) h$rc <- hash_rc_remove_missing else hash_del(h, code)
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
# several with one key); the values of a character variable take the length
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
  for (i in seq_len(nrow(d))) {
    kv <- lapply(h$keys, function(v) cols[[v]][[i]])
    names(kv) <- h$keys
    code <- hash_key_code(kv)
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

#' Create a hash iterator object (DECLARE HITER) over hash object `h`
#' @export
#' @keywords internal
sas_rt_hiter_new <- function(h, .line = NULL) {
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
  h$ord_codes <- names(ents)[sas_order(keys, names(keys), rep(h$ordered == "d", ncol(keys)))]
  h$ord_codes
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
  e <- hash_get(h, it$cur)
  pdv <- pdv_set(pdv, e$data[h$data])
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
sas_rt_hash_num_items <- function(h) as.numeric(hash_size(h))
