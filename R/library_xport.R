# Writing through the XPORT engine (LIBNAME libref XPORT "file"): a member is
# written as a version 5 transport file with haven::write_xpt(version = 5).
#
# What the engine does, as documented for SAS 9.4 (XPORT engine, version 5
# limits):
#   * member and variable names are stored in upper case;
#   * a character variable longer than 200 is truncated to 200, with
#     "NOTE: The variable length for <var> has been truncated to 200 for the
#     V6 engine.";
#   * a variable label longer than 40 is truncated to 40, with "NOTE: The
#     variable label <label> has been truncated to <first 40>."; a data set
#     label longer than 40 is truncated without a NOTE;
#   * numbers are stored in IBM floating point: 0 < |x| < 16^-65 becomes
#     +-16^-65 (haven writes 0, so the value is set before writing), |x| >=
#     16^63 the largest IBM number (haven does the same);
#   * each DATA step rewrites the whole file: only the member of the last
#     step stays. Several members come from PROC COPY, in the order it copies
#     them (each member is written on its own and the files are joined, the
#     library header of the later ones left out).
# The session then holds each member as the file gives it back
# (lib_read_xpt()).
#
# Fails loud: a name, member name or format name longer than 8 (an ERROR in
# SAS), 2^249 <= |x| < 16^63 (haven saturates these values early), a numeric
# length below 8, a non-ASCII name, label or value, a DATA step writing two
# members of one transport library, PROC COPY with values to truncate, any
# other step writing to the library, a stopped step.

# The smallest IBM number (16^-65) and the bounds of the values haven writes
# differently from the XPORT engine.
xpt_ibm_min <- 2^-260
xpt_haven_sat <- 2^249
xpt_ibm_max <- 2^252

# The member `key` (WORK form, metadata `m`) checked against the version 5
# limits: list(notes, df) with the NOTEs of the truncations and the data
# frame for haven::write_xpt().
lib_xport_member <- function(d, m, key) {
  what <- toupper(key)
  mem <- lib_key_mem(key)
  if (nchar(mem) > 8L) {
    abort_unsupported(paste0(
      "the ERROR of a member name longer than 8 in a transport file (",
      what,
      ")"
    ))
  }
  if (nzchar(m@typemem)) {
    abort_unsupported(paste0("the data set type of ", what, " in a transport file"))
  }
  notes <- character()
  cols <- vector("list", length(m@names))
  for (j in seq_along(m@names)) {
    v <- m@names[[j]]
    disp <- m@disp[[j]]
    if (nchar(disp, "bytes") > 8L) {
      abort_unsupported(paste0(
        "the ERROR of the variable name ",
        disp,
        " (longer than 8) in a transport file (",
        what,
        ")"
      ))
    }
    for (f in list(m@formats[[j]], m@informats[[j]])) {
      if (!is.null(f) && nchar(paste0(if (isTRUE(f$char)) "$", f$name)) > 8L) {
        abort_unsupported(paste0(
          "the ERROR of the format name ",
          toupper(f$name),
          " (longer than 8) in a transport file (",
          what,
          ")"
        ))
      }
    }
    # (the label NOTE of a variable comes before its length NOTE)
    lab <- m@labels[[j]]
    if (!is.null(lab)) {
      if (!stringi_ascii(lab)) {
        abort_unsupported(paste0("a non-ASCII label in a transport file (", what, ")"))
      }
      if (nchar(lab) > 40L) {
        short <- substr(lab, 1L, 40L)
        notes <- c(
          notes,
          paste0("NOTE: The variable label ", lab, " has been truncated to ", short, ".")
        )
        lab <- short
      }
    }
    len <- as.integer(m@lengths[[j]])
    x <- d[[v]]
    if (m@types[[j]] == "char") {
      x <- sub(" +$", "", x)
      if (any(!stringi_ascii(x))) {
        abort_unsupported(paste0("a non-ASCII value of ", toupper(v), " in a transport file"))
      }
      if (len > 200L) {
        notes <- c(
          notes,
          paste0(
            "NOTE: The variable length for ",
            disp,
            " has been truncated to 200 for the V6 engine."
          )
        )
        len <- 200L
        x <- substr(x, 1L, 200L)
      }
    } else {
      if (len != 8L) {
        abort_unsupported(paste0(
          "the numeric length ",
          len,
          " of ",
          toupper(v),
          " in a transport file (",
          what,
          ")"
        ))
      }
      code <- sas_miss_code(x)
      x <- as.double(x)
      a <- abs(x)
      if (any(!is.na(a) & a >= xpt_haven_sat & a < xpt_ibm_max)) {
        abort_unsupported(paste0(
          "a value of ",
          toupper(v),
          " between 2**249 and 16**63 in a transport file"
        ))
      }
      tiny <- which(!is.na(a) & a > 0 & a < xpt_ibm_min)
      x[tiny] <- sign(x[tiny]) * xpt_ibm_min
      x <- lib_haven_missing(x, code)
    }
    if (!stringi_ascii(disp)) {
      abort_unsupported(paste0("a non-ASCII name in a transport file (", what, ")"))
    }
    ftext <- function(f) if (!is.null(f)) sub("[.]$", "", toupper(f$text))
    attr(x, "haven_meta") <- haven::meta_var_sas(
      format = ftext(m@formats[[j]]),
      informat = ftext(m@informats[[j]]),
      width = len
    )
    if (!is.null(lab)) {
      attr(x, "label") <- lab
    }
    cols[[j]] <- x
  }
  names(cols) <- toupper(m@disp)
  df <- tibble::new_tibble(cols, nrow = nrow(d))
  if (nzchar(m@memlabel)) {
    if (!stringi_ascii(m@memlabel)) {
      abort_unsupported(paste0("a non-ASCII data set label in a transport file (", what, ")"))
    }
    attr(df, "label") <- substr(m@memlabel, 1L, 40L)
  }
  list(notes = notes, df = df)
}

# Special missing values (sasonr's codes) as haven's tagged NA.
lib_haven_missing <- function(x, code) {
  x[!is.na(code) & code == 1L] <- NA_real_
  sp <- which(!is.na(code) & code != 1L)
  if (length(sp)) {
    x[sp] <- lib_tagged_na()[code[sp] + 1L]
  }
  x
}

# haven's tagged NA of ._, . and .A-.Z (codes 0-27; haven::tagged_na()
# without haven): R's NA with the lower-case tag in byte 4 of the
# little-endian form (byte 3 big-endian). Built once.
lib_tagged_na <- local({
  tab <- NULL
  function() {
    if (is.null(tab)) {
      tags <- c("_", ".", letters)
      at <- if (.Platform$endian == "little") 5L else 4L
      tab <<- vapply(
        tags,
        function(t) {
          b <- writeBin(NA_real_, raw(), endian = .Platform$endian)
          b[at] <- charToRaw(t)
          readBin(b, "double", endian = .Platform$endian)
        },
        0,
        USE.NAMES = FALSE
      )
    }
    tab
  }
})

# The XPORT checks of the output data sets of a finished DATA step before its
# log: the truncation NOTEs go before the step's data set NOTEs. The members
# checked are recorded for lib_flush() (eng$xport_ready).
lib_xport_step_notes <- function(eng, step, tr, env, stopped) {
  session <- eng$session
  if (!length(session$libs)) {
    return(invisible())
  }
  keys <- Filter(
    function(nm) {
      grepl(".", nm, fixed = TRUE) &&
        identical(session$libs[[lib_key_ref(nm)]]$engine, "XPORT")
    },
    tr$outputs
  )
  if (!length(keys)) {
    return(invisible())
  }
  if (stopped || isTRUE(eng$syntax_check)) {
    abort_unsupported(
      paste0("a stopped step writing ", toupper(keys[[1]]), " through the XPORT engine"),
      step$line
    )
  }
  notes <- character()
  for (k in keys) {
    d <- get0(k, envir = session$work, inherits = FALSE)
    if (is.null(d)) {
      next
    }
    notes <- c(notes, lib_xport_member(d, session$meta[[k]], k)$notes)
  }
  eng$xport_ready <- keys
  if (length(notes) && isTRUE(session$options$notes) && eng$step_notes) {
    log_buffer_add(env, notes)
  }
  invisible()
}

# Write the changed members `keys` of the transport library `lib` (in that
# order) to its file; the session then holds them as the file gives them back.
lib_write_xpt <- function(session, lib, keys) {
  if (!haven_writes_sas()) {
    abort_unsupported(paste0("writing ", toupper(keys[1]), " (needs haven 2.6.0.9000 or later)"))
  }
  f <- lib$path
  parts <- character(length(keys))
  on.exit(unlink(parts))
  back <- vector("list", length(keys))
  for (i in seq_along(keys)) {
    k <- keys[[i]]
    got <- lib_xport_member(get(k, envir = session$work), session$meta[[k]], k)
    parts[i] <- tempfile(tmpdir = dirname(f), fileext = ".xpt.tmp")
    tryCatch(
      haven::write_xpt(got$df, parts[i], version = 5, name = toupper(lib_key_mem(k))),
      error = function(e) {
        abort_unsupported(paste0("writing ", toupper(k), ": ", conditionMessage(e)))
      }
    )
    back[[i]] <- lib_read_xpt(parts[i], lib_key_ref(k), lib_key_mem(k), NULL)
  }
  # the members after one library header (3 records of 80 bytes)
  raw <- lapply(seq_along(parts), function(i) {
    b <- readBin(parts[i], "raw", file.info(parts[i])$size)
    if (i > 1L) b[-seq_len(240L)] else b
  })
  tmp <- tempfile(tmpdir = dirname(f), fileext = ".xpt.tmp")
  on.exit(unlink(tmp), add = TRUE)
  writeBin(unlist(raw, use.names = FALSE), tmp)
  if (!file.rename(tmp, f)) {
    abort_unsupported(paste0("writing ", toupper(keys[1]), " (the file cannot be replaced)"))
  }
  sig <- lib_file_sig(f)
  for (i in seq_along(keys)) {
    k <- keys[[i]]
    g <- back[[i]]
    # (a transport file records no sort information)
    meta <- g$meta
    old_order <- attr(meta, "sasonr_meta_order", exact = TRUE)
    if (is.null(old_order)) {
      old_order <- names(meta_list(meta))
    }
    meta@sort_validated <- FALSE
    meta@sortedby <- NULL
    meta@sort_known <- FALSE
    attr(meta, "sasonr_meta_order") <- c(old_order, "sortedby_unknown")
    assign(k, g$data, envir = session$work)
    session$meta[[k]] <- meta
    session$lib_files[[k]] <- list(path = f, sig = sig, ceda = FALSE, data = g$data, meta = meta)
  }
  invisible()
}
