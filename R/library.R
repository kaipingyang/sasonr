# Permanent libraries (LIBNAME). A member of a library that a step reads or
# writes lives in the session's WORK environment and metadata under its
# two-level key "ref.member" (lower case; a WORK key never contains a dot), so
# every reader and writer of WORK works on it unchanged. What lists WORK
# skips those keys (work_members()).
#
# Reading (lib_prepare(), before a step is analysed): a member is read from
# its file unless the session holds it and the file still has the signature
# (size, modification time) the session recorded when it last read or wrote
# it. A .sas7bdat member: the values with haven::read_sas(), the attributes of
# its variables (type, length, format, informat, label), their order and the
# data set label from haven's meta(); the file header (layout, host, encoding)
# from sas7bdat_header(); the stored numbers of date, datetime and time
# variables from a copy of the file without formats (haven would convert
# them, sas7bdat_unformatted_copy()). A member of a transport (XPORT) file:
# the attributes from the NAMESTR records (xpt_meta()). A file that is not
# native to the session (Linux x64, UTF-8) is read through Cross Environment
# Data Access, with its NOTE at every step that reads it.
#
# Writing (lib_flush(), after each step): every member key the step created or
# replaced is written to <directory>/<member>.sas7bdat with
# haven::write_sas() (haven 2.6.0.9000 or later), which keeps the values, the variable names and order,
# the types, character lengths, formats, informats and variable labels. A
# member whose attributes the file cannot hold (a numeric length below 8, a
# data set label, a special data set type) fails loud. The sort information of
# a member is kept by the session only: a member read from a file has unknown
# sort information (PROC CONTENTS of it fails loud).
#
# Writing through the XPORT engine: library_xport.R.
#
# What the files do not give fails loud: an index or a view of the member, a
# big-endian file, reading a non-ASCII name, label or value, reading a
# transport file with several members, writing to a library assigned with
# ACCESS=READONLY.

# The path of the Physical Name line of the LIBNAME NOTE: the full path of
# the library (a relative path is taken from the working directory). When
# "      Physical Name: <path>" is longer than LINESIZE= the name stands alone
# and the path follows on lines indented by 6, LINESIZE= - 6 columns of it
# each: cut after the last blank within those columns, or at the column
# when they hold no blank. list(lines, known): `lines` is the path when it
# fits, else its pieces; `known` is FALSE for a wrapped path with a leading,
# trailing or doubled blank (where the cut goes is not known).
lib_physical_lines <- function(path, ls = rt_linesize()) {
  full <- normalizePath(path, winslash = "/", mustWork = FALSE)
  if (nchar(full) + 21L <= ls) {
    return(list(lines = full, known = TRUE))
  }
  w <- ls - 6L
  known <- !grepl("^ | $|  ", full)
  out <- character()
  rest <- full
  while (nchar(rest) > w) {
    head <- substr(rest, 1L, w)
    blanks <- gregexpr(" ", head, fixed = TRUE)[[1]]
    cut <- if (blanks[1] > 0L) max(blanks) else w
    out <- c(out, sub(" +$", "", substr(rest, 1L, cut)))
    rest <- substr(rest, cut + 1L, nchar(rest))
  }
  list(lines = c(out, rest), known = known)
}

lib_is_key <- function(key) grepl(".", key, fixed = TRUE)

lib_key_ref <- function(key) sub("[.].*$", "", key)
lib_key_mem <- function(key) sub("^[^.]*[.]", "", key)

# The library references of a parsed step: list(key, libref, member, role,
# line), one per occurrence, in the order of the parse tree (preorder). `role`
# is "input" unless the reference names an output data set. A walk with an
# explicit stack: a recursion per level of a long expression (a left-nested
# chain of 800 terms) exhausted the C stack.
lib_step_refs <- function(x) {
  out <- list()
  stack <- list(x)
  n <- 1L
  # in a DATA step a reference is never inside an expression (parse_ds_ref()
  # is not called by the expression parser): expression trees are skipped
  data_step <- identical(x$type, "data")
  while (n > 0L) {
    node <- stack[[n]]
    n <- n - 1L
    if (!is.list(node) || (data_step && is.character(node$node))) {
      next
    }
    if (
      is.character(node$libref) &&
        length(node$libref) == 1L &&
        is.character(node$member) &&
        length(node$member) == 1L &&
        !node$libref %in% c("work", "sashelp", "dictionary")
    ) {
      out[[length(out) + 1L]] <- list(
        key = paste0(node$libref, ".", node$member),
        libref = node$libref,
        member = node$member,
        role = node$role %||% "input",
        line = node$line,
        options = node$options
      )
    }
    # (only the lists inside it can hold a reference)
    kids <- unname(unclass(node))
    kids <- kids[vapply(kids, is.list, NA)]
    k <- length(kids)
    if (k > 0L) {
      stack[n + seq_len(k)] <- rev(kids)
      n <- n + k
    }
  }
  out
}

# The metadata a step is analysed with (its library members were loaded by
# lib_prepare()).
lib_step_meta <- function(session, step) {
  if (identical(step$type, "data") && !step_reads_dataset(step)) {
    return(list())
  }
  lapply(session$meta, meta_list)
}

# Whether a DATA step reads a data set (SET, MERGE, UPDATE or a hash
# DECLARE DATASET=); a step with no reader needs no input metadata.
step_reads_dataset <- function(step) {
  stmt_reads <- function(s) {
    if (!is.list(s)) {
      return(FALSE)
    }
    if (identical(s$stmt, "declare") || !is.null(s$datasets)) {
      return(TRUE)
    }
    for (nm in c("body", "then", "else")) {
      v <- s[[nm]]
      if (!is.list(v)) {
        next
      }
      if (!is.null(v$stmt)) {
        if (stmt_reads(v)) {
          return(TRUE)
        }
      } else if (any(vapply(v, stmt_reads, NA))) {
        return(TRUE)
      }
    }
    FALSE
  }
  any(vapply(step$stmts, stmt_reads, NA))
}

# Load the library members a step reads and check those it writes; the CEDA
# NOTE for each member read from a file that is not native to the session.
lib_prepare <- function(eng, step) {
  refs <- lib_step_refs(step)
  if (!length(refs)) {
    return(invisible())
  }
  if (identical(step$type, "proc") && identical(step$name, "datasets")) {
    abort_unsupported(
      paste0(
        "PROC ",
        toupper(step$origin %||% "datasets"),
        " with a member of a permanent library"
      ),
      refs[[1]]$line
    )
  }
  session <- eng$session
  keys <- vapply(refs, `[[`, "", "key")
  roles <- vapply(refs, `[[`, "", "role")
  ceda <- character()
  for (k in unique(keys)) {
    r <- refs[[match(k, keys)]]
    lib <- session$libs[[r$libref]]
    if (is.null(lib)) {
      abort_unsupported(paste0("library ", toupper(r$libref), " (no LIBNAME assigns it)"), r$line)
    }
    if (any(roles[keys == k] == "output")) {
      lib_check_output(lib, k, r$line, step = step, input = any(roles[keys == k] == "input"))
    }
    if (any(roles[keys == k] == "input")) {
      got <- lib_load(session, k, r$line, need = lib_step_need(step, refs[keys == k]))
      if (isTRUE(got$ceda)) ceda <- c(ceda, k)
    }
  }
  # one member of a transport library per step (each step rewrites the file)
  out <- unique(keys[roles == "output"])
  xp <- out[vapply(out, function(k) identical(session$libs[[lib_key_ref(k)]]$engine, "XPORT"), NA)]
  if (anyDuplicated(lib_key_ref(xp))) {
    abort_unsupported(
      paste0("a step writing two members of the transport library ", toupper(lib_key_ref(xp[1]))),
      refs[[1]]$line
    )
  }
  if (length(ceda) && isTRUE(session$options$notes)) {
    for (k in ceda) {
      r <- refs[[match(k, keys)]]
      log_emit(
        eng,
        id = "lib.ceda",
        name = toupper(k),
        phase = "compile",
        src = r$line %||% step$line
      )
    }
  }
  invisible()
}

# The columns a DATA step reads from a library member: NULL (all of them)
# unless every reference to the member in the step is an input with KEEP= or
# DROP= and only the options KEEP=, DROP=, RENAME=, IN=, FIRSTOBS= and OBS=
# (no WHERE=). Else a function of the member's variables (lower case) that
# gives the variables those options keep (the union over the references),
# NULL when they cannot be resolved or keep none (the full member is read and
# the step gives its own messages). The step's reader selects these
# variables by name (sas_rt_ds(), which fails loud on a variable the partial
# member does not hold).
lib_step_need <- function(step, rs) {
  if (!identical(step$type, "data")) {
    return(NULL)
  }
  ok <- c("keep", "drop", "rename", "in_var", "firstobs", "obs")
  for (r in rs) {
    o <- r$options
    if (
      !identical(r$role, "input") ||
        !all(names(o) %in% ok) ||
        (is.null(o$keep) && is.null(o$drop))
    ) {
      return(NULL)
    }
  }
  function(vars) {
    one <- function(o) {
      k <- vars
      if (!is.null(o$keep)) {
        k <- intersect(k, resolve_ds_items(o$keep, vars, NULL))
      }
      if (!is.null(o$drop)) {
        k <- setdiff(k, resolve_ds_items(o$drop, vars, NULL))
      }
      k
    }
    got <- tryCatch(
      unique(unlist(lapply(rs, function(r) one(r$options)), use.names = FALSE)),
      error = function(e) NULL
    )
    if (!length(got)) {
      return(NULL)
    }
    vars[vars %in% got]
  }
}

# A member a step writes. Through the XPORT engine: a DATA step (`step`)
# that does not also read the member, or PROC COPY (`step` NULL,
# engine_copy()).
lib_check_output <- function(lib, key, line, step = NULL, input = FALSE) {
  xport_ok <- identical(lib$engine, "XPORT") &&
    (is.null(step) || (identical(step$type, "data") && !input))
  if (!identical(lib$engine, "V9") && !xport_ok) {
    abort_unsupported(
      paste0(
        "writing ",
        toupper(key),
        " through the ",
        lib$engine,
        " engine",
        if (identical(lib$engine, "XPORT")) " (only a DATA step or PROC COPY)"
      ),
      line
    )
  }
  if (isTRUE(lib$readonly)) {
    abort_unsupported(
      paste0("writing ", toupper(key), " to a library assigned with ACCESS=READONLY"),
      line
    )
  }
  invisible()
}

# Drop the members of a libref from the session (LIBNAME reassignment, CLEAR).
lib_drop_members <- function(session, ref) {
  keys <- ls(session$work)
  keys <- keys[startsWith(keys, paste0(ref, "."))]
  if (length(keys)) {
    rm(list = keys, envir = session$work)
  }
  session$meta[keys] <- NULL
  if (length(session$lib_files)) {
    session$lib_files <- session$lib_files[!startsWith(names(session$lib_files), paste0(ref, "."))]
  }
  invisible()
}

# The file of a member: <dir>/<member>.sas7bdat (V9), the transport file (XPORT).
lib_member_file <- function(lib, mem) {
  if (identical(lib$engine, "XPORT")) lib$path else file.path(lib$path, paste0(mem, ".sas7bdat"))
}

lib_file_sig <- function(f) {
  i <- file.info(f, extra_cols = FALSE)
  if (is.na(i$size)) NULL else c(size = i$size, mtime = as.numeric(i$mtime))
}

# A library member in the store: read when the session does not hold it or
# its file changed since the session read or wrote it. Returns
# list(ceda = TRUE) when the file is not native to the session. `need`
# (lib_step_need()): read only the variables it gives (`cols` of the entry);
# a held member that lacks a variable needed is read again.
lib_load <- function(session, key, line = NULL, need = NULL) {
  ref <- lib_key_ref(key)
  mem <- lib_key_mem(key)
  lib <- session$libs[[ref]]
  f <- lib_member_file(lib, mem)
  sig <- lib_file_sig(f)
  st <- session$lib_files[[key]]
  if (!is.null(st) && identical(st$sig, sig) && lib_holds(st, need)) {
    # the member as the session last read or wrote it (a step that failed
    # may have left other values or metadata under its key)
    cur <- get0(key, envir = session$work, inherits = FALSE)
    if (!bits_identical(cur, st$data) || !identical(session$meta[[key]], st$meta)) {
      assign(key, st$data, envir = session$work)
      session$meta[[key]] <- st$meta
    }
    return(st)
  }
  if (is.null(sig)) {
    if (!identical(lib$engine, "V9")) {
      lib_missing_member(ref, mem, line)
    }
    # a member that does not exist (also every member of a library whose
    # folder does not exist): the step that reads it writes the ERROR "File
    # REF.MEM.DATA does not exist." as for a WORK member
    if (exists(key, envir = session$work, inherits = FALSE)) {
      rm(list = key, envir = session$work)
    }
    session$meta[[key]] <- NULL
    session$lib_files[[key]] <- NULL
    return(NULL)
  }
  if (!requireNamespace("haven", quietly = TRUE)) {
    abort_unsupported(paste0(toupper(key), " (reading a library needs the haven package)"), line)
  }
  got <- if (identical(lib$engine, "XPORT")) {
    lib_read_xpt(lib$path, ref, mem, line)
  } else {
    lib_read_sas7bdat(f, ref, mem, line, need = need)
  }
  # the sort information of the file, as far as it is decoded
  if (identical(got$sort$status, "sorted")) {
    gm <- meta_descriptor(got$meta)
    gm@sortedby <- got$sort$sortedby
    gm@sort_known <- TRUE
    gm@sort_validated <- TRUE
  } else if (!identical(got$sort$status, "unsorted")) {
    gm <- meta_descriptor(got$meta)
    gm@sort_validated <- FALSE
    gm@sortedby <- NULL
    gm@sort_known <- FALSE
  } else {
    gm <- meta_descriptor(got$meta)
  }
  attr(gm, "sasonr_meta_order") <- c(
    names(got$meta),
    if (identical(got$sort$status, "sorted")) "sortedby",
    if (!identical(got$sort$status, "sorted") && !identical(got$sort$status, "unsorted")) {
      "sortedby_unknown"
    }
  )
  assign(key, got$data, envir = session$work)
  session$meta[[key]] <- gm
  st <- list(
    path = f,
    sig = sig,
    ceda = isTRUE(got$ceda),
    data = got$data,
    meta = gm,
    cols = got$cols
  )
  session$lib_files[[key]] <- st
  st
}

# Whether a held member has the variables a step needs.
lib_holds <- function(st, need) {
  if (is.null(st$cols)) {
    return(TRUE)
  }
  if (is.null(need)) {
    return(FALSE)
  }
  want <- need(st$meta$vars)
  !is.null(want) && all(want %in% st$cols)
}

lib_missing_member <- function(ref, mem, line) {
  abort_unsupported(
    paste0("File ", toupper(ref), ".", toupper(mem), ".DATA does not exist (an ERROR)"),
    line
  )
}

lib_read_xpt <- function(path, ref, mem, line) {
  m <- xpt_meta(path)
  names <- vapply(m$members, function(x) tolower(x$name), "")
  k <- match(mem, names)
  if (is.na(k)) {
    lib_missing_member(ref, mem, line)
  }
  if (length(names) > 1L) {
    abort_unsupported(paste0("a transport file with several members (", toupper(ref), ")"), line)
  }
  v <- m$members[[k]]$vars
  # a numeric variable shorter than 8 bytes in a transport file: the
  # conversion of its truncated IBM value is not modelled
  short <- v$type == "num" & v$len != 8L
  if (any(short)) {
    abort_unsupported(
      paste0(
        "the numeric length ",
        v$len[short][1],
        " of ",
        v$name[short][1],
        " in a transport file"
      ),
      line
    )
  }
  # haven converts date, datetime and time variables by their format: their
  # stored numbers are read from a copy without formats
  d <- as.data.frame(haven::read_xpt(path, n_max = 0L))
  if (any(vapply(d, function(x) inherits(x, c("Date", "POSIXct", "difftime")), NA))) {
    path <- xpt_unformatted_copy(path)
    on.exit(unlink(path), add = TRUE)
  }
  d <- as.data.frame(haven::read_xpt(path))
  # special missing values (.A-.Z, ._) arrive as tagged NA
  d[] <- lapply(d, haven_tagged_missing)
  # the largest IBM number (16^63 (1 - 16^-14)) arrives as an infinity; read,
  # it is the largest double below 16^63
  d[] <- lapply(d, function(x) {
    if (is.double(x) && any(is.infinite(x))) {
      i <- is.infinite(x)
      x[i] <- sign(x[i]) * xpt_ibm_max * (1 - 2^-53)
    }
    x
  })
  lib_finish(
    d,
    v$name,
    v$type,
    v$len,
    v$format,
    v$informat,
    v$label,
    m$members[[k]]$label,
    ref,
    mem,
    line
  )
}

# The fields of a .sas7bdat file header that haven does not report:
# list(u64, little, os ("unix"/"windows"), encoding (code), release, host).
sas7bdat_header <- function(f) {
  con <- file(f, "rb")
  on.exit(close(con))
  b <- readBin(con, "raw", 1024L)
  # bytes 85-92 hold the file signature (eight ASCII characters)
  magic <- as.raw(c(0x53, 0x41, 0x53, 0x20, 0x46, 0x49, 0x4c, 0x45))
  if (length(b) < 300L || !identical(b[85:92], magic)) {
    return(NULL)
  }
  a1 <- if (b[36] == as.raw(0x33)) 4L else 0L
  a2 <- if (b[33] == as.raw(0x33)) 4L else 0L
  txt <- function(off, n) {
    x <- b[off + seq_len(n)]
    trimws(rawToChar(x[x != as.raw(0)]))
  }
  list(
    u64 = a2 == 4L,
    little = b[38] == as.raw(1),
    os = switch(rawToChar(b[40]), "1" = "unix", "2" = "windows", "other"),
    encoding = as.integer(b[71]),
    release = txt(216L + a1 + a2, 8L),
    host = txt(224L + a1 + a2, 16L)
  )
}

# Whether a file is native to the session: the data representation of
# Linux x64 (64-bit, little-endian, Unix) and the UTF-8 encoding (code 20).
sas7bdat_native <- function(h) {
  isTRUE(h$u64) && isTRUE(h$little) && identical(h$os, "unix") && identical(h$encoding, 20L)
}

# A file read through Cross Environment Data Access with its NOTE: the
# representation of 64-bit Windows files (32-bit layout, little-endian) in
# the WLATIN1 encoding (code 62). Other foreign files fail loud.
sas7bdat_ceda_known <- function(h) {
  !isTRUE(h$u64) && isTRUE(h$little) && identical(h$os, "windows") && identical(h$encoding, 62L)
}

# A copy of a little-endian .sas7bdat file in which no variable has a format,
# so that haven reads the stored numbers of date, datetime and time variables
# as they are (it converts them by their format). The length of the format
# name reference of each column format subheader is set to 0; NULL when not
# every variable's subheader is found.
sas7bdat_unformatted_copy <- function(f, ncol) {
  tmp <- tempfile(fileext = ".sas7bdat")
  if (!file.copy(f, tmp)) {
    return(NULL)
  }
  got <- sas7bdat_scan(tmp, ncol, patch = TRUE)
  if (is.null(got) || got$formats != ncol) {
    unlink(tmp)
    return(NULL)
  }
  tmp
}

# The sort information a 64-bit little-endian file records:
# list(status = "unsorted" | "sorted" | "unknown", sortedby). Decoded: the
# sort key position of each variable (bits 0-6 of the last two bytes of its
# column name entry, bit 7 DESCENDING), the number of keys (bytes 760-761 of
# the row size subheader) and a validated sort by PROC SORT or an ORDER BY
# (bytes 756-759: 2, 2). Anything else (a SORTEDBY= indicator that is not
# validated, NODUPKEY or NODUPREC flags, other layouts) is unknown.
sas7bdat_sort_info <- function(f, vars) {
  unknown <- list(status = "unknown")
  got <- sas7bdat_scan(f, length(vars), patch = FALSE)
  if (is.null(got) || length(got$rowsize) != 808L || length(got$extra) != length(vars)) {
    return(unknown)
  }
  rs <- got$rowsize
  u16 <- function(o) as.integer(rs[o + 1L]) + 256L * as.integer(rs[o + 2L])
  nkeys <- u16(760L)
  ex <- got$extra
  if (nkeys == 0L && all(ex == 0L) && u16(756L) == 0L && u16(758L) == 0L) {
    return(list(status = "unsorted"))
  }
  if (nkeys < 1L || u16(756L) != 2L || u16(758L) != 2L || any(ex > 255L)) {
    return(unknown)
  }
  pos <- bitwAnd(ex, 0x7FL)
  if (!identical(sort(pos[pos > 0L]), seq_len(nkeys))) {
    return(unknown)
  }
  k <- match(seq_len(nkeys), pos)
  list(
    status = "sorted",
    sortedby = list(
      vars = tolower(vars[k]),
      descending = bitwAnd(ex[k], 0x80L) > 0L,
      nodupkey = FALSE,
      noduprec = FALSE
    )
  )
}

# Walk the subheaders of the meta pages of a little-endian .sas7bdat file:
# list(rowsize (the bytes of the row size subheader), extra (per variable the
# last two bytes of its column name entry, as a number), formats (the column
# format subheaders found)). With `patch`, the length of the format name
# reference of each column format subheader is set to 0 in the file. NULL
# for a file that is not read this way.
sas7bdat_scan <- function(f, ncol, patch = FALSE) {
  con <- file(f, if (patch) "r+b" else "rb")
  on.exit(close(con))
  h <- readBin(con, "raw", 1024L)
  if (length(h) < 300L || h[38] != as.raw(1)) {
    return(NULL)
  }
  a1 <- if (h[36] == as.raw(0x33)) 4L else 0L
  u64 <- h[33] == as.raw(0x33)
  le_int <- function(b) sum(as.numeric(b) * 256^(seq_along(b) - 1L))
  hdr_len <- le_int(h[197:200 + a1])
  page_size <- le_int(h[201:204 + a1])
  page_count <- le_int(h[205:(if (u64) 212L else 208L) + a1])
  phs <- if (u64) 40L else 24L
  isz <- if (u64) 8L else 4L
  psz <- if (u64) 24L else 12L
  fref <- if (u64) 50L else 38L
  # (the first four bytes of a subheader of a little-endian file)
  is_sig <- function(page, off, sig) identical(page[off + 1:4], sig)
  sig_fmt <- as.raw(c(0xFE, 0xFB, 0xFF, 0xFF))
  sig_name <- as.raw(c(0xFF, 0xFF, 0xFF, 0xFF))
  sig_row <- as.raw(c(0xF7, 0xF7, 0xF7, 0xF7))
  formats <- 0L
  extra <- integer()
  rowsize <- NULL
  for (pg in seq_len(page_count) - 1L) {
    base <- hdr_len + pg * page_size
    seek(con, base, "start", rw = "read")
    page <- readBin(con, "raw", page_size)
    type <- le_int(page[phs - 8L + 1:2])
    if (bitwAnd(type, 0x0F00) == 0x0100) {
      next
    }
    n <- le_int(page[phs - 4L + 1:2])
    for (k in seq_len(n) - 1L) {
      po <- phs + k * psz
      off <- le_int(page[po + seq_len(isz)])
      len <- le_int(page[po + isz + seq_len(isz)])
      comp <- as.integer(page[po + 2L * isz + 1L])
      if (len < 16L || comp %in% c(1L, 4L) || off + len > page_size) {
        next
      }
      if (is_sig(page, off, sig_row)) {
        rowsize <- page[off + seq_len(len)]
      } else if (is_sig(page, off, sig_name)) {
        # column name entries of 8 bytes after the signature, the remainder
        # field and padding (16 bytes in a 64-bit file, 12 in a 32-bit one)
        # and before 12 (8) bytes of padding
        first <- if (u64) 16L else 12L
        m <- (len - first - (if (u64) 12L else 8L)) %/% 8L
        for (e in seq_len(max(0L, m)) - 1L) {
          b <- page[off + first + e * 8L + 7:8]
          extra <- c(extra, le_int(b))
        }
      } else if (is_sig(page, off, sig_fmt) && len >= fref + 2L) {
        formats <- formats + 1L
        if (patch) {
          seek(con, base + off + fref, "start", rw = "write")
          writeBin(as.raw(c(0, 0)), con)
        }
      }
    }
    if (formats >= ncol && length(extra) >= ncol && !is.null(rowsize)) {
      break
    }
  }
  list(rowsize = rowsize, extra = extra, formats = formats)
}

lib_read_sas7bdat <- function(f, ref, mem, line, need = NULL, header = FALSE) {
  key <- paste0(toupper(ref), ".", toupper(mem))
  base <- file.path(dirname(f), mem)
  if (file.exists(paste0(base, ".sas7bndx"))) {
    abort_unsupported(paste0("the index of ", key, " (.sas7bndx)"), line)
  }
  if (file.exists(paste0(base, ".sas7bvew"))) {
    abort_unsupported(paste0("a view ", key, " next to the data file"), line)
  }
  h <- sas7bdat_header(f)
  if (is.null(h)) {
    abort_unsupported(paste0(key, " (the file is not a .sas7bdat data file)"), line)
  }
  if (!isTRUE(h$little)) {
    abort_unsupported(paste0(key, " (a big-endian data file)"), line)
  }
  if (!sas7bdat_native(h) && !sas7bdat_ceda_known(h)) {
    abort_unsupported(
      paste0(key, " (a data file of another host or encoding, code ", h$encoding, ")"),
      line
    )
  }
  if (haven_form() != "meta") {
    abort_unsupported(paste0(key, " (reading a .sas7bdat member needs haven 2.6.0 or later)"), line)
  }
  rd <- function(path, n_max = Inf, cols = NULL) {
    tryCatch(
      if (is.null(cols)) {
        haven::read_sas(path, n_max = n_max)
      } else {
        haven::read_sas(path, n_max = n_max, col_select = dplyr::all_of(cols))
      },
      error = function(e) {
        abort_unsupported(
          paste0(key, " (the file cannot be read: ", conditionMessage(e), ")"),
          line
        )
      }
    )
  }
  # the attributes from the file; the values from a copy without formats when
  # haven would convert dates, datetimes or times
  d <- rd(f, 0)
  # the attributes only (lib_header_meta())
  if (header) {
    d0 <- tibble::as_tibble(lapply(d, function(x) {
      attributes(x) <- NULL
      x
    }))
    return(lib_sas7bdat_finish(d, d0, rep(TRUE, ncol(d)), f, h, ref, mem, line, key))
  }
  # the variables the step reads (all when `need` gives NULL)
  sel <- if (!is.null(need)) need(tolower(names(d)))
  sel <- if (length(sel)) tolower(names(d)) %in% sel else rep(TRUE, ncol(d))
  part <- !all(sel)
  vals <- sas7bdat_values(f, names(d), sel)
  if (!is.null(vals)) {
    # (the data set attributes haven gives the values, from the same header)
    at <- attributes(d)
    at <- at[setdiff(names(at), c("names", "row.names", "class"))]
    attributes(vals)[names(at)] <- at
    got <- lib_sas7bdat_finish(d, vals, sel, f, h, ref, mem, line, key, stored = TRUE)
    if (part) {
      got$cols <- tolower(names(d)[sel])
    }
    return(got)
  }
  conv <- vapply(d[sel], function(x) inherits(x, c("Date", "POSIXct", "difftime")), NA)
  src <- f
  if (any(conv)) {
    src <- sas7bdat_unformatted_copy(f, ncol(d))
    if (is.null(src)) {
      abort_unsupported(paste0(key, " (the stored values of its date and time variables)"), line)
    }
    on.exit(unlink(src), add = TRUE)
  }
  vals <- rd(src, cols = if (part) names(d)[sel])
  if (!identical(names(vals), names(d)[sel])) {
    abort_unsupported(paste0(key, " (the variables of the file are not read consistently)"), line)
  }
  # deleted observations (a DELETE of PROC SQL marks them in the file): the
  # observation numbers of the rows left (PROC PRINT, FIRSTOBS=, OBS=) are
  # those of the file, which is not modelled
  sc <- sas7bdat_scan(f, ncol(d))
  rs <- sc$rowsize
  if (is.null(rs)) {
    abort_unsupported(paste0(key, " (its row size subheader is not found)"), line)
  }
  le <- function(o, n) sum(as.numeric(rs[o + seq_len(n)]) * 256^(seq_len(n) - 1L))
  isz <- if (isTRUE(h$u64)) 8L else 4L
  total <- le(if (isTRUE(h$u64)) 48L else 24L, isz)
  deleted <- le(if (isTRUE(h$u64)) 56L else 28L, isz)
  if (deleted > 0) {
    abort_unsupported(paste0(key, " (a file with deleted observations)"), line)
  }
  if (nrow(vals) != total) {
    abort_unsupported(paste0(key, " (the observations read do not match the file)"), line)
  }
  got <- lib_sas7bdat_finish(d, vals, sel, f, h, ref, mem, line, key)
  if (part) {
    got$cols <- tolower(names(d)[sel])
  }
  got
}

# The values of the variables `sel` of an uncompressed .sas7bdat file read by
# the package's own reader (src/sas7bdat_read.cpp), as a data frame in the
# form lib_value_numbers() gives: stored numbers (no date conversion), special
# missing values as sas_na()'s, character values without trailing blanks.
# NULL when the reader does not handle the file (compressed rows, deleted
# observations, another layout, a non-ASCII value ...): the caller reads it
# through haven as before. `options(sasonr.sas7bdat_reader = "haven")` turns
# the reader off.
sas7bdat_values <- function(f, vars, sel) {
  if (!identical(getOption("sasonr.sas7bdat_reader", "sasonr"), "sasonr") || !any(sel)) {
    return(NULL)
  }
  miss <- sas_missing_vec(c(".", "._", paste0(".", LETTERS)))
  cols <- sas7bdat_read_cpp(path.expand(f), length(vars), which(sel) - 1L, miss)
  # the reader's columns must all have the length the file records
  if (is.null(cols) || length(unique(lengths(cols))) != 1L) {
    return(NULL)
  }
  names(cols) <- vars[sel]
  structure(cols, class = "data.frame", row.names = c(NA_integer_, -length(cols[[1L]])))
}

# The member read from a .sas7bdat file: `d` the file's attributes (no rows),
# `vals` the values of the variables `sel` (`stored`: already in the form
# lib_value_numbers() gives).
lib_sas7bdat_finish <- function(d, vals, sel, f, h, ref, mem, line, key, stored = FALSE) {
  vars <- names(d)
  hm <- lapply(d, function(x) attr(x, "haven_meta", exact = TRUE))
  type <- vapply(d, function(x) if (is.character(x)) "char" else "num", "", USE.NAMES = FALSE)
  len <- vapply(
    hm,
    function(m) as.integer(S7::prop(m, "width") %||% NA_integer_),
    1L,
    USE.NAMES = FALSE
  )
  fmt_text <- function(t) {
    t <- t %||% ""
    if (nzchar(t) && !grepl(".", t, fixed = TRUE)) paste0(t, ".") else t
  }
  fmt <- vapply(hm, function(m) fmt_text(S7::prop(m, "format")), "", USE.NAMES = FALSE)
  inf <- vapply(hm, function(m) fmt_text(S7::prop(m, "informat")), "", USE.NAMES = FALSE)
  lab <- vapply(d, function(x) attr(x, "label", exact = TRUE) %||% "", "", USE.NAMES = FALSE)
  memlabel <- attr(d, "label", exact = TRUE) %||% ""
  texts <- c(vars, lab, memlabel, fmt, inf)
  if (anyNA(len) || any(!stringi_ascii(texts))) {
    abort_unsupported(
      paste0(key, " (a variable without a length or a non-ASCII name or label)"),
      line
    )
  }
  d <- as.data.frame(vals)
  if (!stored) {
    d[] <- lapply(seq_along(d), function(j) lib_value_numbers(d[[j]], vars[sel][j], key, line))
  }
  got <- lib_finish(
    d,
    vars,
    type,
    len,
    fmt,
    inf,
    lab,
    memlabel,
    ref,
    mem,
    line,
    ceda = !sas7bdat_native(h),
    sel = sel
  )
  got$sort <- sas7bdat_sort_info(f, vars)
  got
}

# The metadata of library member `key` from its file's header, without its
# rows (sas_translate(): the layout of a member a PROC SQL query reads), as
# lib_load() records it; NULL when the member has no .sas7bdat file or its
# header is not read.
lib_header_meta <- function(session, key, line = NULL) {
  ref <- lib_key_ref(key)
  mem <- lib_key_mem(key)
  lib <- session$libs[[ref]]
  if (is.null(lib) || identical(lib$engine, "XPORT")) {
    return(NULL)
  }
  f <- lib_member_file(lib, mem)
  if (is.null(lib_file_sig(f))) {
    return(NULL)
  }
  got <- tryCatch(
    lib_read_sas7bdat(f, ref, mem, line, header = TRUE),
    sasonr_error = function(e) NULL
  )
  if (is.null(got)) {
    return(NULL)
  }
  if (identical(got$sort$status, "sorted")) {
    gm <- meta_descriptor(got$meta)
    gm@sortedby <- got$sort$sortedby
    gm@sort_known <- TRUE
    gm@sort_validated <- TRUE
  } else if (!identical(got$sort$status, "unsorted")) {
    gm <- meta_descriptor(got$meta)
    gm@sort_validated <- FALSE
    gm@sortedby <- NULL
    gm@sort_known <- FALSE
  } else {
    gm <- meta_descriptor(got$meta)
  }
  attr(gm, "sasonr_meta_order") <- c(
    names(got$meta),
    if (identical(got$sort$status, "sorted")) "sortedby",
    if (!identical(got$sort$status, "sorted") && !identical(got$sort$status, "unsorted")) {
      "sortedby_unknown"
    }
  )
  gm
}

# The metadata (variable names and observation count) of a library member
# without loading its rows: the macro layer gets this through the session's
# `on_ds_meta` callback, not by calling the library engine directly.
lib_member_info <- function(session, key, line = NULL) {
  ref <- lib_key_ref(key)
  mem <- lib_key_mem(key)
  lib <- session$libs[[ref]]
  if (is.null(lib) || identical(lib$engine, "XPORT")) {
    return(NULL)
  }
  meta <- lib_header_meta(session, key, line)
  if (is.null(meta)) {
    return(NULL)
  }
  f <- lib_member_file(lib, mem)
  h <- sas7bdat_header(f)
  sc <- sas7bdat_scan(f, length(meta@names))
  rs <- sc$rowsize
  if (is.null(rs)) {
    return(NULL)
  }
  le <- function(o, n) sum(as.numeric(rs[o + seq_len(n)]) * 256^(seq_len(n) - 1L))
  isz <- if (isTRUE(h$u64)) 8L else 4L
  list(vars = meta@names, nobs = le(if (isTRUE(h$u64)) 48L else 24L, isz))
}

# A character column read from a file (no value longer than `len`) as WORK
# keeps it: a missing value blank, every value padded to `len`; each
# distinct ASCII value is padded once.
lib_pad_char <- function(x, len) {
  if (anyNA(x)) {
    x[is.na(x)] <- ""
  }
  d <- chr_distinct(x)
  if (is.null(d)) {
    return(sas_as_char(x, len))
  }
  p <- char_pad_ascii(d$u, len)
  if (is.null(p)) x else chr_distinct_map(d, p)
}

# Whether each value has only ASCII bytes (a missing value counts as ASCII).
# (stri_enc_isascii() is one C pass; a regular expression per value took
# 0.2 s of the 0.9 s read of an 83 652-row member.)
stringi_ascii <- function(x) {
  a <- stringi::stri_enc_isascii(x)
  is.na(a) | a
}

# A column as haven gives it (read without formats: no date conversion),
# with special missing values as sasonr's.
lib_value_numbers <- function(x, var, key, line) {
  if (inherits(x, c("Date", "POSIXct", "difftime"))) {
    abort_unsupported(paste0("the stored values of ", var, " in ", key), line)
  }
  if (is.character(x)) {
    # (each distinct value checked once: a column repeats few values; a
    # value with a byte outside ASCII is a distinct value of its own)
    if (any(!stringi_ascii(collapse::funique(x)))) {
      abort_unsupported(paste0("a non-ASCII value of ", var, " in ", key), line)
    }
    return(x)
  }
  x <- as.double(unclass(x))
  # (a column without missing values has no special missing value)
  if (!anyNA(x)) {
    return(x)
  }
  tags <- haven::na_tag(x)
  if (any(!is.na(tags))) {
    at <- which(!is.na(tags))
    x[at] <- vapply(tags[at], function(t) sas_na(paste0(".", t)), 1, USE.NAMES = FALSE)
  }
  x
}

# The data frame (lower-case names, character values padded to their length)
# and its metadata in the form of WORK's (out_meta()).
lib_finish <- function(
  df,
  vars,
  type,
  len,
  fmt,
  informat,
  label,
  memlabel,
  ref,
  mem,
  line,
  ceda = FALSE,
  sel = rep(TRUE, length(vars))
) {
  df[] <- lapply(df, function(x) {
    attributes(x) <- NULL
    x
  })
  disp <- vars
  vars <- tolower(vars)
  names(df) <- tolower(names(df))
  if (!identical(names(df), vars[sel])) {
    abort_unsupported(
      paste0(
        "the variables of ",
        toupper(ref),
        ".",
        toupper(mem),
        " (the file's attributes do not match its columns)"
      ),
      line
    )
  }
  for (j in seq_along(vars)) {
    if (type[j] == "char") {
      if (!sel[j]) {
        next
      }
      x <- df[[vars[j]]]
      if (any(nchar(x[!is.na(x)], "bytes") > len[j])) {
        abort_unsupported(paste0("values of ", disp[j], " longer than its length"), line)
      }
      df[[vars[j]]] <- lib_pad_char(x, as.integer(len[j]))
    } else if (len[j] < 3L || len[j] > 8L) {
      abort_unsupported(
        paste0(
          "the numeric length ",
          len[j],
          " of ",
          disp[j],
          " in ",
          toupper(ref),
          ".",
          toupper(mem)
        ),
        line
      )
    }
  }
  pf <- function(t) {
    if (nzchar(t)) {
      tryCatch(mac_parse_format(t), error = function(e) {
        abort_unsupported(paste0("the format ", t, " of a library member"), line)
      })
    }
  }
  fmts <- stats::setNames(lapply(fmt, pf), vars)
  infs <- stats::setNames(lapply(informat, pf), vars)
  labs <- stats::setNames(lapply(label, function(l) if (nzchar(l)) l), vars)
  meta <- list(
    vars = vars,
    type = stats::setNames(as.list(type), vars),
    len = stats::setNames(as.list(as.integer(len)), vars),
    formats = Filter(Negate(is.null), fmts),
    disp = stats::setNames(as.list(disp), vars),
    labels = Filter(Negate(is.null), labs),
    informats = Filter(Negate(is.null), infs)
  )
  if (nzchar(memlabel)) {
    meta$memlabel <- memlabel
  }
  list(data = tibble::as_tibble(df), meta = meta, ceda = ceda)
}

# Write the library members that changed since the session last read or
# wrote them (after each step).
lib_flush <- function(eng) {
  session <- eng$session
  # (no library assigned: WORK holds no member of one, lib_prepare(); the
  # members are not listed after every statement)
  if (!length(session$libs)) {
    return(invisible())
  }
  # (the few library members sorted, not all of WORK: a sorted ls() of WORK
  # after every step made a program's time grow as the square of its steps;
  # method "shell" sorts as ls() does)
  keys <- ls(session$work, sorted = FALSE)
  keys <- sort(keys[grepl(".", keys, fixed = TRUE)], method = "shell")
  # the members of transport libraries: each step rewrites the whole file
  # (lib_write_xpt()), with the members it wrote
  xport <- list()
  for (k in keys) {
    d <- get(k, envir = session$work)
    st <- session$lib_files[[k]]
    m <- session$meta[[k]]
    lib <- session$libs[[lib_key_ref(k)]]
    # (a member of a transport library is written when the step wrote it,
    # eng$xport_ready: the step rewrites the file even with the same values)
    if (identical(lib$engine, "XPORT") && !k %in% eng$xport_ready) {
      if (is.null(st) || !bits_identical(st$data, d) || !identical(st$meta, m)) {
        abort_unsupported(paste0(
          "writing ",
          toupper(k),
          " through the XPORT engine from this step"
        ))
      }
      next
    }
    if (!is.null(st) && bits_identical(st$data, d) && identical(st$meta, m)) {
      next
    }
    if (isTRUE(eng$syntax_check)) {
      # (the session keeps the member as it last read or wrote it)
      meta_restore_kept(eng, k)
      abort_unsupported(paste0("writing ", toupper(k), " in syntax-check mode"))
    }
    if (is.null(lib)) {
      abort_unsupported(paste0("library ", toupper(lib_key_ref(k)), " (no LIBNAME assigns it)"))
    }
    if (identical(lib$engine, "XPORT")) {
      ref <- lib_key_ref(k)
      xport[[ref]] <- c(xport[[ref]], k)
      next
    }
    lib_check_output(lib, k, NULL)
    f <- lib_member_file(lib, lib_key_mem(k))
    base <- file.path(dirname(f), lib_key_mem(k))
    for (ext in c(".sas7bndx", ".sas7bvew")) {
      if (file.exists(paste0(base, ext))) {
        abort_unsupported(paste0("writing ", toupper(k), " next to its ", ext, " file"))
      }
    }
    # an existing file that is not a SAS data set is not replaced (an ERROR)
    if (file.exists(f) && is.null(sas7bdat_header(f))) {
      abort_unsupported(paste0(
        "the ERROR of replacing ",
        toupper(k),
        " (the existing file is not a .sas7bdat data set)"
      ))
    }
    lib_write_sas7bdat(d, m, f, k)
    session$lib_files[[k]] <- list(
      path = f,
      sig = lib_file_sig(f),
      ceda = FALSE,
      data = d,
      meta = m
    )
  }
  for (ref in names(xport)) {
    ks <- xport[[ref]]
    # several members only from PROC COPY, in the order it copied them
    if (length(ks) > 1L) {
      ord <- eng$xport_ready[eng$xport_ready %in% ks]
      if (!setequal(ord, ks) || is.null(eng$xport_copy)) {
        abort_unsupported(paste0("writing several members of the transport library ", toupper(ref)))
      }
      ks <- ord
    }
    lib_write_xpt(session, session$libs[[ref]], ks)
  }
  eng$xport_ready <- NULL
  eng$xport_copy <- NULL
  invisible()
}

# haven's sas7bdat writer splits format text into name, width and decimals
# and writes informats from version 2.6.0.9000 on.
haven_writes_sas <- function() {
  pkg_installed("haven") && utils::packageVersion("haven") >= "2.6.0.9000"
}

# Write a member (WORK form: lower-case names, padded values; its metadata)
# to `f` through a temporary file in the same directory.
lib_write_sas7bdat <- function(d, m, f, key) {
  m <- meta_list(m)
  what <- toupper(key)
  if (!haven_writes_sas()) {
    abort_unsupported(paste0("writing ", what, " (needs haven 2.6.0.9000 or later)"))
  }
  if (!is.null(m$memlabel)) {
    abort_unsupported(paste0("the data set label of ", what, " in a .sas7bdat file"))
  }
  if (!is.null(m[["sortedby", exact = TRUE]]) || isTRUE(m$sortedby_unknown)) {
    abort_unsupported(paste0("the sort information of ", what, " in a .sas7bdat file"))
  }
  if (!is.null(m$typemem)) {
    abort_unsupported(paste0("the data set type of ", what, " in a .sas7bdat file"))
  }
  short <- vapply(
    m$vars,
    function(v) m$type[[v]] == "num" && !identical(as.integer(m$len[[v]]), 8L),
    NA
  )
  if (any(short)) {
    abort_unsupported(paste0(
      "the numeric length ",
      m$len[[m$vars[short][1]]],
      " of ",
      toupper(m$vars[short][1]),
      " in a .sas7bdat file (",
      what,
      ")"
    ))
  }
  if (!ncol(d)) {
    abort_unsupported(paste0(what, " without variables in a .sas7bdat file"))
  }
  # (non-ASCII names, labels and values: the file is written in UTF-8, the
  # encoding of the session, GETOPTION(ENCODING))
  vmeta <- new.env(parent = emptyenv())
  cols <- lapply(m$vars, function(v) {
    x <- d[[v]]
    if (m$type[[v]] == "char") {
      # (the trailing blanks off: each distinct value trimmed once; a
      # column without attributes is not copied)
      if (!is.null(attributes(x))) {
        attributes(x) <- NULL
      }
      x <- chr_rtrim(x)
    } else {
      x <- lib_haven_num(x)
    }
    fmt <- m$formats[[v]]
    inf <- m$informats[[v]]
    # the writer splits "NAMEw.d" into name, width and decimals; a format
    # without decimals is given without its period ("DATE9", "$CHAR12")
    ftext <- function(f) if (!is.null(f)) sub("[.]$", "", toupper(f$text))
    fm <- ftext(fmt)
    im <- ftext(inf)
    w <- as.integer(m$len[[v]])
    # (one meta object per distinct format, informat and width: variables
    # share them, and each S7 constructor call validates its properties)
    mk <- paste(fm %||% "\001", im %||% "\001", w, sep = "\002")
    hm <- vmeta[[mk]]
    if (is.null(hm)) {
      hm <- haven::meta_var_sas(format = fm, informat = im, width = w)
      vmeta[[mk]] <- hm
    }
    attr(x, "haven_meta") <- hm
    lab <- m$labels[[v]]
    if (!is.null(lab)) {
      attr(x, "label") <- lab
    }
    x
  })
  names(cols) <- vapply(m$vars, function(v) m$disp[[v]] %||% v, "", USE.NAMES = FALSE)
  df <- tibble::new_tibble(cols, nrow = nrow(d))
  attr(df, "haven_meta") <- haven::meta_df_sas(table_name = toupper(lib_key_mem(key)))
  tmp <- tempfile(tmpdir = dirname(f), fileext = ".sas7bdat.tmp")
  on.exit(unlink(tmp))
  tryCatch(haven::write_sas(df, tmp), error = function(e) {
    abort_unsupported(paste0("writing ", what, ": ", conditionMessage(e)))
  })
  if (!file.rename(tmp, f)) {
    abort_unsupported(paste0("writing ", what, " (the file cannot be replaced)"))
  }
  invisible()
}

# A numeric column as haven writes it: missing values as NA or tagged NA;
# the codes of the missing values only (most columns have none).
lib_haven_num <- function(x) {
  x <- as.double(x)
  # (a column without missing values: no logical vector of the rows)
  if (!anyNA(x)) {
    return(x)
  }
  na <- which(is.na(x))
  m <- x[na]
  x[na] <- lib_haven_missing(m, sas_miss_code(m))
  x
}

# PROC SORT of a member of a permanent library: SAS checks the sort
# information of its input ("Input data set is already sorted" NOTEs, no
# sorting), which is not modelled for library members; the step fails loud
# when that information is unknown or the BY variables begin with the key the
# member is sorted by.
proc_sort_check_lib_input <- function(name, meta, by, line) {
  if (!is.character(name) || length(name) != 1L || !grepl(".", name, fixed = TRUE)) {
    return(invisible())
  }
  m <- meta[[name]]
  if (is.null(m)) {
    return(invisible())
  }
  if (isTRUE(m$sortedby_unknown)) {
    abort_unsupported(
      paste0("PROC SORT of ", toupper(name), " (its sort information is not read)"),
      line
    )
  }
  sb <- m[["sortedby", exact = TRUE]]
  if (!is.null(sb) && identical(tolower(by$vars[1]), tolower(sb$vars[1]))) {
    abort_unsupported(paste0("PROC SORT of ", toupper(name), " by the key it is sorted by"), line)
  }
  invisible()
}

# Whether output data set `nm` of a step that an ERROR or exception stopped
# existed: a WORK member, or a member of a permanent library that the session
# holds or whose file is there (a file that is not a .sas7bdat data set
# fails loud).
stopped_output_exists <- function(eng, nm) {
  if (!grepl(".", nm, fixed = TRUE)) {
    return(!is.null(get0(nm, envir = eng$session$work, inherits = FALSE)))
  }
  lib <- eng$session$libs[[lib_key_ref(nm)]]
  if (is.null(lib)) {
    return(FALSE)
  }
  f <- lib_member_file(lib, lib_key_mem(nm))
  if (!file.exists(f)) {
    return(FALSE)
  }
  if (is.null(sas7bdat_header(f))) {
    abort_unsupported(paste0(
      "a stopped step and the file of ",
      toupper(nm),
      " that is not a .sas7bdat data set"
    ))
  }
  TRUE
}
