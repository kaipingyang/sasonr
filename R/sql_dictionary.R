# DICTIONARY tables of PROC SQL (spec 03 P0-3): COLUMNS and TABLES, built
# from the session's metadata of the WORK members (data sets and SQL views).
#
# The columns, their lengths and labels; npos counts the
# numeric columns first, then the character ones, in creation order; type and
# xtype are "char" / "num"; notnull "no", precision 0, scale missing,
# transcode "yes", idxusage blank; sortedby is the position in the sort key
# (0 when not sorted by it).  A view has a missing nobs.
# The dictionary lists every library (SASHELP too): sasonr builds the WORK
# rows only, so a query must restrict libname to 'WORK' (else it fails loud).
# Columns that depend on the host (dates, sizes, pages, encoding...) fail
# loud when a query names them (also through `*`).

sql_dict_cols <- list(
  columns = list(
    c("libname", "char", 8L, "Library Name"),
    c("memname", "char", 32L, "Member Name"),
    c("memtype", "char", 8L, "Member Type"),
    c("name", "char", 32L, "Column Name"),
    c("type", "char", 4L, "Column Type"),
    c("length", "num", 8L, "Column Length"),
    c("npos", "num", 8L, "Column Position"),
    c("varnum", "num", 8L, "Column Number in Table"),
    c("label", "char", 256L, "Column Label"),
    c("format", "char", 49L, "Column Format"),
    c("informat", "char", 49L, "Column Informat"),
    c("idxusage", "char", 9L, "Column Index Type"),
    c("sortedby", "num", 8L, "Order in Key Sequence"),
    c("xtype", "char", 12L, "Extended Type"),
    c("notnull", "char", 3L, "Not NULL?"),
    c("precision", "num", 8L, "Precision"),
    c("scale", "num", 8L, "Scale"),
    c("transcode", "char", 3L, "Transcoded?")
  ),
  tables = list(
    c("libname", "char", 8L, "Library Name"),
    c("memname", "char", 32L, "Member Name"),
    c("memtype", "char", 8L, "Member Type"),
    c("dbms_memtype", "char", 32L, "DBMS Member Type"),
    c("memlabel", "char", 256L, "Data Set Label"),
    c("typemem", "char", 8L, "Data Set Type"),
    c("crdate", "num", 8L, "Date Created"),
    c("modate", "num", 8L, "Date Modified"),
    c("nobs", "num", 8L, "Number of Physical Observations"),
    c("obslen", "num", 8L, "Observation Length"),
    c("nvar", "num", 8L, "Number of Variables"),
    c("protect", "char", 3L, "Type of Password Protection"),
    c("compress", "char", 8L, "Compression Routine"),
    c("encrypt", "char", 8L, "Encryption"),
    c("npage", "num", 8L, "Number of Pages"),
    c("filesize", "num", 8L, "Size of File"),
    c("pcompress", "num", 8L, "Percent Compression"),
    c("reuse", "char", 3L, "Reuse Space"),
    c("bufsize", "num", 8L, "Bufsize"),
    c("delobs", "num", 8L, "Number of Deleted Observations"),
    c("nlobs", "num", 8L, "Number of Logical Observations"),
    c("maxvar", "num", 8L, "Longest variable name"),
    c("maxlabel", "num", 8L, "Longest label"),
    c("maxgen", "num", 8L, "Maximum number of generations"),
    c("gen", "num", 8L, "Generation number"),
    c("attr", "char", 3L, "Data Set Attributes"),
    c("indxtype", "char", 9L, "Type of Indexes"),
    c("datarep", "char", 32L, "Data Representation"),
    c("sortname", "char", 8L, "Name of Collating Sequence"),
    c("sorttype", "char", 4L, "Sorting Type"),
    c("sortchar", "char", 8L, "Charset Sorted By"),
    c("reqvector", "char", 24L, "Requirements Vector"),
    c("datarepname", "char", 170L, "Data Representation Name"),
    c("encoding", "char", 256L, "Data Encoding"),
    c("audit", "char", 3L, "Audit Trail Active?"),
    c("audit_before", "char", 3L, "Audit Before Image?"),
    c("audit_admin", "char", 3L, "Audit Admin Image?"),
    c("audit_error", "char", 3L, "Audit Error Image?"),
    c("audit_data", "char", 3L, "Audit Data Image?"),
    c("num_character", "num", 8L, "Number of Character Variables"),
    c("num_numeric", "num", 8L, "Number of Numeric Variables")
  )
)

# the columns sasonr computes (the others fail loud when named)
sql_dict_known <- list(
  columns = vapply(sql_dict_cols$columns, `[`, "", 1L),
  tables = c(
    "libname",
    "memname",
    "memtype",
    "memlabel",
    "typemem",
    "nobs",
    "nlobs",
    "nvar",
    "num_character",
    "num_numeric",
    "delobs"
  )
)

# SASHELP views of the dictionary tables
sql_dict_views <- c(vcolumn = "columns", vtable = "tables")

sql_dict_name <- function(libref, name) {
  if (identical(libref, "dictionary")) {
    return(name)
  }
  if (identical(libref, "sashelp") && name %in% names(sql_dict_views)) {
    return(sql_dict_views[[name]])
  }
  NULL
}

# Table lookup --------------------------------------------------------------------

# The member metadata of `tables`, a data frame with one row per member:
# libname, memname, memtype, nobs, memlabel, typemem and a list column
# `descriptor` of sas_descriptor objects.  For a lookup function that is its
# "members" attribute; a named list of data frames is normalised here.
sql_dict_members <- function(tables) {
  if (is.function(tables)) {
    members <- attr(tables, "members", exact = TRUE)
  } else if (
    is.list(tables) &&
      !is.data.frame(tables) &&
      !is.null(attr(tables, "members", exact = TRUE))
  ) {
    members <- attr(tables, "members", exact = TRUE)
  } else if (is.list(tables) && !is.data.frame(tables)) {
    if (!length(tables)) {
      members <- tibble::tibble(
        libname = character(),
        memname = character(),
        memtype = character(),
        nobs = numeric(),
        memlabel = character(),
        typemem = character(),
        sort_trust = logical(),
        sortedby_unknown = logical(),
        unordered = logical(),
        descriptor = list(),
        meta = list()
      )
      return(members)
    }
    nms <- names(tables)
    if (is.null(nms) || anyNA(nms) || any(!nzchar(nms))) {
      rlang::abort("`tables` must name every member.", class = "sasonr_internal_error")
    }
    parts <- strsplit(nms, ".", fixed = TRUE)
    lib <- vapply(parts, function(p) if (length(p) > 1L) p[1] else "WORK", "")
    mem <- vapply(
      parts,
      function(p) if (length(p) > 1L) paste(p[-1], collapse = ".") else p[1],
      ""
    )
    metas <- lapply(tables, function(df) {
      if (!is.data.frame(df)) {
        rlang::abort("`tables` must hold data frames.", class = "sasonr_internal_error")
      }
      meta_from_columns(df)
    })
    descs <- lapply(metas, descriptor_from_meta)
    members <- tibble::tibble(
      libname = toupper(lib),
      memname = toupper(mem),
      memtype = rep("DATA", length(nms)),
      nobs = vapply(tables, nrow, 1L),
      memlabel = vapply(tables, function(df) attr(df, "label", exact = TRUE) %||% "", ""),
      typemem = vapply(tables, function(df) attr(df, "sasonr.typemem", exact = TRUE) %||% "", ""),
      sort_trust = vapply(
        tables,
        function(df) isTRUE(attr(df, "sasonr.sort_trust", exact = TRUE)),
        NA
      ),
      sortedby_unknown = vapply(
        tables,
        function(df) isTRUE(attr(df, "sasonr.sortedby_unknown", exact = TRUE)),
        NA
      ),
      unordered = vapply(
        tables,
        function(df) isTRUE(attr(df, "sasonr.unordered", exact = TRUE)),
        NA
      ),
      descriptor = descs,
      meta = metas
    )
  } else {
    rlang::abort(
      "`tables` must be a named list of data frames or a lookup function.",
      class = "sasonr_internal_error"
    )
  }
  need <- c("libname", "memname", "memtype", "nobs", "memlabel", "typemem", "descriptor")
  if (!is.data.frame(members) || !all(need %in% names(members))) {
    rlang::abort(
      "the member metadata of `tables` must have libname, memname, memtype, nobs, memlabel, typemem and descriptor",
      class = "sasonr_internal_error"
    )
  }
  if (!"meta" %in% names(members)) {
    members$meta <- lapply(seq_len(nrow(members)), function(i) {
      descriptor_meta(sql_dict_descriptor(
        members$descriptor[[i]],
        members$libname[[i]],
        members$memname[[i]]
      ))
    })
  }
  n <- nrow(members)
  for (nm in c("sort_trust", "sortedby_unknown", "unordered")) {
    if (!nm %in% names(members)) {
      members[[nm]] <- rep(FALSE, n)
    }
  }
  members
}

# One member's descriptor: a sas_descriptor, or the metadata list form
# converted to one (the named-list normal form uses descriptor_from_df()).
sql_dict_descriptor <- function(desc, libname, memname) {
  if (descriptor_known(desc)) {
    return(desc)
  }
  if (is.list(desc) && !is.null(desc$vars)) {
    vars <- desc$vars
    miss <- vars[vapply(
      vars,
      function(v) is.null(desc$type[[v]]) || is.null(desc$len[[v]]) || is.na(desc$len[[v]]),
      logical(1)
    )]
    if (length(miss)) {
      rlang::abort(
        paste0(
          "DICTIONARY: variable ",
          miss[1],
          " of ",
          toupper(libname),
          ".",
          toupper(memname),
          " has no type or length"
        ),
        class = "sasonr_internal_error"
      )
    }
    return(descriptor_from_meta(desc))
  }
  rlang::abort(
    paste0("DICTIONARY: ", toupper(libname), ".", toupper(memname), " has no metadata"),
    class = "sasonr_internal_error"
  )
}

sql_dict_fmt <- function(f) if (is.null(f)) "" else toupper(f$text %||% "")

# The metadata of a dictionary table, from its column specification.
sql_dict_meta <- function(kind) {
  spec <- sql_dict_cols[[kind]]
  n <- length(spec)
  desc <- sas_descriptor(
    names = vapply(spec, `[`, "", 1L),
    disp = vapply(spec, `[`, "", 1L),
    types = vapply(spec, function(c) if (c[2] == "char") "char" else "num", ""),
    lengths = as.integer(vapply(spec, function(c) as.integer(c[3]), 1L)),
    formats = rep(list(NULL), n),
    informats = rep(list(NULL), n),
    labels = lapply(spec, `[`, 4L),
    sortedby = NULL
  )
  descriptor_meta(desc)
}

# DICTIONARY.TABLES / COLUMNS from the member metadata of `tables`; no
# session and no WORK access.
sql_dictionary <- function(tables, which) {
  if (!is.character(which) || length(which) != 1L || is.na(which)) {
    rlang::abort("`which` must be one dictionary table name.", class = "sasonr_error")
  }
  kind <- tolower(which)
  if (!kind %in% names(sql_dict_cols)) {
    abort_unsupported(paste0("DICTIONARY.", toupper(kind)))
  }
  members <- sql_dict_members(tables)
  ord <- order(toupper(members$memname), method = "radix")
  members <- members[ord, , drop = FALSE]
  descs <- lapply(seq_len(nrow(members)), function(i) {
    sql_dict_descriptor(
      members$descriptor[[i]],
      toupper(members$libname[[i]]),
      toupper(members$memname[[i]])
    )
  })
  if (kind == "columns") {
    total <- sum(vapply(descs, function(d) length(d@names), integer(1)))
    rows <- vector("list", total)
    k <- 0L
    for (i in seq_len(nrow(members))) {
      libname <- toupper(members$libname[[i]])
      memname <- toupper(members$memname[[i]])
      memtype <- toupper(members$memtype[[i]])
      desc <- descs[[i]]
      vars <- desc@names
      types <- desc@types
      len <- as.numeric(desc@lengths)
      num <- types == "num"
      npos <- numeric(length(vars))
      npos[num] <- c(0, cumsum(len[num]))[seq_len(sum(num))]
      off <- sum(len[num])
      npos[!num] <- off + c(0, cumsum(len[!num]))[seq_len(sum(!num))]
      sb <- desc@sortedby$vars
      for (j in seq_along(vars)) {
        v <- vars[j]
        k <- k + 1L
        rows[[k]] <- list(
          libname = libname,
          memname = memname,
          memtype = memtype,
          name = desc@disp[[j]] %||% v,
          type = types[[j]],
          length = len[[j]],
          npos = npos[j],
          varnum = j,
          label = desc@labels[[j]] %||% "",
          format = sql_dict_fmt(desc@formats[[j]]),
          informat = sql_dict_fmt(desc@informats[[j]]),
          idxusage = "",
          sortedby = if (v %in% sb) match(v, sb) else 0,
          xtype = types[[j]],
          notnull = "no",
          precision = 0,
          scale = NA_real_,
          transcode = "yes"
        )
      }
    }
  } else {
    rows <- vector("list", nrow(members))
    for (i in seq_len(nrow(members))) {
      libname <- toupper(members$libname[[i]])
      memname <- toupper(members$memname[[i]])
      memtype <- toupper(members$memtype[[i]])
      desc <- descs[[i]]
      types <- desc@types
      rows[[i]] <- list(
        libname = libname,
        memname = memname,
        memtype = memtype,
        memlabel = members$memlabel[[i]] %||% "",
        typemem = members$typemem[[i]] %||% "",
        nobs = as.numeric(members$nobs[[i]]),
        nlobs = as.numeric(members$nobs[[i]]),
        nvar = length(desc@names),
        num_character = sum(types == "char"),
        num_numeric = sum(types == "num"),
        delobs = if (identical(memtype, "VIEW")) NA_real_ else 0
      )
    }
  }
  spec <- sql_dict_cols[[kind]]
  cols <- lapply(spec, function(c) {
    v <- lapply(rows, function(r) r[[c[1]]] %||% (if (c[2] == "char") "" else NA_real_))
    if (c[2] == "char") vapply(v, as.character, "") else vapply(v, as.numeric, 1)
  })
  names(cols) <- vapply(spec, `[`, "", 1L)
  tibble::as_tibble(cols, .rows = length(rows))
}

sql_dict_data <- function(tables, kind, line) {
  if (!kind %in% names(sql_dict_cols)) {
    abort_unsupported(paste0("DICTIONARY.", toupper(kind)), line)
  }
  list(data = sql_dictionary(tables, kind), meta = sql_dict_meta(kind))
}

# A query that reads a dictionary table: its WHERE must have a conjunct
# libname = 'WORK', and it may not name the host columns (nor `*`).
sql_dict_check <- function(q, kind, line) {
  known <- sql_dict_known[[kind]]
  walk <- function(x) {
    if (!is.list(x)) {
      return(character())
    }
    out <- character()
    if (identical(x$node, "col") && is.character(x$name)) {
      out <- tolower(x$name)
    }
    if (isTRUE(x$star)) {
      out <- "*"
    }
    for (el in x) {
      out <- c(out, walk(el))
    }
    out
  }
  used <- unique(c(walk(q$items), walk(q$where), walk(q$order), walk(q$group), walk(q$having)))
  bad <- setdiff(used, c(known, "*"))
  host <- intersect(bad, vapply(sql_dict_cols[[kind]], `[`, "", 1L))
  if ("*" %in% used && kind == "tables") {
    host <- c(host, "*")
  }
  if (length(host)) {
    abort_unsupported(
      paste0(
        "DICTIONARY.",
        toupper(kind),
        " column ",
        toupper(host[1]),
        " (its value depends on the host)"
      ),
      line
    )
  }
  conj <- function(e) {
    if (is.list(e) && identical(e$node, "binary") && identical(tolower(e$op %||% ""), "and")) {
      c(conj(e$lhs), conj(e$rhs))
    } else {
      list(e)
    }
  }
  is_work <- function(e) {
    if (!is.list(e) || !identical(e$node, "compare") || !identical(e$op, "=")) {
      return(FALSE)
    }
    sides <- list(e$lhs, e$rhs)
    col <- vapply(
      sides,
      function(s) identical(s$node, "col") && identical(tolower(s$name), "libname"),
      logical(1)
    )
    str <- vapply(
      sides,
      function(s) identical(s$node, "str") && identical(toupper(trimws(s$value %||% "")), "WORK"),
      logical(1)
    )
    any(col) && any(str)
  }
  if (is.null(q$where) || !any(vapply(conj(q$where), is_work, logical(1)))) {
    abort_unsupported(
      paste0(
        "DICTIONARY.",
        toupper(kind),
        " without WHERE libname = 'WORK' (sasonr lists the WORK members only)"
      ),
      line
    )
  }
  invisible()
}
