# Column and data-frame attributes at the step boundary.
#
# Inside a session the metadata of a member lives in `s$meta` (vars, type,
# len, formats, informats, labels, disp, memlabel, sortedby, typemem); WORK
# columns are bare. Attributes on columns are used only where a data frame
# leaves or enters a session. This file is the only place that knows the
# attribute names:
#
#   column        label              variable label, character(1)
#                 format.sas         format text (haven's legacy form), or
#                 haven_meta         a haven meta_var_sas object (format,
#                                    informat; haven versions with meta())
#                 sasonr.informat    informat text when haven_meta is not used
#                 sasonr.length      declared length (bytes; numbers 3-8)
#                 sasonr.var         the lower-case variable name the
#                                    attributes were written for
#                 sasonr.type        "char"/"num", only on an all-missing
#                                    logical column
#                 format             not read: a plain `format` attribute
#                                    (fmtr) is not a SAS format; dropped with
#                                    a message in prepare_work()
#   data frame    label              data set label
#                 sasonr.sortedby    sort information (or list(unknown = TRUE))
#                 sasonr.typemem     special data set type
#                 sasonr.unordered   TRUE: the rows have no defined order

col_attr_names <- c(
  "label",
  "format.sas",
  "haven_meta",
  "sasonr.informat",
  "sasonr.length",
  "sasonr.var",
  "sasonr.type",
  "width",
  "display_width"
)
df_attr_names <- c("label", "sasonr.sortedby", "sasonr.typemem", "sasonr.unordered")

# "meta" when the installed haven has meta() (column metadata in one
# haven_meta attribute), else "legacy" (format.sas). Decided per call: haven
# may be upgraded during an R session.
haven_form <- function() {
  if (pkg_installed("haven") && "meta_var_sas" %in% getNamespaceExports("haven")) {
    "meta"
  } else {
    "legacy"
  }
}

attr_abort <- function(msg, class = "sasonr_attr_invalid") {
  sasonr_abort(msg, class)
}

# A format spec from the text of a format attribute ("DATE9.", "$CHAR10.",
# "8.2", and the width-only "2"); NULL for an absent or empty text.
attr_fmt_spec <- function(text, what, col) {
  if (is.null(text)) {
    return(NULL)
  }
  if (!is.character(text) || length(text) != 1L || is.na(text)) {
    attr_abort(paste0("the ", what, " attribute of column ", col, " is not a single string"))
  }
  t <- toupper(strip_both(text))
  if (!nzchar(t)) {
    return(NULL)
  }
  if (!grepl(".", t, fixed = TRUE)) {
    t <- paste0(t, ".")
  }
  if (!grepl("^[$]?([A-Z_][A-Z0-9_]*)?[0-9]*[.][0-9]*$", t)) {
    attr_abort(paste0("the ", what, " ", text, " of column ", col, " is not a format name"))
  }
  f <- sas_fmt(t)
  if (!identical(toupper(f$text), t)) {
    attr_abort(paste0("the ", what, " ", text, " of column ", col, " is not a format name"))
  }
  f
}

attr_fmt_same <- function(a, b) identical(toupper(a$text), toupper(b$text))

# The SAS type a column's R storage gives; NULL when it does not decide it
# (a logical column).
col_storage_type <- function(x) {
  if (is.character(x)) {
    "char"
  } else if (is.double(x) || is.integer(x)) {
    "num"
  }
}

#' Read the SAS attributes of a column
#'
#' @param x A column.
#' @param col The column name, for messages.
#' @return list(label, format, informat, length, var, type); absent fields are
#'   NULL; `format` and `informat` are format specs (sas_fmt()).
#' @noRd
col_attrs_get <- function(x, col = "?") {
  fmt <- attr_fmt_spec(attr(x, "format.sas", exact = TRUE), "format", col)
  inf <- attr_fmt_spec(attr(x, "sasonr.informat", exact = TRUE), "informat", col)
  hm <- attr(x, "haven_meta", exact = TRUE)
  if (!is.null(hm)) {
    # an S7 object: read only through the haven that defines it
    if (haven_form() != "meta") {
      abort_unsupported(paste0(
        "the haven_meta attribute of column ",
        col,
        " (it needs a haven version with meta())"
      ))
    }
    if (!S7::S7_inherits(hm, haven::meta_var_sas)) {
      abort_unsupported(paste0(
        "the haven_meta attribute of column ",
        col,
        " (metadata of another file type, not meta_var_sas)"
      ))
    }
    mf <- attr_fmt_spec(S7::prop(hm, "format"), "format", col)
    mi <- attr_fmt_spec(S7::prop(hm, "informat"), "informat", col)
    if (!is.null(mf) && !is.null(fmt) && !attr_fmt_same(mf, fmt)) {
      attr_abort(
        paste0(
          "column ",
          col,
          " has the format ",
          toupper(mf$text),
          " in haven_meta and ",
          toupper(fmt$text),
          " in format.sas"
        ),
        "sasonr_attr_conflict"
      )
    }
    if (!is.null(mi) && !is.null(inf) && !attr_fmt_same(mi, inf)) {
      attr_abort(
        paste0(
          "column ",
          col,
          " has the informat ",
          toupper(mi$text),
          " in haven_meta and ",
          toupper(inf$text),
          " in sasonr.informat"
        ),
        "sasonr_attr_conflict"
      )
    }
    fmt <- mf %||% fmt
    inf <- mi %||% inf
  }
  label <- attr(x, "label", exact = TRUE)
  if (!is.null(label)) {
    if (!is.character(label) || length(label) != 1L || is.na(label)) {
      attr_abort(paste0("the label of column ", col, " is not a single string"))
    }
    if (nchar(label, type = "bytes") > 256L) {
      attr_abort(paste0("the label of column ", col, " is longer than 256 bytes"))
    }
  }
  var <- attr(x, "sasonr.var", exact = TRUE)
  if (!is.null(var) && (!is.character(var) || length(var) != 1L || is.na(var))) {
    attr_abort(paste0("the sasonr.var attribute of column ", col, " is not a single string"))
  }
  type <- attr(x, "sasonr.type", exact = TRUE)
  if (!is.null(type)) {
    if (!identical(type, "char") && !identical(type, "num")) {
      attr_abort(paste0("the sasonr.type attribute of column ", col, " is not \"char\" or \"num\""))
    }
    if (!is.logical(x) || !all(is.na(x))) {
      attr_abort(paste0(
        "the sasonr.type attribute of column ",
        col,
        " is allowed only on an all-missing logical column"
      ))
    }
  }
  st <- col_storage_type(x) %||% type
  len <- attr(x, "sasonr.length", exact = TRUE)
  if (!is.null(len)) {
    if (!is.numeric(len) || length(len) != 1L || is.na(len) || len != trunc(len)) {
      attr_abort(paste0("the sasonr.length attribute of column ", col, " is not a whole number"))
    }
    len <- vctrs::vec_cast(len, integer())
    rng <- if (identical(st, "char")) c(1L, 32767L) else c(3L, 8L)
    if (len < rng[1] || len > rng[2]) {
      attr_abort(paste0("the length ", len, " of column ", col, " is out of range"))
    }
  }
  if (!is.null(st)) {
    for (f in list(fmt, inf)) {
      if (!is.null(f) && !identical(f$char, st == "char")) {
        attr_abort(paste0(
          "the format or informat ",
          toupper(f$text),
          " of column ",
          col,
          " does not match its type (",
          if (st == "char") "character" else "numeric",
          ")"
        ))
      }
    }
  }
  list(label = label, format = fmt, informat = inf, length = len, var = var, type = type)
}

#' Write the SAS attributes of a column
#'
#' Writes exactly the non-NULL fields of `a` (as col_attrs_get() returns them)
#' and removes every other attribute of the table above, including haven's
#' legacy format.sas, width and display_width.
#' @noRd
col_attrs_set <- function(x, a) {
  for (nm in col_attr_names) {
    attr(x, nm) <- NULL
  }
  if (!is.null(a$label)) {
    attr(x, "label") <- a$label
  }
  fmt <- if (!is.null(a$format)) toupper(a$format$text)
  inf <- if (!is.null(a$informat)) toupper(a$informat$text)
  if (!is.null(fmt) || !is.null(inf)) {
    if (haven_form() == "meta") {
      attr(x, "haven_meta") <- haven::meta_var_sas(format = fmt, informat = inf)
    } else {
      if (!is.null(fmt)) {
        attr(x, "format.sas") <- fmt
      }
      if (!is.null(inf)) attr(x, "sasonr.informat") <- inf
    }
  }
  if (!is.null(a$length)) {
    attr(x, "sasonr.length") <- vctrs::vec_cast(a$length, integer())
  }
  if (!is.null(a$var)) {
    attr(x, "sasonr.var") <- a$var
  }
  if (!is.null(a$type)) {
    attr(x, "sasonr.type") <- a$type
  }
  x
}

#' Data-frame attributes: list(label, sortedby, typemem, unordered)
#' @noRd
df_attrs_get <- function(df) {
  label <- attr(df, "label", exact = TRUE)
  if (!is.null(label)) {
    if (!is.character(label) || length(label) != 1L || is.na(label)) {
      attr_abort("the data set label is not a single string")
    }
    if (nchar(label, type = "bytes") > 256L) {
      attr_abort("the data set label is longer than 256 bytes")
    }
  }
  typemem <- attr(df, "sasonr.typemem", exact = TRUE)
  if (!is.null(typemem) && (!is.character(typemem) || length(typemem) != 1L || is.na(typemem))) {
    attr_abort("the sasonr.typemem attribute is not a single string")
  }
  sb <- attr(df, "sasonr.sortedby", exact = TRUE)
  if (!is.null(sb) && !is.list(sb)) {
    attr_abort("the sasonr.sortedby attribute is not a list")
  }
  list(
    label = label,
    sortedby = sb,
    typemem = typemem,
    unordered = isTRUE(attr(df, "sasonr.unordered", exact = TRUE))
  )
}

#' @noRd
df_attrs_set <- function(df, a) {
  for (nm in df_attr_names) {
    attr(df, nm) <- NULL
  }
  if (!is.null(a$label)) {
    attr(df, "label") <- a$label
  }
  if (!is.null(a$sortedby)) {
    attr(df, "sasonr.sortedby") <- a$sortedby
  }
  if (!is.null(a$typemem)) {
    attr(df, "sasonr.typemem") <- a$typemem
  }
  if (isTRUE(a$unordered)) {
    attr(df, "sasonr.unordered") <- TRUE
  }
  df
}

#' Write a member's metadata onto its columns and the data frame
#'
#' @param df The member as stored in WORK (lower-case names, `m@names`).
#' @param m Its metadata (`s$meta[[member]]`, a `sas_descriptor`).
#' @param unordered Whether the member's rows have no defined order.
#' @return `df` with display-case names and the attributes of every `m` field.
#' @noRd
meta_to_columns <- function(df, m, unordered = FALSE) {
  vars <- m@names
  if (!identical(names(df), vars)) {
    rlang::abort(
      "meta_to_columns(): the columns do not match the metadata variables",
      class = "sasonr_internal_error"
    )
  }
  for (j in seq_along(vars)) {
    v <- vars[[j]]
    x <- df[[v]]
    type <- m@types[[j]]
    if (!identical(col_storage_type(x), type)) {
      rlang::abort(
        paste0("meta_to_columns(): column ", v, " is not stored as its type ", type),
        class = "sasonr_internal_error"
      )
    }
    len <- m@lengths[[j]]
    df[[v]] <- col_attrs_set(
      x,
      list(
        label = m@labels[[j]],
        format = m@formats[[j]],
        informat = m@informats[[j]],
        length = len,
        var = v
      )
    )
  }
  names(df) <- m@disp
  sb <- if (!isTRUE(m@sort_known)) list(unknown = TRUE) else m@sortedby
  df_attrs_set(
    df,
    list(
      label = if (nzchar(m@memlabel)) m@memlabel,
      sortedby = sb,
      typemem = if (nzchar(m@typemem)) m@typemem,
      unordered = unordered
    )
  )
}

#' Read a member's metadata from its columns and the data frame
#'
#' The inverse of meta_to_columns(): `names` = lower-case names, `disp` = the
#' names, the column attributes per column (defaults from descriptor_default() for
#' what a column does not carry), the data-frame attributes. Values are not
#' changed or checked here (the type table of prepare_work() runs first);
#' the row-order flag is read with df_attrs_get().
#' @noRd
meta_from_columns <- function(df) {
  disp <- names(df)
  vars <- tolower(disp)
  # preallocated and named once (a list grown by name is copied per column)
  type <- len <- formats <- informats <- labels <- vector("list", length(vars))
  for (j in seq_along(vars)) {
    x <- df[[j]]
    a <- col_attrs_get(x, disp[j])
    t <- col_storage_type(x) %||% a$type
    if (is.null(t)) {
      rlang::abort(
        paste0("meta_from_columns(): column ", disp[j], " has no type"),
        class = "sasonr_internal_error"
      )
    }
    type[j] <- list(t)
    len[j] <- list(a$length %||% (if (t == "char") descriptor_default(as.character(x)) else 8L))
    formats[j] <- list(a$format)
    informats[j] <- list(a$informat)
    labels[j] <- list(a$label)
  }
  names(type) <- names(len) <- names(formats) <- names(informats) <- names(labels) <- vars
  da <- df_attrs_get(df)
  unknown <- identical(da$sortedby, list(unknown = TRUE))
  m <- new_descriptor(
    names = vars,
    disp = disp,
    types = unname(vapply(type, function(x) as.character(x), "")),
    lengths = unname(vapply(len, function(x) vctrs::vec_cast(x, integer()), 1L)),
    formats = unname(formats),
    informats = unname(informats),
    labels = unname(labels),
    memlabel = da$label %||% "",
    typemem = da$typemem %||% "",
    sortedby = if (unknown) NULL else da$sortedby,
    sort_known = !unknown,
    sort_validated = FALSE
  )
  ord <- c(
    "vars",
    "type",
    "len",
    "formats",
    "disp",
    "labels",
    "informats",
    if (nzchar(m@memlabel)) "memlabel",
    if (!isTRUE(m@sort_known)) {
      "sortedby_unknown"
    } else if (!is.null(m@sortedby)) {
      "sortedby"
    },
    if (nzchar(m@typemem)) "typemem"
  )
  attr(m, "sasonr_meta_order") <- ord
  m
}

#' @noRd
descriptor_empty <- function() {
  m <- new_descriptor(
    names = character(),
    disp = character(),
    types = character(),
    lengths = integer(),
    formats = list(),
    informats = list(),
    labels = list()
  )
  attr(m, "sasonr_meta_order") <- c("vars", "type", "len", "formats", "disp")
  m
}

# The values of descriptor property `prop` for the variables `vars`, in that
# order, as a list (NULL where a variable or a property value is missing).
descriptor_lookup <- function(m, prop, vars = m@names) {
  vals <- S7::prop(m, prop)
  idx <- match(vars, m@names)
  lapply(idx, function(i) if (is.na(i)) NULL else vals[[i]])
}

# One variable's value of descriptor property `prop` (default when the
# variable or its value is missing).
descriptor_value <- function(m, prop, v, default = NULL) {
  i <- match(v, m@names)
  if (is.na(i)) {
    return(default)
  }
  val <- S7::prop(m, prop)[[i]]
  if (is.null(val)) default else val
}

#' The descriptor `m` with the variables at `keep` (logical or positions).
#' @noRd
descriptor_subset <- function(m, keep) {
  d <- new_descriptor(
    names = m@names[keep],
    disp = m@disp[keep],
    types = m@types[keep],
    lengths = m@lengths[keep],
    formats = m@formats[keep],
    informats = m@informats[keep],
    labels = m@labels[keep],
    memlabel = m@memlabel,
    typemem = m@typemem,
    sortedby = m@sortedby,
    sort_known = m@sort_known,
    sort_validated = m@sort_validated
  )
  for (a in c("sasonr_meta_order", "sasonr_meta_extra")) {
    v <- attr(m, a, exact = TRUE)
    if (!is.null(v)) attr(d, a) <- v
  }
  d
}

# Transitional bridges for the files not converted yet (removed in step 6).
#' @noRd
meta_descriptor <- function(m) {
  if (descriptor_known(m)) {
    return(m)
  }
  d <- descriptor_from_meta(m)
  attr(d, "sasonr_meta_order") <- names(m)
  known <- c(
    "vars",
    "type",
    "len",
    "formats",
    "informats",
    "labels",
    "disp",
    "memlabel",
    "typemem",
    "sortedby",
    "sortedby_unknown",
    "sort_trust"
  )
  extra <- m[setdiff(names(m), known)]
  if (length(extra)) {
    attr(d, "sasonr_meta_extra") <- extra
  }
  d
}

#' @noRd
meta_list <- function(m) {
  if (!descriptor_known(m)) {
    return(m)
  }
  out <- descriptor_meta(m)
  extra <- attr(m, "sasonr_meta_extra", exact = TRUE)
  if (length(extra)) {
    out[names(extra)] <- extra
  }
  ord <- attr(m, "sasonr_meta_order", exact = TRUE)
  if (!is.null(ord)) {
    out <- out[intersect(ord, names(out))]
  }
  out
}
