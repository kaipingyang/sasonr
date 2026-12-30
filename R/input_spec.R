# INPUT descriptors and an INPUT item-list specification (spec 25 section 4).
#
# `sas_var_spec` is one variable descriptor of an INPUT statement: its type,
# variable length, informat, column range and the pointer controls that
# precede it.  `sas_input_spec` is an ordered named list of descriptors with
# the trailing hold and the N= line count.  The SAS item-list text is both
# accepted by the constructor and returned by format().

input_spec_check_var <- function(self) {
  if (!is.null(self@pointers)) {
    if (!is.list(self@pointers)) {
      return("`pointers` must be a list of pointer controls or NULL")
    }
    for (p in self@pointers) {
      kind <- if (is.list(p)) p$kind else NULL
      if (is.null(kind) || !kind %in% c("at", "skip", "line", "next", "after")) {
        return("each pointer control must have kind at, skip, line, next or after")
      }
      if (kind == "next") {
        next
      }
      value <- p$value
      if (kind == "after") {
        if (!is.character(value) || length(value) != 1L || is.na(value)) {
          return("an after pointer needs one string value")
        }
      } else if (
        !is.numeric(value) ||
          length(value) != 1L ||
          is.na(value) ||
          value != trunc(value)
      ) {
        return(paste0("a ", kind, " pointer needs one integer value"))
      }
    }
  }
  if (!is.null(self@name)) {
    if (
      !is.character(self@name) ||
        length(self@name) != 1L ||
        is.na(self@name) ||
        !nzchar(self@name)
    ) {
      return("`name` must be one non-empty string or NULL")
    }
    if (!grepl("^[A-Za-z_][A-Za-z0-9_]*$", self@name)) {
      return(paste0("invalid variable name: ", self@name))
    }
  }
  if (!self@type %in% c("char", "num")) {
    return("`type` must be \"char\" or \"num\"")
  }
  if (!is.null(self@cols) && !is.null(self@informat)) {
    return("`cols` and `informat` cannot both be given")
  }
  if (!is.null(self@length)) {
    if (
      !is.numeric(self@length) ||
        length(self@length) != 1L ||
        is.na(self@length) ||
        self@length != trunc(self@length)
    ) {
      return("`length` must be one integer or NULL")
    }
    if (self@type == "char" && (self@length < 1 || self@length > 32767)) {
      return("a character length must be from 1 to 32767")
    }
    if (self@type == "num" && (self@length < 3 || self@length > 8)) {
      return("a numeric length must be from 3 to 8")
    }
  }
  if (!is.null(self@informat)) {
    if (
      !is.character(self@informat) ||
        length(self@informat) != 1L ||
        is.na(self@informat) ||
        !nzchar(self@informat) ||
        !endsWith(self@informat, ".")
    ) {
      return("`informat` must be one SAS informat name with its period, or NULL")
    }
    fmt <- tryCatch(sas_fmt(self@informat), error = function(e) NULL)
    if (is.null(fmt)) {
      return(paste0("invalid informat: ", self@informat))
    }
    if (!identical(fmt$char, self@type == "char")) {
      return(paste0(
        "the informat ",
        self@informat,
        " has the other type than the descriptor"
      ))
    }
  }
  for (f in c("format", "label")) {
    v <- S7::prop(self, f)
    if (
      !is.null(v) &&
        (!is.character(v) || length(v) != 1L || is.na(v))
    ) {
      return(paste0("`", f, "` must be one string or NULL"))
    }
  }
  if (!is.null(self@cols)) {
    if (
      !is.numeric(self@cols) ||
        length(self@cols) != 2L ||
        anyNA(self@cols) ||
        any(self@cols != trunc(self@cols)) ||
        any(self@cols < 1) ||
        self@cols[1L] > self@cols[2L] ||
        self@cols[2L] > 32767
    ) {
      return("`cols` must be c(first, last) with 1 <= first <= last <= 32767")
    }
    if (!is.null(self@informat)) {
      return("`cols` and `informat` cannot both be given")
    }
  }
  if (!is.null(self@decimals)) {
    if (
      !is.numeric(self@decimals) ||
        length(self@decimals) != 1L ||
        is.na(self@decimals) ||
        self@decimals != trunc(self@decimals) ||
        self@decimals < 0
    ) {
      return("`decimals` must be one non-negative integer or NULL")
    }
  }
  if (
    !is.character(self@modifier) ||
      length(self@modifier) != 1L ||
      is.na(self@modifier) ||
      !self@modifier %in% c("", ":", "&", "~")
  ) {
    return("`modifier` must be one of \"\", \":\", \"&\", \"~\"")
  }
  if (!is.null(self@line)) {
    ok <- if (is.numeric(self@line)) {
      length(self@line) == 1L &&
        !is.na(self@line) &&
        self@line == trunc(self@line) &&
        self@line >= 1
    } else {
      is.character(self@line) &&
        length(self@line) == 1L &&
        !is.na(self@line) &&
        grepl("^\\+[0-9]+$", self@line)
    }
    if (!ok) {
      return("`line` must be a positive integer or \"+k\"")
    }
  }
  for (f in c("at", "skip")) {
    v <- S7::prop(self, f)
    if (
      !is.null(v) &&
        (!is.numeric(v) ||
          length(v) != 1L ||
          is.na(v) ||
          v != trunc(v))
    ) {
      return(paste0("`", f, "` must be one integer or NULL"))
    }
  }
  if (
    !is.null(self@after) &&
      (!is.character(self@after) || length(self@after) != 1L || is.na(self@after))
  ) {
    return("`after` must be one string or NULL")
  }
  if (!is.logical(self@named) || length(self@named) != 1L || is.na(self@named)) {
    return("`named` must be TRUE or FALSE")
  }
  NULL
}

#' Variable descriptor of an INPUT statement
#'
#' `sas_var_spec` is the S7 class of one variable descriptor of
#' [sas_input_spec()], built by [sas_char()] or [sas_num()].  A descriptor
#' carries the variable name and type, its length or informat, the column
#' range and the pointer controls of the INPUT item that precedes it.
#'
#' @param name The variable name (lower case), or `NULL`.
#' @param type `"char"` or `"num"`.
#' @param length The variable length: 1 to 32767 for a character variable,
#'   3 to 8 for a numeric one.
#' @param informat The SAS informat text with its period, or `NULL`.
#' @param format,label The format and label used by [sas_attrs()], or `NULL`.
#' @param cols The column range `c(first, last)`, or `NULL`.
#' @param decimals The number of decimals of a column input item, or `NULL`.
#' @param modifier The INPUT modifier: `""`, `":"`, `"&"` or `"~"`.
#' @param line The input line: an integer (`#n`) or `"+k"` (`/`).
#' @param at,skip The column pointer `@n` or `+n`, or `NULL`.
#' @param after The text of `@'text'`, or `NULL`.
#' @param named `TRUE` for a named INPUT item (`name=`).
#' @param pointers Internal ordered pointer controls; `NULL` builds them from
#'   `line`, `at`, `skip` and `after`.
#' @rdname sas_input_spec
#' @export
sas_var_spec <- S7::new_class(
  "sas_var_spec",
  package = "sasonr",
  properties = list(
    name = S7::class_any,
    type = S7::class_character,
    length = S7::class_any,
    informat = S7::class_any,
    format = S7::class_any,
    label = S7::class_any,
    cols = S7::class_any,
    decimals = S7::class_any,
    modifier = S7::class_character,
    line = S7::class_any,
    at = S7::class_any,
    skip = S7::class_any,
    after = S7::class_any,
    named = S7::class_logical,
    pointers = S7::class_any
  ),
  constructor = function(
    name = NULL,
    type = "char",
    length = NULL,
    informat = NULL,
    format = NULL,
    label = NULL,
    cols = NULL,
    decimals = NULL,
    modifier = "",
    line = NULL,
    at = NULL,
    skip = NULL,
    after = NULL,
    named = FALSE,
    pointers = NULL
  ) {
    if (!is.null(length)) {
      length <- as.integer(length)
    }
    if (!is.null(cols)) {
      cols <- as.integer(cols)
    }
    if (!is.null(decimals)) {
      decimals <- as.integer(decimals)
    }
    if (is.numeric(line) && !is.na(line)) {
      line <- as.integer(line)
    }
    if (is.numeric(at) && !is.na(at)) {
      at <- as.integer(at)
    }
    if (is.numeric(skip) && !is.na(skip)) {
      skip <- as.integer(skip)
    }
    if (!is.null(name)) {
      name <- tolower(name)
    }
    if (!is.null(informat)) {
      informat <- tolower(trimws(informat))
    }
    if (is.null(pointers)) {
      pointers <- input_spec_ptr_entries(line, at, skip, after)
    }
    fields <- input_spec_ptr_fields(pointers)
    line <- fields$line
    at <- fields$at
    skip <- fields$skip
    after <- fields$after
    S7::new_object(
      S7::S7_object,
      name = name,
      type = type,
      length = length,
      informat = informat,
      format = format,
      label = label,
      cols = cols,
      decimals = decimals,
      modifier = modifier,
      line = line,
      at = at,
      skip = skip,
      after = after,
      named = named,
      pointers = pointers
    )
  },
  validator = input_spec_check_var
)

input_spec_ptr_entries <- function(line, at, skip, after) {
  n_line <- 0L
  if (!is.null(line)) {
    if (is.character(line)) {
      n_line <- as.integer(sub("^\\+", "", line))
      if (is.na(n_line) || n_line < 0L) n_line <- 0L
    } else {
      n_line <- 1L
    }
  }
  n <- as.integer(
    n_line + !is.null(at) + !is.null(skip) + !is.null(after)
  )
  out <- vector("list", n)
  i <- 0L
  if (!is.null(line)) {
    if (is.character(line)) {
      for (j in seq_len(n_line)) {
        i <- i + 1L
        out[[i]] <- list(kind = "next")
      }
    } else {
      i <- i + 1L
      out[[i]] <- list(kind = "line", value = as.integer(line))
    }
  }
  if (!is.null(at)) {
    i <- i + 1L
    out[[i]] <- list(kind = "at", value = as.integer(at))
  }
  if (!is.null(skip)) {
    i <- i + 1L
    out[[i]] <- list(kind = "skip", value = as.integer(skip))
  }
  if (!is.null(after)) {
    i <- i + 1L
    out[[i]] <- list(kind = "after", value = after)
  }
  out
}

input_spec_ptr_fields <- function(pointers) {
  kinds <- vapply(pointers, function(p) p$kind, "")
  line_kinds <- kinds %in% c("line", "next")
  line <- NULL
  if (sum(line_kinds) == 1L) {
    line <- pointers[[which(line_kinds)]]$value
    if (is.null(line)) {
      line <- "+1"
    }
  } else if (length(kinds) && all(kinds == "next")) {
    line <- paste0("+", length(kinds))
  }
  field <- function(kind) {
    which_kind <- which(kinds == kind)
    if (length(which_kind) == 1L) pointers[[which_kind]]$value else NULL
  }
  list(
    line = line,
    at = field("at"),
    skip = field("skip"),
    after = field("after")
  )
}

# One descriptor as SAS item-list text (no leading INPUT or trailing `;`).
input_spec_ptr_text <- function(p) {
  switch(
    p$kind,
    at = paste0("@", p$value, " "),
    skip = paste0("+", p$value, " "),
    line = paste0("#", p$value, " "),
    "next" = "/ ",
    after = {
      if (grepl("'", p$value, fixed = TRUE)) {
        abort_unsupported("an INPUT @'text' pointer containing an apostrophe")
      }
      paste0("@'", p$value, "' ")
    }
  )
}

input_spec_var_text <- function(x) {
  ptr <- vapply(x@pointers %||% list(), input_spec_ptr_text, "")
  nm <- x@name %||% ""
  if (!nzchar(nm)) {
    rlang::abort("an INPUT descriptor has no variable name", class = "sasonr_error")
  }
  fixed <- character(7L)
  fixed[1L] <- if (isTRUE(x@named)) paste0(nm, "= ") else paste0(nm, " ")
  if (nzchar(x@modifier)) {
    fixed[2L] <- paste0(x@modifier, " ")
  }
  if (!is.null(x@cols)) {
    if (x@type == "char") {
      fixed[3L] <- "$ "
    }
    fixed[4L] <- as.character(x@cols[1L])
    if (x@cols[1L] != x@cols[2L]) {
      fixed[5L] <- paste0("-", x@cols[2L])
    }
    if (!is.null(x@decimals)) {
      fixed[6L] <- paste0(" .", x@decimals)
    }
  } else if (!is.null(x@informat)) {
    fixed[7L] <- x@informat
  } else if (x@type == "char") {
    if (!is.null(x@length) && x@length != 8L) {
      fixed[7L] <- paste0("$", x@length, ".")
    } else {
      fixed[7L] <- "$"
    }
  }
  trimws(paste(c(paste(ptr, collapse = ""), fixed), collapse = ""))
}

S7::method(format, sas_var_spec) <- function(x, ...) input_spec_var_text(x)

input_spec_check <- function(self) {
  if (!is.list(self@items) || length(self@items) && is.null(names(self@items))) {
    return("`items` must be a list of sas_var_spec objects")
  }
  for (x in self@items) {
    if (!S7::S7_inherits(x, sas_var_spec)) {
      return("`items` must contain sas_var_spec objects")
    }
    if (is.null(x@name) || !nzchar(x@name)) {
      return("every INPUT descriptor needs a variable name")
    }
  }
  if (length(self@items) && anyDuplicated(names(self@items))) {
    return("INPUT variable names must be unique")
  }
  if (!is.character(self@hold) || length(self@hold) != 1L || !self@hold %in% c("", "@", "@@")) {
    return("`hold` must be \"\", \"@\" or \"@@\"")
  }
  if (!is.null(self@lines)) {
    if (
      !is.numeric(self@lines) ||
        length(self@lines) != 1L ||
        is.na(self@lines) ||
        self@lines < 1 ||
        self@lines != trunc(self@lines)
    ) {
      return("`lines` must be a positive integer or NULL")
    }
  }
  NULL
}

input_spec_with_name <- function(x, nm) {
  if (!is.null(x@name) || !nzchar(nm)) {
    return(x)
  }
  sas_var_spec(
    name = nm,
    type = x@type,
    length = x@length,
    informat = x@informat,
    format = x@format,
    label = x@label,
    cols = x@cols,
    decimals = x@decimals,
    modifier = x@modifier,
    line = x@line,
    at = x@at,
    skip = x@skip,
    after = x@after,
    named = x@named,
    pointers = x@pointers
  )
}

input_spec_normalize_item <- function(x, nm = NULL) {
  if (!is.null(nm)) {
    x <- input_spec_with_name(x, nm)
  }
  if (!is.null(x@format) || !is.null(x@label)) {
    rlang::abort(
      "an INPUT descriptor carries no format or label (use FORMAT/LABEL/ATTRIB)",
      class = "sasonr_error"
    )
  }
  len <- x@length
  if (is.null(len)) {
    len <- if (is.null(x@cols) && is.null(x@informat)) 8L else NULL
  }
  sas_var_spec(
    name = x@name,
    type = x@type,
    length = len,
    informat = x@informat,
    format = NULL,
    label = NULL,
    cols = x@cols,
    decimals = x@decimals,
    modifier = x@modifier,
    line = x@line,
    at = x@at,
    skip = x@skip,
    after = x@after,
    named = x@named,
    pointers = x@pointers
  )
}

#' S7 class for an INPUT item-list specification
#'
#' `sas_input_spec` is the S7 class of an ordered named list of variable
#' descriptors, a trailing hold (single or double trailing `@`) and the number of records
#' (`N=`, `lines`).  The constructor accepts either SAS INPUT item-list text
#' or already built descriptors.
#'
#' @param text The SAS INPUT item-list text (with or without `INPUT` and the
#'   trailing semicolon), or `NULL`.
#' @param ... Named [sas_var_spec] descriptors, or `NULL`.
#' @param items A list of named [sas_var_spec] descriptors, or `NULL`.
#' @param hold The trailing hold: `""`, `"@"` or `"@@"`.
#' @param lines The `N=` record count, or `NULL`.
#' @rdname sas_input_spec
#' @export
sas_input_spec <- S7::new_class(
  "sas_input_spec",
  package = "sasonr",
  properties = list(
    items = S7::class_list,
    hold = S7::class_character,
    lines = S7::class_any
  ),
  constructor = function(text = NULL, ..., items = NULL, hold = "", lines = NULL) {
    dots <- list(...)
    if (!is.null(text)) {
      if (length(dots) || !is.null(items)) {
        rlang::abort(
          "`sas_input_spec()` takes either `text` or descriptors, not both",
          class = "sasonr_error"
        )
      }
      parsed <- input_spec_parse_text(text)
      items <- parsed$items
      hold <- parsed$hold
      lines <- lines %||% parsed$lines
    } else if (length(dots)) {
      if (!is.null(items)) {
        rlang::abort(
          "give descriptors either as `...` or as `items`, not both",
          class = "sasonr_error"
        )
      }
      if (is.null(names(dots)) || any(!nzchar(names(dots)))) {
        rlang::abort("the descriptors must be named", class = "sasonr_error")
      }
      items <- dots
    }
    if (is.null(items)) {
      items <- list()
    }
    if (!is.list(items)) {
      rlang::abort("`items` must be a list of sas_var_spec objects", class = "sasonr_error")
    }
    nms <- names(items) %||% character(length(items))
    items <- Map(input_spec_normalize_item, items, nms)
    names(items) <- tolower(nms)
    S7::new_object(
      S7::S7_object,
      items = items,
      hold = hold,
      lines = lines
    )
  },
  validator = input_spec_check
)

S7::method(format, sas_input_spec) <- function(x, ...) {
  parts <- vapply(x@items, input_spec_var_text, "")
  head <- paste(parts, collapse = " ")
  if (nzchar(x@hold)) {
    head <- paste0(paste0(head, if (nzchar(head)) " " else ""), x@hold)
  }
  head
}

S7::method(print, sas_input_spec) <- function(x, ...) {
  cat("<sas_input_spec>\ninput ", format(x), ";\n", sep = "")
  invisible(x)
}

input_spec_ptr_value <- function(v) {
  if (is.list(v) && identical(v$node, "num")) {
    return(v$value)
  }
  abort_unsupported("an INPUT pointer operand that is not a numeric constant")
}

input_spec_from_stmt <- function(st) {
  n <- length(st$items)
  items <- vector("list", n)
  ni <- 0L
  ptrs <- vector("list", n)
  np <- 0L
  for (it in st$items) {
    if (identical(it$k, "var")) {
      type <- if (isTRUE(it$char)) "char" else "num"
      length <- NULL
      informat <- NULL
      if (!is.null(it$fmt)) {
        informat <- it$fmt$text
      } else if (!identical(it$mode, "column")) {
        length <- 8L
      }
      modifier <- if (isTRUE(it$colon)) {
        ":"
      } else if (isTRUE(it$amp)) {
        "&"
      } else if (isTRUE(it$tilde)) {
        "~"
      } else {
        ""
      }
      if (nzchar(it$qq %||% "")) {
        abort_unsupported("INPUT ?/?? modifiers are not part of a descriptor")
      }
      ni <- ni + 1L
      items[[ni]] <- sas_var_spec(
        name = it$name,
        type = type,
        length = length,
        informat = informat,
        cols = if (identical(it$mode, "column")) c(it$from, it$to),
        decimals = if (!is.null(it$cd)) as.integer(it$cd) else NULL,
        modifier = modifier,
        named = isTRUE(it$named),
        pointers = ptrs[seq_len(np)]
      )
      np <- 0L
    } else if (identical(it$k, "col")) {
      np <- np + 1L
      ptrs[[np]] <- list(kind = "at", value = as.integer(input_spec_ptr_value(it$v)))
    } else if (identical(it$k, "rel")) {
      np <- np + 1L
      ptrs[[np]] <- list(kind = "skip", value = as.integer(input_spec_ptr_value(it$v)))
    } else if (identical(it$k, "line")) {
      np <- np + 1L
      ptrs[[np]] <- list(kind = "line", value = as.integer(input_spec_ptr_value(it$v)))
    } else if (identical(it$k, "next")) {
      np <- np + 1L
      ptrs[[np]] <- list(kind = "next")
    } else if (identical(it$k, "col_str")) {
      np <- np + 1L
      ptrs[[np]] <- list(kind = "after", value = as.character(it$v$value))
    } else {
      abort_unsupported(paste("INPUT item kind", it$k))
    }
  }
  if (np > 0L) {
    abort_unsupported("a trailing input pointer is not supported in an input spec")
  }
  items <- items[seq_len(ni)]
  names(items) <- vapply(items, function(x) x@name %||% "", "")
  list(items = items, hold = st$hold %||% "", lines = NULL)
}

input_spec_parse_text <- function(text) {
  if (!is.character(text) || length(text) != 1L || is.na(text)) {
    rlang::abort("the INPUT text must be one string", class = "sasonr_error")
  }
  txt <- trimws(text)
  txt <- sub("^[Ii][Nn][Pp][Uu][Tt]\\s+", "", txt)
  txt <- sub(";\\s*$", "", txt)
  if (!nzchar(txt)) {
    return(list(items = list(), hold = "", lines = NULL))
  }
  p <- parse_program(
    paste0("data _null_; input ", txt, "; run;"),
    allow_named_input = TRUE
  )
  st <- Filter(
    function(s) identical(s$stmt, "input"),
    p$steps[[1L]]$stmts
  )
  if (length(st) != 1L) {
    rlang::abort("the text did not parse as one INPUT statement", class = "sasonr_error")
  }
  input_spec_from_stmt(st[[1L]])
}
