# Formats as factors and labelled vectors (spec 12 section 7b): the bridge
# from the format engine to the tidyverse.  sas_format_factor() writes the
# values with a format (PUT) and orders the levels by the ORDER= rules of a
# procedure, reusing the level code of the procedures themselves
# (freq_levels(), means_class_levels(), tab_levels()); sas_format_labelled()
# turns a discrete VALUE format into haven value labels.

#' Formatted values as a factor
#'
#' Writes the values of `x` with a format, as `PUT()` writes them, and returns
#' a factor whose levels are the formatted values in the order a procedure
#' lists its class levels. The levels are those of the class variable of PROC
#' FREQ (a TABLES variable), PROC MEANS or PROC SUMMARY (a CLASS variable) or
#' PROC TABULATE (a CLASS variable) with the same values, format and `ORDER=`
#' option.
#'
#' Values that share a formatted value form one level. The procedures order
#' the levels like this:
#'
#' | `order` | levels |
#' |---|---|
#' | `"internal"` | by the lowest value of each level (the default) |
#' | `"formatted"` | by the formatted value |
#' | `"data"` | in the order of their first row |
#' | `"freq"` | by descending count |
#'
#' Under `order = "freq"` the procedures break ties differently. PROC FREQ
#' breaks them by the formatted value, PROC TABULATE by the order of the first
#' row.
#'
#' Missing values (`NA`, special missing values, blank strings) are left out:
#' their rows are `NA` in the factor. With `missing = TRUE` they form levels
#' too, as with the MISSING option. PROC FREQ lists the missing levels first,
#' in the order `.`, `.A` to `.Z`, `._`.
#'
#' These cases stop with an "unsupported" error, because their level order is
#' not established:
#'
#' * `order = "formatted"` with `proc = "freq"`, `"means"` or `"summary"`;
#' * `order = "freq"` with `proc = "means"` or `"summary"` when two levels
#'   have the same count;
#' * `order = "freq"` with `proc = "freq"`, numbers without a format, when two
#'   levels with the same count sort differently as numbers and as text;
#' * `missing = TRUE` with `proc = "means"` or `"summary"` when `x` has
#'   missing values;
#' * two levels with the same text (numbers without a format that differ
#'   beyond the 12 characters of `BEST12.`).
#'
#' @param x A numeric or character vector.
#' @param fmt The format, a string such as `"sexf."`, `"$sexf."` or
#'   `"5.1"`. `NULL` (the default) writes numbers with `BEST12.` and keeps
#'   character values as they are.
#' @param order The `ORDER=` option: `"internal"`, `"formatted"`, `"data"` or
#'   `"freq"`.
#' @param proc The procedure whose level order is used: `"freq"`, `"means"`,
#'   `"summary"` or `"tabulate"`. There is no default.
#' @param missing `TRUE` keeps the missing values as levels (the MISSING
#'   option).
#' @param .settings The settings that hold the user formats:
#'   `sas_settings(formats = catalog)` with a catalog from
#'   [sas_proc_format()].
#' @return A factor as long as `x`. The levels are the formatted values
#'   without leading and trailing blanks.
#' @seealso [sas_format_labelled()] for value labels, [sas_proc_format()].
#' @examples
#' fmts <- sas_proc_format(
#'   value = "sevf 1 = 'Mild' 2 = 'Moderate' 3 = 'Severe'"
#' )
#' sev <- c(2, 1, 3, 2, 1, 2)
#' # levels by value, as PROC FREQ lists them by default
#' sas_format_factor(
#'   sev,
#'   fmt = "sevf.",
#'   proc = "freq",
#'   .settings = sas_settings(formats = fmts)
#' )
#' # levels by descending count
#' sas_format_factor(
#'   sev,
#'   fmt = "sevf.",
#'   order = "freq",
#'   proc = "freq",
#'   .settings = sas_settings(formats = fmts)
#' )
#' # levels in the order of the data
#' sas_format_factor(
#'   c("b", "a", "c", "a"),
#'   order = "data",
#'   proc = "tabulate"
#' )
#' @export
sas_format_factor <- function(
  x,
  fmt = NULL,
  order = c("internal", "formatted", "data", "freq"),
  proc,
  missing = FALSE,
  .settings = sas_settings()
) {
  order <- rlang::arg_match(order)
  if (base::missing(proc)) {
    rlang::abort(
      "`proc` must be given: \"freq\", \"means\", \"summary\" or \"tabulate\".",
      class = "sasonr_error"
    )
  }
  proc <- format_bridge_choice(proc, c("freq", "means", "summary", "tabulate"), "proc")
  if (!rlang::is_bool(missing)) {
    rlang::abort("`missing` must be `TRUE` or `FALSE`.", class = "sasonr_error")
  }
  x <- format_bridge_values(x)
  format_bridge_settings(.settings)
  with_fmt_catalog(.settings$formats, {
    info <- list(fmt = format_bridge_fmt(fmt, x))
    format_factor_in(x, info, order, proc, missing)
  })
}

format_factor_in <- function(x, info, order, proc, missing) {
  ptxt <- toupper(proc)
  if (order == "formatted" && proc != "tabulate") {
    abort_unsupported(paste0("the level order of PROC ", ptxt, " ORDER=FORMATTED"))
  }
  miss <- sas_is_missing(x)
  if (missing && proc %in% c("means", "summary") && any(miss)) {
    abort_unsupported(paste0("the missing levels of PROC ", ptxt, " with the MISSING option"))
  }
  keep <- if (missing) rep(TRUE, length(x)) else !miss
  xk <- x[keep]
  # the level code of the procedures
  l <- switch(
    proc,
    freq = freq_levels(xk, rep(1, length(xk)), info, order),
    tabulate = tab_levels(xk, list(order = order, descending = FALSE), info, NULL),
    means_class_levels(xk, rep(1, length(xk)), list(order = order, descending = FALSE), info)
  )
  idx <- match(l$key, l$keys)
  if (order == "freq" && length(l$keys)) {
    cnt <- tabulate(idx, length(l$keys))
    format_factor_tie_check(l, cnt, info, proc, is.numeric(x))
  }
  text <- l$text %||% proc_value_text(l$values, info)
  if (anyDuplicated(text)) {
    abort_unsupported(paste0(
      "two levels with the same text (",
      text[anyDuplicated(text)],
      ") in a factor of formatted values"
    ))
  }
  out <- rep(NA_integer_, length(x))
  out[keep] <- idx
  structure(out, levels = text, class = "factor")
}

# ORDER=FREQ ties whose order is not established fail loud: every tie of
# PROC MEANS / SUMMARY, and PROC FREQ ties of numbers without a format where
# the order of their text (the procedure's tie order) and of their values
# differ.
format_factor_tie_check <- function(l, cnt, info, proc, numeric) {
  if (!anyDuplicated(cnt)) {
    return(invisible())
  }
  if (proc %in% c("means", "summary")) {
    abort_unsupported(paste0("the order of tied levels of PROC ", toupper(proc), " ORDER=FREQ"))
  }
  if (proc == "freq" && numeric && is.null(info$fmt)) {
    miss <- !is.na(sas_miss_code(l$values))
    by_value <- order(!miss, -cnt, match(seq_along(l$values), proc_internal_order(l$values)))
    if (!identical(by_value, seq_along(cnt))) {
      abort_unsupported(
        "the order of tied levels of PROC FREQ ORDER=FREQ for numbers without a format"
      )
    }
  }
  invisible()
}

#' A VALUE format as value labels
#'
#' Converts a vector and a user VALUE format into a `haven_labelled` vector
#' ([haven::labelled()]): the values of `x` unchanged, and one value label per
#' value of the format. The labels are the text `PUT()` writes for each value
#' with the format, so a width in `fmt` or the DEFAULT= width of the format
#' applies. Value labels hold single values only, so the format must be
#' discrete: each range one value, numeric or character.
#'
#' These formats stop with an "unsupported" error, because value labels cannot
#' hold them: ranges (`1 - 5`, `low -< 18`), `OTHER`, a format nested in a
#' label (`[yn.]`), PICTURE formats, labels for missing values, built-in
#' formats and informats. Special missing values (`.A` to `.Z`, `._`) in `x`
#' stop with the same error.
#'
#' The haven package must be installed.
#'
#' @param x A numeric or character vector.
#' @param fmt The user VALUE format, a string such as `"yn."` or `"$sexf."`.
#' @inheritParams sas_format_factor
#' @return A `haven_labelled` vector with the values of `x` (character values
#'   without trailing blanks) and the labels, sorted by value.
#' @seealso [sas_format_factor()], [sas_proc_format()].
#' @examples
#' fmts <- sas_proc_format(value = "yn 1 = 'Yes' 0 = 'No'")
#' sas_format_labelled(
#'   c(1, 0, 1),
#'   fmt = "yn.",
#'   .settings = sas_settings(formats = fmts)
#' )
#' @export
sas_format_labelled <- function(x, fmt, .settings = sas_settings()) {
  rlang::check_installed("haven", "to make value labels")
  x <- format_bridge_values(x)
  format_bridge_settings(.settings)
  with_fmt_catalog(.settings$formats, {
    f <- format_bridge_fmt(fmt, x)
    uf <- user_fmt(f$name, f$char || is.character(x))
    if (is.null(uf)) {
      abort_unsupported(paste0(
        "value labels of the format ",
        toupper(f$text),
        " (only a user VALUE format converts)"
      ))
    }
    vals <- format_labelled_values(uf, toupper(f$text))
    if (is.character(x)) {
      x <- sas_rt_rtrim(x)
    } else if (any(sas_miss_code(x) != 1L, na.rm = TRUE)) {
      abort_unsupported("special missing values in a vector with value labels")
    }
    vals <- sort(vals, method = "radix")
    labs <- proc_value_text(vals, list(fmt = f))
    haven::labelled(x, labels = stats::setNames(vals, labs))
  })
}

# The single values of a discrete VALUE format, in the order of its ranges;
# a range that is not one value fails loud.
format_labelled_values <- function(uf, name) {
  no <- function(what) {
    abort_unsupported(paste0("value labels of the format ", name, " (", what, ")"))
  }
  if (isTRUE(uf$picture)) {
    no("a PICTURE format")
  }
  vals <- lapply(uf$entries, function(e) {
    if (isTRUE(e$other)) {
      no("an OTHER range")
    }
    if (!is.null(e$picture)) {
      no("a PICTURE format")
    }
    if (!is.null(e$nested)) {
      no("a nested format")
    }
    if (!is.null(e$miss)) {
      no("a label for missing values")
    }
    if (
      isTRUE(e$lo_low) ||
        isTRUE(e$hi_high) ||
        isTRUE(e$lo_excl) ||
        isTRUE(e$hi_excl) ||
        !is.null(e[["hi"]]) && !identical(e[["hi"]], e[["lo"]])
    ) {
      no("a range of values")
    }
    e[["lo"]]
  })
  if (uf$char) {
    sas_rt_rtrim(as.character(unlist(vals)))
  } else {
    as.double(unlist(vals))
  }
}

# Arguments shared by the bridges ------------------------------------------------

format_bridge_choice <- function(x, choices, arg) {
  if (!rlang::is_string(x) || !x %in% choices) {
    rlang::abort(
      paste0(
        "`",
        arg,
        "` must be one of ",
        paste0("\"", choices, "\"", collapse = ", "),
        "."
      ),
      class = "sasonr_error"
    )
  }
  x
}

# The values: a plain numeric (as double, haven's tagged missing values as
# special missing values) or character vector.
format_bridge_values <- function(x) {
  if (is.object(x) && !inherits(x, "haven_labelled") || !(is.numeric(x) || is.character(x))) {
    rlang::abort("`x` must be a numeric or character vector.", class = "sasonr_error")
  }
  x <- as.vector(unclass(x))
  if (is.numeric(x)) {
    x <- haven_tagged_missing(as.double(x))
  }
  x
}

format_bridge_settings <- function(settings) {
  if (!inherits(settings, "sasonr_settings")) {
    rlang::abort("`.settings` must come from `sas_settings()`.", class = "sasonr_error")
  }
  invisible(settings)
}

# The format spec of the string `fmt` (NULL: none), checked against the type
# of the values and against the features of sasonr (an unknown format fails
# loud).
format_bridge_fmt <- function(fmt, x) {
  if (is.null(fmt)) {
    return(NULL)
  }
  if (!rlang::is_string(fmt) || !nzchar(trimws(fmt))) {
    rlang::abort("`fmt` must be one format name, such as \"yn.\".", class = "sasonr_error")
  }
  f <- putn_spec(fmt, NULL, NULL)
  if (is.character(x) && !f$char && is.null(user_fmt(f$name, TRUE))) {
    rlang::abort(
      paste0("The numeric format ", toupper(f$text), " cannot write character values."),
      class = "sasonr_error"
    )
  }
  if (is.numeric(x) && f$char) {
    rlang::abort(
      paste0("The character format ", toupper(f$text), " cannot write numbers."),
      class = "sasonr_error"
    )
  }
  putn_check(f, "format")
  f[c("name", "w", "d", "char", "text")]
}
