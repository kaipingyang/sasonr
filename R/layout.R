# Data set layouts and procedure plans (spec 20, D11) ---------------------------
# A layout is the shape of a data set without its rows: the variables in
# order, with their types, lengths, formats, informats, labels and the sort
# information.  A procedure is described by its IR (`sas_proc_ir`, one class
# per procedure: the statements and options of the step, as the SAS parser and
# the R call sas_proc_xxx() both build them).  Two generics act on an IR:
#
# * proc_plan(ir, input_layout): the layouts of the output data sets, named by data
#   set, from the IR and the layout of the input alone (no data).  A layout
#   that depends on the values read is `sas_layout_undetermined()`.
# * proc_execute(ir, data): the result of the step; it computes the values, builds
#   the output data sets by the same plan and fails loud when a data set made
#   differs from its planned layout.
#
# sas_translate() calls proc_plan() only: the steps that read an output data set
# translate before the program runs.  The session keeps metadata lists
# (`vars`, `type`, `len`, `formats`, `informats`, `labels`, `disp`,
# `sortedby`); descriptor_from_meta() and descriptor_meta() convert.  The
# descriptor class itself lives in sasonr.functions.

# A layout that depends on the values read (TRANSPOSE ID, ...): `reason` says
# why.  The steps that read the data set are not translated before the run.
#' @noRd
sas_layout_undetermined <- S7::new_class(
  "sas_layout_undetermined",
  package = "sasonr",
  properties = list(reason = S7::class_character)
)

# A partially known layout: ordered segments of complete layouts and dynamic
# rules (a name rule plus the attributes every generated column has).  The
# dynamic segment stands for COL1..COLk / prefix + sequence; k is known only
# when the step runs.  `descriptor_known()` stays FALSE for this class: only the
# paths that explicitly support a partial layout use it.
#' @noRd
sas_layout_partial <- S7::new_class(
  "sas_layout_partial",
  package = "sasonr",
  properties = list(
    # each segment: list(kind = "fixed", layout = sas_descriptor) or
    # list(kind = "dynamic", rule = list(...))
    segments = S7::class_list,
    reason = S7::class_character
  )
)

#' @noRd
layout_partial <- function(segments, reason = "a layout known only in part") {
  sas_layout_partial(segments = segments, reason = reason)
}

# The session-metadata form of a partial layout (a list with the segments; the
# consumers that know a partial layout read `$segments` and `$reason`).
#' @noRd
layout_partial_meta <- function(l) {
  structure(
    list(segments = l@segments, reason = l@reason),
    class = c("sas_meta_partial", "list")
  )
}

# The fixed column names of a partial layout, in segment order.
layout_partial_fixed <- function(l) {
  unlist(
    lapply(l@segments, function(s) {
      if (identical(s$kind, "fixed")) s$layout@names else character()
    }),
    use.names = FALSE
  )
}

# The dynamic columns a rule names for `n` values (lower case).
layout_partial_names <- function(rule, n) {
  seq <- seq.int(rule$start %||% 1L, length.out = n)
  tolower(paste0(rule$prefix %||% "COL", seq, rule$suffix %||% ""))
}

# Whether the columns `cols` a step references can be translated against a
# partial layout: fixed columns and columns matching a dynamic rule are
# allowed; `expect` lists the dynamic ones for the runtime guard.  Anything
# that needs the full column set (`_all_`, `*`, `:`) is not allowed.
#' @noRd
an_partial_uses <- function(cols, l) {
  if (any(grepl("^(_all_|\\*|:)", cols) | grepl("[*:]", cols))) {
    return(list(ok = FALSE, expect = character(), unknown = cols))
  }
  fixed <- layout_partial_fixed(l)
  rules <- lapply(l@segments, function(s) if (identical(s$kind, "dynamic")) s$rule else NULL)
  rules <- Filter(Negate(is.null), rules)
  v <- tolower(cols)
  is_fixed <- v %in% fixed
  dynamic <- rep(FALSE, length(v))
  for (r in rules) {
    rx <- paste0(
      "^",
      gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", tolower(r$prefix %||% "COL")),
      "[0-9]+",
      gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", tolower(r$suffix %||% "")),
      "$"
    )
    dynamic <- dynamic | grepl(rx, v)
  }
  expect <- v[dynamic]
  unknown <- v[!is_fixed & !dynamic]
  list(ok = !length(unknown), expect = unique(expect), unknown = unique(unknown))
}

# Materialise the dynamic segments of a partial layout for the columns `cols`
# a consumer expects: one complete sas_descriptor, in segment order.  This is used
# only after an_partial_uses() accepted the references; the runtime guard
# (.expect_cols) still checks that the columns exist.
#' @noRd
layout_partial_materialize <- function(l, cols = character()) {
  cols <- tolower(cols)
  pieces <- lapply(l@segments, function(s) {
    if (identical(s$kind, "fixed")) {
      fl <- s$layout
      return(list(
        names = fl@names,
        disp = fl@disp,
        types = fl@types,
        lengths = fl@lengths,
        formats = fl@formats,
        informats = fl@informats,
        labels = fl@labels
      ))
    }
    r <- s$rule
    pat <- paste0("^", tolower(r$prefix %||% "COL"), "([0-9]+)", tolower(r$suffix %||% "$"))
    hit <- cols[grepl(pat, cols)]
    if (!length(hit)) {
      return(list(
        names = character(),
        disp = character(),
        types = character(),
        lengths = integer(),
        formats = list(),
        informats = list(),
        labels = list()
      ))
    }
    num <- as.integer(sub(pat, "\\1", hit))
    n <- max(num)
    nm <- layout_partial_names(r, n)
    k <- length(nm)
    seq <- seq.int(r$start %||% 1L, length.out = k)
    list(
      names = nm,
      disp = paste0(r$prefix %||% "COL", seq, r$suffix %||% ""),
      types = rep(r$type, k),
      lengths = rep(as.integer(r$length), k),
      formats = rep(list(r$format), k),
      informats = rep(list(NULL), k),
      labels = rep(list(r$label), k)
    )
  })
  merge <- function(key, recursive = FALSE) {
    unlist(lapply(pieces, `[[`, key), recursive = recursive, use.names = FALSE)
  }
  new_descriptor(
    names = merge("names"),
    disp = merge("disp"),
    types = merge("types"),
    lengths = as.integer(merge("lengths")),
    formats = merge("formats", recursive = FALSE),
    informats = merge("informats", recursive = FALSE),
    labels = merge("labels", recursive = FALSE),
    sortedby = NULL
  )
}

# The IR of a procedure step: the parent of one class per procedure.
#' @noRd
sas_proc_ir <- S7::new_class(
  "sas_proc_ir",
  package = "sasonr",
  abstract = TRUE,
  properties = list(
    # the input data set as named in the step, NULL for none
    data = NULL | S7::class_character,
    # the BY variables and whether each is DESCENDING
    by = NULL | S7::class_character,
    by_desc = NULL | S7::class_logical,
    # the SAS line of the PROC statement
    line = S7::class_numeric
  )
)

# proc_plan(ir, input_layout): the layouts of the output data sets (a named list of
# sas_descriptor or sas_layout_undetermined), without data.
proc_plan <- S7::new_generic("proc_plan", "ir", function(ir, input_layout, ...) S7::S7_dispatch())

# proc_execute(ir, data): the result of the step (procedure-specific), built by
# proc_plan(); fails loud when an output data set differs from its plan.
proc_execute <- S7::new_generic("proc_execute", "ir", function(ir, data, ...) S7::S7_dispatch())

# Conversions ---------------------------------------------------------------------

# The layout of the variables `vars` of a data frame as a step receives it,
# with the attributes the IR records for them (`info`: proc_var_info()):
# what proc_plan() checks the IR against when the step runs.
layout_of_input <- function(df, info) {
  vars <- intersect(names(info), names(df))
  new_descriptor(
    names = vars,
    disp = vapply(vars, function(v) info[[v]]$disp %||% v, "", USE.NAMES = FALSE),
    types = vapply(
      vars,
      function(v) if (is.character(df[[v]])) "char" else "num",
      "",
      USE.NAMES = FALSE
    ),
    lengths = vapply(
      vars,
      function(v) vctrs::vec_cast(info[[v]]$len %||% 8L, integer()),
      1L,
      USE.NAMES = FALSE
    ),
    formats = unname(lapply(vars, function(v) info[[v]]$fmt)),
    informats = unname(lapply(vars, function(v) info[[v]]$informat)),
    labels = unname(lapply(vars, function(v) info[[v]]$label)),
    sortedby = NULL
  )
}

# The layout of the variables recorded in an IR (`info`), as the translation
# knows the input.
layout_of_info <- function(info) {
  vars <- names(info)
  new_descriptor(
    names = vars,
    disp = vapply(vars, function(v) info[[v]]$disp %||% v, "", USE.NAMES = FALSE),
    types = vapply(
      vars,
      function(v) if (isTRUE(info[[v]]$char)) "char" else "num",
      "",
      USE.NAMES = FALSE
    ),
    lengths = vapply(
      vars,
      function(v) vctrs::vec_cast(info[[v]]$len %||% 8L, integer()),
      1L,
      USE.NAMES = FALSE
    ),
    formats = unname(lapply(vars, function(v) info[[v]]$fmt)),
    informats = unname(lapply(vars, function(v) info[[v]]$informat)),
    labels = unname(lapply(vars, function(v) info[[v]]$label)),
    sortedby = NULL
  )
}

# Fail loud unless every variable the IR reads (`info`) is in the input layout
# `input` with the type the IR records.
layout_check_input <- function(info, input, line = NULL) {
  for (v in names(info)) {
    k <- match(v, input@names)
    want <- if (isTRUE(info[[v]]$char)) "char" else "num"
    if (is.na(k) || input@types[[k]] != want) {
      descriptor_abort(
        paste0("the input variable ", toupper(v), " differs from the step's declaration"),
        line
      )
    }
  }
  invisible(TRUE)
}
