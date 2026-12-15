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
# `sortedby`); layout_from_meta() and layout_meta() convert.

layout_types <- c("num", "char")

#' @noRd
sas_layout <- S7::new_class(
  "sas_layout",
  package = "sasonr",
  properties = list(
    # variable names (lower case) and the names as written
    names = S7::class_character,
    disp = S7::class_character,
    # "num" or "char"
    types = S7::class_character,
    # bytes: 3 to 8 for numbers, 1 to 32767 for characters
    lengths = S7::class_integer,
    # one entry per variable: a format (informat) spec, or NULL
    formats = S7::class_list,
    informats = S7::class_list,
    # one entry per variable: the label, or NULL
    labels = S7::class_list,
    # the sort information (vars, descending, nodupkey, noduprec), or NULL
    sortedby = NULL | S7::class_list
  ),
  validator = function(self) {
    n <- length(self@names)
    sizes <- c(
      length(self@disp),
      length(self@types),
      length(self@lengths),
      length(self@formats),
      length(self@informats),
      length(self@labels)
    )
    if (any(sizes != n)) {
      return("every property must have one entry per variable")
    }
    if (anyDuplicated(self@names)) {
      return("variable names must be unique")
    }
    if (!all(self@types %in% layout_types)) {
      return("@types must be \"num\" or \"char\"")
    }
    if (anyNA(self@lengths)) {
      return("@lengths must not be missing")
    }
    num <- self@types == "num"
    if (any(self@lengths[num] < 3L | self@lengths[num] > 8L)) {
      return("a numeric variable has a length of 3 to 8 bytes")
    }
    if (any(self@lengths[!num] < 1L | self@lengths[!num] > 32767L)) {
      return("a character variable has a length of 1 to 32767 bytes")
    }
    NULL
  }
)

# A layout that depends on the values read (TRANSPOSE ID, ...): `reason` says
# why.  The steps that read the data set are not translated before the run.
#' @noRd
sas_layout_undetermined <- S7::new_class(
  "sas_layout_undetermined",
  package = "sasonr",
  properties = list(reason = S7::class_character)
)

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
# sas_layout or sas_layout_undetermined), without data.
proc_plan <- S7::new_generic("proc_plan", "ir", function(ir, input_layout, ...) S7::S7_dispatch())

# proc_execute(ir, data): the result of the step (procedure-specific), built by
# proc_plan(); fails loud when an output data set differs from its plan.
proc_execute <- S7::new_generic("proc_execute", "ir", function(ir, data, ...) S7::S7_dispatch())

# Conversions ---------------------------------------------------------------------

# The layout of session metadata `m` (meta lists of out_meta(), proc_out_meta()).
layout_from_meta <- function(m) {
  vars <- as.character(m$vars)
  per <- function(x) unname(lapply(vars, function(v) x[[v]]))
  sas_layout(
    names = vars,
    disp = vapply(vars, function(v) as.character(m$disp[[v]] %||% v), "", USE.NAMES = FALSE),
    types = vapply(vars, function(v) as.character(m$type[[v]]), "", USE.NAMES = FALSE),
    lengths = vapply(
      vars,
      function(v) vctrs::vec_cast(m$len[[v]] %||% 8L, integer()),
      1L,
      USE.NAMES = FALSE
    ),
    formats = per(m$formats),
    informats = per(m$informats),
    labels = per(m$labels),
    sortedby = m[["sortedby", exact = TRUE]]
  )
}

# The session metadata of layout `l` (the form of proc_out_meta()).
layout_meta <- function(l) {
  vars <- l@names
  named <- function(x) stats::setNames(x, vars)
  m <- list(
    vars = vars,
    type = named(as.list(l@types)),
    len = named(as.list(l@lengths)),
    formats = Filter(Negate(is.null), named(l@formats)),
    informats = Filter(Negate(is.null), named(l@informats)),
    labels = Filter(Negate(is.null), named(l@labels)),
    disp = named(as.list(l@disp))
  )
  if (!is.null(l@sortedby)) {
    m$sortedby <- l@sortedby
  }
  m
}

# Whether `x` is a determined layout.
layout_known <- function(x) S7::S7_inherits(x, sas_layout)

# The layout of the variables `vars` of a data frame as a step receives it,
# with the attributes the IR records for them (`info`: proc_var_info()):
# what proc_plan() checks the IR against when the step runs.
layout_of_input <- function(df, info) {
  vars <- intersect(names(info), names(df))
  sas_layout(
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
  sas_layout(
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
      layout_abort(
        paste0("the input variable ", toupper(v), " differs from the step's declaration"),
        line
      )
    }
  }
  invisible(TRUE)
}

# Fail loud unless data set `df` with metadata `m` (named `name`) has the
# layout `planned`: the same variables in order, types, lengths, formats,
# informats and labels.
layout_assert <- function(planned, df, m, name, line = NULL) {
  if (!layout_known(planned)) {
    return(invisible(TRUE))
  }
  got <- layout_from_meta(m)
  types <- vapply(df, function(x) if (is.character(x)) "char" else "num", "", USE.NAMES = FALSE)
  bad <- c(
    if (!identical(names(df), planned@names) || !identical(types, planned@types)) "data",
    vapply(
      c("names", "types", "lengths", "formats", "informats", "labels", "disp", "sortedby"),
      function(p) if (identical(S7::prop(planned, p), S7::prop(got, p))) "" else p,
      ""
    )
  )
  bad <- bad[nzchar(bad)]
  if (length(bad)) {
    layout_abort(
      paste0(
        "the data set ",
        toupper(name),
        " differs from its planned layout (",
        paste(bad, collapse = ", "),
        ")"
      ),
      line
    )
  }
  invisible(TRUE)
}

layout_abort <- function(msg, line = NULL) {
  rlang::abort(
    paste0(
      "internal error: ",
      msg,
      if (!is.null(line)) paste0(" (SAS line ", line, ")")
    ),
    class = c("sasonr_layout_mismatch", "sasonr_internal_error")
  )
}
