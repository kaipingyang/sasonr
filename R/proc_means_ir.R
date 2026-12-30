# The IR of PROC MEANS / PROC SUMMARY (spec 20, D11) ----------------------------
# means_step_spec() reads the step (from the SAS parser, or from the R call
# sas_proc_means() / sas_proc_summary(), which builds the same step) into a
# computation spec; means_ir_of() makes it a `means_ir`, the declaration
# proc_plan() and proc_execute() act on.  The translated code carries the spec as a
# list (r_lit()); the procedure makes it an IR again when it runs.

#' @noRd
means_ir <- S7::new_class(
  "means_ir",
  package = "sasonr",
  parent = sas_proc_ir,
  properties = list(
    # "means" or "summary"
    pname = S7::class_character,
    # the step prints its table (PRINT / not NOPRINT)
    print = S7::class_logical,
    # the statistics of the printed table
    stats = S7::class_character,
    # VAR, CLASS (name, missing, order, descending), ID, FREQ, WEIGHT
    vars = S7::class_character,
    class = S7::class_list,
    ids = S7::class_character,
    freq = NULL | S7::class_character,
    weight = NULL | S7::class_character,
    # TYPES (a list of CLASS variable sets), WAYS, NWAY, DESCENDTYPES
    types = NULL | S7::class_list,
    ways = S7::class_numeric,
    nway = S7::class_logical,
    descendtypes = S7::class_logical,
    # the attributes of the variables the step reads (input layout with the
    # FORMAT, LABEL and ATTRIB statements of the step: proc_var_info())
    info = S7::class_list,
    # options of the PROC statement
    maxdec = NULL | S7::class_numeric,
    fw = S7::class_numeric,
    alpha = S7::class_numeric,
    vardef = S7::class_character,
    qntldef = S7::class_numeric,
    exclnpwgt = S7::class_logical,
    nonobs = S7::class_logical,
    idmin = S7::class_logical,
    stackodsoutput = S7::class_logical,
    two_sided = S7::class_logical,
    # OUTPUT statements: name, ds_opts, specs (stat, vars, names, disp),
    # opts (AUTONAME, AUTOLABEL, NOINHERIT, KEEPLEN ...), line, two_sided
    outputs = S7::class_list
  ),
  validator = function(self) {
    if (!self@pname %in% c("means", "summary")) {
      return("@pname must be \"means\" or \"summary\"")
    }
    if (length(self@freq) > 1L || length(self@weight) > 1L) {
      return("@freq and @weight name one variable at most")
    }
    if (!all(c(self@vars, self@ids, self@freq, self@weight, self@by) %in% names(self@info))) {
      return("@info must describe every variable the step reads")
    }
    for (o in self@outputs) {
      if (!is.character(o$name) || length(o$name) != 1L) {
        return("every OUTPUT statement names its data set")
      }
    }
    NULL
  }
)

# The fields of a MEANS spec that are not IR properties (added for the run).
means_spec_extra <- "inputs"

# The IR of computation spec `sp` (means_step_spec()).
means_ir_of <- function(sp) {
  if (S7::S7_inherits(sp, means_ir)) {
    return(sp)
  }
  props <- setdiff(names(sp), means_spec_extra)
  rlang::exec(means_ir, !!!sp[props])
}

# The computation spec of IR `ir` (the list means_compute() reads).
means_spec_of <- function(ir) S7::props(ir)

# The layouts of the OUTPUT data sets, after their KEEP=/DROP=/RENAME=.
S7::method(proc_plan, means_ir) <- function(ir, input_layout, ...) {
  sp <- means_spec_of(ir)
  layout_check_input(sp$info, input_layout, sp$line)
  outs <- lapply(sp$outputs, function(o) {
    m <- means_out_layout(sp, o)$meta
    if (length(o$ds_opts) > 0) {
      d0 <- tibble::as_tibble(stats::setNames(rep(list(logical()), length(m$vars)), m$vars))
      m <- proc_out_options(d0, m, o$ds_opts, o$line, o$name, warned = TRUE)$meta
    }
    descriptor_from_meta(m)
  })
  stats::setNames(outs, vapply(sp$outputs, `[[`, "", "name"))
}

# The result of the step (tables, data, events: means_compute()); every
# OUTPUT data set is checked against proc_plan().
S7::method(proc_execute, means_ir) <- function(ir, data, ...) {
  sp <- means_spec_of(ir)
  lay <- proc_plan(ir, layout_of_input(data, sp$info))
  res <- means_compute(data, sp)
  for (nm in names(res$data)) {
    descriptor_assert(lay[[nm]], res$data[[nm]]$data, res$data[[nm]]$meta, nm, sp$line)
  }
  res
}
