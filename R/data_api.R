# ODS tables as R objects: as.data.frame() of one table and print() of a list
# of tables (sas_tables()).  A procedure on a data frame is its procedure form,
# sas_proc_<name>() (proc_form.R); for PROC SORT it is sas_sort_df()
# (proc.R).

#' @export
as.data.frame.sasonr_ods_table <- function(x, row.names = NULL, optional = FALSE, ...) {
  keep <- setdiff(names(attributes(x)), c("names", "row.names", "class"))
  attributes(x)[keep] <- NULL
  as.data.frame(tibble::as_tibble(unclass(x)), row.names = row.names, optional = optional, ...)
}

#' @export
print.sasonr_ods_list <- function(x, ...) {
  cat("<sasonr_ods_list> ", length(x), " tables\n", sep = "")
  for (tb in x) {
    print(tb)
  }
  invisible(x)
}
