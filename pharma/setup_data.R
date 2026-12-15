# Write the input data sets of the clinical examples as SAS data sets
# (.sas7bdat files), the way a study keeps them on disk:
#
#   <dir>/sdtm/  dm, ds, ex, ae, lb      from pharmaverse/pharmaversesdtm
#   <dir>/adam/  (empty) the ADaM programs of adam/ write here
#   <dir>/adamref/  adsl, adae, adlb     from pharmaverse/pharmaverseadam,
#                                        the input of the tables in tfl/
#
# The SAS programs assign these folders with LIBNAME statements. By default
# `dir` is pharma/data under the working directory, the folder the programs
# use when no other one is set (see README.md). The folder is not part of
# the repository (it is listed in .gitignore).
#
# Usage (from the root of the sasonr repository), once:
#   Rscript pharma/setup_data.R
#   Rscript pharma/setup_data.R /another/folder
# or, in an R session:
#   source("pharma/setup_data.R")
#   pharma_setup_data()
#
# Needs the packages haven (2.6.0 or later), pharmaversesdtm and
# pharmaverseadam.

pharma_setup_data <- function(dir = file.path("pharma", "data"), quiet = FALSE) {
  sets <- list(
    sdtm = list(
      package = "pharmaversesdtm",
      members = c("dm", "ds", "ex", "ae", "lb")
    ),
    adamref = list(
      package = "pharmaverseadam",
      members = c("adsl", "adae", "adlb")
    )
  )
  for (lib in names(sets)) {
    path <- file.path(dir, lib)
    dir.create(path, recursive = TRUE, showWarnings = FALSE)
    for (member in sets[[lib]]$members) {
      df <- getExportedValue(sets[[lib]]$package, member)
      pharma_write_sas(df, file.path(path, paste0(member, ".sas7bdat")), member)
    }
  }
  dir.create(file.path(dir, "adam"), recursive = TRUE, showWarnings = FALSE)
  if (!quiet) {
    cat("SAS data sets written to", normalizePath(dir), "\n")
    cat("  sdtm/    ", paste(sets$sdtm$members, collapse = " "), "\n")
    cat("  adamref/ ", paste(sets$adamref$members, collapse = " "), "\n")
    cat("  adam/     (output of the ADaM programs)\n")
  }
  invisible(normalizePath(dir))
}

# One data set as a .sas7bdat file. Dates get the format DATE9. and
# datetimes DATETIME19. (the values: days and seconds since 1 January 1960;
# a datetime is taken in UTC); character variables keep their length (the
# longest value), every variable its label.
pharma_write_sas <- function(df, file, member) {
  df <- as.data.frame(df)
  for (v in names(df)) {
    x <- df[[v]]
    label <- attr(x, "label", exact = TRUE)
    format <- NULL
    if (inherits(x, "POSIXct")) {
      x <- as.numeric(x) - as.numeric(as.POSIXct("1960-01-01", tz = "UTC"))
      format <- "DATETIME19"
    } else if (inherits(x, "Date")) {
      x <- as.numeric(x) - as.numeric(as.Date("1960-01-01"))
      format <- "DATE9"
    } else if (is.factor(x)) {
      x <- as.character(x)
    } else if (is.numeric(x)) {
      x <- as.double(x)
    }
    attributes(x) <- NULL
    if (!is.null(format)) {
      attr(x, "haven_meta") <- haven::meta_var_sas(format = format)
    }
    if (!is.null(label)) {
      attr(x, "label") <- label
    }
    df[[v]] <- x
  }
  df <- tibble::as_tibble(df)
  attr(df, "haven_meta") <- haven::meta_df_sas(table_name = toupper(member))
  haven::write_sas(df, file)
  invisible(file)
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  if (length(args)) pharma_setup_data(args[1]) else pharma_setup_data()
}
