# Write the output of pharma/tfl/t_ae_soc_pt/t_ae_soc_pt.sas with sasonr:
# the listing (output/t_ae_soc_pt.lst) and the table in ODS RTF
# (output/t_ae_soc_pt.rtf). The program runs as it is, between an
# ODS RTF FILE= statement and ODS RTF CLOSE.
#
# pharma/setup_data.R first writes the reference data sets as .sas7bdat
# files into pharma/data/adamref; the program reads them through LIBNAME,
# as it does when it is submitted from the IDE.
#
# Usage (from the root of the sasonr repository):
#   Rscript pharma/tfl/t_ae_soc_pt/make_output.R
#
# Needs the packages sasonr, haven and pharmaverseadam.

library(sasonr)

# The input data sets as SAS data sets in pharma/data (setup_data.R)
source(file.path("pharma", "setup_data.R"))
pharma_setup_data()

dir <- file.path("pharma", "tfl", "t_ae_soc_pt")
out <- file.path(dir, "output")
dir.create(out, showWarnings = FALSE)
rtf <- file.path(out, "t_ae_soc_pt.rtf")
unlink(rtf)

code <- paste(readLines(file.path(dir, "t_ae_soc_pt.sas")), collapse = "\n")
code <- paste0("ods rtf file=\"", rtf, "\";\n", code, "\nods rtf close;\n")
res <- sas_run(code)
if (res$status != "ok") {
  cat(res$errors, sep = "\n")
  stop("t_ae_soc_pt.sas ended with an ERROR")
}
writeLines(res$listing, file.path(out, "t_ae_soc_pt.lst"))
cat("Written:", file.path(out, "t_ae_soc_pt.lst"), rtf, sep = "\n  ")
