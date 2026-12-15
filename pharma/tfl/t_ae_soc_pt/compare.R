# Run pharma/tfl/t_ae_soc_pt/t_ae_soc_pt.sas with sasonr on the ADSL and ADAE reference
# data sets published by pharmaverse/pharmaverseadam, and check the numbers
# of the table (data set WORK.FINAL, before PROC REPORT) against an
# independent reference: an analysis results data set (ARD) computed with
# the cards package from the same data sets.
#
# pharma/setup_data.R first writes the reference data sets as .sas7bdat
# files into pharma/data/adamref; the program reads them through LIBNAME,
# as it does when it is submitted from the IDE.
#
# Usage (from the root of the sasonr repository):
#   Rscript pharma/tfl/t_ae_soc_pt/compare.R
#
# Needs the packages sasonr, haven, cards, dplyr, tidyr and pharmaverseadam.

library(sasonr)
library(dplyr, warn.conflicts = FALSE)

# The input data sets as SAS data sets in pharma/data (setup_data.R)
source(file.path("pharma", "setup_data.R"))
pharma_setup_data()

# Run the program as a file, the way the IDE submits it
file <- "t_ae_soc_pt.sas"
code <- paste(readLines(file.path("pharma", "tfl", "t_ae_soc_pt", file)), collapse = "\n")
session <- sas_session()
res <- sas_run(code, session = session)
if (res$status != "ok") {
  cat(res$errors, sep = "\n")
  stop(file, " ended with an ERROR")
}
run <- list(file = file, res = res, macro = sas_macro_vars(session))
sas_session_close(session)
work <- run$res$work
names(work) <- tolower(names(work))
got <- work$final
names(got) <- tolower(names(got))

# Reference counts, computed with cards (cards_reference.R) ---------------------

source(file.path("pharma", "tfl", "t_ae_soc_pt", "cards_reference.R"))
ref <- cards_reference(pharmaverseadam::adsl, pharmaverseadam::adae)
big_n <- ref$big_n
expected <- ref$expected

# The table lines of sasonr, one row per line and column ------------------------

cells <- lapply(1:4, function(k) {
  cell <- got[[paste0("col", k)]]
  data.frame(
    level = got$ord2,
    AEBODSYS = sub(" +$", "", got$aebodsys),
    AEDECOD = sub(" +$", "", got$aedecod),
    trtn = k,
    cell = cell
  )
})
cells <- bind_rows(cells) |>
  mutate(
    AEBODSYS = coalesce(AEBODSYS, ""),
    AEDECOD = coalesce(AEDECOD, ""),
    n_got = as.integer(sub("^ *([0-9]+).*$", "\\1", cell)),
    pct_got = suppressWarnings(as.numeric(sub("^.*\\( *([0-9.]+)\\)$", "\\1", cell)))
  )

# The program's own rule applied to the reference: n (%) with n in 3
# columns and the percentage rounded half away from zero to one decimal in
# 5 columns (PUT with 3. and 5.1); a zero count is "  0"
expected <- expected |>
  mutate(
    cell_exp = if_else(
      n > 0,
      sprintf("%3d (%5.1f)", n, floor(pct * 10 + 0.5) / 10),
      "  0"
    )
  )

cmp <- full_join(
  cells,
  expected,
  by = c("level", "AEBODSYS", "AEDECOD", "trtn")
) |>
  mutate(
    n = coalesce(n, 0L),
    n_got = coalesce(n_got, NA_integer_),
    cell_exp = coalesce(cell_exp, "  0"),
    line_missing = is.na(cell),
    n_diff = is.na(n_got) | n_got != n,
    pct_diff = n > 0 & (is.na(pct_got) | abs(pct_got - floor(pct * 10 + 0.5) / 10) > 1e-9),
    text_diff = is.na(cell) | cell != cell_exp
  )

macro_n <- as.integer(unlist(run$macro[paste0("n", 1:4)]))

cat("Program run:", run$file, "\n")
cat("Data: pharmaverseadam", format(packageVersion("pharmaverseadam")))
cat(", reference: cards", format(packageVersion("cards")))
cat(", sasonr", format(packageVersion("sasonr")), "\n")
cat("Big N (macro variables N1-N4):", macro_n, "\n")
cat("Big N (cards):                ", big_n$bign, "\n")
cat("Big N the same:", identical(macro_n, big_n$bign), "\n")
cat(
  "Table lines: sasonr",
  nrow(got),
  "/ expected",
  nrow(distinct(expected, level, AEBODSYS, AEDECOD)),
  "\n"
)
cat("Cells compared:", nrow(cmp), "\n")
cat("  lines missing in sasonr:", sum(cmp$line_missing), "\n")
cat("  n differing:            ", sum(cmp$n_diff), "\n")
cat("  % differing:            ", sum(cmp$pct_diff), "\n")
cat("  cell text differing:    ", sum(cmp$text_diff), "\n")
bad <- cmp |> filter(line_missing | n_diff | pct_diff | text_diff)
if (nrow(bad)) {
  print(
    as.data.frame(head(bad[, c("level", "AEBODSYS", "AEDECOD", "trtn", "cell", "cell_exp")], 20)),
    row.names = FALSE
  )
}

# The listing; runs of blank lines are shown as one (the footnotes are placed
# at the foot of the page, and the page has no length limit by default)
lst <- sas_listing(run$res)
blank <- !nzchar(trimws(lst))
lst <- lst[!(blank & c(FALSE, head(blank, -1)))]
cat("\nListing:\n")
cat(lst, sep = "\n")
