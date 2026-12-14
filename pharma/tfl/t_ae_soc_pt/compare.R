# Run pharma/tfl/t_ae_soc_pt/t_ae_soc_pt.sas with sasonr on the ADSL and ADAE reference
# data sets published by pharmaverse/pharmaverseadam, and check the numbers
# of the table (data set WORK.FINAL, before PROC REPORT) against counts
# computed independently in R with dplyr from the same data sets.
#
# When the program stops on a feature that sasonr does not run yet, the
# script runs t_ae_soc_pt_fallback.sas, the same table with a simpler
# PROC REPORT step.
#
# Usage (from the root of the sasonr repository):
#   Rscript pharma/tfl/t_ae_soc_pt/compare.R
#
# Needs the packages sasonr, dplyr and pharmaverseadam.

library(sasonr)
library(dplyr, warn.conflicts = FALSE)

read_program <- function(file) {
  paste(readLines(file.path("pharma", "tfl", "t_ae_soc_pt", file)), collapse = "\n")
}

input <- list(adsl = pharmaverseadam::adsl, adae = pharmaverseadam::adae)

run_program <- function(file) {
  session <- sas_session()
  res <- tryCatch(
    sas_run(read_program(file), work = input, session = session),
    sasonr_unsupported = function(e) e
  )
  if (inherits(res, "condition")) {
    cat(file, "stopped:", conditionMessage(res), "\n\n")
    sas_session_close(session)
    return(NULL)
  }
  if (res$status != "ok") {
    cat(res$errors, sep = "\n")
    stop(file, " ended with an ERROR")
  }
  macro <- sas_macro_vars(session)
  sas_session_close(session)
  list(file = file, res = res, macro = macro)
}

run <- run_program("t_ae_soc_pt.sas")
if (is.null(run)) {
  run <- run_program("t_ae_soc_pt_fallback.sas")
}
stopifnot(!is.null(run))
work <- run$res$work
names(work) <- tolower(names(work))
got <- work$final
names(got) <- tolower(names(got))

# Expected counts, computed with dplyr ----------------------------------------

arms <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")

saf <- input$adsl |>
  filter(SAFFL == "Y") |>
  transmute(USUBJID, trtn = match(TRT01A, arms))
saf <- bind_rows(saf, mutate(saf, trtn = 4L))

big_n <- saf |>
  count(trtn, name = "bign")

teae <- input$adae |>
  filter(TRTEMFL == "Y") |>
  inner_join(saf, by = "USUBJID", relationship = "many-to-many") |>
  distinct(USUBJID, trtn, AEBODSYS, AEDECOD)

count_subjects <- function(df, level, ...) {
  df |>
    group_by(trtn, ...) |>
    summarise(n = n_distinct(USUBJID), .groups = "drop") |>
    mutate(level = level)
}

expected <- bind_rows(
  count_subjects(teae, 0),
  count_subjects(teae, 1, AEBODSYS),
  count_subjects(teae, 2, AEBODSYS, AEDECOD)
) |>
  mutate(
    AEBODSYS = coalesce(AEBODSYS, ""),
    AEDECOD = coalesce(AEDECOD, "")
  ) |>
  left_join(big_n, by = "trtn") |>
  mutate(pct = n / bign * 100)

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

# n (%) as the program writes it: n in 3 columns, the percentage rounded half
# away from zero to one decimal in 5 columns; a zero count is "  0"
expected <- expected |>
  mutate(cell_exp = sprintf("%3d (%5.1f)", n, floor(pct * 10 + 0.5) / 10))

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
cat("Reference: pharmaverseadam", format(packageVersion("pharmaverseadam")))
cat(", sasonr", format(packageVersion("sasonr")), "\n")
cat("Big N (macro variables N1-N4):", macro_n, "\n")
cat("Big N (dplyr):                ", big_n$bign, "\n")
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
