# Performance tier: writing and reading a .sas7bdat library member grows
# linearly with its rows.

test_that("writing and reading a member of 4000 rows takes about 4 times 1000", {
  skip_if_not_perf()
  skip_if_not(asNamespace("sasonr")$haven_writes_sas(), "haven 2.6.0.9000 or later")
  d <- withr::local_tempdir()
  sas_run(paste0(
    "libname out '",
    d,
    "';\n",
    "data out.seed;\n",
    "  length c $20 k $8;\n",
    "  format n 8.2;\n",
    "  label c = 'Char label';\n",
    "  input c $ k $ n;\n",
    "  datalines;\n",
    "abc a1 1.25\n",
    "xyz b2 .\n",
    "uvw c3 .A\n",
    "rst d4 -0\n",
    ";\n"
  ))
  ns <- asNamespace("sasonr")
  seed <- ns$lib_read_sas7bdat(file.path(d, "seed.sas7bdat"), "out", "seed", NULL)
  f <- file.path(d, "big.sas7bdat")
  t_of <- function(n) {
    df <- seed$data[rep_len(seq_len(nrow(seed$data)), n), ]
    system.time(
      for (i in 1:10) {
        ns$lib_write_sas7bdat(df, seed$meta, f, "out.big")
        ns$lib_read_sas7bdat(f, "out", "big", NULL)
      }
    )[["elapsed"]]
  }
  t_of(1000)
  ratio <- t_of(4000) / max(t_of(1000), 1e-3)
  expect_lt(ratio, 8)
})

test_that("the package's reader reads 40000 rows in about 4 times 10000", {
  skip_if_not_perf()
  skip_if_not(asNamespace("sasonr")$haven_writes_sas(), "haven 2.6.0.9000 or later")
  ns <- asNamespace("sasonr")
  d <- withr::local_tempdir()
  sas_run(paste0(
    "libname out '",
    d,
    "';\n",
    "data out.seed;\n",
    "  length c $20 k $8;\n",
    "  input c $ k $ n;\n",
    "  datalines;\n",
    "abc a1 1.25\n",
    "xyz b2 .\n",
    "uvw c3 .A\n",
    ";\n"
  ))
  seed <- ns$lib_read_sas7bdat(file.path(d, "seed.sas7bdat"), "out", "seed", NULL)
  t_of <- function(n) {
    f <- file.path(d, paste0("r", n, ".sas7bdat"))
    df <- seed$data[rep_len(seq_len(nrow(seed$data)), n), ]
    df$k <- sprintf("%08d", seq_len(n))
    ns$lib_write_sas7bdat(df, seed$meta, f, "out.big")
    expect_false(is.null(ns$sas7bdat_values(f, names(df), rep(TRUE, ncol(df)))))
    system.time(
      for (i in 1:10) {
        ns$sas7bdat_values(f, names(df), rep(TRUE, ncol(df)))
      }
    )[["elapsed"]]
  }
  t_of(10000)
  ratio <- t_of(40000) / max(t_of(10000), 1e-3)
  expect_lt(ratio, 8)
})
