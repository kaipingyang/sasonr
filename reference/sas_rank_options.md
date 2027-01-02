# Options of the PROC RANK statement

Builds the `options` argument of `sas_proc_rank()`: one argument per
option of the PROC RANK statement that sasonr implements, with the
default of the statement. An option that is not an argument here is not
implemented. A plain list (`options = list(ties = "low")`) is accepted
too and checked by the same rules. The data sets (`data`, `out`) are
arguments of the procedure, not options.

## Usage

``` r
sas_rank_options(
  ties = NULL,
  descending = FALSE,
  groups = NULL,
  fraction = FALSE,
  percent = FALSE,
  nplus1 = FALSE,
  savage = FALSE,
  normal = NULL
)
```

## Arguments

  - ties:
    
    How tied values are ranked: `"mean"` (the mean of their ranks),
    `"low"`, `"high"` or `"dense"` (consecutive ranks for the distinct
    values; `"condense"` is the same). The default is `"high"` with
    `fraction`, `percent` and `nplus1`, else `"mean"`.

  - descending:
    
    The largest value gets rank 1.

  - groups:
    
    The number of groups: the rank becomes a group number from 0 to
    `groups - 1` (quartiles with `groups = 4`).

  - fraction:
    
    Each rank divided by the number of nonmissing values.

  - percent:
    
    The fraction times 100.

  - nplus1:
    
    Each rank divided by the number of nonmissing values plus one.

  - savage:
    
    Savage (exponential) scores: for rank r of n values, the sum of 1/j
    for j from n - r + 1 to n, minus 1. Tied values get the mean of the
    scores of their ranks (`ties = "mean"`), the first or the last.

  - normal:
    
    Normal scores through the inverse normal (PROBIT) of a fraction of
    rank r of n values: `"blom"` (r - 3/8) / (n + 1/4), `"tukey"` (r -
    1/3) / (n + 1/3) or `"vw"` (van der Waerden) r / (n + 1). Tied
    values get the mean of the scores of their ranks; only `ties =
    "mean"` is implemented. The last bits of a score may differ from
    exact values, so the scores run only when the accepted numeric
    precision includes their level (see
    [sasonr\_strict](https://kaipingyang.github.io/sasonr.functions/reference/sasonr_strict.html)).

## Value

A `sasonr_proc_options` object: the options given, in the order given
(switches that are `FALSE` and values that are `NULL` left out).

## Details

At most one of `groups`, `fraction`, `percent`, `nplus1`, `savage` and
`normal` is given.

## Examples

``` r
sas_rank_options(groups = 4)
#> <sasonr PROC RANK options>
#>   groups = 4
scores <- data.frame(subj = c("S01", "S02", "S03", "S04"), aval = c(12, 7, 12, 3))
res <- scores |>
  sas_proc_rank(
    out = "ranked",
    options = sas_rank_options(ties = "low"),
    var = aval,
    ranks = raval
  )
res@out[[1]]
#> # A tibble: 4 × 3
#>   subj   aval raval
#>   <chr> <dbl> <dbl>
#> 1 S01      12     3
#> 2 S02       7     2
#> 3 S03      12     3
#> 4 S04       3     1
```
