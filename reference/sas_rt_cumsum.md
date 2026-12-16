# Running total for a vectorised sum statement (`n + x;`)

The accumulator after each row: the additions in row order in double
precision (as SUM(acc, x): a missing value counts as +0, both missing
stay missing); never cumsum(), which accumulates in extended precision.
With `first` (the FIRST. flag of a reset `if first.g then n = init;`)
the total starts again at `init` on every row where the flag is set. The
additions are those of `collapse::fcumsum()` over `sas_rt_sum_incr()`.
An addition that overflows (a data error in a SAS program) fails loud.

## Usage

``` r
sas_rt_cumsum(x, init, n, first = NULL)
```
