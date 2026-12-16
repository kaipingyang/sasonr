# Three-way SAS comparison (missing sorts lowest)

`sub0 = TRUE` (the comparison operators): a number below the smallest
normal number compared with a number that is not compares as a zero; two
such numbers compared with each other fail loud (not known). Otherwise
any such number fails loud.

## Usage

``` r
sas_cmp(a, b, sub0 = FALSE)
```
