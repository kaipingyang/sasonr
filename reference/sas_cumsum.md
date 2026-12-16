# Running total of a sum statement

`sas_cumsum(x)` is the value of the accumulator of the SAS sum statement
`total + x;` after each row:

## Usage

``` r
sas_cumsum(x, init = 0)
```

## Arguments

  - x:
    
    A numeric vector: the values added, in row order.

  - init:
    
    The value of the accumulator before the first row (a number, not
    missing).

## Value

A numeric vector as long as `x`.

## Details

  - The accumulator starts at `init` (0, its documented initial value,
    unless a RETAIN statement gives another one) and keeps its value
    from row to row.

  - A missing value of `x` adds 0, so the total is never missing.

  - The additions are made one row after the other in double precision,
    as the sum statement makes them (`collapse::fcumsum()`); R's
    `cumsum()` adds in extended precision and can differ in the last
    bits.

  - A total too large for a number (overflow) fails.

For a total per BY group, as `if first.grp then total = 0;` before the
sum statement, call it inside `dplyr::mutate(.by = grp)`.

## See also

Other SAS operators and values: `sas_add()`, `sas_as_char()`,
`sas_concat()`, `sas_eq()`, `sas_first()`, `sas_fn_lag()`,
`sas_if_else()`, `sas_in()`, `sas_retain()`, `sas_true()`

## Examples

``` r
# a missing value adds 0
sas_cumsum(c(1, NA, 2))
#> [1] 1 1 3
# 1 1 3
# RETAIN total 10;
sas_cumsum(c(1, 2), init = 10)
#> [1] 11 13
# 11 13
# one addition per row in double precision
sas_cumsum(c(1e16, 1, -1e16))
#> [1] 1e+16 1e+16 0e+00
# 1e16 1e16 0
```
