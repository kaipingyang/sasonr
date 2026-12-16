# A retained running value over the rows: `t = t + e;`

Row by row `t[r] = t[r - 1] + e[r]` with the + operator of the step
(missing when an operand is missing, its place counted for the NOTE),
starting from `start` on the first row, or on every row of the FIRST.
flag `first` (the reset `if first.g then t = c;`). The additions run in
row order in double precision (collapse::fcumsum()); the result is
checked against the operator applied to the previous values, and
anything else (a total that overflows, a difference in the last bit) is
not supported here (the step then runs row by row).

## Usage

``` r
sas_rt_recur_add(
  e,
  start,
  first = NULL,
  n = length(first %||% e),
  side = "lhs",
  .at = NULL,
  .exact = TRUE,
  .gen_a = FALSE,
  .gen_b = FALSE
)
```

## Arguments

  - e:
    
    The values added (numeric, one per row).

  - start:
    
    The value before the first row (of each run of `first`).

  - first:
    
    NULL or the FIRST. flag of the reset.

  - n:
    
    The number of rows (`e` is recycled to it).

  - side:
    
    `"lhs"` for `t + e`, `"rhs"` for `e + t`.

  - .at, .exact, .gen\_a, .gen\_b:
    
    As for the + operator (`sas_rt_arith()`).
