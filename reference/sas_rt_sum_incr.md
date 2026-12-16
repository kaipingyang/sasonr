# Increments of a sum statement for collapse::fcumsum()

`collapse::fcumsum(sas_rt_sum_incr(x, start, first), g =
sas_rt_runs(first))` is the running total of the sum statement `v + x;`
whose accumulator is `start` on the first row and on every row where
`first` is set: the (grouped) cumulative sum adds the increments in row
order in double precision, one addition per row, as the sum statement
does. A missing `x` adds 0; the first row of each run carries `start +
x` (the first addition of the sum statement). A missing `start` (`.`,
reset with `v = .`) stays missing while the values of the run are
missing: those rows keep their missing value (fcumsum with `na.rm =
TRUE` leaves them and skips them), the first value that is not missing
starts the total at `0 + x`. `start` must not be -0 (fcumsum begins at
+0).

## Usage

``` r
sas_rt_sum_incr(
  x,
  start,
  first = NULL,
  n = length(first %||% x),
  run = NULL,
  init = start
)
```

## Arguments

  - x:
    
    The values added (numeric, as long as the data).

  - start:
    
    The accumulator before the first addition of a run.

  - first:
    
    NULL or the FIRST. flag that starts a new run.

  - n:
    
    The number of rows (`x` is recycled to it).

  - run:
    
    NULL (the statement runs on every row) or a logical vector: the rows
    where it runs (inside IF/SELECT); the other rows add nothing.

  - init:
    
    The accumulator before the first row when `first` is not set there
    (a reset under conditions, `if c then v = 0;`): the RETAIN value
    (not missing, not -0).
