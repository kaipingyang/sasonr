# A temporary array of constants as a look-up

The values of the elements at subscripts `i` of a one-dimensional
*TEMPORARY* array with initial values `vals` and lower bound `lo` that
the step never assigns. A subscript that is not a whole number is
truncated toward zero (as everywhere in sasonr arrays). A subscript
outside the bounds after truncation (also a missing one) is unsupported
here: the engine re-runs the step row by row, which raises the
out-of-range error where it occurs.

## Usage

``` r
sas_rt_tarr(i, vals, lo)
```

## Arguments

  - i:
    
    The subscripts (numeric).

  - vals:
    
    The initial values of the elements.

  - lo:
    
    The lower bound of the array.
