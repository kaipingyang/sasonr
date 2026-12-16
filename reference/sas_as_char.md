# The value of a character variable of a given length

`sas_as_char(x, length)` is the value a character variable of length
`length` holds after the assignment `v = x;`:

## Usage

``` r
sas_as_char(x, length)
```

## Arguments

  - x:
    
    A character or numeric vector.

  - length:
    
    The length of the variable in bytes: a whole number from 0, or one
    per value (`x` and `length` are then recycled to the longer of the
    two).

## Value

A character vector.

## Details

  - A longer value is cut to `length` bytes; a shorter one is padded
    with blanks. Lengths count bytes, so a character outside ASCII takes
    more than one; a cut inside such a character is not supported and
    fails.

  - A number is first written with the format BEST12., right-aligned in
    12 characters (the documented conversion).

  - A missing number (`NA_real_`, or a logical `NA`) is written with
    BEST12., as `.` right-aligned; a character `NA` is the blank value
    `" "`.

## See also

Other SAS operators and values: `sas_add()`, `sas_concat()`,
`sas_cumsum()`, `sas_eq()`, `sas_first()`, `sas_fn_lag()`,
`sas_if_else()`, `sas_in()`, `sas_retain()`, `sas_true()`

## Examples

``` r
sas_as_char("ABCDE", 3)
#> [1] "ABC"
# "ABC"
sas_as_char("A", 3)
#> [1] "A  "
# "A  "
sas_as_char(3.5, 12)
#> [1] "         3.5"
# "         3.5"
```
