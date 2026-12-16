# Options of the PROC FORMAT statement

Builds the `options` argument of `sas_proc_format()`: one argument per
option of the PROC FORMAT statement that sasonr accepts. A plain list
(`options = list(library = "work")`) is accepted too and checked by the
same rules. CNTLIN= and CNTLOUT= are not implemented: given to
`sas_proc_format()` they stop with an "unsupported" error.

## Usage

``` r
sas_format_options(
  library = NULL,
  maxlablen = NULL,
  maxselen = NULL,
  nofmtlib = FALSE,
  fmtlib = FALSE
)
```

## Arguments

  - library:
    
    The catalog the formats are written to: only `"work"` (the default);
    any other library stops with an "unsupported" error.

  - maxlablen, maxselen:
    
    The longest label and the longest range value that the FMTLIB
    listing prints. They change nothing else.

  - nofmtlib:
    
    No FMTLIB listing (the default).

  - fmtlib:
    
    The FMTLIB listing of the catalog: not implemented, it stops with an
    "unsupported" error.

## Value

A `sasonr_proc_options` object: the options given, in the order given
(switches that are `FALSE` and values that are `NULL` left out).

## Examples

``` r
sas_format_options(library = "work")
#> <sasonr PROC FORMAT options>
#>   library = "work"
sas_proc_format(
  options = sas_format_options(library = "work"),
  value = "yn 1 = 'Yes' 0 = 'No'"
)
#> <sasonr format catalog: 1 format>
#>   YN  VALUE    numeric    2 ranges
```
