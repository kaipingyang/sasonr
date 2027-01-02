# The TABLE statement of PROC TABULATE

Marks the dimensions of a TABLE statement (page, row and column, crossed
with `*`, concatenated with blanks, `ALL` for totals) as SAS syntax for
the `table` argument of `sas_proc_tabulate()`; the text is checked when
the helper is called.

## Usage

``` r
sas_tabulate_table(text)
```

## Arguments

  - text:
    
    The TABLE statement without the keyword (`"grp all, x*(n mean)"`).

## Value

The text with class `sas_tabulate_table` (and `sas_stmt_text`).

## Examples

``` r
sas_tabulate_table("sex all, arm*n")
#> <sas_stmt_text> sex all, arm*n
```
