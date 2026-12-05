# A VALUE format as value labels

Converts a vector and a user VALUE format into a `haven_labelled` vector
(`haven::labelled()`): the values of `x` unchanged, and one value label
per value of the format. The labels are the text `PUT()` writes for each
value with the format, so a width in `fmt` or the DEFAULT= width of the
format applies. A label is that text without leading and trailing blanks
(`" No"` gives `"No"`). Value labels hold single values only, so the
format must be discrete: each range one value, numeric or character. Two
values that the format writes with the same text keep one label each,
with that text.

## Usage

``` r
sas_format_labelled(x, fmt, .settings = sas_settings())
```

## Arguments

  - x:
    
    A numeric or character vector.

  - fmt:
    
    The user VALUE format, a string such as `"yn."` or `"$sexf."`.

  - .settings:
    
    The settings that hold the user formats: `sas_settings(formats =
    catalog)` with a catalog from `sas_proc_format()`.

## Value

A `haven_labelled` vector with the values of `x` (character values
without trailing blanks) and the labels, sorted by value.

## Details

These formats stop with an "unsupported" error, because value labels
cannot hold them: ranges (`1 - 5`, `low -< 18`), `OTHER`, a format
nested in a label (`[yn.]`), PICTURE formats, labels for missing values,
built-in formats and informats. Special missing values (`.A` to `.Z`,
`._`) in `x` stop with the same error.

The haven package must be installed.

## See also

`sas_format_factor()`, `sas_proc_format()`.

## Examples

``` r
fmts <- sas_proc_format(value = "yn 1 = 'Yes' 0 = 'No'")
sas_format_labelled(
  c(1, 0, 1),
  fmt = "yn.",
  .settings = sas_settings(formats = fmts)
)
#> <labelled<double>[3]>
#> [1] 1 0 1
#> 
#> Labels:
#>  value label
#>      0    No
#>      1   Yes
```
