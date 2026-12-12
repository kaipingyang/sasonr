# Formatted values as a factor

Writes the values of `x` with a format, as `PUT()` writes them, and
returns a factor whose levels are the formatted values in the order a
procedure lists its class levels. The levels are those of the class
variable of PROC FREQ (a TABLES variable), PROC MEANS or PROC SUMMARY (a
CLASS variable) or PROC TABULATE (a CLASS variable) with the same
values, format and `ORDER=` option.

## Usage

``` r
sas_format_factor(
  x,
  fmt = NULL,
  order = c("internal", "formatted", "data", "freq"),
  proc,
  missing = FALSE,
  .settings = sas_settings()
)
```

## Arguments

  - x:
    
    A numeric or character vector.

  - fmt:
    
    The format, a string such as `"sexf."`, `"$sexf."` or `"5.1"`.
    `NULL` (the default) writes numbers with `BEST12.` and keeps
    character values as they are.

  - order:
    
    The `ORDER=` option: `"internal"`, `"formatted"`, `"data"` or
    `"freq"`.

  - proc:
    
    The procedure whose level order is used: `"freq"`, `"means"`,
    `"summary"` or `"tabulate"`. There is no default.

  - missing:
    
    `TRUE` keeps the missing values as levels (the MISSING option).

  - .settings:
    
    The settings that hold the user formats: `sas_settings(formats =
    catalog)` with a catalog from `sas_proc_format()`.

## Value

A factor as long as `x`, with the level texts described above.

## Details

Values that share a formatted value form one level, in every procedure:
two values that a format writes with the same label are one level. The
procedures order the levels like this:

|               |                                                 |
| ------------- | ----------------------------------------------- |
| `order`       | levels                                          |
| `"internal"`  | by the lowest value of each level (the default) |
| `"formatted"` | by the formatted value                          |
| `"data"`      | in the order of their first row                 |
| `"freq"`      | by descending count                             |

Under `order = "freq"` the procedures break ties differently. PROC FREQ
breaks them by the formatted value; PROC MEANS, SUMMARY and TABULATE by
the order of the first row. Under `order = "formatted"` PROC TABULATE
sorts numbers without a format, or with `BEST12.`, by their text
right-aligned in 12 columns, so `9` comes before `-1` and `-1` before
`10`.

Missing values (`NA`, special missing values, blank strings) are left
out: their rows are `NA` in the factor. With `missing = TRUE` they form
levels too, as with the MISSING option. PROC FREQ lists the missing
levels first, in the order `.`, `.A` to `.Z`, `._`.

The level texts are the formatted values without leading and trailing
blanks: a label `" No"` gives the level `"No"`. One exception: with
`proc = "means"` or `"summary"`, a character value without a format
keeps its leading blanks, so `" a"` and `"a"` are two levels, as PROC
MEANS lists them.

These cases stop with an "unsupported" error, because their level order
is not established:

  - `order = "formatted"` with `proc = "freq"`;

  - `order = "formatted"` on numbers whose formatted texts differ in
    length, with `proc = "means"` or `"summary"`, and with `proc =
    "tabulate"` and a built-in format other than `BEST12.`;

  - `missing = TRUE` with `proc = "means"` or `"summary"` when `x` has
    missing values;

  - with `proc = "freq"`: a format that writes a missing value and a
    nonmissing value of `x` with the same text;

  - with `proc = "freq"`: character values that differ only in their
    leading blanks (without a user format);

  - with `proc = "freq"`: `order = "freq"` when levels of numbers
    (without a user format) have the same count and their texts differ
    in length or do not sort as their values;

  - with `proc = "freq"`: `order = "data"` and `missing = TRUE` when `x`
    has missing values;

  - with `proc = "means"`, `"summary"` or `"tabulate"`: two levels with
    the same text, such as numbers without a format that differ beyond
    the 12 characters of `BEST12.`, or (TABULATE) character values that
    differ only in their leading blanks. PROC FREQ groups the values by
    their text, so there such values form one level.

## See also

`sas_format_labelled()` for value labels, `sas_proc_format()`.

## Examples

``` r
fmts <- sas_proc_format(
  value = "sevf 1 = 'Mild' 2 = 'Moderate' 3 = 'Severe'"
)
sev <- c(2, 1, 3, 2, 1, 2)
# levels by value, as PROC FREQ lists them by default
sas_format_factor(
  sev,
  fmt = "sevf.",
  proc = "freq",
  .settings = sas_settings(formats = fmts)
)
#> [1] Moderate Mild     Severe   Moderate Mild     Moderate
#> Levels: Mild Moderate Severe
# levels by descending count
sas_format_factor(
  sev,
  fmt = "sevf.",
  order = "freq",
  proc = "freq",
  .settings = sas_settings(formats = fmts)
)
#> [1] Moderate Mild     Severe   Moderate Mild     Moderate
#> Levels: Moderate Mild Severe
# levels in the order of the data
sas_format_factor(
  c("b", "a", "c", "a"),
  order = "data",
  proc = "tabulate"
)
#> [1] b a c a
#> Levels: b a c
```
