# Formats and informats

``` r
library(sasonr)
```

A format writes a value as text. An informat reads text as a value.
sasonr gives the SAS functions PUT and INPUT as R functions.

| SAS                           | R                                | result                        |
| ----------------------------- | -------------------------------- | ----------------------------- |
| `PUTN(x, '8.2')`              | `sas_fn_putn(x, "8.2")`          | character                     |
| `PUTC(s, '$5.')`              | `sas_fn_putc(s, "$5.")`          | character                     |
| `INPUTN(s, 'comma8.')`        | `sas_fn_inputn(s, "comma8.")`    | numeric                       |
| `INPUTC(s, '$3.')`            | `sas_fn_inputc(s, "$3.")`        | character                     |
| `PUT(x, 8.2)`, `INPUT(s, 8.)` | `sas_fn_put()`, `sas_fn_input()` | the form translated code uses |

User formats from PROC FORMAT turn into factors or labelled vectors:

| function                | gives                                        |
| ----------------------- | -------------------------------------------- |
| `sas_format_factor()`   | a factor with the formatted values as levels |
| `sas_format_labelled()` | a `haven_labelled` vector                    |

## Writing values

``` r
# 8.2 rounds to two decimals, right-aligned in 8 columns
sas_fn_putn(12.345, "8.2")
#> [1] "   12.35"
# "   12.35"
# format 1. rounds 2.5 half away from zero
sas_fn_putn(2.5, "1.")
#> [1] "3"
# "3"
# a value too wide for 8. is written in E notation
sas_fn_putn(1e10, "8.")
#> [1] "    1E10"
# "    1E10"
# DOLLAR10.2: dollar sign, thousands separator, minus sign
sas_fn_putn(-1234.5, "dollar10.2")
#> [1] "$-1,234.50"
# "$-1,234.50"
# $UPCASE3. writes the value in upper case
sas_fn_putc("abc", "$upcase3.")
#> [1] "ABC"
# "ABC"
```

## Reading values

``` r
# without a decimal point in the text, 4.2 places two implied decimals
sas_fn_inputn("1234", "4.2")
#> [1] 12.34
# 12.34
# COMMA8. ignores the thousands separator
sas_fn_inputn("1,234", "comma8.")
#> [1] 1234
# 1234
# COMMA5. reads a value in parentheses as negative
sas_fn_inputn("(12)", "comma5.")
#> [1] -12
# -12
```

## User formats

`sas_proc_format()` defines user formats. `sas_format_factor()` applies
one and orders the levels as a procedure would list them.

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
```

More on PROC FORMAT: [PROC
FORMAT](https://kaipingyang.github.io/sasonr/articles/guide-proc-format.md).
Formats inside a DATA step: [Functions, formats and
rounding](https://kaipingyang.github.io/sasonr/articles/guide-functions.md).
