# Variable attributes of the output data sets of a DATA step

`sas_attrs()` gives the attributes that the LENGTH, FORMAT, INFORMAT,
LABEL and ATTRIB statements give to output variables. It is the `attrs`
argument of `sas_data_output()`. Each argument is `variable =
sas_char()` or `variable = sas_num()`.

## Usage

``` r
sas_attrs(...)

sas_char(
  length = NULL,
  informat = NULL,
  format = NULL,
  label = NULL,
  cols = NULL,
  modifier = "",
  line = NULL,
  at = NULL,
  skip = NULL,
  after = NULL
)

sas_num(
  informat = NULL,
  format = NULL,
  label = NULL,
  length = NULL,
  cols = NULL,
  decimals = NULL,
  modifier = "",
  line = NULL,
  at = NULL,
  skip = NULL,
  after = NULL
)
```

## Arguments

  - ...:
    
    `variable = sas_char()` or `variable = sas_num()`, named by the
    output variables (by their names before a rename).

  - length:
    
    The length: 1 to 32767 for a character variable, 3 to 8 for a
    numeric one.

  - informat:
    
    The informat, as text.

  - format:
    
    The format, as text (for example `"5.1"`).

  - label:
    
    The variable label.

  - cols:
    
    The column range `c(first, last)`.

  - modifier:
    
    The INPUT modifier: `""`, `":"`, `"&"` or `"~"`.

  - line:
    
    The input line: an integer (`#n`) or `"+k"` (`/`).

  - at, skip:
    
    The column pointer `@n` or `+n`.

  - after:
    
    The text of `@'text'`.

  - decimals:
    
    The number of decimals of a column input item.

## Value

`sas_attrs()`: an attribute list for `attrs` of `sas_data_output()`.
`sas_char()`, `sas_num()`: a `sas_var_spec` descriptor.

## Details

  - `sas_char()` describes a character variable, `sas_num()` a numeric
    one. The type must be the type of the column.

  - An attribute left `NULL` is not given by a statement. It comes from
    the input data set, or for a new variable from its first assignment
    (numeric: length 8; character: the length of the value).

  - With `.sas_src` in `sas_data_step()` the attributes must equal those
    of the SAS text, or the step fails. Without it, a new character
    variable needs its length here.

## See also

`sas_data_output()`, `sas_input_spec()`,
[sas\_step\_verbs](https://kaipingyang.github.io/sasonr/reference/sas_step_verbs.md)
for `sas_data_step()`.

## Examples

``` r
s <- sas_session(work = list(dm = data.frame(age = c(45, 70))))
s |>
  sas_data_step(
    data = "q",
    set = "dm",
    \(df) {
      df |>
        dplyr::mutate(g = "abc") |>
        sas_data_output(
          "q",
          attrs = sas_attrs(g = sas_char(length = 5, label = "G"), age = sas_num(label = "Age"))
        )
    }
  )
# LENGTH g $5 and LABEL g = 'G': the length is 5
m <- sas_meta(s)$q
m@lengths[[match("g", m@names)]]
#> [1] 5
# 5
# the label of g
m@labels[[match("g", m@names)]]
#> [1] "G"
# "G"
# the value is padded to the length
sas_work(s, trim = FALSE)$q$g[1]
#> [1] "abc  "
# "abc  "
```
