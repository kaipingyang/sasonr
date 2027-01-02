# Variable descriptor of an INPUT statement

`sas_var_spec` is the S7 class of one variable descriptor of
`sas_input_spec()`, built by `sas_char()` or `sas_num()`. A descriptor
carries the variable name and type, its length or informat, the column
range and the pointer controls of the INPUT item that precedes it.

`sas_input_spec` is the S7 class of an ordered named list of variable
descriptors, a trailing hold (single or double trailing `@`) and the
number of records (`N=`, `lines`). The constructor accepts either SAS
INPUT item-list text or already built descriptors.

## Usage

``` r
sas_var_spec(
  name = NULL,
  type = "char",
  length = NULL,
  informat = NULL,
  format = NULL,
  label = NULL,
  cols = NULL,
  decimals = NULL,
  modifier = "",
  line = NULL,
  at = NULL,
  skip = NULL,
  after = NULL,
  named = FALSE,
  pointers = NULL
)

sas_input_spec(text = NULL, ..., items = NULL, hold = "", lines = NULL)
```

## Arguments

  - name:
    
    The variable name (lower case), or `NULL`.

  - type:
    
    `"char"` or `"num"`.

  - length:
    
    The variable length: 1 to 32767 for a character variable, 3 to 8 for
    a numeric one.

  - informat:
    
    The SAS informat text with its period, or `NULL`.

  - format, label:
    
    The format and label used by `sas_attrs()`, or `NULL`.

  - cols:
    
    The column range `c(first, last)`, or `NULL`.

  - decimals:
    
    The number of decimals of a column input item, or `NULL`.

  - modifier:
    
    The INPUT modifier: `""`, `":"`, `"&"` or `"~"`.

  - line:
    
    The input line: an integer (`#n`) or `"+k"` (`/`).

  - at, skip:
    
    The column pointer `@n` or `+n`, or `NULL`.

  - after:
    
    The text of `@'text'`, or `NULL`.

  - named:
    
    `TRUE` for a named INPUT item (`name=`).

  - pointers:
    
    Internal ordered pointer controls; `NULL` builds them from `line`,
    `at`, `skip` and `after`.

  - text:
    
    The SAS INPUT item-list text (with or without `INPUT` and the
    trailing semicolon), or `NULL`.

  - ...:
    
    Named sas\_var\_spec descriptors, or `NULL`.

  - items:
    
    A list of named sas\_var\_spec descriptors, or `NULL`.

  - hold:
    
    The trailing hold: `""`, `"@"` or `"@"`.

  - lines:
    
    The `N=` record count, or `NULL`.
