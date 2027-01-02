# CALL SYMPUTX and CALL SYMPUT in a DATA step

`sas_macro_symputx()` and `sas_macro_symput()` write macro variables
from a DATA step in its procedure form (`sas_data_step()` with `set` or
`merge`). They are the CALL SYMPUTX and CALL SYMPUT routines. Put them
in the pipe of the step's function; `sas_data_step()` sets the macro
variables after the function returns. Outside a step they fail.

## Usage

``` r
sas_macro_symputx(x, ..., .when = NULL)

sas_macro_symput(x, ..., .when = NULL)
```

## Arguments

  - x:
    
    The data frame of the step, in the pipe of the step's function.

  - ...:
    
    `name = value` pairs: the name of the macro variable and the value,
    evaluated on the rows of `x`.

  - .when:
    
    Rows on which the call runs (a condition evaluated on the rows of
    `x`); `NULL`: every row.

## Value

`x`, unchanged (the pipe goes on to the next stage).

## Details

  - Each `name = value` pair is one call. The value is evaluated on the
    rows of `x` and must be character or numeric.

  - With `.when` the call runs only on the rows where the condition
    holds, as `IF ... THEN CALL SYMPUTX(...)`. The value of the last
    call that ran stays.

  - Two stages that write the same macro variable are not supported and
    fail.

Read the macro variables of a session with `sas_macro_vars()`.

## See also

`sas_data_output()`,
[sas\_step\_verbs](https://kaipingyang.github.io/sasonr/reference/sas_step_verbs.md)
for `sas_data_step()`.

## Examples

``` r
s <- sas_session(
  work = list(
    dm = data.frame(usubjid = c("01-001", "01-002", "01-003"), aval = c(3, NA, 2))
  )
)
s |>
  sas_data_step(
    data = "_null_",
    set = "dm",
    end = "eof",
    \(df) {
      df |>
        sas_macro_symputx(lastpos = usubjid, .when = sas_gt(aval, 0)) |>
        sas_macro_symputx(n = as.numeric(dplyr::row_number()), .when = eof)
    }
  )
# the last row where AVAL is above 0
sas_macro_vars(s)$lastpos
#> [1] "01-003"
# "01-003"
# the number of rows, set on the last row only
sas_macro_vars(s)$n
#> [1] "3"
# "3"
```
