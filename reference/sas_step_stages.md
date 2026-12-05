# Stages of a DATA step in its procedure form

The procedure form of the DATA step (`sas_data_step()` with `set` or
`merge`) is being designed. `sas_step()` ends the pipe of the step's
function and collects what its stages recorded: the output data sets
(`sas_data_output()`) and the macro variables (`sas_symputx()`,
`sas_symput()`). The stages fail outside `sas_step()`.

## Usage

``` r
sas_step(x)

sas_symputx(x, ..., .when = NULL)

sas_symput(x, ..., .when = NULL)

sas_if(cond, then, `else` = NA)

sas_attrs(...)

sas_char(length = NULL, label = NULL, format = NULL, informat = NULL)

sas_num(label = NULL, format = NULL, informat = NULL, length = NULL)

sas_rt_sum_acc(x)
```

## Arguments

  - x:
    
    The data frame of the step (a stage), or the pipe (`sas_step()`).

  - ...:
    
    `sas_symputx()`, `sas_symput()`: `name = value`, the value evaluated
    on the rows of `x`. `sas_attrs()`: `variable = sas_char()` or
    `sas_num()`.

  - .when:
    
    Rows on which the stage executes (a condition evaluated on the rows
    of `x`); `NULL`: every row.

  - cond, then, else:
    
    The condition and the two branches of `sas_if()`.

  - length, label, format, informat:
    
    Variable attributes (`NULL`: not given by a statement).

## Value

`sas_step()`: the result of the step (class `sasonr_ds_result`). The
stages: `x`, unchanged.

## Details

`sas_if()` evaluates `then` only on the rows where `cond` is true (SAS
truth: not missing and not 0) and `else` only on the other rows, as an
IF/THEN/ELSE statement executes one branch.

`sas_attrs()` gives the attributes that LENGTH, FORMAT, INFORMAT, LABEL
and ATTRIB statements give to output variables (`sas_char()`,
`sas_num()`); the other attributes come from the input data sets, or for
a new variable from its first assignment (numeric: length 8). With
`.sas_src` they must equal the attributes of the SAS text, or the step
fails. Without it, a new character variable needs its length here.

`sas_rt_sum_acc()` is the value of `t = sum(t, x)` after the rows of
`x`, `t` starting missing (a sum in row order, one addition per row).
