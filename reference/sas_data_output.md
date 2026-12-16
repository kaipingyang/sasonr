# Write rows to an output data set of a DATA step

`sas_data_output()` is the OUTPUT statement of a DATA step written in
its procedure form: `sas_data_step()` with `set` or `merge` and a
function of one data frame (the form is being designed; its other stages
are internal for now). The rows of `x` go to the output data sets
`name`.

## Usage

``` r
sas_data_output(
  x,
  name = NULL,
  keep = NULL,
  drop = NULL,
  rename = NULL,
  attrs = NULL,
  .when = NULL
)
```

## Arguments

  - x:
    
    The data frame of the step, in the pipe of the step's function.

  - name:
    
    The output data sets (of `data` of `sas_data_step()`); `NULL`: all
    of them.

  - keep, drop:
    
    Variables to keep or to drop (character vectors), as the KEEP and
    DROP statements or the KEEP= and DROP= data set options.

  - rename:
    
    New names of output variables, `c(new = "old")`, as the RENAME
    statement or the RENAME= data set option (`keep` and `drop` name the
    variables before they are renamed).

  - attrs:
    
    Attributes of output variables, `sas_attrs()` (by the names before
    they are renamed).

  - .when:
    
    The rows that go out: a condition evaluated on the rows of `x`
    (logical, or numeric with SAS truth); `NULL`: every row.

## Value

`x`, unchanged (the pipe goes on to the next stage).

## Details

  - Without `.when` every row goes out. With `.when` only the rows where
    the condition holds go out, as an `OUTPUT` statement after an `IF`.

  - Without `name` the rows go to every data set of `data`, as
    `OUTPUT;`.

  - A step whose function calls `sas_data_output()` nowhere writes every
    row it returns to every data set of `data` (the implicit output at
    the end of each iteration).

  - Several calls may write to the same data set, with `dplyr::mutate()`
    stages between them. The data set gets the rows in the order the
    step writes them: by input row, and for one row in the order of the
    calls. No rows may be removed between two such calls.

The step decides the order of the columns: the variables of the input
data sets first, in their order, then the new variables (the order of
the program data vector). Columns whose names start with a dot are
helper columns and never go out. Character values reach the function
with their trailing blanks, as sasonr stores them; compare them with
`sas_eq()`. Variables that the step creates take their attributes from
`attrs` (the LENGTH, FORMAT, INFORMAT, LABEL and ATTRIB statements),
variables of the input data sets keep theirs.

`keep`, `drop`, `rename` and `attrs` describe a data set: give them in
one of the calls that write it, or the same in each. With several data
sets in `name` a value applies to each of them; a list named by data set
gives each its own.

## See also

[sas\_step\_verbs](https://kaipingyang.github.io/sasonr/reference/sas_step_verbs.md)
for `sas_data_step()`.

## Examples

``` r
s <- sas_session(work = list(lb = data.frame(id = c(1, 2, 3), aval = c(5, 12, 8))))
s |>
  sas_data_step(
    data = c("high", "all"),
    set = "lb",
    \(df) {
      df |>
        dplyr::mutate(flag = sas_if_else(sas_gt(aval, 7) ~ 1, .else = 0)) |>
        sas_data_output("high", .when = flag == 1) |>
        sas_data_output("all", drop = "flag")
    }
  )
# the rows with AVAL above 7
sas_work(s)$high$id
#> [1] 2 3
# 2 3

# two OUTPUT statements in one step: each row twice, the second time with
# TRTN set to 4
s |>
  sas_data_step(
    data = "both",
    set = "lb",
    \(df) {
      df |>
        dplyr::mutate(trtn = 1) |>
        sas_data_output() |>
        dplyr::mutate(trtn = 4) |>
        sas_data_output()
    }
  )
sas_work(s)$both$trtn
#> [1] 1 4 1 4 1 4
# 1 4 1 4 1 4
```
