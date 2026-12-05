# Write rows to an output data set of a DATA step

`sas_data_output()` is the OUTPUT statement of a DATA step written in
its procedure form: `sas_data_step()` with `set` or `merge` and a
function of one data frame (the form is being designed; its other stages
are internal for now). The rows of `x` go to the output data set `name`.

## Usage

``` r
sas_data_output(x, name, keep = NULL, drop = NULL, attrs = NULL, .when = NULL)
```

## Arguments

  - x:
    
    The data frame of the step, in the pipe of the step's function.

  - name:
    
    The output data set (one of `data` of `sas_data_step()`).

  - keep, drop:
    
    Variables to keep or to drop (character vectors), as the KEEP and
    DROP statements.

  - attrs:
    
    Attributes of output variables, `sas_attrs()`.

  - .when:
    
    The rows that go out: a condition evaluated on the rows of `x`
    (logical, or numeric with SAS truth); `NULL`: every row.

## Value

`x`, unchanged (the pipe goes on to the next stage).

## Details

  - Without `.when` every row goes out. This is the implicit output at
    the end of each iteration of a step without an OUTPUT statement.

  - With `.when` only the rows where the condition holds go out, as an
    `OUTPUT` statement after an `IF`.

  - Call it once for each data set the step writes.

The step decides the order of the columns: the variables of the input
data sets first, in their order, then the new variables (the order of
the program data vector). Character values reach the function with their
trailing blanks, as SAS stores them; compare them with `sas_eq()`.
Variables that the step creates take their attributes from `attrs` (the
LENGTH, FORMAT, INFORMAT, LABEL and ATTRIB statements), variables of the
input data sets keep theirs.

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
        dplyr::mutate(flag = sas_if(sas_gt(aval, 7), 1, 0)) |>
        sas_data_output("high", .when = flag == 1) |>
        sas_data_output("all", drop = "flag") |>
        sas_step()
    }
  )
# the rows with AVAL above 7
sas_work(s)$high$id
#> [1] 2 3
# 2 3
```
