# A data set with data set options

The `data` and `out` arguments of the step verbs (and `out` of
`sas_stats_output()`) take a data set name, or `sas_dataset()` for a
data set with data set options.

## Usage

``` r
sas_dataset(
  name,
  keep = NULL,
  drop = NULL,
  rename = NULL,
  where = NULL,
  firstobs = NULL,
  obs = NULL,
  in_var = NULL,
  label = NULL
)
```

## Arguments

  - name:
    
    The data set name (`"adsl"`, `"lib.adsl"`).

  - keep, drop:
    
    Variables: names (`c(a, b)`), strings, or `sas_vars()`.

  - rename:
    
    New names for variables: `c(new = old)`, as `dplyr::rename()`.

  - where:
    
    The condition: `sas_expr()`.

  - firstobs, obs:
    
    Observation numbers.

  - in\_var:
    
    The IN= variable (input data sets).

  - label:
    
    The data set label (output data sets of a DATA step).

## Value

The reference as text with class `sas_dataset`.

## Examples

``` r
sas_dataset("trial", where = sas_expr("week > 0"), keep = c(arm, aval))
#> <sas_stmt_text> trial(keep=arm aval where=(week > 0))
sas_dataset("m", drop = `_type_`, rename = c(mean_aval = aval))
#> <sas_stmt_text> m(drop=_type_ rename=(aval=mean_aval))
```
