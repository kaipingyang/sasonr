# Begin an iteration: reset values, `_N_` and `_ERROR_`

Returns "ok", the status of the iteration until a DELETE, RETURN or
subsetting IF changes it. A second argument (the PDV that the code of
earlier versions passed) stops with a message: see `sas_rt_iter_run()`.

## Usage

``` r
sas_rt_iter_begin(st, ...)
```
