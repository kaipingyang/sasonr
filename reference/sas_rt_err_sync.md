# Copy a pending data error into `_ERROR_` (and its NOTEs into the log)

Called from generated L3 code after statements that can raise data
errors (and at the end of each iteration, sas\_rt\_iter\_end()). `pdv`:
the program data vector (an environment, changed in place; a list is
returned changed); `env`: the frame of the step (its log buffer and
state).

## Usage

``` r
sas_rt_err_sync(pdv, env = parent.frame())
```
