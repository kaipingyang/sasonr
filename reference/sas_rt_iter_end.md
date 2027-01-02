# End an iteration

`status`: how it ended ("ok", "return", "delete" or "stop"). The pending
data errors go to `_ERROR_` and the log, the PDV dump is written when
`_ERROR_` is set, a record held by a trailing `@` is released, and with
`output` (the implicit OUTPUT of a step without OUTPUT statements) the
observation is written unless the iteration was deleted or stopped.
Returns whether the step ends here: after a STOP (or the end of a
reader's input), after the one iteration of a step without readers, and
after an iteration that ran no reader (the looping NOTE,
sas\_rt\_loop\_unread(); the step state's `why`: the reason this case is
not supported, if it is not).

## Usage

``` r
sas_rt_iter_end(st, status = "ok", output = FALSE)
```
