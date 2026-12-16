# Start the state of a row-by-row DATA step

`pdv`: the initial program data vector (a named list); `reset`: the
variables set to their initial value at the start of each iteration;
`outputs`: the variables written to each output data set; `dump`: the
error dump spec (`sas_rt_dump_spec()`); `readers`: the reader objects of
its SET, MERGE and INPUT statements; `inf`: the INFILE stream of its
INPUT statements; `why`: the reason an iteration that ran no reader is
not supported, if it is not; `drive`: the readers whose observations
drive the iterations; `implicit`: the step writes its data sets by the
implicit OUTPUT. The state holds the PDV as an environment (`st$pdv`)
and the frame of the step (its log buffer).

## Usage

``` r
sas_rt_step_state(
  pdv,
  reset = character(),
  outputs = list(),
  dump = NULL,
  readers = list(),
  inf = NULL,
  drive = list(),
  implicit = FALSE,
  why = NULL
)
```
