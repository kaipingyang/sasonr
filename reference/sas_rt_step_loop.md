# Run the loop of a row-by-row step

`loop` (the generated `repeat` loop) runs in the frame of the step; when
the readers of the step have many observations (`st$compile`) it is
compiled to byte code first, once. The end of a reader's input and STOP
end the step with a condition: its handler finishes the iteration that
was running (sas\_rt\_iter\_end() with status "stop").

## Usage

``` r
sas_rt_step_loop(st, loop)
```
