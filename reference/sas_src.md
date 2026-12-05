# The SAS source of a step

Provenance of a step verb in a script: the program lines it came from
and its text, written as the source echo of the log. A verb called
without it runs the same computation; the log then echoes a SAS form of
the call.

## Usage

``` r
sas_src(lines, text)
```

## Arguments

  - lines:
    
    Integer program line numbers of the step.

  - text:
    
    The SAS text of the step (after macro resolution).

## Value

A `sas_src` object.

## Examples

``` r
sas_src(8:10, "proc sort data=adsl out=bysubj;\n  by descending age;\nrun;")
#> <sas_src> lines 8-10
#> proc sort data=adsl out=bysubj;
#>   by descending age;
#> run;
```
