# Write the PUT output of a step to the print file (FILE PRINT)

The lines of the step become pages of the listing: each page holds the
TITLE lines in force (no blank line after them) and then as many lines
as fit in PAGESIZE. The value is the step's listing (page breaks
marked); the number of lines is kept for the NOTE `"<n> lines were
written to file PRINT."` What is not modelled fails loud: a line longer
than LINESIZE, a page that would start or end with a blank line
(FOOTNOTE lines: engine\_add\_listing()).

## Usage

``` r
sas_rt_print_file(lines, titles, settings, sink)
```

## Arguments

  - lines:
    
    The PUT lines of the step.

  - titles:
    
    The TITLE lines in force.

  - settings:
    
    The step settings (`linesize`, `pagesize`).

  - sink:
    
    Callback that records the number of written lines (the engine passes
    `sas_rt_print_n()`).
