# Settings of a procedure

`sas_settings()` builds the settings value object (an S7 class of
`sasonr.functions`) that a procedure form reads through its `.settings`
argument: LINESIZE, PAGESIZE, CENTER, the user format catalog, the
pending ODS OUTPUT requests, ODS TRACE and the TITLE lines. Read its
fields with `@` (`s@linesize`). A settings value never changes once
made: the format catalog it holds is a copy. To take the settings
snapshot of a session, use `session_settings(s)`.

## Arguments

  - linesize:
    
    LINESIZE: one whole number from 64 to 256 (default 132).

  - pagesize:
    
    PAGESIZE: `Inf` (default) or one whole number of at least 15.

  - center:
    
    CENTER (`TRUE`) or NOCENTER (`FALSE`).

  - formdlim:
    
    FORMDLIM: `""` (default) or one character.

  - formats:
    
    The user format catalog: a catalog from `sas_proc_format()` or a
    named list of format definitions keyed `"value:name"`,
    `"value:$name"` or `"invalue:name"`.

  - ods\_output:
    
    The pending ODS OUTPUT requests (a list).

  - ods\_trace:
    
    ODS TRACE ON (`TRUE`) or OFF (`FALSE`, the default).

  - titles:
    
    The TITLE lines (a character vector).

  - footnotes:
    
    The FOOTNOTE lines (a character vector).

## Value

A `sas_settings` S7 value of `sasonr.functions`.

## Examples

``` r
s <- sas_settings(linesize = 100)
s@linesize
#> [1] 100
```
