# PROC FORMAT

The procedure form of PROC FORMAT: user formats and informats defined
without a session. The result is a format catalog (a
`sasonr_format_catalog`) that the other procedures read through their
settings: `.settings = sas_settings(formats = catalog)`.

## Usage

``` r
sas_proc_format(..., options = NULL, .settings = sas_settings())
```

## Arguments

  - ...:
    
    The statements: arguments named `value`, `invalue` or `picture`,
    each one string with the text of the statement after its keyword. A
    text held in a variable is injected with `!!` (`value = !!txt`); a
    variable name alone is an error. The text is not given to the macro
    processor: a macro reference (`&name`, `%name`) outside
    single-quoted strings stops with an "unsupported" error.

  - options:
    
    The options of the PROC FORMAT statement: `sas_format_options()`, or
    a list of them.

  - .settings:
    
    The settings the definitions read: a nested format with no width
    takes its default width from a format of `sas_settings(formats = )`.

## Value

A `sasonr_format_catalog`: a named list of format definitions, keyed
`"value:name"`, `"value:$name"` (character formats; PICTURE formats are
numeric VALUE formats) and `"invalue:name"`. Printing it lists the
formats with their type and number of ranges. Catalogs combine with
`c()`, a later definition of a format replacing an earlier one; the
formats of a session join with `c(sas_proc_format(),
session_settings(s)@formats, catalog)` (a catalog first).

## Details

Each VALUE, INVALUE or PICTURE statement is one argument, named by its
keyword, with the text of the statement after the keyword:

  - `value = "$sexf 'F' = 'Female' 'M' = 'Male'"`;

  - `invalue = "yn 'Y' = 1 'N' = 0"`;

  - `picture = "pct low - high = '009.9%'"`.

The statements come in the order of the step; a keyword may be given
several times. A format defined twice keeps its last definition.

In a session the same call runs as a step inside `sas_proc_step()`: the
formats go into the format catalog of the session, as with a PROC FORMAT
step of a program, and the later steps of the session use them. Inside
`sas_proc_step()` the call is not run as written, and it takes no
`.settings`.

Not implemented, so they stop with an "unsupported" error: the FMTLIB
listing, a library other than WORK, CNTLIN= and CNTLOUT=, the SELECT and
EXCLUDE statements (an unknown argument), and the format options other
than DEFAULT= (MULTILABEL, NOTSORTED, MIN=, MAX=, FUZZ=, JUST, UPCASE).

## See also

`sas_settings()` to give the catalog to a procedure, `sas_proc_step()`
for the step in a session.

## Examples

``` r
fmts <- sas_proc_format(
  value = "agegrp low -< 18 = 'Child' 18 -< 65 = 'Adult' 65 - high = 'Senior'",
  value = "$sexf 'F' = 'Female' 'M' = 'Male'"
)
fmts
#> <sasonr format catalog: 2 formats>
#>   AGEGRP  VALUE    numeric    3 ranges
#>   $SEXF   VALUE    character  2 ranges
# the catalog in the settings of a procedure
pts <- data.frame(sex = c("F", "M"), age = c(12, 40))
pts |>
  sas_proc_print(
    options = sas_print_options(noobs = TRUE),
    format = c(sex = "$sexf.", age = "agegrp."),
    .settings = sas_settings(formats = fmts)
  )
#> 
#> ── Log ──
#> 
#> No ERRORs or WARNINGs
#> 
#> ── Listing ──
#> 
#> The sasonr System
#> 
#>  sex       age
#> 
#> Female    Child
#> Male      Adult
# the step in a session
s <- sas_session()
s |> sas_proc_step(sas_proc_format(value = "yn 1 = 'Yes' 0 = 'No'"))
invisible(sas_run("data a; length t $ 3; t = put(1, yn.); run;", session = s))
sas_work(s)$a
#> # A tibble: 1 × 1
#>   t    
#>   <chr>
#> 1 Yes  
sas_session_close(s)
```
