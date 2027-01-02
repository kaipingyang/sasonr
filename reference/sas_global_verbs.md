# Set system options, titles, footnotes and librefs in a session

The global statements OPTIONS, TITLE, FOOTNOTE and LIBNAME as R calls.
Each takes a session from `sas_session()`, changes it as the statement
does in `sas_run()`, and returns the session invisibly.

## Usage

``` r
sas_options(session, ..., .sas_src = NULL)

sas_title(
  session,
  text = NULL,
  n = 1L,
  .resolve = TRUE,
  .sas_src = NULL,
  .echo = TRUE
)

sas_footnote(
  session,
  text = NULL,
  n = 1L,
  .resolve = TRUE,
  .sas_src = NULL,
  .echo = TRUE
)

sas_libname(
  session,
  libref,
  path,
  engine = NULL,
  access = NULL,
  .sas_src = NULL
)
```

## Arguments

  - session:
    
    A session from `sas_session()`.

  - ...:
    
    System options as `name = value` (full lower-case SAS names).

  - .sas\_src:
    
    The SAS text of the statement in the program (from a translated
    script): it gives the source echo of the log.

  - text:
    
    The title or footnote text: a string, or a named character vector
    (names `left`, `right`, `center`; `""` for no justification). `NULL`
    clears the line.

  - n:
    
    The line number, 1 to 10.

  - .resolve:
    
    Whether macro references in `text` are resolved.

  - .echo:
    
    Whether the statement is echoed to the log.

  - libref, path:
    
    The libref and the directory (or transport file).

  - engine:
    
    `NULL` (the default engine) or `"xport"`, `"base"`, `"v9"`.

  - access:
    
    `NULL` or `"readonly"`.

## Value

`session`, invisibly.

## Details

  - `sas_options()` takes the system options by their full lower-case
    SAS names. An option that is on or off takes `TRUE` or `FALSE`
    (`FALSE` is the `NO` form: `center = FALSE` is NOCENTER). An option
    with a value takes a number or a string (`linesize = 100`, `missing
    = "-"`, `orientation = "landscape"`, `linesize = "max"`).

  - `sas_title()` and `sas_footnote()` set line `n` (1 to 10) to `text`;
    without `text` they clear line `n` and the lines after it. A named
    vector gives the justification of each piece (`c(left = "A", right =
    "B")` is `J=LEFT "A" J=RIGHT "B"`). Macro references in `text` are
    resolved when the call runs, as in a double-quoted SAS string;
    `.resolve = FALSE` keeps the text as written (a single-quoted
    string).

  - `sas_libname()` assigns libref `libref` to directory `path`; `engine
    = "xport"` reads a transport file, `access = "readonly"` protects
    the library.

## Examples

``` r
s <- sas_session()
s |> sas_options(center = FALSE, linesize = 100)
s |> sas_title("Demographics", n = 2)
s |> sas_footnote(c(left = "Program: adsl.sas", right = "Page 1"))
sas_session_close(s)
```
