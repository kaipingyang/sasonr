# The output of the HTML destination

On a result, `sas_ods_html()` gives the procedure output of the result
as an HTML document: one table per ODS table, under the titles, the
procedure title and the BY lines. Tables go to the HTML destination
while it is open: it is open when a program starts, `ODS HTML CLOSE;`
closes it and `ODS HTML;` opens it again.

## Usage

``` r
sas_ods_html(x, file = NULL)
```

## Arguments

  - x:
    
    A result of `sas_run()`, of a procedure (`sas_proc_means()`), an ODS
    table of a program result (`res$ods`), or a session
    (`sas_session()`).

  - file:
    
    `NULL`, or a path: the document is written there.

## Value

The document as one string (invisibly when `file` is given).

## Details

On a session it gives what the HTML destination opened by
`sas_ods_open(s, "html", file = )` (`ODS HTML FILE=`) received so far,
before `sas_ods_close()` writes its file; with no such destination open
it is an error.

The style sheet is `system.file("css", "sasonr.css", package =
"sasonr")`; the document embeds it.

## Examples

``` r
res <- sas_run(
  "
data a;
  input grp $ x;
  datalines;
a 1
a 2
b 4
;
run;
proc means data=a;
  class grp;
  var x;
run;
"
)
doc <- sas_ods_html(res)
substr(doc, 1, 60)
#> [1] "<!DOCTYPE html>\n<html>\n<head>\n<meta charset=\"utf-8\">\n<title>"
```
