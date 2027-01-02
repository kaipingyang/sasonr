# Structured PROC REPORT statements

Builders for the statements passed to `sas_proc_report()`: COLUMN,
DEFINE, BREAK, RBREAK and COMPUTE.

## Usage

``` r
sas_report_column(...)

sas_report_define(
  item,
  usage = NULL,
  stat = NULL,
  heading = NULL,
  format = NULL,
  width = NULL,
  order = NULL,
  spacing = NULL,
  noprint = FALSE,
  flow = FALSE,
  center = FALSE,
  left = FALSE,
  right = FALSE,
  descending = FALSE,
  missing = FALSE
)

sas_report_break(
  where,
  var,
  summarize = FALSE,
  ol = FALSE,
  ul = FALSE,
  dol = FALSE,
  dul = FALSE,
  skip = FALSE,
  suppress = FALSE,
  page = FALSE
)

sas_report_rbreak(
  where,
  summarize = FALSE,
  ol = FALSE,
  ul = FALSE,
  dol = FALSE,
  dul = FALSE,
  skip = FALSE,
  suppress = FALSE
)

sas_report_line(text, at = NULL)

sas_report_compute(where, target = NULL, lines)
```

## Arguments

  - ...:
    
    Report item names (COLUMN), or the parts of a COMPUTE block.

  - item:
    
    The report item of a DEFINE.

  - usage:
    
    `"display"`, `"order"`, `"group"` or `"analysis"`.

  - stat:
    
    An analysis statistic (e.g. `"sum"`).

  - heading:
    
    The column heading.

  - format, width, order, spacing:
    
    Format, width and order options.

  - noprint, flow, center, left, right, descending, missing, summarize,
    ol, ul, dol, dul, skip, suppress, page:
    
    Statement flags.

  - where:
    
    `"before"` or `"after"`.

  - var:
    
    The BREAK variable.

  - text:
    
    The line text.

  - at:
    
    Optional line position.

  - target:
    
    The COMPUTE target (`NULL`, `"_page_"` or a report item).

  - lines:
    
    The LINE statements of a COMPUTE block.

## Value

A `sas_report_stmt` (also a `sas_stmt_text`).
