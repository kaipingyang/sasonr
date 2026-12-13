# Clinical examples: ADaM from SDTM

This folder holds SAS programs that build ADaM data sets from SDTM data
sets, run with sasonr. Each program is compared with a reference data set
published by the pharmaverse project, column by column.

The examples show how sasonr runs the kind of program a clinical programmer
writes: DATA steps, PROC SORT, MERGE with BY, PROC SQL and the macro
language.

The folder is not part of the R package (it is listed in `.Rbuildignore`).
No data are stored here: the input and the reference data sets are read
from the R packages that publish them.

## Sources

| Role | Repository | Data sets | Version | Licence |
|---|---|---|---|---|
| SDTM input | [pharmaverse/pharmaversesdtm](https://github.com/pharmaverse/pharmaversesdtm) | `dm`, `ds`, `ex`, `ae`, `lb` | 1.6.0 | Apache License 2.0 |
| Reference | [pharmaverse/pharmaverseadam](https://github.com/pharmaverse/pharmaverseadam) | `adsl` | 1.4.0 | Apache License 2.0 |
| Derivation rules | [pharmaverse/admiral](https://github.com/pharmaverse/admiral) | template `ad_adsl.R` | 1.1.1 | Apache License 2.0 |

The SDTM data sets are those of the CDISC pilot study (CDISCPILOT01) as
published in pharmaversesdtm. The reference is the reference data set
published by pharmaverse/pharmaverseadam. The SAS programs follow the
derivation rules of the admiral templates; no admiral file is copied.

## Examples

| Folder | Data set | Program | Comparison |
|---|---|---|---|
| `adsl/` | ADSL, subject level | `adsl.sas` | `compare.R` |

## Running an example

Install the packages, then run the comparison from the root of the
repository:

```r
install.packages(c("pharmaversesdtm", "pharmaverseadam"))
```

```sh
Rscript pharma/adsl/compare.R
```

`compare.R` reads the SDTM data sets, passes them to `sas_run()` as WORK
data sets, and compares the resulting `ADSL` with the reference:

- rows matched on `USUBJID`;
- column names and order;
- for each column the type (character or numeric) and the values;
- variable labels.

Values are put on a common scale before the comparison: dates as days
since 1 January 1960, datetimes as seconds since 1 January 1960 00:00:00,
and a missing character value (`NA` in R) as a blank.
