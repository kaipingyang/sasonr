# Clinical examples: ADaM from SDTM, and tables

This folder holds SAS programs run with sasonr, in three folders:

| Folder | Content |
|---|---|
| `sdtm/` | SDTM data sets (none yet) |
| `adam/` | ADaM data sets built from SDTM, each compared column by column with a reference data set published by the pharmaverse project |
| `tfl/` | Tables, listings and figures that read the ADaM reference data sets; their numbers are checked against counts computed in R |

Each example has its own subfolder.

The examples show how sasonr runs the kind of program a clinical programmer
writes: DATA steps, PROC SORT, MERGE with BY, PROC SQL, hash objects and
the macro language.

The folder is not part of the R package (it is listed in `.Rbuildignore`).
No data are stored here: the input and the reference data sets are read
from the R packages that publish them.

## Sources

| Role | Repository | Data sets | Version | Licence |
|---|---|---|---|---|
| SDTM input | [pharmaverse/pharmaversesdtm](https://github.com/pharmaverse/pharmaversesdtm) | `dm`, `ds`, `ex`, `ae`, `lb` | 1.6.0 | Apache License 2.0 |
| Reference, and input of `tfl/` | [pharmaverse/pharmaverseadam](https://github.com/pharmaverse/pharmaverseadam) | `adsl`, `adae`, `adlb` | 1.4.0 | Apache License 2.0 |
| Derivation rules | [pharmaverse/admiral](https://github.com/pharmaverse/admiral) | templates `ad_adsl.R`, `ad_adae.R`, `ad_adlb.R`; NCI-CTCAE v4 grading criteria | 1.5.0 | Apache License 2.0 |

The SDTM data sets are those of the CDISC pilot study (CDISCPILOT01) as
published in pharmaversesdtm. The reference is the reference data set
published by pharmaverse/pharmaverseadam. The SAS programs follow the
derivation rules of the admiral templates; no admiral file is copied.

## Examples

| Folder | Data set | Program | Comparison |
|---|---|---|---|
| `adam/adsl/` | ADSL, subject level | `adsl.sas` | `compare.R` |
| `adam/adae/` | ADAE, adverse events (reads ADSL) | `adae.sas` | `compare.R` |
| `adam/adlb/` | ADLB, laboratory results (reads ADSL) | `adlb.sas` | `compare.R` |
| `tfl/t_ae_soc_pt/` | Table: subjects with treatment-emergent adverse events by system organ class and preferred term | `t_ae_soc_pt.sas`, `t_ae_soc_pt_fallback.sas` | `compare.R` |

## Running an example

Install the packages, then run the comparison from the root of the
repository:

```r
install.packages(c("pharmaversesdtm", "pharmaverseadam"))
```

```sh
Rscript pharma/adam/adsl/compare.R
Rscript pharma/adam/adae/compare.R
Rscript pharma/adam/adlb/compare.R
Rscript pharma/tfl/t_ae_soc_pt/compare.R
```

`compare.R` reads the SDTM data sets, passes them to `sas_run()` as WORK
data sets, and compares the resulting data set with the reference:

- rows matched on the keys of the reference (`USUBJID` for ADSL;
  `STUDYID`, `USUBJID` and `AESEQ` for ADAE; `STUDYID`, `USUBJID` and
  `ASEQ` for ADLB; `adam/adae/compare.R` and `adam/adlb/compare.R` run `adsl.sas`
  first, in the same session);
- column names and order;
- for each column the type (character or numeric) and the values;
- variable labels.

Values are put on a common scale before the comparison: dates as days
since 1 January 1960, datetimes as seconds since 1 January 1960 00:00:00,
and a missing character value (`NA` in R) as a blank.

## The table example

`tfl/t_ae_soc_pt/t_ae_soc_pt.sas` is the classic adverse event table: the number and
percentage of subjects with treatment-emergent adverse events, by system
organ class and preferred term, for each actual treatment and in total, in
the safety population. It reads the ADSL and ADAE reference data sets of
pharmaverseadam and uses the usual steps of a table program:

- the big N of each column in macro variables, with PROC SQL `INTO`;
- subject counts with PROC SQL (`COUNT(DISTINCT USUBJID)`) and PROC FREQ;
- the cells as `n (xx.x)`, made wide with PROC TRANSPOSE;
- PROC REPORT for the listing, with titles and footnotes.

Some features of its PROC REPORT step do not run in sasonr yet (`FLOW`,
`CENTER` on `DEFINE`, `COMPUTE` blocks). sasonr stops with a message that
names the feature. `tfl/t_ae_soc_pt/compare.R` then runs `t_ae_soc_pt_fallback.sas`:
the same table, with a PROC REPORT step written without those features.

`tfl/t_ae_soc_pt/compare.R` checks the numbers only:

- the big N of each column (the macro variables `N1`-`N4`);
- for every line and column of the table (data set `WORK.FINAL`, before
  PROC REPORT), the count n, the percentage and the text of the cell.

The expected values are computed in R with dplyr from the same two data
sets. No reference layout exists for this table, so the layout of the
listing is not compared; the script prints it for reading.

### Output

`tfl/t_ae_soc_pt/make_output.R` writes what sasonr produces for the table
into `tfl/t_ae_soc_pt/output/`: the listing `t_ae_soc_pt.lst`, and the
table in ODS RTF (`t_ae_soc_pt.rtf`) when the program can write it.

```sh
Rscript pharma/tfl/t_ae_soc_pt/make_output.R
```

For now the output comes from `t_ae_soc_pt_fallback.sas`, and only as a
listing:

- `t_ae_soc_pt.sas` stops on its log: the page headers of a log with
  these PROC SQL steps are not placed yet;
- the fallback table is wider than the page in ODS RTF with several
  columns to narrow, a form that stops with a message.
