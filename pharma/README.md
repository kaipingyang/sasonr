# Clinical examples: ADaM from SDTM, and tables

This folder holds SAS programs run with sasonr, in three folders:

| Folder | Content |
|---|---|
| `sdtm/` | SDTM data sets (none yet) |
| `adam/` | ADaM data sets built from SDTM, each compared column by column with a reference data set published by the pharmaverse project |
| `tfl/` | Tables, listings and figures that read the ADaM reference data sets; their numbers are checked against an analysis results data set computed with cards, and the same tables are built with the pharmaverse table packages |

Each example has its own subfolder.

The examples show how sasonr runs the kind of program a clinical programmer
writes: DATA steps, PROC SORT, MERGE with BY, PROC SQL, hash objects and
the macro language.

The folder is not part of the R package (it is listed in `.Rbuildignore`).
No data are stored in the repository: `setup_data.R` writes the input and
the reference data sets from the R packages that publish them as SAS data
sets (`.sas7bdat` files), and the programs read them with LIBNAME
statements, the way a clinical program reads the data of a study.

## Sources

| Role | Repository | Data sets | Version | Licence |
|---|---|---|---|---|
| SDTM input | [pharmaverse/pharmaversesdtm](https://github.com/pharmaverse/pharmaversesdtm) | `dm`, `ds`, `ex`, `ae`, `lb` | 1.6.0 | Apache License 2.0 |
| Reference, and input of `tfl/` | [pharmaverse/pharmaverseadam](https://github.com/pharmaverse/pharmaverseadam) | `adsl`, `adae`, `adlb` | 1.4.0 | Apache License 2.0 |
| Derivation rules | [pharmaverse/admiral](https://github.com/pharmaverse/admiral) | templates `ad_adsl.R`, `ad_adae.R`, `ad_adlb.R`; NCI-CTCAE v4 grading criteria | 1.5.0 | Apache License 2.0 |

The table examples in `tfl/` also use these R packages (they are needed
only for the examples, not by sasonr):

| Role | Package | Version | Licence |
|---|---|---|---|
| Reference counts (analysis results data set) | [cards](https://github.com/insightsengineering/cards) | 0.9.0 | Apache License 2.0 |
| Table, TLG Catalog layout | [tern](https://github.com/insightsengineering/tern), [rtables](https://github.com/insightsengineering/rtables) | 0.9.13, 0.6.17 | Apache License 2.0 |
| Table | [gtsummary](https://github.com/ddsjoberg/gtsummary) | 2.7.0 | MIT |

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
| `tfl/t_ae_soc_pt/` | Table: subjects with treatment-emergent adverse events by system organ class and preferred term | `t_ae_soc_pt.sas` | `compare.R`; the same table with tern and gtsummary: `reference_tables.R` |

## Running an example

Install the packages:

```r
install.packages(c("haven", "pharmaversesdtm", "pharmaverseadam"))
# for the table examples
install.packages(c("cards", "tidyr", "tern", "rtables", "gtsummary", "gt", "r2rtf"))
```

### The data sets

`setup_data.R` writes the data sets into `pharma/data` (the folder is
listed in `.gitignore`):

| Folder | Library in the programs | Data sets | Written by |
|---|---|---|---|
| `pharma/data/sdtm` | `SDTM` (read only) | `dm`, `ds`, `ex`, `ae`, `lb` from pharmaversesdtm | `setup_data.R` |
| `pharma/data/adam` | `ADAM` | `adsl`, `adae`, `adlb` | the programs in `adam/` |
| `pharma/data/adamref` | `ADAM` in `tfl/` (read only) | `adsl`, `adae`, `adlb` from pharmaverseadam | `setup_data.R` |

Dates are written with the format `DATE9.` and datetimes with
`DATETIME19.`; character variables keep the length of their longest
value, and every variable keeps its label.

### In the IDE

1. Run the setup once, from the root of the repository:

   ```r
   source("pharma/setup_data.R")
   pharma_setup_data()
   ```

   It prints the folder it wrote to. `pharma_setup_data("/another/folder")`
   writes elsewhere.

2. Each program starts with the folders of its libraries in macro
   variables, with defaults relative to the working directory (the root
   of the repository):

   | Macro variable | Default | Programs |
   |---|---|---|
   | `SDTMDIR` | `pharma/data/sdtm` | `adam/` |
   | `ADAMDIR` | `pharma/data/adam` | `adam/` |
   | `ADAMREFDIR` | `pharma/data/adamref` | `tfl/` |

   A default is used only when the macro variable does not exist yet. With
   the data in another folder, submit the `%let` statements first, in the
   same session, for example:

   ```sas
   %let sdtmdir = /another/folder/sdtm;
   %let adamdir = /another/folder/adam;
   ```

3. Open the `.sas` file and submit it (Addins: "Submit SAS file"). Run
   `adam/adsl/adsl.sas` before `adam/adae/adae.sas` and
   `adam/adlb/adlb.sas`: they read `ADAM.ADSL`.

### From the command line

The scripts run the setup and then the programs as files, the same way:

```sh
Rscript pharma/adam/adsl/compare.R
Rscript pharma/adam/adae/compare.R
Rscript pharma/adam/adlb/compare.R
Rscript pharma/tfl/t_ae_soc_pt/compare.R
Rscript pharma/tfl/t_ae_soc_pt/reference_tables.R
```

`compare.R` runs the program (`adam/adae/compare.R` and
`adam/adlb/compare.R` run `adsl.sas` first), reads the data set it wrote to
`pharma/data/adam`, and compares it with the reference:

- rows matched on the keys of the reference (`USUBJID` for ADSL;
  `STUDYID`, `USUBJID` and `AESEQ` for ADAE; `STUDYID`, `USUBJID` and
  `ASEQ` for ADLB);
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
pharmaverseadam (library `ADAM`, folder `pharma/data/adamref`) and uses the
usual steps of a table program:

- the big N of each column in macro variables, with PROC SQL `INTO`;
- subject counts with PROC SQL (`COUNT(DISTINCT USUBJID)`) and PROC FREQ;
- the cells as `n (xx.x)`, made wide with PROC TRANSPOSE;
- PROC REPORT for the listing, with titles and footnotes.

`tfl/t_ae_soc_pt/compare.R` checks the numbers only:

- the big N of each column (the macro variables `N1`-`N4`);
- for every line and column of the table (data set `WORK.FINAL`, before
  PROC REPORT), the count n, the percentage and the text of the cell.

The reference is computed independently from the same two data sets with
the cards package (`cards_reference.R`): `ard_stack_hierarchical()`
returns an analysis results data set (ARD) with the big N of each column
and, for the any-event line, each system organ class and each preferred
term within its class, the number of subjects n and the percentage. The
program's own rule is then applied to the reference: n in 3 columns, the
percentage rounded half away from zero to one decimal in 5 columns, so
`  6 (  6.3)`; a zero count is `  0`. The script reports the number of
cells whose n, percentage or text differ. The layout of the listing is not
compared; the script prints it for reading.

### The same table with tern and gtsummary

`tfl/t_ae_soc_pt/reference_tables.R` builds the table the pharmaverse way
from the same data sets and writes it to `tfl/t_ae_soc_pt/output/`:

| File | Package | Layout |
|---|---|---|
| `t_ae_soc_pt_tern.txt`, `t_ae_soc_pt_tern.rtf` | tern + rtables | AET02 of the TLG Catalog |
| `t_ae_soc_pt_gtsummary.html`, `t_ae_soc_pt_gtsummary.rtf` | gtsummary | `tbl_hierarchical()` |

Read them next to `t_ae_soc_pt.lst` and `t_ae_soc_pt.rtf`. The lines are
in alphabetical order in all of them (the TLG Catalog sorts AET02 by
decreasing frequency; that step is left out). The tables differ in form:

| | SAS program | tern (AET02) | gtsummary |
|---|---|---|---|
| Cell | `n (xx.x)` | `xx (xx.x%)` | `n (x.x%)` |
| Zero count | `  0` | `0` | `0 (0.0%)` |
| Extra lines | | number of events, overall and per class | |

The script also checks every cell of both tables against the cards
reference. The counts are the same. One percentage differs in the tern
table: 6 of 96 subjects is exactly 6.25 %, which tern shows as `6.2%`
(by default rtables rounds as the IEC 60559 standard does, half to even)
and the program as `6.3` (half away from zero). With
`basic_table(round_type = "sas")` and a format string for the
preferred-term rows (the default format of `count_occurrences()` is a
function that rounds on its own) the tern table rounds half away from zero
as well; the script reports that variant too. gtsummary rounds half away
from zero.

### Output

`tfl/t_ae_soc_pt/make_output.R` writes what sasonr produces for the table
into `tfl/t_ae_soc_pt/output/`: the listing `t_ae_soc_pt.lst`, and the
table in ODS RTF (`t_ae_soc_pt.rtf`) when the program can write it.

```sh
Rscript pharma/tfl/t_ae_soc_pt/make_output.R
```

The output comes from `t_ae_soc_pt.sas` itself, run between `ODS RTF
FILE=` and `ODS RTF CLOSE`. The table is wider than the page in ODS RTF:
its first column (system organ class and preferred term) is narrowed and
its text wraps in the narrower cells.
