/*----------------------------------------------------------------------------
  Program : t_ae_soc_pt.sas
  Purpose : Table: subjects with treatment-emergent adverse events by
            system organ class and preferred term, by actual treatment,
            n (%), safety population.
  Input   : ADAM.ADSL, ADAM.ADAE (the reference data sets adsl and adae
            published by pharmaverse/pharmaverseadam, version 1.4.0,
            Apache License 2.0)
  Output  : WORK.FINAL (one row per table line), the report listing
----------------------------------------------------------------------------*/

/*----------------------------------------------------------------------------
  Library
    ADAMREFDIR  folder of the ADaM reference data sets (read only)
  pharma/setup_data.R writes the ADSL and ADAE reference data sets as
  .sas7bdat files into pharma/data/adamref. The default folder is relative
  to the working directory, the root of the sasonr repository. To use
  another folder, set the macro variable before the program runs (for
  example %let adamrefdir = /study/data/adam; in the same session) or
  change the default below.
----------------------------------------------------------------------------*/
%if %symexist(adamrefdir) = 0 %then %do;
  %let adamrefdir = pharma/data/adamref;
%end;

libname adam "&adamrefdir" access=readonly;

options nocenter ls=132 ps=60 missing=' ';

title1 "Table 14.3.1.1";
title2 "Subjects with Treatment-Emergent Adverse Events by System Organ Class and Preferred Term";
title3 "Safety Population";
footnote1 "N = number of subjects in the safety population; n = number of subjects with at least one event.";
footnote2 "A subject is counted once per system organ class and once per preferred term.";

/*----------------------------------------------------------------------------
  Treatment columns: 1 Placebo, 2 Xanomeline Low Dose, 3 Xanomeline High
  Dose, 4 Total
----------------------------------------------------------------------------*/
%let ntrt = 4;

data saf;
  set adam.adsl;
  where saffl = 'Y';
  length trtn 8;
  if trt01a = 'Placebo' then trtn = 1;
  else if trt01a = 'Xanomeline Low Dose' then trtn = 2;
  else if trt01a = 'Xanomeline High Dose' then trtn = 3;
  output;
  trtn = 4;
  output;
  keep usubjid trtn;
run;

/* Big N per column */
proc sql noprint;
  select count(distinct usubjid) into :n1 - :n4
    from saf
    group by trtn
    order by trtn;
quit;

%put NOTE: Big N: &n1 &n2 &n3 &n4;

/* Treatment-emergent events of subjects in the safety population */
proc sql;
  create table teae as
    select distinct a.usubjid, s.trtn, a.aebodsys, a.aedecod
      from adam.adae as a inner join saf as s
        on a.usubjid = s.usubjid
      where a.trtemfl = 'Y'
      order by a.usubjid, s.trtn, a.aebodsys, a.aedecod;
quit;

/*----------------------------------------------------------------------------
  Counts of subjects
----------------------------------------------------------------------------*/

/* Any event: one record per subject and column, counted with PROC FREQ */
proc sort data=teae out=anyae nodupkey;
  by usubjid trtn;
run;

proc freq data=anyae noprint;
  tables trtn / out=cnt_any(drop=percent);
run;

/* System organ class */
proc sql;
  create table cnt_soc as
    select trtn, aebodsys, count(distinct usubjid) as count
      from teae
      group by trtn, aebodsys;

  /* Preferred term within system organ class */
  create table cnt_pt as
    select trtn, aebodsys, aedecod, count(distinct usubjid) as count
      from teae
      group by trtn, aebodsys, aedecod;
quit;

/* Stack the three levels; ORD1/ORD2 sort the lines of the table */
data counts;
  length aebodsys aedecod $200 label $200;
  set cnt_any (in=in_any)
      cnt_soc (in=in_soc)
      cnt_pt  (in=in_pt);
  if in_any then do;
    level = 0;
    label = 'Subjects with at least one TEAE';
  end;
  else if in_soc then do;
    level = 1;
    label = aebodsys;
  end;
  else do;
    level = 2;
    label = '  ' || aedecod;
  end;
run;

/* Percentages against the big N of the column */
data counts;
  set counts;
  array bign {&ntrt} _temporary_ (&n1 &n2 &n3 &n4);
  pct = count / bign{trtn} * 100;
  length cell $20;
  cell = put(count, 3.) || ' (' || put(pct, 5.1) || ')';
run;

proc sort data=counts;
  by level aebodsys aedecod label trtn;
run;

proc transpose data=counts out=wide(drop=_name_) prefix=col;
  by level aebodsys aedecod label;
  id trtn;
  var cell;
run;

/* Empty cells are zero counts */
data final;
  set wide;
  array c {*} $ col1 - col&ntrt;
  do i = 1 to dim(c);
    if c{i} = ' ' then c{i} = '  0';
  end;
  drop i;
run;

/* Order: any-event line first, then SOC alphabetically, PTs below their SOC */
proc sort data=final;
  by aebodsys level aedecod;
run;

data final;
  set final;
  by aebodsys level aedecod;
  if level = 0 then ord1 = 0;
  else if first.aebodsys then ord1 + 1;
  ord2 = level;
run;

proc sort data=final;
  by ord1 ord2 aedecod;
run;

/*----------------------------------------------------------------------------
  The report
----------------------------------------------------------------------------*/
proc report data=final nowd headline headskip split='|' missing;
  column ord1 ord2 label col1 col2 col3 col4;
  define ord1  / order noprint;
  define ord2  / order noprint;
  define label / display "System Organ Class|  Preferred Term" width=45 flow;
  define col1  / display "Placebo|(N=&n1)" width=14 center;
  define col2  / display "Xanomeline|Low Dose|(N=&n2)" width=14 center;
  define col3  / display "Xanomeline|High Dose|(N=&n3)" width=14 center;
  define col4  / display "Total|(N=&n4)" width=14 center;
  compute after ord1;
    line ' ';
  endcomp;
  compute before _page_;
    line @1 "Treatment-emergent: AE start on or after the first dose (TRTEMFL='Y').";
  endcomp;
run;
