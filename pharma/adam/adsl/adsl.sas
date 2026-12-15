/*----------------------------------------------------------------------------
  Program : adsl.sas
  Purpose : Subject-Level Analysis Data Set (ADSL) from the SDTM domains
            DM, DS, EX, AE and LB of the CDISC pilot study (CDISCPILOT01).
  Input   : SDTM.DM, SDTM.DS, SDTM.EX, SDTM.AE, SDTM.LB
  Output  : ADAM.ADSL
  Notes   : The derivations follow those of the ADSL reference data
            set published by pharmaverse/pharmaverseadam (data set adsl,
            version 1.4.0, Apache License 2.0), which follow the ADSL
            template ad_adsl.R of pharmaverse/admiral (Apache License 2.0).
----------------------------------------------------------------------------*/

/*----------------------------------------------------------------------------
  Libraries
    SDTMDIR  folder of the SDTM data sets (read only)
    ADAMDIR  folder the ADaM data sets are written to and read from
  pharma/setup_data.R writes the SDTM data sets as .sas7bdat files into
  pharma/data/sdtm. The default folders are relative to the working
  directory, the root of the sasonr repository. To use other folders,
  set the macro variables before the program runs (for example
  %let sdtmdir = /study/data/sdtm; in the same session) or change the
  defaults below.
----------------------------------------------------------------------------*/
%if %symexist(sdtmdir) = 0 %then %do;
  %let sdtmdir = pharma/data/sdtm;
%end;
%if %symexist(adamdir) = 0 %then %do;
  %let adamdir = pharma/data/adam;
%end;

libname sdtm "&sdtmdir" access=readonly;
libname adam "&adamdir";

/*----------------------------------------------------------------------------
  Utility macros
----------------------------------------------------------------------------*/

/* %dtc2dt: ISO 8601 date (YYYY-MM-DD, YYYY-MM or YYYY) to a SAS date.
     DTC=    character variable with the ISO 8601 date (or datetime)
     DT=     numeric variable that receives the date
     IMPUTE= NONE  : partial dates stay missing
             FIRST : a missing day (month) is imputed with the first one
     FLAG=   optional imputation flag variable: D (day) or M (month)
   The generated code starts with IF, so it may follow an ELSE. */
%macro dtc2dt(dtc=, dt=, impute=NONE, flag=);
  if length(&dtc) >= 10 then &dt = input(substr(&dtc, 1, 10), yymmdd10.);
  %if %upcase(&impute) = FIRST %then %do;
  else if length(&dtc) = 7 then do;
    &dt = input(cats(&dtc, '-01'), yymmdd10.);
    %if %length(&flag) %then &flag = 'D';;
  end;
  else if length(&dtc) = 4 then do;
    &dt = input(cats(&dtc, '-01-01'), yymmdd10.);
    %if %length(&flag) %then &flag = 'M';;
  end;
  %end;
%mend dtc2dt;

/* %dtc2dtm: ISO 8601 datetime to a SAS datetime, for complete dates only.
     DTC=  character variable with the ISO 8601 datetime
     DTM=  numeric variable that receives the datetime
     TMF=  time imputation flag variable: H (hour) or M (minute); seconds
           are not collected, so their imputation is not flagged
     TIME= FIRST : missing time parts are imputed with 00
           LAST  : missing time parts are imputed with 23:59:59 */
%macro dtc2dtm(dtc=, dtm=, tmf=, time=FIRST);
  %local hh mi ss;
  %if %upcase(&time) = LAST %then %do;
    %let hh = 23;
    %let mi = 59;
    %let ss = 59;
  %end;
  %else %do;
    %let hh = 0;
    %let mi = 0;
    %let ss = 0;
  %end;
  if length(&dtc) >= 10 then do;
    _date = input(substr(&dtc, 1, 10), yymmdd10.);
    if length(&dtc) >= 19 then _time = input(substr(&dtc, 12, 8), time8.);
    else if length(&dtc) = 16 then _time = input(substr(&dtc, 12, 5), time5.) + &ss;
    else if length(&dtc) = 13 then do;
      _time = hms(input(substr(&dtc, 12, 2), 2.), &mi, &ss);
      &tmf = 'M';
    end;
    else do;
      _time = hms(&hh, &mi, &ss);
      &tmf = 'H';
    end;
    if not missing(_date) then &dtm = dhms(_date, 0, 0, _time);
    else &tmf = ' ';
  end;
  drop _date _time;
%mend dtc2dtm;

/* Exposure records that count as treatment: a positive dose, or a zero
   dose of placebo */
%let trtcond = (exdose > 0 or (exdose = 0 and index(extrt, 'PLACEBO') > 0));

/*----------------------------------------------------------------------------
  Treatment start and end (first and last exposure)
----------------------------------------------------------------------------*/
data ex_ext;
  set sdtm.ex;
  length exsttmf exentmf $1;
  %dtc2dtm(dtc=exstdtc, dtm=exstdtm, tmf=exsttmf, time=FIRST)
  %dtc2dtm(dtc=exendtc, dtm=exendtm, tmf=exentmf, time=LAST)
  format exstdtm exendtm datetime20.;
run;

proc sort data=ex_ext out=ex_start;
  where &trtcond and not missing(exstdtm);
  by studyid usubjid exstdtm exseq;
run;

data ex_start;
  set ex_start;
  by studyid usubjid;
  if first.usubjid;
  keep studyid usubjid exstdtm exsttmf;
  rename exstdtm = trtsdtm exsttmf = trtstmf;
run;

proc sort data=ex_ext out=ex_end;
  where &trtcond and not missing(exendtm);
  by studyid usubjid exendtm exseq;
run;

data ex_end;
  set ex_end;
  by studyid usubjid;
  if last.usubjid;
  keep studyid usubjid exendtm exentmf;
  rename exendtm = trtedtm exentmf = trtetmf;
run;

/*----------------------------------------------------------------------------
  Disposition dates and end-of-study status
----------------------------------------------------------------------------*/
data ds_ext;
  set sdtm.ds;
  %dtc2dt(dtc=dsstdtc, dt=dsstdt)
  format dsstdt date9.;
run;

proc sql;
  create table ds_dates as
    select studyid, usubjid,
           max(case when dscat = 'DISPOSITION EVENT' and dsdecod = 'SCREEN FAILURE'
                    then dsstdt else . end) as scrfdt format=date9.,
           max(case when dscat = 'DISPOSITION EVENT' and dsdecod ne 'SCREEN FAILURE'
                    then dsstdt else . end) as eosdt format=date9.,
           max(case when dscat = 'OTHER EVENT' and dsdecod = 'FINAL RETRIEVAL VISIT'
                    then dsstdt else . end) as frvdt format=date9.,
           max(case when dsdecod = 'RANDOMIZED' then dsstdt else . end)
             as randdt format=date9.
      from ds_ext
      group by studyid, usubjid
      order by studyid, usubjid;
quit;

data ds_eos;
  set ds_ext;
  where dscat = 'DISPOSITION EVENT';
  length eosstt $12;
  if dsdecod = 'COMPLETED' then eosstt = 'COMPLETED';
  else if dsdecod = 'SCREEN FAILURE' then eosstt = ' ';
  else if not missing(dsdecod) then eosstt = 'DISCONTINUED';
  keep studyid usubjid eosstt;
run;

proc sort data=ds_eos;
  by studyid usubjid;
run;

/*----------------------------------------------------------------------------
  Cause of death: a fatal adverse event first, then a death disposition
----------------------------------------------------------------------------*/
data dth_src;
  length dthcaus $200 dthdom $2;
  set sdtm.ae(in=in_ae where=(aeout = 'FATAL'))
      sdtm.ds(in=in_ds where=(dsdecod = 'DEATH' and index(dsterm, 'DEATH DUE TO') > 0));
  if in_ae then do;
    dthcaus = aedecod;
    evnr = 1;
  end;
  else do;
    dthcaus = dsterm;
    evnr = 2;
  end;
  dthdom = domain;
  keep studyid usubjid dthcaus dthdom evnr;
run;

proc sort data=dth_src;
  by studyid usubjid evnr;
run;

data dth_src;
  set dth_src;
  by studyid usubjid;
  if first.usubjid;
  drop evnr;
run;

/*----------------------------------------------------------------------------
  Subject level: DM + treatment + disposition + death
----------------------------------------------------------------------------*/
proc sort data=sdtm.dm out=dm_s;
  by studyid usubjid;
run;

data adsl1;
  merge dm_s(in=in_dm drop=domain)
        ex_start ex_end ds_dates
        ds_eos(in=in_eos)
        dth_src;
  by studyid usubjid;
  if in_dm;

  /* Safety population: subjects with at least one treatment record (EX_EXT
     holds every EX record) */
  if _n_ = 1 then do;
    declare hash saf(dataset: "ex_ext(keep=usubjid exdose extrt where=(&trtcond))");
    saf.definekey('usubjid');
    saf.definedone();
  end;

  length trt01p trt01a $40 saffl $1 dthdtf $1;
  trt01p = arm;
  trt01a = actarm;

  /* Age in completed years at the reference start date; DM AGE is kept
     when the birth date is not complete */
  %dtc2dt(dtc=brthdtc, dt=_brthdt)
  %dtc2dt(dtc=rfstdtc, dt=_rfstdt)
  if nmiss(_brthdt, _rfstdt) = 0 then age = floor(yrdif(_brthdt, _rfstdt, 'AGE'));

  trtsdt = datepart(trtsdtm);
  trtedt = datepart(trtedtm);
  if nmiss(trtsdt, trtedt) = 0 then do;
    trtdurd = trtedt - trtsdt;
    if trtdurd >= 0 then trtdurd = trtdurd + 1;
  end;

  if not in_eos then eosstt = 'ONGOING';

  /* death date, a partial date imputed with the first day (month) */
  %dtc2dt(dtc=dthdtc, dt=dthdt, impute=FIRST, flag=dthdtf)

  if nmiss(dthdt, trtsdt) = 0 then do;
    dthady = dthdt - trtsdt;
    if dthady >= 0 then dthady = dthady + 1;
  end;
  if nmiss(dthdt, trtedt) = 0 then lddtheld = dthdt - trtedt;

  saffl = ifc(saf.check() = 0, 'Y', 'N');

  drop _brthdt _rfstdt;
  format trtsdt trtedt dthdt date9.;
run;

/*----------------------------------------------------------------------------
  Last known alive date: latest of AE start/end, LB collection (partial dates
  imputed with the first day/month) and the last treatment date
----------------------------------------------------------------------------*/
data alive;
  set sdtm.ae(keep=studyid usubjid aestdtc rename=(aestdtc=dtc))
      sdtm.ae(keep=studyid usubjid aeendtc rename=(aeendtc=dtc))
      sdtm.lb(keep=studyid usubjid lbdtc rename=(lbdtc=dtc))
      adsl1(keep=studyid usubjid trtedt where=(not missing(trtedt)));
  if not missing(trtedt) then alvdt = trtedt;
  else %dtc2dt(dtc=dtc, dt=alvdt, impute=FIRST)
  if not missing(alvdt);
  keep studyid usubjid alvdt;
run;

proc sql;
  create table lstalv as
    select studyid, usubjid, max(alvdt) as lstalvdt format=date9.
      from alive
      group by studyid, usubjid
      order by studyid, usubjid;
quit;

/*----------------------------------------------------------------------------
  Groupings and final variable order
----------------------------------------------------------------------------*/
data adsl2;
  merge adsl1(in=in_adsl) lstalv;
  by studyid usubjid;
  if in_adsl;

  length racegr1 $9 agegr1 $7 region1 $7 lddthgr1 $5 dth30fl dtha30fl dthb30fl $1
    dthcgr1 $20;

  if race = 'WHITE' then racegr1 = 'White';
  else if not missing(race) then racegr1 = 'Non-white';

  if missing(age) then agegr1 = ' ';
  else if age < 18 then agegr1 = '<18';
  else if age <= 64 then agegr1 = '18-64';
  else agegr1 = '>64';

  if country in ('CAN', 'USA') then region1 = 'NA';
  else if not missing(country) then region1 = 'RoW';

  /* a grouping without a value is 'Missing' */
  array grp{*} racegr1 agegr1 region1;
  do _i = 1 to dim(grp);
    if missing(grp{_i}) then grp{_i} = 'Missing';
  end;
  drop _i;

  if not missing(lddtheld) then do;
    if lddtheld <= 30 then lddthgr1 = '<= 30';
    else lddthgr1 = '> 30';
  end;
  if lddthgr1 = '<= 30' then dth30fl = 'Y';
  if lddthgr1 = '> 30' then dtha30fl = 'Y';
  if nmiss(dthdt, trtsdt) = 0 then do;
    if dthdt <= trtsdt + 30 then dthb30fl = 'Y';
  end;

  if missing(dthdom) then dthcgr1 = ' ';
  else if dthdom = 'AE' then dthcgr1 = 'ADVERSE EVENT';
  else if prxmatch('/(PROGRESSIVE DISEASE|DISEASE RELAPSE)/', dthcaus) then
    dthcgr1 = 'PROGRESSIVE DISEASE';
  else dthcgr1 = 'OTHER';
run;

data adam.adsl;
  retain studyid usubjid subjid siteid country rfstdtc rfendtc rfxstdtc rfxendtc
    rfpendtc scrfdt frvdt dthdtc dthady dthfl lddtheld lddthgr1 dth30fl dtha30fl
    dthdom dthb30fl region1 dmdtc dmdy age ageu agegr1 sex race racegr1 ethnic
    saffl arm armcd actarm actarmcd trt01p trt01a trtsdt trtsdtm trtstmf trtedt
    trtedtm trtetmf eosstt eosdt rficdtc randdt lstalvdt trtdurd dthdt dthdtf
    dthcaus dthcgr1 brthdtc armnrs actarmud;
  set adsl2;
  keep studyid--actarmud;
  label
    scrfdt = 'Screen Failure Date'
    frvdt = 'Final Retrieval Visit Date'
    dthady = 'Relative Day of Death'
    lddtheld = 'Elapsed Days from Last Dose to Death'
    lddthgr1 = 'Last Dose to Death - Days Elapsed Grp 1'
    dth30fl = 'Death Within 30 Days of Last Trt Flag'
    dtha30fl = 'Death After 30 Days from Last Trt Flag'
    dthdom = 'Domain for Date of Death Collection'
    dthb30fl = 'Death Within 30 Days of First Trt Flag'
    region1 = 'Geographic Region 1'
    agegr1 = 'Pooled Age Group 1'
    racegr1 = 'Pooled Race Group 1'
    saffl = 'Safety Population Flag'
    trt01p = 'Planned Treatment for Period 01'
    trt01a = 'Actual Treatment for Period 01'
    trtsdt = 'Date of First Exposure to Treatment'
    trtsdtm = 'Datetime of First Exposure to Treatment'
    trtstmf = 'Time of First Exposure Imput. Flag'
    trtedt = 'Date of Last Exposure to Treatment'
    trtedtm = 'Datetime of Last Exposure to Treatment'
    trtetmf = 'Time of Last Exposure Imput. Flag'
    eosstt = 'End of Study Status'
    eosdt = 'End of Study Date'
    randdt = 'Date of Randomization'
    lstalvdt = 'Date Last Known Alive'
    trtdurd = 'Total Treatment Duration (Days)'
    dthdt = 'Date of Death'
    dthdtf = 'Date of Death Imputation Flag'
    dthcaus = 'Cause of Death'
    dthcgr1 = 'Cause of Death Reason 1';
run;
