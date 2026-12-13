/*----------------------------------------------------------------------------
  Program : adsl.sas
  Purpose : Subject-Level Analysis Data Set (ADSL) from the SDTM domains
            DM, DS, EX, AE and LB of the CDISC pilot study (CDISCPILOT01).
  Input   : WORK.DM, WORK.DS, WORK.EX, WORK.AE, WORK.LB
  Output  : WORK.ADSL
  Notes   : The derivations follow those of the ADSL reference data
            set published by pharmaverse/pharmaverseadam (data set adsl,
            version 1.4.0, Apache License 2.0), which follow the ADSL
            template ad_adsl.R of pharmaverse/admiral (Apache License 2.0).
----------------------------------------------------------------------------*/

/* Exposure records that count as treatment: a positive dose, or a zero
   dose of placebo */
%let trtcond = (exdose > 0 or (exdose = 0 and index(extrt, 'PLACEBO') > 0));

/*----------------------------------------------------------------------------
  Treatment start and end (first and last exposure)
----------------------------------------------------------------------------*/
data ex_ext;
  set ex;
  length exsttmf exentmf $1;
  /* exstdtc -> exstdtm: a missing time is imputed with 00:00:00;
     exsttmf is the highest imputed component (H, M or S) */
  if length(exstdtc) >= 10 then do;
    _date = input(substr(exstdtc, 1, 10), yymmdd10.);
    if length(exstdtc) >= 19 then _time = input(substr(exstdtc, 12, 8), time8.);
    else if length(exstdtc) = 16 then do;
      _time = input(substr(exstdtc, 12, 5), time5.) + 0;
      exsttmf = 'S';
    end;
    else if length(exstdtc) = 13 then do;
      _time = input(substr(exstdtc, 12, 2), 2.) * 3600 + 0 * 60 + 0;
      exsttmf = 'M';
    end;
    else do;
      _time = 0;
      exsttmf = 'H';
    end;
    if not missing(_date) then exstdtm = dhms(_date, 0, 0, _time);
    else exsttmf = ' ';
  end;
  /* exendtc -> exendtm: a missing time is imputed with 23:59:59;
     exentmf is the highest imputed component (H, M or S) */
  if length(exendtc) >= 10 then do;
    _date = input(substr(exendtc, 1, 10), yymmdd10.);
    if length(exendtc) >= 19 then _time = input(substr(exendtc, 12, 8), time8.);
    else if length(exendtc) = 16 then do;
      _time = input(substr(exendtc, 12, 5), time5.) + 59;
      exentmf = 'S';
    end;
    else if length(exendtc) = 13 then do;
      _time = input(substr(exendtc, 12, 2), 2.) * 3600 + 59 * 60 + 59;
      exentmf = 'M';
    end;
    else do;
      _time = hms(23, 59, 59);
      exentmf = 'H';
    end;
    if not missing(_date) then exendtm = dhms(_date, 0, 0, _time);
    else exentmf = ' ';
  end;
  drop _date _time;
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

/* Safety population: subjects with at least one treatment record */
proc sql;
  create table saf as
    select distinct studyid, usubjid
      from ex
      where &trtcond;
quit;

/*----------------------------------------------------------------------------
  Disposition dates and end-of-study status
----------------------------------------------------------------------------*/
data ds_ext;
  set ds;
  if length(dsstdtc) >= 10 then dsstdt = input(substr(dsstdtc, 1, 10), yymmdd10.);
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
  set ae(in=in_ae where=(aeout = 'FATAL'))
      ds(in=in_ds where=(dsdecod = 'DEATH' and index(dsterm, 'DEATH DUE TO') > 0));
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
proc sort data=dm out=dm_s;
  by studyid usubjid;
run;

proc sort data=saf;
  by studyid usubjid;
run;

data adsl1;
  merge dm_s(in=in_dm drop=domain)
        ex_start ex_end ds_dates
        ds_eos(in=in_eos)
        dth_src
        saf(in=in_saf);
  by studyid usubjid;
  if in_dm;

  length trt01p trt01a $40 saffl $1 dthdtf $1;
  trt01p = arm;
  trt01a = actarm;

  trtsdt = datepart(trtsdtm);
  trtedt = datepart(trtedtm);
  if nmiss(trtsdt, trtedt) = 0 then do;
    trtdurd = trtedt - trtsdt;
    if trtdurd >= 0 then trtdurd = trtdurd + 1;
  end;

  if not in_eos then eosstt = 'ONGOING';

  /* death date, a partial date imputed with the first day (month) */
  if length(dthdtc) >= 10 then dthdt = input(substr(dthdtc, 1, 10), yymmdd10.);
  else if length(dthdtc) = 7 then do;
    dthdt = input(cats(dthdtc, '-01'), yymmdd10.);
    dthdtf = 'D';
  end;
  else if length(dthdtc) = 4 then do;
    dthdt = input(cats(dthdtc, '-01-01'), yymmdd10.);
    dthdtf = 'M';
  end;

  if nmiss(dthdt, trtsdt) = 0 then do;
    dthady = dthdt - trtsdt;
    if dthady >= 0 then dthady = dthady + 1;
  end;
  if nmiss(dthdt, trtedt) = 0 then lddtheld = dthdt - trtedt;

  saffl = ifc(in_saf, 'Y', 'N');

  format trtsdt trtedt dthdt date9.;
run;

/*----------------------------------------------------------------------------
  Last known alive date: latest of AE start/end, LB collection (partial dates
  imputed with the first day/month) and the last treatment date
----------------------------------------------------------------------------*/
data alive;
  set ae(keep=studyid usubjid aestdtc rename=(aestdtc=dtc))
      ae(keep=studyid usubjid aeendtc rename=(aeendtc=dtc))
      lb(keep=studyid usubjid lbdtc rename=(lbdtc=dtc))
      adsl1(keep=studyid usubjid trtedt where=(not missing(trtedt)));
  if not missing(trtedt) then alvdt = trtedt;
  else if length(dtc) >= 10 then alvdt = input(substr(dtc, 1, 10), yymmdd10.);
  else if length(dtc) = 7 then alvdt = input(cats(dtc, '-01'), yymmdd10.);
  else if length(dtc) = 4 then alvdt = input(cats(dtc, '-01-01'), yymmdd10.);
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
  else racegr1 = 'Missing';

  if missing(age) then agegr1 = 'Missing';
  else if age < 18 then agegr1 = '<18';
  else if age <= 64 then agegr1 = '18-64';
  else agegr1 = '>64';

  if country in ('CAN', 'USA') then region1 = 'NA';
  else if not missing(country) then region1 = 'RoW';
  else region1 = 'Missing';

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

data adsl;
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
