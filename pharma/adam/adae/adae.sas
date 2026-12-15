/*----------------------------------------------------------------------------
  Program : adae.sas
  Purpose : Adverse Events Analysis Data Set (ADAE) from the SDTM domains
            AE and EX of the CDISC pilot study (CDISCPILOT01) and ADSL.
  Input   : SDTM.AE, SDTM.EX, ADAM.ADSL (written by adsl.sas)
  Output  : ADAM.ADAE
  Notes   : The derivations follow those of the ADAE reference data
            set published by pharmaverse/pharmaverseadam (data set adae,
            version 1.4.0, Apache License 2.0), which follow the ADAE
            template ad_adae.R of pharmaverse/admiral (Apache License 2.0).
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
  Utility macro
----------------------------------------------------------------------------*/

/* %dtc2dtm: ISO 8601 date/time to a SAS datetime, with imputation.
     DTC=     character variable with the ISO 8601 date or datetime
     DTM=     numeric variable that receives the datetime
     DTF=     optional date imputation flag variable: D (day) or M (month)
     TMF=     optional time imputation flag variable: H (hour) or M (minute);
              seconds are not collected, so their imputation is not flagged
     HIGHEST= H : only the time is imputed (a partial date gives no value)
              M : a missing day or month is imputed too
     DATE=    FIRST or LAST day (month) of a partial date
     TIME=    FIRST (00:00:00) or LAST (23:59:59) for a missing time
     MIN=     date variable: a partial date whose range holds it is imputed
              with no earlier date than this one
     MAX=     date variables: a partial date whose range holds one of them
              is imputed with no later date than that one */
%macro dtc2dtm(dtc=, dtm=, dtf=, tmf=, highest=H, date=FIRST, time=FIRST,
               min=, max=);
  %local hh mi ss i mx;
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
  _lo = .;
  _hi = .;
  if length(&dtc) >= 10 then do;
    _lo = input(substr(&dtc, 1, 10), yymmdd10.);
    _hi = _lo;
  end;
  %if %upcase(&highest) = M %then %do;
  else if length(&dtc) = 7 then do;
    _lo = input(cats(&dtc, '-01'), yymmdd10.);
    _hi = intnx('month', _lo, 0, 'end');
    %if %length(&dtf) %then %do; &dtf = 'D'; %end;
  end;
  else if length(&dtc) = 4 then do;
    _lo = mdy(1, 1, input(&dtc, 4.));
    _hi = mdy(12, 31, input(&dtc, 4.));
    %if %length(&dtf) %then %do; &dtf = 'M'; %end;
  end;
  %end;
  %if %upcase(&date) = LAST %then %do;
  _date = _hi;
  %end;
  %else %do;
  _date = _lo;
  %end;
  %if %length(&min) %then %do;
  if not missing(&min) and _lo <= &min <= _hi then _date = max(_date, &min);
  %end;
  %let i = 1;
  %do %while (%length(%scan(&max, &i, %str( ))));
    %let mx = %scan(&max, &i, %str( ));
  if not missing(&mx) and _lo <= &mx <= _hi then _date = min(_date, &mx);
    %let i = %eval(&i + 1);
  %end;
  if not missing(_date) then do;
    if length(&dtc) >= 19 then _time = input(substr(&dtc, 12, 8), time8.);
    else if length(&dtc) = 16 then _time = input(substr(&dtc, 12, 5), time5.) + &ss;
    else if length(&dtc) = 13 then do;
      _time = hms(input(substr(&dtc, 12, 2), 2.), &mi, &ss);
      %if %length(&tmf) %then %do; &tmf = 'M'; %end;
    end;
    else do;
      _time = hms(&hh, &mi, &ss);
      %if %length(&tmf) %then %do; &tmf = 'H'; %end;
    end;
    &dtm = dhms(_date, 0, 0, _time);
  end;
  %if %length(&dtf) %then %do;
  else &dtf = ' ';
  %end;
  drop _lo _hi _date _time;
%mend dtc2dtm;

/* Exposure records that count as treatment: a positive dose, or a zero
   dose of placebo */
%let trtcond = (exdose > 0 or (exdose = 0 and index(extrt, 'PLACEBO') > 0));

/*----------------------------------------------------------------------------
  Exposure start and end (a missing time is imputed with 00:00:00)
----------------------------------------------------------------------------*/
data ex_ext;
  set sdtm.ex;
  %dtc2dtm(dtc=exstdtc, dtm=exstdtm)
  %dtc2dtm(dtc=exendtc, dtm=exendtm)
  format exstdtm exendtm datetime20.;
  keep studyid usubjid extrt exdose exdosu exstdtm exendtm;
run;

/*----------------------------------------------------------------------------
  Analysis dates, relative days, duration, severity and treatment emergence
----------------------------------------------------------------------------*/
proc sort data=sdtm.ae out=ae_s;
  by studyid usubjid aeseq;
run;

data adae1;
  merge ae_s(in=in_ae)
        adam.adsl(drop=brthdtc armnrs actarmud);
  by studyid usubjid;
  if in_ae;

  length astdtf asttmf aendtf aentmf $1 aduru $4 trtemfl $1;

  /* start: a partial date is imputed with the first day (month), but not
     before the first treatment date */
  %dtc2dtm(dtc=aestdtc, dtm=astdtm, dtf=astdtf, tmf=asttmf, highest=M,
           date=FIRST, time=FIRST, min=trtsdt)
  /* end: a partial date is imputed with the last day (month), but not
     after the death date or the end of study date */
  %dtc2dtm(dtc=aeendtc, dtm=aendtm, dtf=aendtf, tmf=aentmf, highest=M,
           date=LAST, time=LAST, max=dthdt eosdt)
  astdt = datepart(astdtm);
  aendt = datepart(aendtm);

  if nmiss(astdt, trtsdt) = 0 then do;
    astdy = astdt - trtsdt;
    if astdy >= 0 then astdy = astdy + 1;
  end;
  if nmiss(aendt, trtsdt) = 0 then do;
    aendy = aendt - trtsdt;
    if aendy >= 0 then aendy = aendy + 1;
  end;

  if nmiss(astdt, aendt) = 0 then do;
    adurn = aendt - astdt;
    if adurn >= 0 then adurn = adurn + 1;
    aduru = 'days';
  end;

  asev = aesev;
  arel = aerel;
  select (asev);
    when ('MILD') asevn = 1;
    when ('MODERATE') asevn = 2;
    when ('SEVERE') asevn = 3;
    when ('DEATH THREATENING') asevn = 4;
    otherwise asevn = .;
  end;

  /* treatment emergent: started on or after the first treatment date and
     not more than 30 days after the last one; not for an event that ended
     before treatment */
  if missing(trtsdt) then trtemfl = ' ';
  else if not missing(aendt) and aendt < trtsdt then trtemfl = ' ';
  else if missing(astdt) then trtemfl = 'Y';
  else if astdt >= trtsdt and (missing(trtedt) or astdt <= trtedt + 30) then
    trtemfl = 'Y';

  format astdt aendt date9. astdtm aendtm datetime20.;
run;

/*----------------------------------------------------------------------------
  Last dose before the event and the dose at the event start
----------------------------------------------------------------------------*/

/* EX records with a dosing period from EXSTDTM to EXENDTM, one dose a day.
   A hash with several items per subject (MULTIDATA) holds the treatment
   records of each subject in the order of EXSTDTM; FIND and FIND_NEXT walk
   through them for every event:
   - LDOSEDTM: the last dose day on or before the event start;
   - DOSEON, DOSEU: the dose of the last record whose period (plus one day)
     holds the event start. */
proc sort data=ex_ext out=ex_trt;
  by studyid usubjid exstdtm;
  where &trtcond and not missing(exstdtm);
run;

data adae2;
  if 0 then set ex_trt(keep=exstdtm exendtm exdose exdosu);
  if _n_ = 1 then do;
    declare hash ex(dataset: 'ex_trt', multidata: 'y');
    ex.definekey('studyid', 'usubjid');
    ex.definedata('exstdtm', 'exendtm', 'exdose', 'exdosu');
    ex.definedone();
  end;
  set adae1;
  length doseu $8;
  ldosedtm = .;
  doseon = .;
  doseu = ' ';
  rc = ex.find();
  do while (rc = 0);
    if exstdtm <= astdtm then do;
      if not missing(exendtm) then
        ldosedtm = max(ldosedtm, dhms(min(datepart(exendtm), datepart(astdtm)), 0, 0, 0));
      if missing(exendtm) or astdtm < exendtm + 86400 then do;
        doseon = exdose;
        doseu = exdosu;
      end;
    end;
    rc = ex.find_next();
  end;
  format ldosedtm datetime20.;
  drop exstdtm exendtm exdose exdosu rc;
run;

/*----------------------------------------------------------------------------
  First occurrence of the most severe treatment emergent event
----------------------------------------------------------------------------*/
proc sort data=adae2(where=(trtemfl = 'Y') keep=studyid usubjid aeseq trtemfl asevn astdtm)
          out=occ;
  by studyid usubjid descending asevn astdtm aeseq;
run;

data occ;
  set occ;
  by studyid usubjid;
  if first.usubjid;
  length aoccifl $1;
  aoccifl = 'Y';
  keep studyid usubjid aeseq aoccifl;
run;

proc sort data=occ;
  by studyid usubjid aeseq;
run;

data adam.adae;
  retain studyid usubjid subjid siteid country domain rfstdtc rfendtc rfxstdtc
    rfxendtc rfpendtc scrfdt frvdt dthdtc dthady dthfl lddtheld lddthgr1 dth30fl
    dtha30fl dthdom dthb30fl region1 dmdtc dmdy age ageu agegr1 sex race racegr1
    ethnic saffl arm armcd actarm actarmcd trt01p trt01a trtsdt trtsdtm trtstmf
    trtedt trtedtm trtetmf eosstt eosdt rficdtc randdt lstalvdt trtdurd dthdt
    dthdtf dthcaus dthcgr1 aeseq aeterm aedecod aebodsys aebdsycd aellt aelltcd
    aeptcd aehlt aehltcd aehlgt aehlgtcd aesoc aesoccd aestdtc astdt astdtm
    astdtf asttmf aeendtc aendt aendtm aendtf aentmf astdy aestdy aendy aeendy
    adurn aduru trtemfl aoccifl aeser aesdth aeslife aeshosp aesdisab aescong
    aesev asev asevn aerel arel aeacn aespid aeout aescan aesod aedtc ldosedtm
    doseon doseu;
  merge adae2 occ;
  by studyid usubjid aeseq;
  keep studyid--doseu;
  label
    astdt = 'Analysis Start Date'
    astdtm = 'Analysis Start Date/Time'
    astdtf = 'Analysis Start Date Imputation Flag'
    asttmf = 'Analysis Start Time Imputation Flag'
    aendt = 'Analysis End Date'
    aendtm = 'Analysis End Date/Time'
    aendtf = 'Analysis End Date Imputation Flag'
    aentmf = 'Analysis End Time Imputation Flag'
    astdy = 'Analysis Start Relative Day'
    aendy = 'Analysis End Relative Day'
    adurn = 'Analysis Duration (N)'
    aduru = 'Analysis Duration Units'
    trtemfl = 'Treatment Emergent Analysis Flag'
    aoccifl = '1st Max Sev./Int. Occurrence Flag'
    asev = 'Analysis Severity/Intensity'
    asevn = 'Analysis Severity/Intensity (N)'
    arel = 'Analysis Causality'
    ldosedtm = 'End Date/Time of Last Dose'
    doseon = 'Treatment Dose'
    doseu = 'Treatment Dose Unit';
run;
