/*----------------------------------------------------------------------------
  Program : adlb.sas
  Purpose : Laboratory Analysis Data Set (ADLB) from the SDTM domain LB of
            the CDISC pilot study (CDISCPILOT01) and ADSL.
  Input   : SDTM.LB, ADAM.ADSL (written by adsl.sas)
  Output  : ADAM.ADLB
  Notes   : The derivations follow those of the ADLB reference data
            set published by pharmaverse/pharmaverseadam (data set adlb,
            version 1.4.0, Apache License 2.0), which follow the ADLB
            template ad_adlb.R of pharmaverse/admiral (Apache License 2.0).
            Toxicity grades follow NCI-CTCAE version 4 as coded in the
            grading criteria of pharmaverse/admiral.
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
  Look-up tables
----------------------------------------------------------------------------*/

/* PARAMCD, PARAM and PARAMN for each LBTESTCD */
data param_lookup;
  infile datalines dsd dlm='|' truncover;
  length lbtestcd paramcd $8 param $50;
  input lbtestcd $ paramcd $ param $ paramn;
  datalines;
ALB|ALB|Albumin (g/L)|1
ALP|ALKPH|Alkaline Phosphatase (U/L)|2
ALT|ALT|Alanine Aminotransferase (U/L)|3
ANISO|ANISO|Anisocytes|4
AST|AST|Aspartate Aminotransferase (U/L)|5
BASO|BASO|Basophils Abs (10^9/L)|6
BASOLE|BASOLE|Basophils/Leukocytes (FRACTION)|7
BILI|BILI|Bilirubin (umol/L)|8
BUN|BUN|Blood Urea Nitrogen (mmol/L)|9
CA|CA|Calcium (mmol/L)|10
CHOL|CHOLES|Cholesterol (mmol/L)|11
CK|CK|Creatinine Kinase (U/L)|12
CL|CL|Chloride (mmol/L)|13
COLOR|COLOR|Color|14
CREAT|CREAT|Creatinine (umol/L)|15
EOS|EOS|Eosinophils (10^9/L)|16
EOSLE|EOSLE|Eosinophils/Leukocytes (FRACTION)|17
GGT|GGT|Gamma Glutamyl Transferase (U/L)|18
GLUC|GLUC|Glucose (mmol/L)|19
HBA1C|HBA1C|Hemoglobin A1C (1)|20
HCT|HCT|Hematocrit (1)|21
HGB|HGB|Hemoglobin (mmol/L)|22
K|POTAS|Potassium (mmol/L)|23
KETONES|KETON|Ketones|24
LYM|LYMPH|Lymphocytes Abs (10^9/L)|25
LYMLE|LYMPHLE|Lymphocytes/Leukocytes (FRACTION)|26
MACROCY|MACROC|Macrocytes|27
MCH|MCH|Ery. Mean Corpuscular Hemoglobin (fmol(Fe))|28
MCHC|MCHC|Ery. Mean Corpuscular HGB Concentration (mmol/L)|29
MCV|MCV|Ery. Mean Corpuscular Volume (f/L)|30
MICROCY|MICROC|Microcytes|31
MONO|MONO|Monocytes (10^9/L)|32
MONOLE|MONOLE|Monocytes/Leukocytes (FRACTION)|33
PH|PH|pH|34
PHOS|PHOS|Phosphate (mmol/L)|35
PLAT|PLAT|Platelet (10^9/L)|36
POIKILO|POIKIL|Poikilocytes|37
POLYCHR|POLYCH|Polychromasia|38
PROT|PROT|Protein (g/L)|39
RBC|RBC|Erythrocytes (TI/L)|40
SODIUM|SODIUM|Sodium (mmol/L)|41
SPGRAV|SPGRAV|Specific Gravity|42
TSH|TSH|Thyrotropin (mU/L)|43
URATE|URATE|Urate (umol/L)|44
UROBIL|UROBIL|Urobilinogen|45
VITB12|VITB12|Vitamin B12 (pmol/L)|46
WBC|WBC|Leukocytes (10^9/L)|47
;
run;

/* Terms of the toxicity grades for low (ATOXDSCL) and high (ATOXDSCH)
   values (NCI-CTCAE version 4) */
data grade_lookup;
  infile datalines dsd dlm='|' truncover;
  length paramcd $8 atoxdscl atoxdsch $40;
  input paramcd $ atoxdscl $ atoxdsch $;
  datalines;
ALB|Hypoalbuminemia|
ALKPH||Alkaline phosphatase increased
ALT||Alanine aminotransferase increased
AST||Aspartate aminotransferase increased
BILI||Blood bilirubin increased
CA|Hypocalcemia|Hypercalcemia
CHOLES||Cholesterol high
CK||CPK increased
CREAT||Creatinine increased
GGT||GGT increased
GLUC|Hypoglycemia|Hyperglycemia
HGB|Anemia|Hemoglobin increased
POTAS|Hypokalemia|Hyperkalemia
LYMPH|CD4 lymphocytes decreased|
PHOS|Hypophosphatemia|
PLAT|Platelet count decreased|
SODIUM|Hyponatremia|Hypernatremia
WBC|White blood cell decreased|Leukocytosis
;
run;

/* Absolute counts derived from the fraction of the white blood cells */
data abs_lookup;
  infile datalines dsd dlm='|' truncover;
  length paramcd diffcd $8 param $50;
  input paramcd $ diffcd $ param $ paramn;
  datalines;
BASO|BASOLE|Basophils Abs (10^9/L)|6
LYMPH|LYMPHLE|Lymphocytes Abs (10^9/L)|25
;
run;

/*----------------------------------------------------------------------------
  Grading macros (NCI-CTCAE version 4). Each generates an IF-ELSE chain
  that sets VAR= to the grade, or to blank when no grade can be given.
----------------------------------------------------------------------------*/

/* Low values: AVAL below fixed limits gives grade 4, 3 or 2; below ANRLO
   gives grade LLN= */
%macro grade_low(var=atoxgrl, g4=, g3=, g2=, lln=1);
  if missing(aval) then &var = ' ';
  %if %length(&g4) %then %do; else if aval < &g4 then &var = '4'; %end;
  %if %length(&g3) %then %do; else if aval < &g3 then &var = '3'; %end;
  %if %length(&g2) %then %do; else if aval < &g2 then &var = '2'; %end;
  else if missing(anrlo) then &var = ' ';
  else if aval < anrlo then &var = "&lln";
  else &var = '0';
%mend grade_low;

/* High values: AVAL above fixed limits gives grade 4, 3 or 2; above ANRHI
   gives grade 1 (no ANRHI step when ULN=NO) */
%macro grade_high(var=atoxgrh, g4=, g3=, g2=, uln=YES);
  if missing(aval) then &var = ' ';
  %if %length(&g4) %then %do; else if aval > &g4 then &var = '4'; %end;
  %if %length(&g3) %then %do; else if aval > &g3 then &var = '3'; %end;
  %if %length(&g2) %then %do; else if aval > &g2 then &var = '2'; %end;
  %if &uln = YES %then %do;
  else if missing(anrhi) then &var = ' ';
  else if aval > anrhi then &var = '1';
  %end;
  else &var = '0';
%mend grade_high;

/* High values as multiples of ANRHI (upper limit of normal) */
%macro grade_xuln(var=atoxgrh, m4=, m3=, m2=);
  if missing(aval) or missing(anrhi) then &var = ' ';
  else if aval > &m4 * anrhi then &var = '4';
  else if aval > &m3 * anrhi then &var = '3';
  else if aval > &m2 * anrhi then &var = '2';
  else if aval > anrhi then &var = '1';
  else &var = '0';
%mend grade_xuln;

/*----------------------------------------------------------------------------
  Treatment dates, analysis date and day, parameter, analysis value
----------------------------------------------------------------------------*/
proc sort data=sdtm.lb out=lb_s;
  by studyid usubjid;
run;

data adlb1;
  if 0 then set param_lookup;
  if _n_ = 1 then do;
    declare hash par(dataset: 'param_lookup');
    par.definekey('lbtestcd');
    par.definedata('paramcd', 'param', 'paramn');
    par.definedone();
  end;
  merge lb_s(in=in_lb)
        adam.adsl(keep=studyid usubjid trtsdt trtedt trt01a trt01p);
  by studyid usubjid;
  if in_lb;

  /* ADT: the date part of LBDTC; a partial date gives no date */
  if length(lbdtc) >= 10 then adt = input(substr(lbdtc, 1, 10), yymmdd10.);
  else adt = .;
  if nmiss(adt, trtsdt) = 0 then do;
    ady = adt - trtsdt;
    if ady >= 0 then ady = ady + 1;
  end;
  else ady = .;

  if par.find() ne 0 then call missing(paramcd, param, paramn);
  length parcat1 $20 avalc $200;
  parcat1 = lbcat;
  aval = lbstresn;
  /* AVALC only when the character result says more than AVAL */
  if missing(lbstresn) or strip(put(lbstresn, best16.)) ne lbstresc then
    avalc = lbstresc;
  else avalc = ' ';
  anrlo = lbstnrlo;
  anrhi = lbstnrhi;
  format adt date9.;
run;

/*----------------------------------------------------------------------------
  Absolute basophils and lymphocytes from WBC and the fraction, where the
  absolute value is not present at that visit and date
----------------------------------------------------------------------------*/
proc sql;
  create table abs_cnt as
    select w.studyid, w.usubjid, w.trtsdt, w.trtedt, w.trt01a, w.trt01p,
           w.domain, w.visit, w.visitnum, w.adt, w.ady,
           a.paramcd, a.param, a.paramn,
           'CALCULATION' as dtype length=20,
           'HEMATOLOGY' as parcat1 length=20,
           w.aval * d.aval as aval
      from adlb1 as w
           inner join adlb1 as d
             on d.usubjid = w.usubjid and d.visit = w.visit
                and d.visitnum = w.visitnum and d.adt = w.adt
           inner join abs_lookup as a
             on d.paramcd = a.diffcd
           left join adlb1 as b
             on b.paramcd = a.paramcd and b.usubjid = w.usubjid
                and b.visit = w.visit and b.visitnum = w.visitnum
                and b.adt = w.adt
      where w.paramcd = 'WBC' and missing(b.paramcd)
            and not missing(w.aval) and not missing(d.aval)
      order by a.paramn, w.usubjid, w.adt;
quit;

/*----------------------------------------------------------------------------
  Analysis visit, on-treatment flag, reference range indicator, toxicity
  terms
----------------------------------------------------------------------------*/
data adlb2;
  if 0 then set grade_lookup;
  if _n_ = 1 then do;
    declare hash tox(dataset: 'grade_lookup');
    tox.definekey('paramcd');
    tox.definedata('atoxdscl', 'atoxdsch');
    tox.definedone();
  end;
  length dtype $20 avisit $30 anrind $8 basetype $4;
  set adlb1 abs_cnt;

  if index(visit, 'SCREEN') > 0 then avisit = 'Baseline';
  else if not missing(visit) then avisit = propcase(visit);
  else avisit = ' ';
  if avisit = 'Baseline' then avisitn = 0;
  else avisitn = visitnum;

  /* on treatment: on the first treatment day (not at baseline), or after
     it up to the last treatment day */
  ontrtfl = ' ';
  if (missing(adt) and not missing(trtsdt))
     or (nmiss(adt, trtsdt) = 0 and adt = trtsdt) then ontrtfl = 'Y';
  if avisit = 'Baseline' then ontrtfl = ' ';
  if nmiss(adt, trtsdt) = 0 and trtsdt < adt
     and (missing(trtedt) or adt <= trtedt) then ontrtfl = 'Y';

  if nmiss(aval, anrlo) = 0 and missing(anrhi) and aval >= anrlo then
    anrind = 'NORMAL';
  else if nmiss(aval, anrhi) = 0 and missing(anrlo) and aval <= anrhi then
    anrind = 'NORMAL';
  else if nmiss(aval, anrlo, anrhi) = 0 and anrlo <= aval <= anrhi then
    anrind = 'NORMAL';
  else if nmiss(aval, anrlo) = 0 and aval < anrlo then anrind = 'LOW';
  else if nmiss(aval, anrhi) = 0 and aval > anrhi then anrind = 'HIGH';
  else anrind = ' ';

  basetype = 'LAST';
  if tox.find() ne 0 then call missing(atoxdscl, atoxdsch);
  _row = _n_;
run;

/*----------------------------------------------------------------------------
  Baseline: the last record with a value on or before the first treatment
  date, by parameter
----------------------------------------------------------------------------*/
proc sort data=adlb2(where=(not missing(aval) and nmiss(adt, trtsdt) = 0
                           and adt <= trtsdt))
          out=bl;
  by studyid usubjid basetype paramcd adt visitnum lbseq;
run;

data bl;
  set bl;
  by studyid usubjid basetype paramcd;
  if last.paramcd;
  keep studyid usubjid basetype paramcd _row aval avalc anrind;
  rename _row = _blrow aval = base avalc = basec anrind = bnrind;
run;

proc sort data=adlb2;
  by studyid usubjid basetype paramcd;
run;

/*----------------------------------------------------------------------------
  Baseline values, change from baseline, toxicity grades, ratios
----------------------------------------------------------------------------*/
data adlb3;
  merge adlb2 bl(in=in_bl);
  by studyid usubjid basetype paramcd;
  length ablfl $1 atoxgrl atoxgrh atoxgr $2 _unit $20;
  if in_bl and _row = _blrow then ablfl = 'Y';
  else ablfl = ' ';

  /* post-baseline records only */
  if avisitn > 0 then do;
    chg = aval - base;
    if nmiss(aval, base) = 0 and base ne 0 then
      pchg = (aval - base) / abs(base) * 100;
  end;

  /* unit: the text between the first '(' and the last ')' of PARAM */
  _p1 = index(param, '(');
  _p2 = find(param, ')', -length(param));
  if _p1 > 0 and _p2 > _p1 then
    _unit = upcase(compress(substr(param, _p1 + 1, _p2 - _p1 - 1), '()'));
  else _unit = ' ';

  /* toxicity grade for low values; a term with a unit is graded only in
     that unit */
  atoxgrl = ' ';
  select (upcase(atoxdscl));
    when ('ANEMIA') if _unit = 'G/L' then do;
      %grade_low(g3=80, g2=100)
    end;
    when ('CD4 LYMPHOCYTES DECREASED') if _unit = '10^9/L' then do;
      %grade_low(g4=0.05, g3=0.2, g2=0.5)
    end;
    when ('HYPOALBUMINEMIA') if _unit = 'G/L' then do;
      %grade_low(g3=20, g2=30)
    end;
    when ('HYPOCALCEMIA') if _unit = 'MMOL/L' then do;
      %grade_low(g4=1.5, g3=1.75, g2=2)
    end;
    when ('HYPOGLYCEMIA') if _unit = 'MMOL/L' then do;
      %grade_low(g4=1.7, g3=2.2, g2=3)
    end;
    when ('HYPOKALEMIA') if _unit = 'MMOL/L' then do;
      %grade_low(g4=2.5, g3=3, lln=2)
    end;
    when ('HYPONATREMIA') if _unit = 'MMOL/L' then do;
      %grade_low(g4=120, g3=130)
    end;
    when ('HYPOPHOSPHATEMIA') if _unit = 'MMOL/L' then do;
      %grade_low(g4=0.3, g3=0.6, g2=0.8)
    end;
    when ('PLATELET COUNT DECREASED') if _unit = '10^9/L' then do;
      %grade_low(g4=25, g3=50, g2=75)
    end;
    when ('WHITE BLOOD CELL DECREASED') if _unit = '10^9/L' then do;
      %grade_low(g4=1, g3=2, g2=3)
    end;
    otherwise;
  end;

  /* toxicity grade for high values */
  atoxgrh = ' ';
  select (upcase(atoxdsch));
    when ('ALANINE AMINOTRANSFERASE INCREASED',
          'ASPARTATE AMINOTRANSFERASE INCREASED') do;
      %grade_xuln(m4=20, m3=5, m2=3)
    end;
    when ('ALKALINE PHOSPHATASE INCREASED', 'GGT INCREASED') do;
      %grade_xuln(m4=20, m3=5, m2=2.5)
    end;
    when ('BLOOD BILIRUBIN INCREASED') do;
      %grade_xuln(m4=10, m3=3, m2=1.5)
    end;
    when ('CPK INCREASED') do;
      %grade_xuln(m4=10, m3=5, m2=2.5)
    end;
    when ('CHOLESTEROL HIGH') if _unit = 'MMOL/L' then do;
      %grade_high(g4=12.92, g3=10.34, g2=7.75)
    end;
    when ('HYPERCALCEMIA') if _unit = 'MMOL/L' then do;
      %grade_high(g4=3.4, g3=3.1, g2=2.9)
    end;
    when ('HYPERGLYCEMIA') if _unit = 'MMOL/L' then do;
      %grade_high(g4=27.8, g3=13.9, uln=NO)
    end;
    when ('HYPERKALEMIA') if _unit = 'MMOL/L' then do;
      %grade_high(g4=7, g3=6, g2=5.5)
    end;
    when ('HYPERNATREMIA') if _unit = 'MMOL/L' then do;
      %grade_high(g4=160, g3=155, g2=150)
    end;
    when ('LEUKOCYTOSIS') if _unit = '10^9/L' then do;
      %grade_high(g3=100, uln=NO)
    end;
    /* creatinine: compared with ANRHI and with the baseline value */
    when ('CREATININE INCREASED') do;
      if missing(aval) then atoxgrh = ' ';
      else if not missing(anrhi) and aval > 6 * anrhi then atoxgrh = '4';
      else if not missing(anrhi) and aval > 3 * anrhi then atoxgrh = '3';
      else if not missing(base) and aval > 3 * base then atoxgrh = '3';
      else if not missing(anrhi) and aval > 1.5 * anrhi then atoxgrh = '2';
      else if not missing(base) and aval > 1.5 * base then atoxgrh = '2';
      else if not missing(anrhi) and aval > anrhi then atoxgrh = '1';
      else if not missing(base) and aval > base then atoxgrh = '1';
      else if missing(anrhi) or missing(base) then atoxgrh = ' ';
      else atoxgrh = '0';
    end;
    /* hemoglobin: the limit is ANRHI, or the baseline value when that is
       above ANRHI */
    when ('HEMOGLOBIN INCREASED') if _unit = 'G/L' then do;
      if missing(aval) or missing(anrhi) then atoxgrh = ' ';
      else do;
        if not missing(base) and base > anrhi then _lim = base;
        else _lim = anrhi;
        if aval > _lim + 40 then atoxgrh = '3';
        else if aval > _lim + 20 then atoxgrh = '2';
        else if aval > _lim then atoxgrh = '1';
        else atoxgrh = '0';
      end;
    end;
    otherwise;
  end;

  /* overall grade: negative for low values */
  if missing(atoxgrl) and missing(atoxgrh) then atoxgr = ' ';
  else if atoxgrl >= '1' then atoxgr = cats('-', atoxgrl);
  else if atoxgrh >= '1' then atoxgr = atoxgrh;
  else if (atoxgrl = '0' or missing(atoxdscl)) and atoxgrh = '0' then
    atoxgr = '0';
  else if (atoxgrh = '0' or missing(atoxdsch)) and atoxgrl = '0' then
    atoxgr = '0';
  else atoxgr = ' ';

  if nmiss(aval, base) = 0 and base ne 0 then r2base = aval / base;
  if nmiss(aval, anrlo) = 0 and anrlo ne 0 then r2anrlo = aval / anrlo;
  if nmiss(aval, anrhi) = 0 and anrhi ne 0 then r2anrhi = aval / anrhi;
  drop _p1 _p2 _unit _lim _blrow;
run;

/* baseline toxicity grades */
data blgr;
  set adlb3(where=(ablfl = 'Y'));
  keep studyid usubjid basetype paramcd atoxgrl atoxgrh atoxgr;
  rename atoxgrl = btoxgrl atoxgrh = btoxgrh atoxgr = btoxgr;
run;

data adlb4;
  merge adlb3 blgr;
  by studyid usubjid basetype paramcd;
  length shift1 shift2 $20;
  shift1 = catx(' to ', coalescec(bnrind, 'NULL'), coalescec(anrind, 'NULL'));
  if not missing(atoxdscl) or not missing(atoxdsch) then
    shift2 = catx(' to ', coalescec(btoxgr, 'NULL'), coalescec(atoxgr, 'NULL'));
  else shift2 = ' ';
  trtp = trt01p;
  trta = trt01a;
run;

/*----------------------------------------------------------------------------
  ANL01FL: last on-treatment record of each analysis visit;
  LVOTFL: last on-treatment record. Ordered by ADT and AVAL, a missing
  AVAL counting as the largest value.
----------------------------------------------------------------------------*/
data ontrt;
  set adlb4(where=(ontrtfl = 'Y') keep=usubjid paramcd avisit avisitn adt aval
            ontrtfl _row);
  _avalna = missing(aval);
run;

proc sort data=ontrt(where=(not missing(avisitn))) out=anl;
  by usubjid paramcd avisit adt _avalna aval;
run;

data anl;
  set anl;
  by usubjid paramcd avisit;
  if last.avisit;
  length anl01fl $1;
  anl01fl = 'Y';
  keep _row anl01fl;
run;

proc sort data=ontrt out=lvot;
  by usubjid paramcd adt _avalna aval;
run;

data lvot;
  set lvot;
  by usubjid paramcd;
  if last.paramcd;
  length lvotfl $1;
  lvotfl = 'Y';
  keep _row lvotfl;
run;

proc sort data=anl;
  by _row;
run;

proc sort data=lvot;
  by _row;
run;

proc sort data=adlb4;
  by _row;
run;

data adlb5;
  merge adlb4 anl lvot;
  by _row;
run;

/*----------------------------------------------------------------------------
  Post-baseline minimum, maximum and last value: copies of the on-treatment
  record with the lowest and the highest value and of the last one
----------------------------------------------------------------------------*/
proc sort data=adlb5(where=(not missing(aval) and ontrtfl = 'Y')) out=xmin;
  by studyid usubjid paramcd basetype aval adt avisitn;
run;

data xmin;
  set xmin;
  by studyid usubjid paramcd basetype;
  if first.basetype;
  avisitn = 9997;
  avisit = 'POST-BASELINE MINIMUM';
  dtype = 'MINIMUM';
run;

proc sort data=adlb5(where=(not missing(aval) and ontrtfl = 'Y')) out=xmax;
  by studyid usubjid paramcd basetype descending aval adt avisitn;
run;

data xmax;
  set xmax;
  by studyid usubjid paramcd basetype;
  if first.basetype;
  avisitn = 9998;
  avisit = 'POST-BASELINE MAXIMUM';
  dtype = 'MAXIMUM';
run;

proc sort data=adlb5(where=(ontrtfl = 'Y')) out=xlov;
  by studyid usubjid paramcd basetype adt avisitn;
run;

data xlov;
  set xlov;
  by studyid usubjid paramcd basetype;
  if last.basetype;
  avisitn = 9999;
  avisit = 'POST-BASELINE LAST';
  dtype = 'LOV';
run;

/*----------------------------------------------------------------------------
  ASEQ, then the other ADSL variables
----------------------------------------------------------------------------*/
data adlb6;
  set adlb5 xmin xmax xlov;
run;

proc sort data=adlb6;
  by studyid usubjid paramcd adt avisitn visitnum;
run;

data adlb6;
  set adlb6;
  by studyid usubjid;
  if first.usubjid then aseq = 0;
  aseq + 1;
run;

data adam.adlb;
  retain studyid usubjid subjid siteid country domain rfstdtc rfendtc rfxstdtc
    rfxendtc rfpendtc scrfdt frvdt dthdtc dthady dthfl lddtheld lddthgr1 dth30fl
    dtha30fl dthdom dthb30fl aseq region1 dmdtc dmdy age ageu agegr1 sex race
    racegr1 ethnic saffl arm armcd actarm actarmcd trtp trta trt01p trt01a
    trtsdt trtsdtm trtstmf trtedt trtedtm trtetmf eosstt eosdt rficdtc randdt
    lstalvdt trtdurd dthdt dthdtf dthcaus dthcgr1 adt ady avisit avisitn param
    paramcd paramn parcat1 aval avalc base basec basetype chg pchg r2base
    r2anrlo r2anrhi shift1 shift2 dtype atoxgr btoxgr anrind bnrind anrlo anrhi
    atoxgrl atoxgrh btoxgrl btoxgrh atoxdscl atoxdsch ablfl anl01fl ontrtfl
    lvotfl lbseq lbtestcd lbtest lbcat lborres lborresu lbornrlo lbornrhi
    lbstresc lbstresn lbstresu lbstnrlo lbstnrhi lbnrind lbblfl visitnum visit
    visitdy lbdtc lbdy;
  merge adlb6(in=in_lb)
        adam.adsl(drop=trtsdt trtedt trt01a trt01p brthdtc armnrs actarmud);
  by studyid usubjid;
  if in_lb;
  keep studyid--lbdy;
  label
    aseq = 'Analysis Sequence Number'
    trtp = 'Planned Treatment'
    trta = 'Actual Treatment'
    adt = 'Analysis Date'
    ady = 'Analysis Relative Day'
    avisit = 'Analysis Visit'
    avisitn = 'Analysis Visit (N)'
    param = 'Parameter'
    paramcd = 'Parameter Code'
    paramn = 'Parameter (N)'
    parcat1 = 'Parameter Category 1'
    aval = 'Analysis Value'
    avalc = 'Analysis Value (C)'
    base = 'Baseline Value'
    basec = 'Baseline Value (C)'
    basetype = 'Baseline Type'
    chg = 'Change from Baseline'
    pchg = 'Percent Change from Baseline'
    r2base = 'Ratio to Baseline'
    r2anrlo = 'Ratio of Analysis Val compared to ANRLO'
    r2anrhi = 'Ratio of Analysis Val compared to ANRHI'
    shift1 = 'Shift from Baseline to Analysis Value'
    shift2 = 'Shift from Baseline to Overall Grade'
    dtype = 'Derivation Type'
    atoxgr = 'Analysis Toxicity Grade'
    btoxgr = 'Baseline Toxicity Grade'
    anrind = 'Analysis Reference Range Indicator'
    bnrind = 'Baseline Reference Range Indicator'
    anrlo = 'Analysis Normal Range Lower Limit'
    anrhi = 'Analysis Normal Range Upper Limit'
    atoxgrl = 'Analysis Toxicity Grade Low'
    atoxgrh = 'Analysis Toxicity Grade High'
    btoxgrl = 'Baseline Toxicity Grade Low'
    btoxgrh = 'Baseline Toxicity Grade High'
    atoxdscl = 'Analysis Toxicity Description Low'
    atoxdsch = 'Analysis Toxicity Description High'
    ablfl = 'Baseline Record Flag'
    anl01fl = 'Analysis Flag 01'
    ontrtfl = 'On Treatment Record Flag'
    lvotfl = 'Last Value On Treatment Record Flag';
run;
