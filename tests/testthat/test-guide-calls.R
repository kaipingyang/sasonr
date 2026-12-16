# The PROC guides (vignettes/articles/guide-proc-*.Rmd) show the call that the
# translation writes for a step, laid out by hand. Each pair below is a step of
# a guide and the call the guide shows for it: the call of the translation
# (without `.sas_src`) must parse to the same expression.

guide_calls <- list(
  means = c(
    "proc means data=trial n mean std min max maxdec=2;
  class arm week;
  var aval;
run;",
    's |>
  sas_proc_step(
    sas_proc_means(
      data = "trial",
      options = sas_means_options(maxdec = 2),
      stats = c(n, mean, std, min, max),
      class = c(arm, week),
      var = aval
    )
  )'
  ),
  univariate_by = c(
    "proc univariate data=vitals noprint;
  by arm;
  var sbp;
  output out=stats n=n mean=mean median=median;
run;",
    's |>
  sas_proc_step(
    sas_proc_univariate(
      data = "vitals",
      options = sas_univariate_options(noprint = TRUE),
      by = arm,
      var = sbp,
      output = sas_univariate_output(
        out = "stats",
        n = n,
        mean = mean,
        median = median
      )
    )
  )'
  ),
  univariate_class = c(
    "proc univariate data=vitals noprint;
  class arm;
  var sbp;
  output out=q q1=q1 median=median q3=q3;
run;",
    's |>
  sas_proc_step(
    sas_proc_univariate(
      data = "vitals",
      options = sas_univariate_options(noprint = TRUE),
      class = arm,
      var = sbp,
      output = sas_univariate_output(out = "q", q1 = q1, median = median, q3 = q3)
    )
  )'
  ),
  freq = c(
    "proc freq data=ae order=freq;
  tables arm*sev / chisq;
  exact fisher;
run;",
    's |>
  sas_proc_step(
    sas_proc_freq(
      data = "ae",
      options = sas_freq_options(order = "freq"),
      tables = sas_freq_tables("arm*sev / chisq"),
      exact = sas_freq_exact(fisher)
    )
  )'
  ),
  tabulate = c(
    "proc tabulate data=trial format=6.1;
  class arm sex;
  var age;
  format age 5.1;
  table sex all, arm*age*(n mean);
run;",
    's |>
  sas_proc_step(
    sas_proc_tabulate(
      data = "trial",
      options = sas_tabulate_options(format = "6.1"),
      class = c(arm, sex),
      var = age,
      format = c(age = "5.1"),
      table = sas_tabulate_table("sex all, arm*age*(n mean)")
    )
  )'
  ),
  compare = c(
    "proc compare base=prod compare=qc out=diffs outnoequal;
  id id;
run;",
    's |>
  sas_proc_step(
    sas_proc_compare(
      base = "prod",
      compare = "qc",
      out = "diffs",
      options = sas_compare_options(outnoequal = TRUE),
      id = id
    )
  )'
  ),
  compare_brief = c(
    "proc compare base=prod compare=qcs brief;
  id id;
run;",
    's |>
  sas_proc_step(
    sas_proc_compare(
      base = "prod",
      compare = "qcs",
      options = sas_compare_options(brief = TRUE),
      id = id
    )
  )'
  ),
  compare_sort = c(
    "proc sort data=qc out=qcs; by id; run;",
    's |> sas_proc_step(sas_proc_sort(data = "qc", out = "qcs", by = id))'
  ),
  print = c(
    "proc print data=vitals noobs label; var subj sbp; where sbp > 125; run;",
    's |>
  sas_proc_step(
    sas_proc_print(
      data = "vitals",
      options = sas_print_options(noobs = TRUE, label = TRUE),
      var = c(subj, sbp),
      where = sas_expr("sbp > 125")
    )
  )'
  ),
  sort = c(
    "proc sort data=labs out=bysubj; by subj descending visit; run;",
    's |> sas_proc_step(sas_proc_sort(data = "labs", out = "bysubj", by = c(subj, desc(visit))))'
  ),
  sort_nodupkey = c(
    "proc sort data=labs out=first nodupkey; by subj; run;",
    's |> sas_proc_step(sas_proc_sort(data = "labs", out = "first", nodupkey = TRUE, by = subj))'
  ),
  transpose = c(
    "proc transpose data=labs out=wide;
  by subj visit;
  id param;
  var aval;
run;",
    's |>
  sas_proc_step(
    sas_proc_transpose(
      data = "labs",
      out = "wide",
      by = c(subj, visit),
      id = param,
      var = aval
    )
  )'
  ),
  rank = c(
    "proc rank data=adlb out=ranked groups=2;
  by arm;
  var chg;
  ranks chg_grp;
run;",
    's |>
  sas_proc_step(
    sas_proc_rank(
      data = "adlb",
      out = "ranked",
      options = sas_rank_options(groups = 2),
      by = arm,
      var = chg,
      ranks = chg_grp
    )
  )'
  ),
  rank_replace = c(
    "proc rank data=adlb out=ranked descending ties=dense;
  var chg;
run;",
    's |>
  sas_proc_step(
    sas_proc_rank(
      data = "adlb",
      out = "ranked",
      options = sas_rank_options(descending = TRUE, ties = "dense"),
      var = chg
    )
  )'
  ),
  transpose_prefix = c(
    "proc transpose data=labs out=wide prefix=v_;
  by subj visit;
  var aval;
run;",
    's |>
  sas_proc_step(
    sas_proc_transpose(
      data = "labs",
      out = "wide",
      options = sas_transpose_options(prefix = "v_"),
      by = c(subj, visit),
      var = aval
    )
  )'
  ),
  format = c(
    "proc format;
  value agegrp low -< 18 = 'Child'
               18 -< 65  = 'Adult'
               65 - high = 'Senior';
  value $sexf 'F' = 'Female' 'M' = 'Male';
run;",
    's |>
  sas_proc_step(
    sas_proc_format(
      value = "agegrp low -< 18 = \'Child\' 18 -< 65 = \'Adult\' 65 - high = \'Senior\'",
      value = "$sexf \'F\' = \'Female\' \'M\' = \'Male\'"
    )
  )'
  ),
  format_yn = c(
    "proc format; value yn 1 = 'Yes' 0 = 'No'; run;",
    's |> sas_proc_step(sas_proc_format(value = "yn 1 = \'Yes\' 0 = \'No\'"))'
  ),
  contents = c(
    "proc contents data=adsl varnum out=meta noprint; run;",
    's |>
  sas_proc_step(
    sas_proc_contents(
      data = "adsl",
      out = "meta",
      options = sas_contents_options(varnum = TRUE, noprint = TRUE)
    )
  )'
  ),
  contents_short = c(
    "proc contents data=bytrt short; run;",
    's |>
  sas_proc_step(
    sas_proc_contents(
      data = "bytrt",
      options = sas_contents_options(short = TRUE)
    )
  )'
  ),
  append = c(
    "proc append base=adsl data=extra; run;",
    's |> sas_proc_append(base = "adsl", data = "extra")'
  ),
  datasets = c(
    "proc datasets library=work nolist; modify adsl; rename age = agey; run; quit;",
    's |>
  sas_proc_datasets(
    library = "work",
    nolist = TRUE,
    modify = "adsl",
    rename = "age = agey"
  )'
  ),
  delete = c(
    "proc delete data=extra; run;",
    's |> sas_proc_delete(data = "extra")'
  )
)

test_that("the calls the PROC guides show are the calls of the translation", {
  ids <- data.frame(id = c(1, 2), usubjid = c("S01", "S02"), visit = c(1, 1), aval = c(120, 131))
  work <- list(
    trial = data.frame(arm = "A", week = 0, aval = 10.2, sex = "F", age = 34),
    vitals = data.frame(arm = "A", subj = "S01", sbp = 128),
    ae = data.frame(arm = "A", sev = "MILD"),
    prod = ids,
    qc = ids,
    qcs = ids,
    labs = data.frame(subj = "S01", visit = 1, param = "ALT", aval = 31),
    adlb = data.frame(arm = "A", subj = "S01", chg = 4.5),
    adsl = data.frame(subj = "S01", age = 34),
    bytrt = data.frame(subj = "S01", age = 34),
    extra = data.frame(subj = "S03", age = 29)
  )
  for (nm in names(guide_calls)) {
    sc <- sas_script(sas_translate(guide_calls[[nm]][1], work = work))
    procs <- Filter(function(nd) startsWith(nd$verb, "sas_proc_"), sc)
    expect_length(procs, 1L)
    got <- parse(text = procs[[1]]$text, keep.source = FALSE)[[1]]
    got$.sas_src <- NULL
    want <- parse(text = guide_calls[[nm]][2], keep.source = FALSE)[[1]]
    expect_identical(got, want, info = nm)
  }
})
