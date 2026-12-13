# DATA step hash objects (DECLARE HASH): the methods, their return codes and
# their effect on the PDV.

hash_put <- function(body) {
  r <- sas_run(paste0(
    "data _null_; length k $4 v 8;\n if _n_ = 1 then do;\n declare hash h();\n h.definekey('k');\n h.definedata('v');\n h.definedone();\n end;\n",
    body,
    "\nrun;"
  ))
  as.character(sas_log(r, echo = FALSE))
}

test_that("ADD, FIND, CHECK, REPLACE, REMOVE and their return codes", {
  expect_true(
    "find=0  v=1" %in%
      hash_put(
        "k = 'one'; v = 1; rc = h.add(); k = 'two'; v = 2; rc = h.add(); k = 'one'; rc = h.find(); put 'find=' rc ' v=' v;"
      )
  )
  expect_true(
    "rc=160038 v=." %in%
      hash_put(
        "k = 'one'; v = 1; rc = h.add(); v = .; k = 'missing'; rc = h.find(); put 'rc=' rc 'v=' v;"
      )
  )
  expect_true(
    "check_a=0  v=10" %in%
      hash_put("k = 'a'; v = 10; rc = h.add(); v = 10; rc = h.check(); put 'check_a=' rc ' v=' v;")
  )
  expect_true(
    "add=0  replace=0  find=0  v=2" %in%
      hash_put(
        "k = 'a'; v = 1; rc1 = h.add(); v = 2; rc2 = h.replace(); v = .; rc3 = h.find(); put 'add=' rc1 ' replace=' rc2 ' find=' rc3 ' v=' v;"
      )
  )
  expect_true(
    "remove=0  find_after=160038" %in%
      hash_put(
        "k = 'a'; v = 1; rc = h.add(); rc_rm = h.remove(); rc_f = h.find(); put 'remove=' rc_rm ' find_after=' rc_f;"
      )
  )
  expect_true(
    "add1=0  add2=160036  v=1" %in%
      hash_put(
        "k = 'a'; v = 1; rc1 = h.add(); v = 2; rc2 = h.add(); rc3 = h.find(); put 'add1=' rc1 ' add2=' rc2 ' v=' v;"
      )
  )
  # the return code in a condition; NUM_ITEMS
  expect_true(
    "n=1 found" %in%
      hash_put(
        "k = 'a'; v = 1; rc = h.add(); n = h.num_items; if h.find() = 0 then put 'n=' n 'found';"
      )
  )
})

test_that("DATASET: loads a lookup table; a FIND per observation", {
  withr::local_options(sasonr.step_notes = TRUE)
  r <- sas_run(
    "data lookup; input id $ grp $; datalines;
a g1
b g2
;
data have; input id $ x; datalines;
a 1
b 2
z 3
;
data out;
  length id $4 grp $2 x 8;
  if _n_ = 1 then do;
    declare hash h(dataset: 'lookup');
    h.definekey('id');
    h.definedata('grp');
    h.definedone();
  end;
  set have;
  rc = h.find();
  if rc ne 0 then grp = 'NA';
run;"
  )
  expect_identical(r$work$out$grp, c("g1", "g2", "NA"))
  expect_identical(r$work$out$rc, c(0, 0, 160038))
  m <- as.character(sas_log(r, echo = FALSE))
  expect_false(any(grepl("^WARNING: Multiple lengths", m)))
  expect_lt(
    match("NOTE: There were 2 observations read from the data set WORK.LOOKUP.", m),
    match("NOTE: There were 3 observations read from the data set WORK.HAVE.", m)
  )
})

test_that("what is not supported fails loud", {
  base <- "data _null_; length k $4 v 8; declare hash h(); h.definekey('k'); h.definedata('v'); h.definedone(); k = 'a'; v = 1;"
  expect_error(sas_run(paste(base, "h.find(); run;")), class = "sasonr_unsupported")
  expect_error(
    sas_run(paste(base, "rc = h.add(); h.output(dataset: 'o'); run;")),
    class = "sasonr_unsupported"
  )
  expect_error(
    sas_run(paste(base, "x = 1; if x = 1 and h.find() = 0 then y = 1; run;")),
    class = "sasonr_unsupported"
  )
  expect_error(sas_run("data _null_; declare hiter it('h'); run;"), class = "sasonr_unsupported")
  expect_error(sas_run("data _null_; rc = h.find(); run;"), class = "sasonr_unsupported")
})

test_that("REPLACE adds a missing key; REMOVE of a missing key returns 160032; DECLARE again is a new object", {
  expect_true(
    "rep=0 n=1 rm=160032" %in%
      hash_put(
        "k = 'a'; v = 1; rep = h.replace(); n = h.num_items; k = 'z'; rm = h.remove(); put rep= n= rm=;"
      )
  )
  r <- sas_run(
    "data _null_; length k $4; do i = 1 to 2; declare hash h(); h.definekey('k'); h.definedone(); k = 'a'; rc = h.add(); n = h.num_items; put n=; end; run;"
  )
  expect_identical(
    grep("^n=", as.character(sas_log(r, echo = FALSE)), value = TRUE),
    c("n=1", "n=1")
  )
})

test_that("ADD and REPLACE with KEY: and DATA: values", {
  p <- hash_put(
    "rc = h.add(key: 'x', data: 5); rc2 = h.replace(key: 'x', data: 6); k = 'x'; v = .; rc3 = h.find(); put rc= rc2= rc3= v=;"
  )
  expect_true("rc=0 rc2=0 rc3=0 v=6" %in% p)
  expect_error(
    sas_run(
      "data _null_; length k $4 v 8; declare hash h(); h.definekey('k'); h.definedata('v'); h.definedone(); rc = h.add(key: 'x'); run;"
    ),
    class = "sasonr_unsupported"
  )
})

test_that("OUTPUT of an ordered hash object writes the data variables in key order", {
  r <- sas_run(
    "data nums; input k @@; datalines;
5 -2 . .A 10 0
;
data _null_;
  length k 8;
  if _n_ = 1 then do;
    declare hash ha(ordered: 'a', dataset: 'nums');
    ha.definekey('k'); ha.definedata('k'); ha.definedone();
    declare hash hd(ordered: 'd', dataset: 'nums');
    hd.definekey('k'); hd.definedata('k'); hd.definedone();
  end;
  rc1 = ha.output(dataset: 'outa');
  rc2 = hd.output(dataset: 'outd');
run;"
  )
  a <- sas_missing(".A")
  expect_identical(sasonr:::sas_miss_code(r$work$outa$k), c(1L, 2L, NA, NA, NA, NA))
  expect_identical(r$work$outa$k[3:6], c(-2, 0, 5, 10))
  expect_identical(r$work$outd$k[1:4], c(10, 5, 0, -2))
  # without ORDERED: the order is the object's internal one
  expect_error(
    sas_run(
      "data _null_; length k 8; declare hash h(); h.definekey('k'); h.definedone(); k = 1; rc = h.add(); h.output(dataset: 'o'); run;"
    ),
    class = "sasonr_unsupported"
  )
})

test_that("a hash iterator walks an ordered hash object; past the end it returns 160038 and starts over", {
  r <- sas_run(
    "data _null_; length k $4 v 8;
  declare hash h(ordered: 'a'); h.definekey('k'); h.definedata('v'); h.definedone();
  k = 'b'; v = 2; h.add(); k = 'a'; v = 1; h.add(); k = 'c'; v = 3; h.add();
  declare hiter hi('h');
  rc = hi.next(); put 'n1=' rc v=;
  rc = hi.next(); rc = hi.next(); rc = hi.next(); put 'past=' rc v=;
  rc = hi.next(); put 'again=' rc v=;
  rc = hi.prev(); put 'p=' rc v=;
run;"
  )
  m <- as.character(sas_log(r, echo = FALSE))
  expect_true(all(c("n1=0 v=1", "past=160038 v=3", "again=0 v=1", "p=160038 v=1") %in% m))
})

test_that("a full walk of a hash iterator keeps its place without searching", {
  n_search <- 0L
  local_mocked_bindings(hiter_search = function(it, codes) {
    n_search <<- n_search + 1L
    match(it$cur, codes)
  })
  walk <- function(n) {
    sas_run(paste0(
      "data _null_; length k 8 s 8; declare hash h(ordered: 'd'); ",
      "h.definekey('k'); h.definedata('k'); h.definedone(); ",
      "do k = 1 to ",
      n,
      "; h.add(); end; declare hiter hi('h'); s = 0; ",
      "rc = hi.next(); do while (rc = 0); s + k; rc = hi.next(); end; ",
      "rc = hi.last(); do while (rc = 0); s + k; rc = hi.prev(); end; put s=; run;"
    ))
  }
  m <- as.character(sas_log(walk(200), echo = FALSE))
  expect_true(paste0("s=", 2 * sum(1:200)) %in% m)
  expect_identical(n_search, 0L)
})

test_that("a hash iterator finds its entry again after ADD and REPLACE during the walk", {
  n_search <- 0L
  local_mocked_bindings(hiter_search = function(it, codes) {
    n_search <<- n_search + 1L
    match(it$cur, codes)
  })
  r <- sas_run(
    "data _null_; length k $4 v 8;
  declare hash h(ordered: 'a'); h.definekey('k'); h.definedata('v'); h.definedone();
  k = 'b'; v = 2; h.add(); k = 'd'; v = 4; h.add();
  declare hiter hi('h');
  rc = hi.next(); put 'n1=' v=;
  k = 'a'; v = 1; h.add(); k = 'c'; v = 3; h.add();
  rc = hi.next(); put 'n2=' v=;
  k = 'c'; v = 30; h.replace();
  rc = hi.next(); put 'n3=' v=;
  rc = hi.prev(); put 'p1=' v=;
  rc = hi.prev(); put 'p2=' v=;
  rc = hi.prev(); put 'p3=' v=;
  rc = hi.prev(); put 'p4=' rc v=;
run;"
  )
  m <- as.character(sas_log(r, echo = FALSE))
  expect_true(all(
    c("n1=v=2", "n2=v=3", "n3=v=4", "p1=v=30", "p2=v=2", "p3=v=1", "p4=160038 v=1") %in% m
  ))
  # one search after the two ADDs; REPLACE of a key keeps the set of keys
  expect_identical(n_search, 1L)
})

test_that("DATASET: with data set options loads the data set as SET reads it", {
  withr::local_options(sasonr.step_notes = TRUE)
  ex <- "data ex; input usubjid $ exdose exstdtc :$10.; datalines;
s1 0 2020-01-01
s1 10 2020-01-08
s2 20 2020-02-01
s3 0 2020-03-01
;
data dm; input usubjid $; datalines;
s1
s2
s3
;
"
  # WHERE= before the first entry of a key is kept
  r <- sas_run(paste0(
    ex,
    "data a; if 0 then set ex(keep=usubjid exdose);
  if _n_ = 1 then do;
    declare hash h(dataset: 'ex(where=(exdose > 0))');
    h.definekey('usubjid'); h.definedata('exdose'); h.definedone();
  end;
  set dm; if h.find() ne 0 then exdose = .; run;"
  ))
  expect_identical(r$work$a$exdose, c(10, 20, NA))
  m <- as.character(sas_log(r, echo = FALSE))
  expect_true(any(grepl(
    "There were 2 observations read from the data set WORK.EX.",
    m,
    fixed = TRUE
  )))
  expect_true(any(grepl("WHERE exdose>0;", m, fixed = TRUE)))
  # KEEP=, RENAME= and a WHERE= on the new name; OBS= counts after WHERE=
  r <- sas_run(paste0(
    ex,
    "data a; length usubjid $8 st $10;
  if _n_ = 1 then do;
    declare hash h(dataset: 'ex(keep=usubjid exstdtc exdose rename=(exstdtc=st exdose=d) where=(d > 0) obs=1)');
    h.definekey('usubjid'); h.definedata('st'); h.definedone(); call missing(st);
  end;
  set dm; rc = h.find(); run;"
  ))
  expect_identical(r$work$a$st, c("2020-01-08", "", ""))
  # other options and a WHERE= on a name the options remove fail loud
  for (o in c("in=x", "where=(exdose > 0) keep=usubjid")) {
    expect_error(
      sas_run(paste0(
        ex,
        "data a; length usubjid $8; declare hash h(dataset: 'ex(",
        o,
        ")'); h.definekey('usubjid'); h.definedone(); run;"
      )),
      class = "sasonr_unsupported"
    )
  }
})
