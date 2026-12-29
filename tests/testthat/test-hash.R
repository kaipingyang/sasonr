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
  expect_identical(sasonr.functions:::sas_miss_code(r$work$outa$k), c(1L, 2L, NA, NA, NA, NA))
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

# MULTIDATA: 'Y' -------------------------------------------------------------

hash_md <- function(body) {
  r <- sas_run(paste0(
    "data _null_; length k $4 v 8;\n declare hash h(multidata: 'y');\n h.definekey('k');\n h.definedata('v');\n h.definedone();\n",
    "k = 'a'; v = 1; h.add(); k = 'a'; v = 2; h.add(); k = 'a'; v = 3; h.add(); k = 'b'; v = 9; h.add();\n",
    body,
    "\nrun;"
  ))
  as.character(sas_log(r, echo = FALSE))
}

test_that("MULTIDATA: FIND and FIND_NEXT walk the items of a key in insertion order", {
  r <- sas_run(
    "data ex; input id $ d; datalines;
A 3
B 1
A 1
A 2
;
data out; length id $8 d 8;
  if _n_ = 1 then do;
    declare hash h(dataset: 'ex', multidata: 'y');
    h.definekey('id'); h.definedata('d'); h.definedone();
  end;
  input id $;
  n = 0; d = .; ni = h.num_items;
  rc = h.find();
  do while (rc = 0); n + 1; output; rc = h.find_next(); end;
datalines;
A
B
Z
;"
  )
  out <- r$work$out
  expect_equal(out$id, c("A", "A", "A", "B"))
  expect_equal(out$d, c(3, 1, 2, 1))
  expect_equal(out$n, c(1, 2, 3, 1))
  expect_equal(unique(out$ni), 4)
})

test_that("MULTIDATA: a failing FIND_NEXT or FIND_PREV ends the current item and keeps the PDV", {
  log <- hash_md(paste(
    "k = 'a'; r1 = h.find(); r2 = h.find_next(); r3 = h.find_next(); r4 = h.find_prev(); put 'walk=' r1 r2 r3 r4 'v=' v;",
    "r5 = h.find_next(); r6 = h.find_next(); r7 = h.find_next(); r8 = h.find_prev(); put 'end=' r5 r6 r7 r8 'v=' v;",
    "r9 = h.find(); r10 = h.find_prev(); r11 = h.find_next(); put 'start=' r9 r10 r11 'v=' v;"
  ))
  expect_true("walk=0 0 0 0 v=2" %in% log)
  expect_true("end=0 160038 160038 160038 v=3" %in% log)
  expect_true("start=0 160038 160038 v=1" %in% log)
})

test_that("MULTIDATA: CHECK makes the key's first item current; a failing FIND or CHECK ends it", {
  log <- hash_md(paste(
    "k = 'a'; a1 = h.find(); a2 = h.find_next(); a3 = h.check(); v = .; a4 = h.find_next(); put 'check=' a1 a2 a3 a4 'v=' v;",
    "k = 'a'; b1 = h.find(); k = 'z'; b2 = h.find(); v = .; b3 = h.find_next(); put 'fail=' b1 b2 b3 'v=' v;",
    "k = 'a'; c1 = h.find(); k = 'b'; v = .; c2 = h.find_next(); put 'pdv_key=' c1 c2 'v=' v;"
  ))
  expect_true("check=0 0 0 0 v=2" %in% log)
  expect_true("fail=0 160038 160038 v=." %in% log)
  expect_true("pdv_key=0 0 v=2" %in% log)
})

test_that("MULTIDATA: ADD appends, REPLACE changes every item, REMOVE removes the key; NUM_ITEMS", {
  log <- hash_md(paste(
    "k = 'a'; v = 4; a1 = h.add(); n1 = h.num_items; put 'add=' a1 'n=' n1;",
    "k = 'a'; v = 7; r1 = h.replace(); n2 = h.num_items; v = .; f1 = h.find(); f2 = h.find_next(); put 'replace=' r1 'n=' n2 f1 f2 'v=' v;",
    "k = 'a'; m1 = h.remove(); n3 = h.num_items; m2 = h.remove(); put 'remove=' m1 'n=' n3 m2;"
  ))
  expect_true("add=0 n=5" %in% log)
  expect_true("replace=0 n=5 0 0 v=7" %in% log)
  expect_true("remove=0 n=1 160032" %in% log)
})

test_that("MULTIDATA: REMOVEDUP removes the current item whatever the key in the PDV", {
  log <- hash_md(paste(
    "k = 'z'; d0 = h.removedup(); n0 = h.num_items; put 'none=' d0 'n=' n0;",
    "k = 'a'; f1 = h.find(); f2 = h.find_next(); k = 'b'; d1 = h.removedup(); n1 = h.num_items; g1 = h.find_next(); put 'dup=' f1 f2 d1 'n=' n1 g1;",
    "k = 'a'; v = .; f3 = h.find(); f4 = h.find_next(); put 'left=' f3 f4 'v=' v;",
    "k = 'b'; f5 = h.find(); d2 = h.removedup(); c1 = h.check(); n2 = h.num_items; put 'only=' f5 d2 c1 'n=' n2;"
  ))
  expect_true("none=0 n=4" %in% log)
  expect_true("dup=0 0 0 n=3 160038" %in% log)
  expect_true("left=0 0 v=3" %in% log)
  expect_true("only=0 0 160038 n=2" %in% log)
})

test_that("MULTIDATA: after REMOVE of its key FIND_NEXT walks the removed items", {
  log <- hash_md(
    "k = 'a'; f1 = h.find(); m1 = h.remove(); v = .; f2 = h.find_next(); r = -1; x = h.has_next(result: r); n = h.num_items; put 'gone=' f1 m1 f2 'v=' v 'r=' r 'n=' n;"
  )
  expect_true("gone=0 0 0 v=2 r=1 n=1" %in% log)
})

test_that("MULTIDATA: HAS_NEXT and HAS_PREV set RESULT:", {
  log <- hash_md(paste(
    "r = -1; q = -1; x1 = h.has_next(result: r); x2 = h.has_prev(result: q); put 'none=' x1 x2 r q;",
    "k = 'a'; y = h.find(); y = h.find_next(); x1 = h.has_next(result: r); x2 = h.has_prev(result: q); put 'mid=' x1 x2 r q;",
    "y = h.find_next(); x1 = h.has_next(result: r); put 'last=' x1 r;"
  ))
  expect_true("none=0 0 0 0" %in% log)
  expect_true("mid=0 0 1 1" %in% log)
  expect_true("last=0 0" %in% log)
})

test_that("MULTIDATA: iterators and OUTPUT keep the items of a key in insertion order", {
  r <- sas_run(
    "data src; input k $ v; datalines;
b 1
a 2
c 3
a 4
b 5
;
data it; length dir $1 k $8 v 8;
  declare hash ha(dataset: 'src', multidata: 'y', ordered: 'a');
  ha.definekey('k'); ha.definedata('k', 'v'); ha.definedone();
  declare hiter ia('ha');
  declare hash hd(dataset: 'src', multidata: 'y', ordered: 'd');
  hd.definekey('k'); hd.definedata('k', 'v'); hd.definedone();
  declare hiter id('hd');
  dir = 'a'; rc = ia.first(); do while (rc = 0); output; rc = ia.next(); end;
  dir = 'd'; rc = id.first(); do while (rc = 0); output; rc = id.next(); end;
  dir = 'p'; rc = ia.last(); do while (rc = 0); output; rc = ia.prev(); end;
  k = 'a'; v = 7; ha.add();
  ra = ha.output(dataset: 'outa');
  stop;
run;"
  )
  it <- r$work$it
  expect_equal(it$v[it$dir == "a"], c(2, 4, 1, 5, 3))
  expect_equal(it$v[it$dir == "d"], c(3, 1, 5, 2, 4))
  expect_equal(it$v[it$dir == "p"], c(3, 5, 1, 4, 2))
  expect_equal(r$work$outa$v, c(2, 4, 7, 1, 5, 3))
})

test_that("MULTIDATA: what is not supported fails loud", {
  expect_error(
    hash_md("k = 'a'; rc = h.find(); rc = h.remove(); rc = h.find_prev();"),
    class = "sasonr_unsupported"
  )
  expect_error(
    hash_md("k = 'a'; rc = h.find(); rc = h.removedup(key: 'a');"),
    class = "sasonr_unsupported"
  )
  expect_error(
    sas_run(
      "data _null_; length k $4 v 8; declare hash h(); h.definekey('k'); h.definedata('v'); h.definedone(); k = 'a'; v = 1; h.add(); rc = h.find(); rc = h.find_next(); run;"
    ),
    class = "sasonr_unsupported"
  )
  expect_error(
    sas_run(
      "data _null_; length k $4 v 8; declare hash h(multidata: 'y'); h.definekey('k'); h.definedata('v'); h.definedone(); declare hiter hi('h'); k = 'a'; v = 1; h.add(); rc = hi.first(); run;"
    ),
    class = "sasonr_unsupported"
  )
  expect_error(
    sas_run(
      "data _null_; length k $4 v 8; declare hash h(multidata: 'x'); h.definekey('k'); h.definedone(); run;"
    ),
    class = "sasonr_unsupported"
  )
})
