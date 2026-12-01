# FIRST. and LAST. with several BY variables are hierarchical: a change in a
# BY variable starts a new group in every BY variable after it, so FIRST.B is
# 1 on a row where A changes even when B keeps its value.

test_that("first.b is 1 where a changes and b does not (by a b)", {
  code <- "
data in;
  input a b;
datalines;
1 1
1 2
2 2
2 2
;
run;
data out;
  set in;
  by a b;
  fa = first.a;
  la = last.a;
  fb = first.b;
  lb = last.b;
run;
"
  want <- data.frame(a = c(1, 1, 2, 2), b = c(1, 2, 2, 2),
                     fa = c(1, 0, 1, 0), la = c(0, 1, 0, 1),
                     fb = c(1, 1, 1, 0), lb = c(1, 1, 0, 1))
  for (level in c("auto", "L3")) {
    res <- if (level == "auto") sas_run(code) else sas_run(code, level = "L3")
    expect_identical(as.data.frame(res$work$out), want, label = paste("level", level))
  }
})
