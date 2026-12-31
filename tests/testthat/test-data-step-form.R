# The procedure form of the DATA step (spec 12 sections 9 and 15;
# R/data_step_form.R): each step written in the form gives the products of
# the program path (sas_run() of the same SAS text): WORK, metadata, macro
# variables, log messages.

# the step NOTEs are part of what the two paths must share
withr::local_options(sasonr.step_notes = TRUE)

# The messages of a log (NOTE/WARNING/ERROR with their continuation lines).
form_msgs <- function(s) {
  l <- sas_log(s, echo = FALSE)
  keep <- grepl("^(NOTE|WARNING|ERROR)", l)
  cont <- grepl("^ {6}\\S", l) & !grepl("^ +(real|cpu) time", l)
  out <- character()
  on <- FALSE
  for (i in seq_along(l)) {
    if (keep[i]) {
      out <- c(out, l[i])
      on <- TRUE
    } else if (on && cont[i]) {
      out[length(out)] <- paste(out[length(out)], trimws(l[i]))
    } else {
      on <- FALSE
    }
  }
  out
}

# Run `pre` (SAS, lines 1..), then the form `step(s, src)` for the SAS text
# `text` on the lines after it; the same program through sas_run() in
# another session.  Returns both sessions.
form_vs_program <- function(pre, text, step) {
  n_pre <- length(strsplit(pre, "\n", fixed = TRUE)[[1]])
  n_txt <- length(strsplit(text, "\n", fixed = TRUE)[[1]])
  a <- sas_session()
  sas_run(paste(pre, text, sep = "\n"), session = a)
  b <- sas_session()
  sas_run(pre, session = b)
  step(b, sas_src(n_pre + seq_len(n_txt), text))
  list(program = a, form = b)
}

expect_same_products <- function(r) {
  expect_identical(sas_work(r$form), sas_work(r$program))
  expect_identical(sas_meta(r$form), sas_meta(r$program))
  expect_identical(sas_macro_vars(r$form), sas_macro_vars(r$program))
  expect_identical(form_msgs(r$form), form_msgs(r$program))
}

pre_dm <- "data dm;
  input usubjid $ age aval;
  datalines;
01-001 45 3
01-002 70 .
01-003 12 .A
;
run;"

test_that("a simple derivation (SET, LENGTH, IF/ELSE IF/ELSE, LABEL, FORMAT) equals the program path", {
  text <- "data adsl;
  set dm;
  length agegr $5;
  if age < 18 then agegr = 'CHILD';
  else if age < 65 then agegr = 'ADULT';
  else agegr = 'OLD';
  flag = (aval = .A);
  label agegr = 'Age group';
  format age 5.1;
run;"
  r <- form_vs_program(pre_dm, text, function(s, src) {
    s |>
      sas_data_step(
        data = "adsl",
        set = "dm",
        \(df) {
          df |>
            dplyr::mutate(
              agegr = sas_if_else(
                sas_lt(age, 18) ~ "CHILD",
                sas_lt(age, 65) ~ "ADULT",
                .else = "OLD"
              ),
              flag = sas_eq(aval, sas_na(".A"))
            ) |>
            sas_data_output(
              "adsl",
              attrs = sas_attrs(
                agegr = sas_char(length = 5, label = "Age group"),
                age = sas_num(format = "5.1")
              )
            ) |>
            sas_step()
        },
        .sas_src = src
      )
  })
  expect_same_products(r)
  expect_identical(sas_work(r$form)$adsl$agegr, c("ADULT", "OLD", "CHILD"))
})

pre_have <- "data have;
  input grp $ val;
  datalines;
a 1.1
a 2.2
a 3.3
b 0.1
b 0.2
;
run;"

test_that("a DOW summary (DO UNTIL (LAST.x)) equals the program path", {
  text <- "data want;
  do until (last.grp);
    set have;
    by grp;
    total = sum(total, val);
    n = sum(n, 1);
  end;
  mean = total / n;
run;"
  r <- form_vs_program(pre_have, text, function(s, src) {
    s |>
      sas_data_step(
        data = "want",
        set = "have",
        by = grp,
        dow = TRUE,
        \(df) {
          # VAL (and GRP) come from the last row of each group (the shell)
          df |>
            dplyr::summarise(
              total = sas_rt_sum_acc(val),
              n = sas_rt_sum_acc(rep(1, dplyr::n())),
              .by = grp
            ) |>
            dplyr::mutate(mean = sas_div(total, n)) |>
            sas_data_output("want") |>
            sas_step()
        },
        .sas_src = src
      )
  })
  expect_same_products(r)
  # the sum in row order, one addition per row (1.1 + 2.2 + 3.3 is not 6.6)
  expect_identical(sas_work(r$form)$want$total[1], (1.1 + 2.2) + 3.3)
})

test_that("DO WHILE (NOT LAST.x) is not a DOW loop: the form fails loud", {
  # LAST.x starts at 1: the loop does not run in the first iteration and the
  # step stops looping (the program path writes that); a group summary in the
  # form would be silently wrong
  text <- "data want;
  do while (not last.grp);
    set have;
    by grp;
    total = sum(total, val);
  end;
run;"
  s <- sas_session()
  sas_run(pre_have, session = s)
  expect_error(
    s |>
      sas_data_step(
        data = "want",
        set = "have",
        by = grp,
        dow = TRUE,
        \(df) {
          df |>
            dplyr::summarise(total = sas_rt_sum_acc(val), .by = grp) |>
            sas_data_output("want") |>
            sas_step()
        },
        .sas_src = sas_src(10:16, text)
      ),
    class = "sasonr_unsupported"
  )
})

pre_lr <- "data l;
  input id a;
  datalines;
1 10
3 30
3 31
;
run;
data r;
  input id b;
  datalines;
2 200
3 300
;
run;"

test_that("MERGE with BY and IN= equals the program path", {
  text <- "data out;
  merge l(in=inl) r(in=inr);
  by id;
  only_l = inl and not inr;
  both = inl and inr;
  if last.id then lastflag = 1;
run;"
  r <- form_vs_program(pre_lr, text, function(s, src) {
    s |>
      sas_data_step(
        data = "out",
        merge = list(sas_dataset("l", in_var = inl), sas_dataset("r", in_var = inr)),
        by = id,
        \(df) {
          df |>
            dplyr::mutate(
              only_l = sas_and(inl, sas_not(inr)),
              both = sas_and(inl, inr),
              lastflag = sas_if_else(`last.id` ~ 1, .else = NA)
            ) |>
            sas_data_output("out") |>
            sas_step()
        },
        .sas_src = src
      )
  })
  # LASTFLAG is missing on rows where the assignment does not run (no NOTE in
  # SAS); the form cannot tell that from a generated missing value, so it
  # re-runs the text row by row, and the products still equal the program path
  expect_same_products(r)
})

test_that("a conditional CALL SYMPUTX equals the program path; a deleted row keeps its call", {
  text <- "data _null_;
  set dm end=eof;
  if aval > 0 then call symputx('lastpos', usubjid);
  if eof then call symputx('n', _n_);
run;"
  r <- form_vs_program(pre_dm, text, function(s, src) {
    s |>
      sas_data_step(
        data = "_null_",
        set = "dm",
        end = "eof",
        \(df) {
          df |>
            sas_macro_symputx(lastpos = usubjid, .when = sas_gt(aval, 0)) |>
            sas_macro_symputx(n = as.numeric(dplyr::row_number()), .when = eof) |>
            sas_step()
        },
        .sas_src = src
      )
  })
  expect_same_products(r)
  expect_identical(sas_macro_vars(r$form)$lastpos, "01-001")
  expect_identical(sas_macro_vars(r$form)$n, "3")
})

test_that("sas_if_else() evaluates only the taken branch (no NOTE from the other one)", {
  text <- "data q;
  set dm;
  if age = 45 then y = 0;
  else y = 100 / (age - 45);
run;"
  pre <- "data dm;
  input age;
  datalines;
45
70
;
run;"
  r <- form_vs_program(pre, text, function(s, src) {
    s |>
      sas_data_step(
        data = "q",
        set = "dm",
        \(df) {
          df |>
            dplyr::mutate(
              y = sas_if_else(
                sas_eq(age, 45) ~ 0,
                .else = sas_div(100, sas_sub(age, 45))
              )
            ) |>
            sas_data_output("q") |>
            sas_step()
        },
        .sas_src = src
      )
  })
  expect_same_products(r)
  expect_false(any(grepl("Division by zero", form_msgs(r$form))))
  expect_identical(sas_work(r$form)$q$y, c(0, 4))
})

test_that("a data error in a function written by hand is a placeless NOTE, never a re-run", {
  text <- "data q;
  set dm;
  if age > 50 then y = 1;
  else y = 100 / (age - 45);
run;"
  pre <- "data dm;
  input age;
  datalines;
45
70
;
run;"
  r <- NULL
  expect_warning(
    r <- form_vs_program(pre, text, function(s, src) {
      s |>
        sas_data_step(
          data = "q",
          set = "dm",
          \(df) {
            df |>
              dplyr::mutate(
                y = sas_if_else(
                  sas_gt(age, 50) ~ 1,
                  .else = sas_div(100, sas_sub(age, 45))
                )
              ) |>
              sas_data_output("q") |>
              sas_step()
          },
          .sas_src = src
        )
    }),
    class = "sasonr_data_error"
  )
  # row 1 divides by zero: the function's values, the NOTE without its place
  # (the SAS text gives the echo and the declarations, it does not run)
  expect_identical(sas_work(r$form), sas_work(r$program))
  msgs <- form_msgs(r$form)
  expect_true("NOTE: Division by zero detected." %in% msgs)
  expect_false(any(grepl("_ERROR_=1", sas_log(r$form, echo = FALSE), fixed = TRUE)))
})

test_that("the attributes written in R must equal those of the SAS text", {
  pre <- "data dm;
  input age;
  datalines;
45
;
run;"
  text <- "data q;
  set dm;
  length g $3;
  g = 'abc';
  label age = 'Age';
run;"
  run_form <- function(attrs) {
    s <- sas_session()
    sas_run(pre, session = s)
    s |>
      sas_data_step(
        data = "q",
        set = "dm",
        \(df) df |> dplyr::mutate(g = "abc") |> sas_data_output("q", attrs = attrs) |> sas_step(),
        .sas_src = sas_src(7:12, text)
      )
    sas_work(s)$q
  }
  # the new character variable needs its length
  expect_error(run_form(NULL), class = "sasonr_form_mismatch")
  # the label of AGE comes from the LABEL statement
  expect_error(run_form(sas_attrs(g = sas_char(length = 3))), class = "sasonr_form_mismatch")
  expect_error(
    run_form(sas_attrs(g = sas_char(length = 4), age = sas_num(label = "Age"))),
    class = "sasonr_form_mismatch"
  )
  expect_identical(
    run_form(sas_attrs(g = sas_char(length = 3), age = sas_num(label = "Age")))$g,
    "abc"
  )
})

test_that("the declarations must agree with the SAS text; other forms fail loud", {
  s <- sas_session()
  sas_run(pre_lr, session = s)
  src <- sas_src(1:3, "data o;\n  set l;\nrun;")
  body <- \(df) df |> sas_data_output("o") |> sas_step()
  expect_error(
    sas_data_step(s, data = "o", set = "r", body, .sas_src = src),
    class = "sasonr_form_mismatch"
  )
  expect_error(
    sas_data_step(s, data = "o2", set = "l", body, .sas_src = src),
    class = "sasonr_form_mismatch"
  )
  expect_error(
    sas_data_step(
      s,
      data = "o",
      set = sas_dataset("l", label = "L"),
      body,
      .sas_src = src
    ),
    class = "sasonr_unsupported"
  )
  # the function returns something else than the data frame of the step
  # and writes no rows
  expect_error(
    sas_data_step(s, data = "o", set = "l", \(df) 1, .sas_src = src),
    class = "sasonr_form_mismatch"
  )
  # a column the SAS text does not have
  expect_error(
    sas_data_step(
      s,
      data = "o",
      set = "l",
      \(df) df |> dplyr::mutate(z = 1) |> sas_data_output("o") |> sas_step(),
      .sas_src = src
    ),
    class = "sasonr_form_mismatch"
  )
  # a step that reads conditionally
  src2 <- sas_src(1:3, "data o;\n  if 1 then set l;\nrun;")
  expect_error(
    sas_data_step(s, data = "o", set = "l", body, .sas_src = src2),
    class = "sasonr_unsupported"
  )
})

test_that("the stages fail outside sas_step()", {
  df <- data.frame(x = 1)
  expect_error(sas_macro_symputx(df, a = x), class = "sasonr_error_outside_step")
  expect_error(sas_data_output(df, "a"), class = "sasonr_error_outside_step")
  # evaluated before sas_step() sets up the recorder
  expect_error(
    {
      tmp <- df |> sas_macro_symputx(a = x)
      sas_step(tmp)
    },
    class = "sasonr_error_outside_step"
  )
  res <- df |> sas_macro_symputx(a = x) |> sas_step()
  expect_s3_class(res, "sasonr_ds_result")
  expect_identical(res$symput$a$value, 1)
})

test_that("sas_rt_sum_acc() adds in row order and skips missing values as SUM() does", {
  expect_identical(sas_rt_sum_acc(c(1.1, 2.2, 3.3)), (1.1 + 2.2) + 3.3)
  expect_identical(sas_rt_sum_acc(c(NA, 2, NA)), 2)
  expect_identical(sas_rt_sum_acc(c(NA, NA)), NA_real_)
})

# ---- spec 12 section 15 --------------------------------------------------------

# The session after `pre` (SAS text) and the form `step(s)` without `.sas_src`.
form_by_hand <- function(pre, step) {
  s <- sas_session()
  sas_run(pre, session = s)
  step(s)
  s
}

test_that("sas_data_output() routes rows to the output data sets", {
  s <- form_by_hand(pre_dm, function(s) {
    s |>
      sas_data_step(
        data = c("pos", "rest"),
        set = "dm",
        \(df) {
          df |>
            sas_data_output("pos", keep = "usubjid", .when = sas_gt(aval, 0)) |>
            sas_data_output("rest", .when = !sas_gt(aval, 0)) |>
            sas_step()
        }
      )
  })
  w <- sas_work(s)
  expect_identical(w$pos$usubjid, "01-001")
  expect_identical(names(w$pos), "usubjid")
  expect_identical(w$rest$usubjid, c("01-002", "01-003"))
  expect_error(
    sas_data_output(data.frame(x = 1), "a", keep = 1) |> sas_step(),
    class = "sasonr_error"
  )
})

test_that("a step without .sas_src writes its messages without places and source echo", {
  pre <- "data dm;
  input age aval;
  datalines;
45 1
70 .
;
run;"
  body <- \(df) {
    df |>
      dplyr::mutate(y = sas_add(aval, 1)) |>
      sas_data_output("q") |>
      sas_step()
  }
  s <- form_by_hand(pre, \(s) sas_data_step(s, data = "q", set = "dm", body))
  sub <- s$events[vapply(s$events, `[[`, 1L, "sub") == 2L]
  txt <- unlist(lapply(sub, `[[`, "text"))
  expect_identical(
    txt[nzchar(txt)],
    c(
      "NOTE: Missing values were generated as a result of performing an operation on missing values.",
      "NOTE: There were 2 observations read from the data set WORK.DM.",
      "NOTE: The data set WORK.Q has 2 observations and 3 variables."
    )
  )
  expect_true(all(vapply(sub, function(e) is.null(e$at) && is.null(e$places), NA)))
  # no source echo in the log of the step (the echo of the first submission stays)
  l <- sas_log(s)
  expect_false(any(grepl("^[0-9]+ +data q", l)))
  expect_false(any(grepl("Each place is given by", l, fixed = TRUE)))
  # the same values as the program path; its NOTE keeps its places
  r <- form_vs_program(pre, "data q;\n  set dm;\n  y = aval + 1;\nrun;", \(s, src) {
    sas_data_step(s, data = "q", set = "dm", body, .sas_src = src)
  })
  expect_identical(sas_work(s), sas_work(r$program))
  expect_identical(sas_meta(s), sas_meta(r$program))
  expect_true(any(grepl("^ +1 at 10:", sas_log(r$program, echo = FALSE))))
})

test_that("a data error without .sas_src keeps its value, writes its NOTE and warns in R", {
  pre <- "data dm;
  input age;
  datalines;
45
70
;
run;"
  body <- \(df) {
    df |>
      dplyr::mutate(y = sas_div(100, sas_sub(age, 45))) |>
      sas_data_output("q") |>
      sas_step()
  }
  expect_warning(
    s <- form_by_hand(pre, \(s) sas_data_step(s, data = "q", set = "dm", body)),
    class = "sasonr_data_error"
  )
  expect_true("NOTE: Division by zero detected." %in% sas_log(s, echo = FALSE))
  # with .sas_src the same: the function runs as written
  r <- NULL
  expect_warning(
    r <- form_vs_program(pre, "data q;\n  set dm;\n  y = 100 / (age - 45);\nrun;", \(s, src) {
      sas_data_step(s, data = "q", set = "dm", body, .sas_src = src)
    }),
    class = "sasonr_data_error"
  )
  expect_identical(sas_work(s), sas_work(r$program))
})

test_that("a sas_fn_* data error in a form step written by hand is logged once, placeless", {
  pre <- "data dm;
  input x;
  datalines;
4
-1
;
run;"
  body <- \(df) {
    df |> dplyr::mutate(y = sas_fn_sqrt(x)) |> sas_data_output("q") |> sas_step()
  }
  invalid <- "Invalid argument to function SQRT"
  # without .sas_src: the NOTE without line and column, the merged NOTE
  # without places, the values as an R warning
  w <- 0L
  s <- withCallingHandlers(
    form_by_hand(pre, \(s) sas_data_step(s, data = "q", set = "dm", body)),
    sasonr_data_error = function(c) {
      w <<- w + 1L
      invokeRestart("muffleWarning")
    }
  )
  l <- sas_log(s, echo = FALSE)
  expect_identical(w, 1L)
  expect_identical(sas_work(s)$q$y, c(2, NA))
  expect_identical(sum(grepl(invalid, l, fixed = TRUE)), 1L)
  expect_false(any(grepl(" at [0-9]+ column|at 0:0|Each place is given by", l)))
  # with .sas_src: the same (the SAS text gives the echo, it does not run)
  r <- NULL
  expect_warning(
    r <- form_vs_program(pre, "data q;\n  set dm;\n  y = sqrt(x);\nrun;", \(s, src) {
      sas_data_step(s, data = "q", set = "dm", body, .sas_src = src)
    }),
    class = "sasonr_data_error"
  )
  l <- sas_log(r$form, echo = FALSE)
  expect_identical(sum(grepl(invalid, l, fixed = TRUE)), 1L)
  expect_false(any(grepl(" at line [0-9]+ column|Each place is given by", l)))
  expect_identical(sas_work(r$form), sas_work(r$program))
})

test_that("character values reach the function with their trailing blanks; sas_eq() ignores them", {
  seen <- NULL
  form_by_hand(pre_dm, function(s) {
    s |>
      sas_data_step(
        data = "q",
        set = "dm",
        \(df) {
          seen <<- df$usubjid
          df |>
            dplyr::mutate(one = sas_eq(usubjid, "01-001")) |>
            sas_data_output("q") |>
            sas_step()
        }
      )
  })
  expect_identical(as.vector(seen), c("01-001  ", "01-002  ", "01-003  "))
  expect_identical(sas_eq("AB  ", "AB"), 1)
  expect_identical(sas_eq(c("a", "b "), "b"), c(0, 1))
  expect_identical(sas_eq(c(NA, 1, sas_na(".A")), NA), c(1, 0, 0))
  expect_identical(sas_eq(sas_na(".A"), sas_na(".A")), 1)
  expect_error(sas_eq("1", 1), class = "sasonr_unsupported")
  expect_error(sas_eq(list(1), 1), class = "sasonr_error")
})

test_that("output columns are put in PDV order", {
  text <- "data q;\n  set dm;\n  b = 1;\n  a = 2;\nrun;"
  body <- \(df) {
    df |>
      dplyr::mutate(a = 2, b = 1) |>
      dplyr::select(a, b, dplyr::everything()) |>
      sas_data_output("q") |>
      sas_step()
  }
  r <- form_vs_program(pre_dm, text, \(s, src) {
    sas_data_step(s, data = "q", set = "dm", body, .sas_src = src)
  })
  expect_same_products(r)
  expect_identical(names(sas_work(r$form)$q), c("usubjid", "age", "aval", "b", "a"))
  # without .sas_src: the input variables, then the new ones as the function made them
  s <- form_by_hand(pre_dm, \(s) sas_data_step(s, data = "q", set = "dm", body))
  expect_identical(names(sas_work(s)$q), c("usubjid", "age", "aval", "a", "b"))
})

test_that("attributes: statements in sas_attrs(), the rest derived (first assignment)", {
  # a new character variable without LENGTH has the length of its first
  # assignment: sas_attrs() does not list it
  text <- "data q;\n  set dm;\n  g = 'abc';\n  label age = 'Age';\nrun;"
  r <- form_vs_program(pre_dm, text, \(s, src) {
    s |>
      sas_data_step(
        data = "q",
        set = "dm",
        \(df) {
          df |>
            dplyr::mutate(g = "abc") |>
            sas_data_output("q", attrs = sas_attrs(age = sas_num(label = "Age"))) |>
            sas_step()
        },
        .sas_src = src
      )
  })
  expect_same_products(r)
  expect_identical(descriptor_value(sas_meta(r$form)$q, "lengths", "g"), 3L)
  # a LABEL statement on an input variable: only the label is written, its
  # format comes from the input
  pre <- "data dm;\n  input age;\n  format age 5.1;\n  datalines;\n45\n;\nrun;"
  text2 <- "data q;\n  set dm;\n  label age = 'Age';\nrun;"
  r2 <- form_vs_program(pre, text2, \(s, src) {
    s |>
      sas_data_step(
        data = "q",
        set = "dm",
        \(df) {
          df |>
            sas_data_output("q", attrs = sas_attrs(age = sas_num(label = "Age"))) |>
            sas_step()
        },
        .sas_src = src
      )
  })
  expect_same_products(r2)
  # without .sas_src the length of a new character variable is given
  expect_error(
    form_by_hand(pre_dm, \(s) {
      sas_data_step(s, data = "q", set = "dm", \(df) {
        df |> dplyr::mutate(g = "abc") |> sas_data_output("q") |> sas_step()
      })
    }),
    class = "sasonr_form_mismatch"
  )
  s <- form_by_hand(pre_dm, \(s) {
    sas_data_step(s, data = "q", set = "dm", \(df) {
      df |>
        dplyr::mutate(g = "abc") |>
        sas_data_output("q", attrs = sas_attrs(g = sas_char(length = 5, label = "G"))) |>
        sas_step()
    })
  })
  m <- sas_meta(s)$q
  expect_identical(descriptor_value(m, "lengths", "g"), 5L)
  expect_identical(descriptor_value(m, "labels", "g"), "G")
  expect_identical(sas_work(s, trim = FALSE)$q$g[1], "abc  ")
  # the type of sas_attrs() must be the column's
  expect_error(
    form_by_hand(pre_dm, \(s) {
      sas_data_step(s, data = "q", set = "dm", \(df) {
        df |> sas_data_output("q", attrs = sas_attrs(age = sas_char(length = 3))) |> sas_step()
      })
    }),
    class = "sasonr_form_mismatch"
  )
})

test_that("DOW: the variables the function does not compute come from the last row of each group", {
  s <- form_by_hand(pre_have, \(s) {
    sas_data_step(s, data = "want", set = "have", by = grp, dow = TRUE, \(df) {
      df |>
        dplyr::summarise(total = sas_rt_sum_acc(val), .by = grp) |>
        sas_macro_symputx(lastval = val, .when = sas_true(total)) |>
        sas_data_output("want") |>
        sas_step()
    })
  })
  w <- sas_work(s)$want
  expect_identical(names(w), c("grp", "val", "total"))
  expect_identical(w$val, c(3.3, 0.2))
  expect_identical(sas_macro_vars(s)$lastval, "0.2")
  # one row per BY group
  expect_error(
    form_by_hand(pre_have, \(s) {
      sas_data_step(s, data = "want", set = "have", by = grp, dow = TRUE, \(df) {
        df |> sas_data_output("want") |> sas_step()
      })
    }),
    class = "sasonr_form_mismatch"
  )
  # `dow` must agree with the SAS text
  s2 <- sas_session()
  sas_run(pre_have, session = s2)
  expect_error(
    sas_data_step(
      s2,
      data = "want",
      set = "have",
      by = grp,
      \(df) df |> sas_data_output("want") |> sas_step(),
      .sas_src = sas_src(10:12, "data want;\n  do until (last.grp); set have; by grp; end;\nrun;")
    ),
    class = "sasonr_form_mismatch"
  )
  expect_error(
    sas_data_step(s2, data = "want", merge = "have", by = grp, dow = TRUE, \(df) df),
    class = "sasonr_error"
  )
})

test_that(".sas_src is optional in the procedure form only", {
  s <- sas_session()
  sas_run(pre_dm, session = s)
  expect_error(sas_data_step(s, data = "q", \(work) NULL), class = "sasonr_error")
  expect_error(
    sas_data_step(s, data = "q", set = "dm", \(df) df, .sas_src = "data q; set dm; run;"),
    class = "sasonr_error"
  )
})

test_that("sas_cumsum() is the running total of a sum statement", {
  expect_identical(sas_cumsum(c(1, NA, 2)), c(1, 1, 3))
  expect_identical(sas_cumsum(c(1, 2), init = 10), c(11, 13))
  expect_identical(sas_cumsum(sas_na(".A")), 0)
  expect_identical(sas_cumsum(numeric()), numeric())
  expect_error(sas_cumsum("a"), class = "sasonr_error")
  expect_identical(sas_cumsum(c(NA, 2, NA), init = NA), c(NA, 2, 2))
  # the sum statement per BY group: total + x inside mutate(.by =)
  d <- data.frame(g = c("a", "a", "b"), x = c(1, NA, 5))
  expect_identical(dplyr::mutate(d, t = sas_cumsum(x), .by = g)$t, c(1, 1, 5))
})

test_that("sas_cumsum() resets BY runs and applies the execution mask", {
  # the first row is always a run start
  expect_identical(sas_cumsum(1:3, init = 10, .by = c(FALSE, FALSE, FALSE)), c(11, 13, 16))
  # every run start resets to init
  expect_identical(sas_cumsum(1:3, init = 10, .by = c(TRUE, FALSE, TRUE)), c(11, 13, 13))
  # numeric 0/1 flags are accepted
  expect_identical(sas_cumsum(1:3, .by = c(0, 1, 0)), c(1, 2, 5))
  expect_error(sas_cumsum(1:3, .by = c(TRUE, FALSE)), class = "sasonr_error")
  expect_error(sas_cumsum(1:3, .by = c(TRUE, NA, FALSE)), class = "sasonr_error")
  expect_error(sas_cumsum(1:3, .by = c(0, 2, 0)), class = "sasonr_error")
  # .when runs the sum statement only on the TRUE rows
  expect_identical(sas_cumsum(1:3, .when = c(TRUE, FALSE, TRUE)), c(1, 1, 4))
  expect_identical(sas_cumsum(1:3, init = 10, .when = c(TRUE, FALSE, TRUE)), c(11, 11, 14))
  expect_identical(sas_cumsum(1:3, .when = c(TRUE, NA, TRUE)), c(1, 1, 4))
  expect_identical(sas_cumsum(1:3, .when = TRUE), c(1, 3, 6))
  # a run start resets even on a row where .when is FALSE
  expect_identical(
    sas_cumsum(1:3, .by = c(FALSE, TRUE, FALSE), .when = c(FALSE, FALSE, TRUE)),
    c(0, 0, 3)
  )
  # RETAIN total .; total = sum(total, x);
  expect_identical(
    sas_cumsum(c(NA, NA, 2, NA, NA, 3, NA, NA, NA), init = NA),
    c(NA, NA, 2, 2, 2, 5, 5, 5, 5)
  )
  expect_error(
    sas_cumsum(c(1e308, 1e308), .at = c(7L, 3L)),
    "SAS line 7",
    class = "sasonr_unsupported"
  )
})

test_that("the sum statement adds in row order in double precision", {
  expect_identical(sas_rt_cumsum(c(1e16, 1, -1e16), 0, 3), c(1e16, 1e16, 0))
  tenth <- sas_rt_cumsum(rep(0.1, 10), 0, 10)
  expect_identical(tenth[10], Reduce(`+`, rep(0.1, 10)))
  expect_false(tenth[10] == 1)
  # a missing total stays missing until the first value (SUM(., .) is .)
  expect_identical(sas_rt_cumsum(c(NA, 2, NA), NA_real_, 3), c(NA, 2, 2))
  expect_error(sas_rt_cumsum(c(1e308, 1e308), 0, 2), class = "sasonr_unsupported")
  expect_error(sas_fn_sum(1e308, 1e308), class = "sasonr_unsupported")
  # vectorised and row-by-row code give the same total
  r <- sas_run(
    "data a;
  do i = 1 to 10; x = 0.1; output; end;
run;
data b;
  set a;
  t + x;
run;"
  )
  expect_identical(r$work$b$t[10], Reduce(`+`, rep(0.1, 10)))
  expect_error(
    sas_run("data a; x = 1e308; output; output; run; data b; set a; t + x; run;"),
    class = "sasonr_unsupported"
  )
})

test_that("computed numbers are stored as the program path stores them", {
  pre <- "data dm;
  input age aval;
  datalines;
45 1
70 .A
;
run;"
  # an infinite value: missing, with the NOTE of a mathematical operation
  expect_warning(
    s <- form_by_hand(pre, \(s) {
      sas_data_step(s, data = "q", set = "dm", \(df) {
        df |> dplyr::mutate(y = age * 1e308) |> sas_data_output("q") |> sas_step()
      })
    }),
    class = "sasonr_data_error"
  )
  expect_identical(sas_work(s)$q$y, c(NA_real_, NA_real_))
  expect_true(
    paste(
      "NOTE: Mathematical operations could not be performed.",
      "The results of the operations have been set to missing values."
    ) %in%
      sas_log(s, echo = FALSE)
  )
  # .A + 1 is . in a SAS program; R arithmetic keeps .A. A function written by
  # hand runs as written (its SAS text does not run), so whether the .A came
  # from arithmetic or an assignment is not known: it fails loud, with or
  # without .sas_src
  text <- "data q;\n  set dm;\n  y = aval + 1;\nrun;"
  plus1 <- \(s, src) {
    sas_data_step(
      s,
      data = "q",
      set = "dm",
      \(df) df |> dplyr::mutate(y = aval + 1) |> sas_data_output("q") |> sas_step(),
      .sas_src = src
    )
  }
  expect_error(form_vs_program(pre, text, plus1), class = "sasonr_unsupported")
  # without it: a special missing value the step made fails loud
  expect_error(
    form_by_hand(pre, \(s) {
      sas_data_step(s, data = "q", set = "dm", \(df) {
        df |> dplyr::mutate(y = aval + 1) |> sas_data_output("q") |> sas_step()
      })
    }),
    class = "sasonr_unsupported"
  )
})

test_that("a missing BY value is one group whatever its R form", {
  s <- sas_session(work = list(h = data.frame(g = c(NA, NaN, 1), v = c(1, 2, 3))))
  s |>
    sas_data_step(
      data = "w",
      set = "h",
      by = g,
      dow = TRUE,
      \(df) {
        df |>
          dplyr::summarise(t = sas_rt_sum_acc(v), .by = g) |>
          sas_data_output("w") |>
          sas_step()
      }
    )
  w <- sas_work(s)$w
  expect_identical(w$t, c(3, 3))
  expect_identical(w$v, c(2, 3))
})

test_that("== on a character column in the step function warns once", {
  rlang::reset_warning_verbosity("sasonr_form_eq")
  expect_warning(
    form_by_hand(pre_dm, \(s) {
      sas_data_step(s, data = "q", set = "dm", \(df) {
        df |>
          dplyr::mutate(f = as.numeric(usubjid == "01-001")) |>
          sas_data_output("q") |>
          sas_step()
      })
    }),
    class = "sasonr_form_eq"
  )
})

test_that("a function that differs from its SAS text runs as written", {
  text <- "data q;\n  set dm;\n  y = aval + 1;\nrun;"
  r <- form_vs_program(pre_dm, text, \(s, src) {
    sas_data_step(
      s,
      data = "q",
      set = "dm",
      \(df) {
        df |> dplyr::mutate(y = sas_add(aval, 2)) |> sas_data_output("q") |> sas_step()
      },
      .sas_src = src
    )
  })
  # the function's values (AVAL + 2), not those of the SAS text (AVAL + 1)
  expect_identical(sas_work(r$form)$q$y[1], 5)
  expect_identical(sas_work(r$program)$q$y[1], 4)
  expect_true(all(is.na(sas_work(r$form)$q$y[2:3])))
})

test_that("the function-of-work form names `end` and `dow` as not its arguments", {
  s <- sas_session()
  expect_error(
    sas_data_step(s, data = "q", \(work) NULL, .sas_src = sas_src(1, "data q; run;"), end = "e"),
    "go with `set` or `merge`"
  )
  expect_error(
    sas_data_step(s, data = "q", \(work) NULL, .sas_src = sas_src(1, "data q; run;"), dow = TRUE),
    "go with `set` or `merge`"
  )
})
