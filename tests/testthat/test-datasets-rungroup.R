# RUN-group processing of PROC DATASETS: the procedure stays active after
# RUN until QUIT or the next step; each RUN group runs when its RUN is read,
# with the options of the PROC DATASETS statement.

dsrg_head <- "data a; x = 1; run;\ndata b; set a; run;\ndata c; set a; run;\n"

# sas_run() with the step NOTEs and on_error = "sas"
dsrg_run <- function(prog, ...) {
  withr::with_options(list(sasonr.step_notes = TRUE, sasonr.on_error = "sas"), sas_run(prog, ...))
}

# The log with the source echo of the lines from program line `from` on.
echo_from <- function(r, from) {
  l <- as.character(sas_log(r, echo = TRUE))
  l[which(startsWith(l, formatC(from, width = -11)))[1]:length(l)]
}

test_that("two DELETE RUN groups run one after the other, each echoed before its NOTEs", {
  r <- dsrg_run(paste0(
    dsrg_head,
    "proc datasets nolist;\n  delete c; run;\n  delete b; run;\nquit;\n"
  ))
  expect_identical(names(r$work), "a")
  expect_identical(
    echo_from(r, 4),
    c(
      "4          proc datasets nolist;",
      "5            delete c; run;",
      "",
      "NOTE: Deleting WORK.C (memtype=DATA).",
      "6            delete b; run;",
      "",
      "NOTE: Deleting WORK.B (memtype=DATA).",
      "7          quit;",
      ""
    )
  )
})

test_that("MODIFY ends at RUN; a MODIFY with more text on its line splits the echo of that line", {
  r <- dsrg_run(paste0(
    dsrg_head,
    "proc datasets nolist;\n  modify a; label x='L'; run;\n  modify a; format x 8.2; run;\nquit;\n"
  ))
  expect_identical(descriptor_value(r$meta$a, "labels", "x"), "L")
  expect_identical(descriptor_value(r$meta$a, "formats", "x")$text, "F8.2")
  expect_identical(
    echo_from(r, 5)[1:8],
    c(
      "5            modify a;",
      "5        !             label x='L'; run;",
      "",
      "NOTE: MODIFY was successful for WORK.A.DATA.",
      "6            modify a;",
      "6        !             format x 8.2; run;",
      "",
      "NOTE: MODIFY was successful for WORK.A.DATA."
    )
  )
})

test_that("a MODIFY statement that does not start its line leaves the echo out", {
  r <- dsrg_run("data a; x = 1; run;\nproc datasets nolist; modify a; label x='L'; run;\nquit;\n")
  expect_match(
    paste(as.character(sas_log(r, echo = TRUE)), collapse = "\n"),
    "no source echo",
    fixed = TRUE
  )
  expect_identical(descriptor_value(r$meta$a, "labels", "x"), "L")
})

test_that("macro statements between RUN groups see the state after the earlier group", {
  prog <- paste0(
    dsrg_head,
    "proc datasets nolist;\n  delete c; run;\n%put SYSINFO=&sysinfo;\n",
    "%put %sysfunc(exist(work.c)) %sysfunc(exist(work.b));\n  delete b; run;\nquit;\n"
  )
  r <- lenient(dsrg_run(prog))
  m <- msgs(r)
  m <- m[!startsWith(m, "NOTE: sasonr used approximate")]
  expect_identical(
    tail(m, 4),
    c(
      "NOTE: Deleting WORK.C (memtype=DATA).",
      "SYSINFO=0",
      "0 1",
      "NOTE: Deleting WORK.B (memtype=DATA)."
    )
  )
})

test_that("SYSINFO is known only after PROC DATASETS", {
  expect_error(dsrg_run("%put &sysinfo;"), class = "sasonr_unsupported")
  expect_error(
    dsrg_run(
      "data a; x = 1; run;\nproc datasets nolist; delete a; run; quit;\ndata b; x = 1; run;\n%put &sysinfo;"
    ),
    class = "sasonr_unsupported"
  )
  r <- dsrg_run(
    "data a; x = 1; run;\nproc datasets nolist;\n  delete a;\nrun;\nquit;\n%put &sysinfo;"
  )
  expect_identical(tail(msgs(r), 1), "0")
})

test_that("TITLE and OPTIONS between RUN groups are open code", {
  prog <- paste0(
    dsrg_head,
    "proc datasets nolist;\n  delete c; run;\ntitle 'T';\noptions nonotes;\noptions notes;\n",
    "  delete b; run;\nquit;\n"
  )
  r <- dsrg_run(prog)
  expect_identical(names(r$work), "a")
  expect_identical(
    echo_from(r, 6),
    c(
      "6          title 'T';",
      "7          options nonotes;",
      "8          options notes;",
      "9            delete b; run;",
      "",
      "NOTE: Deleting WORK.B (memtype=DATA).",
      "10         quit;",
      ""
    )
  )
})

test_that("the next step ends PROC DATASETS after a RUN group (no QUIT)", {
  r <- dsrg_run(paste0(
    dsrg_head,
    "proc datasets nolist;\n  delete c; run;\n  delete b; run;\ndata d; set a; run;\n"
  ))
  expect_identical(sort(names(r$work)), c("a", "d"))
  expect_identical(
    echo_from(r, 6)[1:5],
    c(
      "6            delete b; run;",
      "",
      "NOTE: Deleting WORK.B (memtype=DATA).",
      "",
      "7          data d; set a; run;"
    )
  )
})

test_that("DELETE of a member that does not exist writes a NOTE; the next group runs", {
  prog <- paste0(
    dsrg_head,
    "proc datasets nolist;\n  delete nosuch; run;\n  delete b; run;\nquit;\n%put SYSERR=&syserr;\n"
  )
  r <- dsrg_run(prog)
  expect_identical(sort(names(r$work)), c("a", "c"))
  expect_identical(
    tail(msgs(r), 3),
    c(
      "NOTE: The file WORK.NOSUCH (memtype=DATA) was not found, but appears on a DELETE statement.",
      "NOTE: Deleting WORK.B (memtype=DATA).",
      "SYSERR=0"
    )
  )
  expect_identical(r$status, "ok")
})

test_that("RUN groups outside the implemented scope fail loud", {
  for (prog in c(
    # a group that the next step ends, or the end of the program
    paste0(
      dsrg_head,
      "proc datasets nolist;\n  delete c; run;\n  delete b;\ndata d; x = 1; run;\n"
    ),
    paste0(dsrg_head, "proc datasets nolist;\n  delete c; run;\n  delete b;\n"),
    # KILL acts at the PROC statement
    paste0(dsrg_head, "proc datasets nolist kill;\n run;\n  delete b; run;\nquit;\n"),
    # a group after one that stopped with an ERROR
    paste0(dsrg_head, "proc datasets nolist;\n  modify nosuch; run;\n  delete b; run;\nquit;\n")
  )) {
    expect_error(dsrg_run(prog), class = "sasonr_unsupported", info = prog)
  }
})

test_that("a later RUN group runs as a verb call with the source of the group", {
  s <- sas_session()
  invisible(dsrg_run(dsrg_head, session = s))
  s |>
    sas_proc_datasets(
      nolist = TRUE,
      delete = c,
      .sas_src = sas_src(4:5, "proc datasets nolist;\n  delete c; run;")
    )
  s |> sas_proc_datasets(nolist = TRUE, delete = b, .sas_src = sas_src(6L, "  delete b; run;"))
  expect_identical(names(sas_work(s)), "a")
  expect_error(
    s |> sas_proc_datasets(nolist = TRUE, delete = a, .sas_src = sas_src(7L, "  delete b; run;")),
    class = "sasonr_error"
  )
})
