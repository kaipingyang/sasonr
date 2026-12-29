# The single-value fast paths of the sas_fn_* wrappers give the values,
# conditions and log records of the general wrapper path they bypass, exactly
# (identical() on the bits).

fp_ns <- asNamespace("sasonr")
fp_fn_ns <- asNamespace("sasonr.functions")

# Run `f` on `args` with a fresh run-time state, inside a step (a session is
# bound) or outside: the value (or the error), the warnings and messages, the
# records of the run-time state and the flag of a checked call afterwards.
fp_run <- function(f, args, in_step = TRUE) {
  act <- fp_ns$.active
  old <- fp_ns$sas_rt_active(if (in_step) fp_session else NULL)
  on.exit(fp_ns$sas_rt_active(old), add = TRUE)
  if (in_step) {
    act$rt <- fp_ns$new_rt_state()
  }
  conds <- list()
  keep <- function(cnd) {
    conds[[length(conds) + 1L]] <<- list(class(cnd), conditionMessage(cnd))
  }
  val <- tryCatch(
    withCallingHandlers(
      do.call(f, args),
      warning = function(w) {
        keep(w)
        invokeRestart("muffleWarning")
      },
      message = function(m) {
        keep(m)
        invokeRestart("muffleMessage")
      }
    ),
    error = function(e) list(error = class(e), message = conditionMessage(e))
  )
  list(
    value = val,
    conditions = conds,
    rt = if (!is.null(act$rt)) as.list(act$rt, all.names = TRUE, sorted = TRUE),
    flag = fp_fn_ns$.fn_state$fn_layer
  )
}
fp_session <- fp_ns$SasSession$new()

fp_same <- function(new, ref, args, label, in_step = TRUE) {
  a <- fp_run(new, args, in_step)
  b <- fp_run(ref, args, in_step)
  ok <- identical(a, b, num.eq = FALSE, single.NA = FALSE)
  if (!ok) {
    differ <- names(a)[!mapply(identical, a, b, MoreArgs = list(num.eq = FALSE, single.NA = FALSE))]
    testthat::fail(paste0(
      label,
      " (",
      paste(differ, collapse = ", "),
      "): ",
      paste(deparse(args, control = "hexNumeric"), collapse = " "),
      "\n",
      paste(deparse(a[differ], control = "hexNumeric"), collapse = " "),
      "\n",
      paste(deparse(b[differ], control = "hexNumeric"), collapse = " ")
    ))
  } else {
    testthat::succeed()
  }
  invisible(ok)
}

fp_special <- c(lapply(c("_", LETTERS), function(k) sas_missing(paste0(".", k))))

test_that("a wrapper call inside a step gives the results of the general wrapper path", {
  set.seed(20261207)
  # the wrapper without its fast path: the general call of fn_layer_call()
  general <- function(name) {
    w <- fp_fn_ns[[paste0("sas_fn_", name)]]
    g <- function() NULL
    formals(g) <- formals(w)
    # the last statement of the body (fn_layer_wrap())
    body(g) <- body(w)[[length(body(w))]]
    environment(g) <- environment(w)
    g
  }
  calls <- list(
    list("abs", list(-0.5)),
    list("abs", list(fp_special[[3]])),
    list("sum", list(1, 2, NA_real_)),
    list("max", list(1, fp_special[[2]])),
    list("round", list(1.25, 0.1, .at = c(2L, 3L))),
    list("round", list(1.25, -1, .at = c(2L, 3L))),
    list("round", list(1.25, 0.1)),
    list("substr", list("abcde", 2, 9, .at = c(3L, 41L))),
    list("substr", list("héllo", 2, 2, .at = c(3L, 41L))),
    list("length", list("ab  ")),
    list("upcase", list("ab")),
    list("put", list(1.5, "8.2")),
    list("sqrt", list(-1)),
    list("log", list(c(1, 0, NA)))
  )
  for (cl in calls) {
    for (in_step in c(TRUE, FALSE)) {
      w <- fp_fn_ns[[paste0("sas_fn_", cl[[1]])]]
      fp_same(w, general(cl[[1]]), cl[[2]], cl[[1]], in_step)
    }
  }
  # a wrapper call in the arguments of another and in an implementation
  nested <- function(f) function(x) f(sas_fn_abs(x), 0.1, .at = c(1L, 2L))
  fp_same(nested(sas_fn_round), nested(general("round")), list(-1.26), "nested")
})
