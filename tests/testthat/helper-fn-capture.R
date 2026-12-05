# The value of `expr` with every condition it signals (class and message, in
# order); an error ends the evaluation.
fn_capture <- function(expr) {
  conds <- list()
  value <- withCallingHandlers(
    tryCatch(expr, error = function(e) {
      conds[[length(conds) + 1L]] <<- list(class = class(e), msg = conditionMessage(e))
      structure(list(), class = "fn_capture_error")
    }),
    warning = function(w) {
      conds[[length(conds) + 1L]] <<- list(class = class(w), msg = conditionMessage(w))
      invokeRestart("muffleWarning")
    },
    message = function(m) {
      conds[[length(conds) + 1L]] <<- list(class = class(m), msg = conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  list(value = value, conds = conds)
}
