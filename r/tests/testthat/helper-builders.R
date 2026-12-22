# helper-builders.R
# ::R8::
# 2026- EDG rtemis.org

# The class and the message of the condition that refuses `expr`.
refusal_of <- function(expr) {
  e <- tryCatch(expr, error = identity)
  c(class(e), if (inherits(e, "error")) conditionMessage(e))
}

# Each call of `calls` in the namespace `ns` is refused under the code, or with
# the text, that names it.
expect_refused <- function(ns, calls, run = run_in) {
  for (i in seq_along(calls)) {
    refused <- refusal_of(run(ns, calls[[i]]))
    expect_true(
      any(grepl(names(calls)[[i]], refused, fixed = TRUE)),
      info = paste(c(deparse1(calls[[i]]), refused), collapse = "\n")
    )
  }
}

# The code `code` in the namespace `ns`.
run_in <- function(ns, code) declare_in(ns, eval(code))

# The code `code` where `implement()` gives what the core reads it to declare.
built_in_core <- function(ns, code) {
  `implement<-` <- function(..., return_type = NULL, value) {
    call <- implement_call(list(...), return_type, value, parent.frame())
    unwrap_declared(r8_implement(call))
  }
  declare_in(ns, eval(code))
}

# The core refuses each call of `calls`, of `implement()`, as `expect_refused()`
# states, with the class and the message of R's own code.
expect_refused_alike <- function(ns, calls) {
  expect_refused(ns, calls, built_in_core)
  for (call in calls) {
    expect_identical(
      refusal_of(built_in_core(ns, call)),
      refusal_of(run_in(ns, call)),
      info = deparse1(call)
    )
  }
}
