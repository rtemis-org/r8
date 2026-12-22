# helper-builders.R
# ::R8::
# 2026- EDG rtemis.org

# The code `code` where the core's builders declare: its calls of
# `trait_method()`, `new_trait()`, and `generic()` observe their arguments, and
# the core checks and registers what they give. A call of `implement()` gives
# what the core reads it to declare.
built_in_core <- function(ns, code) {
  trait_method <- function(
    params,
    ...,
    description = "",
    default_impl = NULL,
    stochastic = FALSE,
    dispatch = NULL,
    return_type = NULL,
    rules = list()
  ) {
    call <- method_call(
      params,
      description,
      default_impl,
      stochastic,
      dispatch,
      return_type,
      rules
    )
    table_result(unwrap_declared(r8_check_method(call)))
    call
  }
  new_trait <- function(
    name,
    ...,
    methods = list(),
    description = "",
    tag = NULL,
    required_fields = list()
  ) {
    unwrap_declared(r8_new_trait(trait_call(
      name,
      methods,
      description,
      tag,
      required_fields,
      parent.frame()
    )))
  }
  generic <- function(
    name,
    params,
    ...,
    description = "",
    dispatch = NULL,
    return_type = NULL,
    rules = list()
  ) {
    unwrap_declared(r8_new_generic(generic_call(
      name,
      params,
      description,
      dispatch,
      return_type,
      rules,
      parent.frame()
    )))
  }
  `implement<-` <- function(..., return_type = NULL, value) {
    call <- implement_call(list(...), return_type, value, parent.frame())
    unwrap_declared(r8_implement(call))
  }
  env <- list2env(
    list(
      trait_method = trait_method,
      new_trait = new_trait,
      generic = generic,
      `implement<-` = `implement<-`
    ),
    envir = new.env(parent = globalenv())
  )
  op <- options(r8.namespace = ns)
  on.exit(options(op))
  eval(code, env)
}

# The class and the message of the condition that refuses `expr`.
refusal_of <- function(expr) {
  e <- tryCatch(expr, error = identity)
  c(class(e), if (inherits(e, "error")) conditionMessage(e))
}

# The core's builders refuse each call of `calls` in the namespace `ns` under
# the code, or with the text, that names it.
expect_refused_by_core <- function(ns, calls) {
  for (i in seq_along(calls)) {
    by_core <- refusal_of(built_in_core(ns, calls[[i]]))
    expect_true(
      any(grepl(names(calls)[[i]], by_core, fixed = TRUE)),
      info = paste(c(deparse1(calls[[i]]), by_core), collapse = "\n")
    )
  }
}

# So do they, with the class and the message of R's own code.
expect_refused_alike <- function(ns, calls) {
  expect_refused_by_core(ns, calls)
  for (call in calls) {
    expect_identical(
      refusal_of(built_in_core(ns, call)),
      refusal_of(declare_in(ns, eval(call))),
      info = deparse1(call)
    )
  }
}
