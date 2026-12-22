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
    unwrap_declared(r8_check_method(call))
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

# Each call of `calls` is refused in the namespace `ns` with one class and one
# message by R's code and by the core's builders.
expect_refused_alike <- function(ns, calls) {
  refusal <- function(expr) {
    e <- tryCatch(expr, error = identity)
    list(class(e), if (inherits(e, "error")) conditionMessage(e))
  }
  for (call in calls) {
    by_r <- refusal(declare_in(ns, eval(call)))
    by_core <- refusal(built_in_core(ns, call))
    expect_true("error" %in% by_r[[1L]], info = deparse1(call))
    expect_identical(by_core, by_r, info = deparse1(call))
  }
}
