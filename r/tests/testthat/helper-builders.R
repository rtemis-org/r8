# helper-builders.R
# ::R8::
# 2026- EDG rtemis.org

# The code `code` where the core's builders declare: its calls of
# `trait_method()`, `new_trait()`, and `generic()` observe their arguments, and
# the core checks and registers what they give, and `bind_trait()` binds it: the
# result is what the core gives, with `trait`, the trait object. A call of
# `implement()` gives what the core reads it to declare.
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
    call <- trait_call(
      name,
      methods,
      description,
      tag,
      required_fields,
      parent.frame()
    )
    declared <- unwrap_declared(r8_new_trait(call))
    c(declared, trait = list(bind_trait(call[["methods"]], declared)))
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
    call <- generic_call(
      name,
      params,
      description,
      dispatch,
      return_type,
      rules,
      parent.frame()
    )
    declared <- unwrap_declared(r8_new_generic(call))
    methods <- stats::setNames(list(call["method"]), name)
    c(declared, trait = list(bind_trait(methods, declared)))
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

# The trait that `built_in_core()` binds, `built`, is `trait`, the object of the
# same declaration by R's own code: its name, its generics with their formals,
# bodies, and attributes, its default implementations, and its record. The
# functions' environments are those of the two calls.
expect_bound_alike <- function(built, trait) {
  by_core <- unclass(built[["trait"]])
  by_r <- unclass(trait)
  # An empty list holds no part, whether its names are absent or empty.
  given <- function(x) if (length(x) > 0L) x
  expect_identical(class(built[["trait"]]), class(trait))
  expect_identical(names(by_core), names(by_r))
  for (part in names(by_r)) {
    expect_identical(
      given(by_core[[part]]),
      given(by_r[[part]]),
      ignore_function_env = TRUE,
      info = paste(by_r[["name"]], part)
    )
  }
  expect_identical(.r8_traits[[by_r[["name"]]]], built[["trait"]])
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
