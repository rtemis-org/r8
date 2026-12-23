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

# `impl()` and `implement()` as the core declares an impl: each passes what R
# binds to `bind`.
declarers_in_core <- function(bind) {
  declare <- function(trait, types, methods, tag_value, env, merge = FALSE) {
    trait <- unclass(trait)
    call <- impl_call(trait, types, methods, tag_value, env)
    observe <- impl_observer(trait, call[["namespace"]][["ns"]], merge)
    bind(unwrap_declared(r8_new_impl(call, observe)))
  }
  convert <- function(converter, source, fn, env) {
    target <- converter_target(converter)
    name <- sub("^.*::", "", attr(target, "r8_name"))
    trait <- list(name = "R8::From", source_given = observed_position(source))
    types <- function() {
      list(
        converter = observed_position(target),
        label = sprintf("r8converter(%s)", name)
      )
    }
    declare(trait, types, list(from = fn), NULL, env)
  }
  list(
    impl = function(
      trait,
      target = NULL,
      methods = list(),
      tag_value = NULL,
      targets = NULL
    ) {
      types <- function() impl_targets(target, targets)
      declare(trait, types, methods, tag_value, parent.frame())
    },
    `implement<-` = function(..., return_type = NULL, value) {
      given <- list(...)
      if (inherits(given[[1L]], "r8_converter")) {
        convert(given[[1L]], given[[2L]], value, parent.frame())
        return(given[[1L]])
      }
      generic <- classify_generic(given[[1L]])
      method <- if (is.null(return_type)) {
        value
      } else {
        impl_method(value, return_type)
      }
      declare(
        generic[["trait"]],
        function() list(types = lapply(given[-1L], observed_position)),
        stats::setNames(list(method), generic[["method"]]),
        NULL,
        parent.frame(),
        merge = TRUE
      )
      given[[1L]]
    }
  )
}

# The positions `x`, each with its members in the order of their names, since
# they have no order of their own. R's own code keeps the attribute `package` of
# the name of an S4 class, which this drops.
positions_ordered <- function(x) {
  lapply(x, function(p) lapply(p[order(names(p))], as.vector))
}

# The core declares each call of `calls`, over the objects `parts` in the
# namespace `ns`, as R's own code does, or refuses it with the same class and
# message. A call whose name is not empty is refused under that code.
expect_impls_alike <- function(ns, parts, calls) {
  codes <- names(calls) %||% character(length(calls))
  for (i in seq_along(calls)) {
    entry <- NULL
    bound <- NULL
    run <- function(with = list()) {
      env <- list2env(c(parts, with), parent = globalenv())
      call <- calls[[i]]
      refusal_of(declare_in(ns, eval(call, env)))
    }
    in_r <- function() {
      if (nzchar(codes[[i]])) {
        return(run())
      }
      # R's registration of the impl would leave the core's nothing to do.
      testthat::local_mocked_bindings(
        register_impl = function(entry) {
          entry <<- entry
          invisible(NULL)
        },
        .package = "R8"
      )
      run()
    }
    by_r <- in_r()
    by_core <- run(declarers_in_core(function(x) bound <<- x))
    info <- deparse1(calls[[i]])
    if (nzchar(codes[[i]])) {
      expect_true(paste0("r8_error_", codes[[i]]) %in% by_core, info = info)
      expect_identical(by_core, by_r, info = info)
      next
    }
    expect_false("error" %in% by_r, info = info)
    expect_false("error" %in% by_core, info = info)
    same <- c("trait_name", "key", "namespace", "record")
    expect_identical(bound[same], entry[same], info = info)
    expect_identical(
      tuple_key(bound[["positions"]]),
      entry[["type_name"]],
      info = info
    )
    expect_identical(
      bound[["adopted"]],
      entry[["adopted"]] %||% character(),
      info = info
    )
    expect_identical(
      positions_ordered(bound[["s4_classes"]]),
      positions_ordered(entry[["s4_classes"]]),
      info = info
    )
    # The function of a call of implement() follows those that R holds from
    # earlier ones.
    one <- identical(calls[[i]][[1L]], quote(`<-`))
    kept <- if (one) utils::head(names(entry[["fns"]]), -1L)
    expect_identical(bound[["kept"]], kept %||% character(), info = info)
  }
}
