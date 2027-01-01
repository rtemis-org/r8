# helper-builders.R
# ::R8::
# 2026- EDG rtemis.org

# The class and the message of the condition that refuses `expr`, and each of
# its problems as `<code> at <path>`.
refusal_of <- function(expr) {
  e <- tryCatch(expr, error = identity)
  p <- if (inherits(e, "r8_error")) e[["problems"]]
  c(
    class(e),
    if (inherits(e, "error")) conditionMessage(e),
    if (!is.null(p)) paste(p[["code"]], "at", p[["path"]])
  )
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

# Each call of `calls`, over the objects `parts` in the namespace `ns`, declares
# the impl that its name states: the positions of its key; its methods, first
# those of earlier calls; and after `has`, those that the class has already.
# The entries that R binds, by the call's name.
expect_impls <- function(ns, parts, calls) {
  bind <- bind_impl
  entries <- list()
  for (i in seq_along(calls)) {
    entry <- NULL
    testthat::with_mocked_bindings(
      declare_in(ns, eval(calls[[i]], list2env(parts, parent = globalenv()))),
      bind_impl = function(entry) {
        entry <<- entry
        bind(entry)
      },
      .package = "R8"
    )
    adopted <- entry[["adopted"]]
    text <- paste(
      c(
        paste0(paste(r8_key_positions(entry[["key"]]), collapse = ", "), ":"),
        names(entry[["fns"]]),
        if (length(adopted) > 0L) c("has", adopted)
      ),
      collapse = " "
    )
    info <- deparse1(calls[[i]])
    expect_identical(text, names(calls)[[i]], info = info)
    expect_identical(entry[["namespace"]], ns, info = info)
    entries[[text]] <- entry
    # R holds the impl's functions under the key that the registry holds.
    expect_setequal(
      names(.r8_impls[[entry[["key"]]]]),
      c(names(entry[["fns"]]), adopted)
    )
    for (m in c(names(entry[["fns"]]), adopted)) {
      at <- entry[["type_name"]]
      if (!grepl(",", at, fixed = TRUE)) {
        held <- r8_impls_defining(entry[["trait_name"]], m, at)
        expect_true(entry[["key"]] %in% held, info = info)
      }
    }
  }
  invisible(entries)
}

# The rule `r` with false in place of a missing answer, as `rule(<condition> ?? FALSE)` holds it.
decided <- function(r) {
  parts <- unclass(r)
  parts[["invariant"]] <- list(`??` = list(parts[["invariant"]], FALSE))
  structure(parts, class = class(r))
}
