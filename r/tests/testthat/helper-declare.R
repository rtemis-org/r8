# helper-declare.R
# ::R8::
# 2026- EDG rtemis.org

# Evaluates declarations outside any package namespace, so that they belong
# to the namespace `ns` through the option `r8.namespace`.
declare_in <- function(ns, expr) {
  op <- options(r8.namespace = ns)
  on.exit(options(op))
  # Outside any namespace, with the caller's variables visible.
  env <- list2env(
    as.list(parent.frame()),
    envir = new.env(parent = globalenv())
  )
  # The declarations find these helpers where the tests run on an installed
  # package too. The environment of each is that of the call: a function declared
  # here is saved with its environment, which must not hold R8's own on the
  # search path.
  for (name in c("declare_in", "expect_problem", "expect_problem_at")) {
    helper <- get(name, mode = "function")
    environment(helper) <- env
    env[[name]] <- helper
  }
  eval(substitute(expr), envir = env)
}

# Checks that the declaration `call` is refused, and that its problem begins
# with `text`.
expect_problem <- function(call, text) {
  message <- conditionMessage(expect_error(call, class = "r8_error"))
  problem <- sub("^Declaration of `[^`]*` failed:[^\n]*\n- ", "", message)
  expect_identical(substr(problem, 1L, nchar(text)), text)
}

# The RFC 8785 text of a fixture file in tests/testthat/fixtures.
fixture_canonical <- function(file) {
  text <- paste(
    readLines(test_path("fixtures", file), warn = FALSE),
    collapse = "\n"
  )
  R8:::r8_canonical_json(text)
}
