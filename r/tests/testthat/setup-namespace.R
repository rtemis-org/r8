# setup-namespace.R
# ::R8::
# 2026- EDG rtemis.org

# Gives the tests a top level of their own, as a user's script has. testthat
# evaluates the tests in a copy of R8's namespace, which R reads as R8 while the
# copy holds `.__NAMESPACE__.`, and R8's namespace takes the core's declarations
# alone. Without that entry, topenv() stops at the copy for its `.packageName`,
# and a test declares into `getOption("r8.namespace", "global")`. The copy's
# parent is the global environment, since R's compiler refuses a function whose
# top level encloses a namespace, that of base included.
if (!identical(environment(), asNamespace("R8"))) {
  test_env <- environment()
  rm(list = ".__NAMESPACE__.", envir = test_env)
  parent.env(test_env) <- globalenv()
  rm(test_env)
}
