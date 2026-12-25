# teardown-conditions.R
# ::R8::
# 2026- EDG rtemis.org

# Ends the check of the conditions of R8 that `setup-conditions.R` starts,
# after the last test.

if (identical(Sys.getenv("R8_CHECK_CONDITIONS"), "true")) {
  signal_end()
}
