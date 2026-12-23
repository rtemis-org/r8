# setup-conditions.R
# ::R8::
# 2026- EDG rtemis.org

# Starts the check of the conditions that R8 signals during the run
# (`helper-conditions.R`) where `R8_CHECK_CONDITIONS` is `"true"`.
# spec: R8/cleanup#the-check-of-conditions-in-the-tests

if (identical(Sys.getenv("R8_CHECK_CONDITIONS"), "true")) {
  signal_start(environment(), r8_catalog_codes())
}
