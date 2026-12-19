# test-143-version.R
# ::R8::
# 2026- EDG rtemis.org

# The version of the runtime that the package is built with.

test_that("r8runtime_version() returns one version string", {
  v <- r8runtime_version()
  expect_type(v, "character")
  expect_length(v, 1L)
  expect_match(v, "^[0-9]+\\.[0-9]+\\.[0-9]+")
})

test_that("the line on attach names the versions and the threads", {
  # The setting `string_writes` at "direct" adds a second line
  # (test-183-string-writes.R).
  text <- with_opts(
    list(r8.string_writes = "api"),
    r8_startup_text("1.2.3", 5L)
  )
  expect_identical(
    text,
    paste0(
      "R8 1.2.3 (rtemis-r8 ",
      r8runtime_version(),
      "); 5 threads available (option r8.n_threads)"
    )
  )
  expect_match(
    r8_startup_text("1.2.3", 1L),
    "; 1 thread available",
    fixed = TRUE
  )
  # A build without checks says so; this one checks.
  expect_false(grepl("checks no values", text, fixed = TRUE))
})
