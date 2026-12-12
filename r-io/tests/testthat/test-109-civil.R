# test-109-civil.R
# ::R8.io::
# 2026- EDG rtemis.org

# Date-times without an offset: civil date-times without `time_zone`, and the
# instants at which the clocks of its zone show them with it. spec: R8/io#the-package

test_that("a date-time without an offset reads as a civil date-time without a zone", {
  f <- file_of(
    "civil,instant,mixed",
    "2024-03-10 02:30,2024-03-10T02:30:00Z,2024-03-10 02:30",
    "2024-11-03T01:30:00.5,2024-11-03 01:30:00+01:00,2024-11-03T01:30:00Z"
  )
  x <- r8read_table(f, verbosity = 0L)
  expect_identical(
    x$civil,
    R8::r8as_civil(c("2024-03-10 02:30", "2024-11-03 01:30:00.5"))
  )
  # A text with an offset is an instant whose zone is unset.
  expect_identical(x$instant, .POSIXct(c(1710037800, 1730593800), tz = ""))
  # A column of texts with and without an offset is text.
  expect_identical(x$mixed, c("2024-03-10 02:30", "2024-11-03T01:30:00Z"))
  expect_identical(
    R8::r8columns(x)$type,
    paste(
      "optional",
      c("civil date-time", "date-time, zone unset", "character")
    )
  )
})

test_that("time_zone reads a date-time without an offset as an instant of its zone", {
  f <- file_of("at", "2024-06-01 08:15", "2024-01-15 23:00")
  # 08:15 in New York in June is 12:15 UTC, and 23:00 in January 04:00 UTC of
  # the next day; the column states the zone it was read in.
  x <- r8read_table(f, time_zone = "America/New_York", verbosity = 0L)
  expect_identical(
    x$at,
    .POSIXct(c(1717244100, 1705377600), tz = "America/New_York")
  )
  # A declared column states the zone of its type.
  T <- R8::type_table(columns = list(at = R8::type_posixct(zone = "UTC")))
  y <- r8read_table(f, type = T, time_zone = "America/New_York", verbosity = 0L)
  expect_identical(y$at, .POSIXct(c(1717244100, 1705377600), tz = "UTC"))
  # A column of texts with and without an offset reads as instants.
  z <- r8read_table(
    file_of("at", "2024-06-01 08:15", "2024-06-01T12:15:00Z"),
    time_zone = "America/New_York",
    verbosity = 0L
  )
  expect_identical(
    z$at,
    .POSIXct(c(1717244100, 1717244100), tz = "America/New_York")
  )
})

test_that("a declared column reads the date-times of its kind alone", {
  civil <- R8::type_table(columns = list(at = R8::type_civil_datetime()))
  e <- expect_error(
    r8read_table(
      file_of("at", "2024-01-31 10:00", "2024-01-31T10:00:00Z"),
      type = civil
    ),
    class = "r8_value_error"
  )
  expect_match(conditionMessage(e), "\"2024-01-31T10:00:00Z\"", fixed = TRUE)
  expect_match(conditionMessage(e), "A civil date-time reads as", fixed = TRUE)
  # Without a zone, a column of instants does not read a text without an offset.
  instant <- R8::type_table(columns = list(at = R8::type_posixct()))
  e <- expect_error(
    r8read_table(file_of("at", "2024-01-31 10:00"), type = instant),
    class = "r8_value_error"
  )
  expect_match(conditionMessage(e), "`time_zone`", fixed = TRUE)
  rep <- r8check_file(
    file_of("at", "2024-01-31T10:00:00Z"),
    R8::type_table(
      columns = list(at = R8::type_option(R8::type_civil_datetime()))
    )
  )
  expect_identical(
    rep$problems$message,
    "must be a civil date-time, such as 2024-01-31 10:00:00"
  )
  rep <- r8check_file(
    file_of("at", "2024-01-31 10:00"),
    R8::type_table(
      columns = list(at = R8::type_option(R8::type_posixct_open()))
    )
  )
  expect_identical(
    rep$problems$message,
    "must be a date-time, such as 2024-01-31T10:00:00Z"
  )
})

test_that("a civil date-time of a table in memory keeps its type", {
  civ <- R8::r8as_civil(c("2024-03-10 02:30", NA))
  raw <- data.frame(n = 1:2)
  raw$at <- civ
  rep <- r8infer(raw, time_zone = "America/New_York")
  same_type(rep$types$at, R8::type_option(R8::type_civil_datetime()))
  expect_identical(
    r8set_types(raw, time_zone = "America/New_York", verbosity = 0L)$at,
    civ
  )
  # A column of texts is read by `time_zone`.
  txt <- data.frame(at = c(rep("2024-06-01 08:15", 10L), NA))
  same_type(
    r8infer(txt)$types$at,
    R8::type_option(R8::type_civil_datetime())
  )
  same_type(
    r8infer(txt, time_zone = "UTC")$types$at,
    R8::type_option(R8::type_posixct(zone = "UTC"))
  )
})

test_that("a civil date-time is written and reads back from CSV and Parquet", {
  x <- R8::Raven(
    n = 1:3,
    at = R8::r8as_civil(c("2024-03-10 02:30", NA, "2024-07-01 12:00:00.5"))
  )
  csv <- tempfile(fileext = ".csv")
  parquet <- tempfile(fileext = ".parquet")
  on.exit(unlink(c(csv, parquet)))
  r8write_table(x, csv, verbosity = 0L)
  expect_identical(
    readLines(csv),
    c("n,at", "1,2024-03-10 02:30:00", "2,", "3,2024-07-01 12:00:00.5")
  )
  expect_identical(r8read_table(csv, verbosity = 0L)$at, x$at)
  r8write_table(x, parquet, verbosity = 0L)
  expect_identical(r8read_table(parquet, verbosity = 0L)$at, x$at)
  # With a zone, the civil date-times of a Parquet file read as instants.
  expect_identical(
    r8read_table(parquet, time_zone = "UTC", verbosity = 0L)$at,
    .POSIXct(c(1710037800, NA, 1719835200.5), tz = "UTC")
  )
})
