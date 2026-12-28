# test-814-parquet.R
# ::R8::
# 2026- EDG rtemis.org

# Parquet files: those of other writers, typed values under a declared type, and
# clock readings of a time zone.

fixture <- function(name) testthat::test_path("fixtures", name)

test_that("a Parquet file of arrow reads as the types it stores", {
  # The column `d` holds NaN, which a declared type admits.
  t <- type_table(
    columns = list(d = type_double(nan = TRUE, na = TRUE)),
    open = TRUE
  )
  x <- r8read_table(fixture("arrow_zstd.parquet"), type = t, verbosity = 0L)
  expect_s3_class(x, "r8_table")
  df <- r8to_data_frame(x)
  expect_identical(df$i, c(1L, NA, 3L))
  expect_identical(df$d, c(1.5, NaN, NA))
  # A string is a quoted text: "" is a text.
  expect_identical(df$s, c("a", NA, ""))
  expect_identical(df$b, c(TRUE, NA, FALSE))
  expect_identical(df$dt, as.Date(c("2020-01-31", NA, "1969-12-31")))
  # The factor of R is a text without a type, and INT64 is an integer where it fits.
  expect_identical(df$f, c("lo", "hi", NA))
  expect_identical(df$i64, c(1L, 2L, NA))
  expect_identical(df$big, c(2^40, 1, 2))
  # A timestamp adjusted to UTC is an instant whose zone is unset.
  ts <- .POSIXct(
    as.numeric(as.POSIXct("2020-01-31 10:00:00", tz = "UTC")),
    tz = ""
  )
  expect_identical(df$ts, .POSIXct(as.numeric(ts) + c(0, NA, 0.5), tz = ""))
  # A timestamp not adjusted to UTC is a civil date-time, and the clock reading
  # of `time_zone` where it is given.
  expect_identical(df$naive[[1L]], r8as_civil("2020-01-31 10:00:00"))
  ny <- r8read_table(
    fixture("arrow_zstd.parquet"),
    type = t,
    time_zone = "America/New_York",
    verbosity = 0L
  )
  expect_identical(
    r8to_data_frame(ny)$naive[[1L]],
    .POSIXct(as.numeric(ts) + 5 * 3600, tz = "America/New_York")
  )
})

test_that("a value of another type is reported by its text and recoded", {
  Type <- new_table_type(
    "Counts",
    columns = list(
      d = type_integer(na = TRUE),
      dec = type_integer(na = TRUE)
    ),
    open = TRUE
  )
  e <- expect_error(
    r8read_table(fixture("arrow_zstd.parquet"), type = Type),
    class = "r8_value_error"
  )
  expect_match(conditionMessage(e), "\"1.5\"", fixed = TRUE)
  expect_match(conditionMessage(e), "\"1.25\"", fixed = TRUE)
  expect_match(
    conditionMessage(e),
    "recode_in = list(d = c(\"1.5\" = , \"NaN\" = ), dec = c(\"1.25\" = ))",
    fixed = TRUE
  )
  x <- r8read_table(
    fixture("arrow_zstd.parquet"),
    type = Type,
    recode_in = list(d = c("1.5" = 2L), dec = c("1.25" = 1L)),
    na_strings_in = list(d = "NaN"),
    verbosity = 0L
  )
  expect_identical(x$d, c(2L, NA, NA))
  expect_identical(x$dec, c(1L, NA, 3L))
  report <- r8check_file(fixture("arrow_zstd.parquet"), Type)
  expect_identical(report$unread$text, c("1.5", "NaN", "1.25"))
})

test_that("a missing code makes a typed cell missing where it reads as the cell's value", {
  p <- tempfile(fileext = ".parquet")
  on.exit(unlink(p))
  r8write_table(
    Raven(
      n = c(-99L, 5L),
      x = c(-99, 0.5),
      d = as.Date(c("2020-01-31", NA))
    ),
    p,
    verbosity = 0L
  )
  x <- r8read_table(
    p,
    na_strings_in = list(n = "-99.0", x = "-99", d = "2020-01-31"),
    descriptor = FALSE,
    verbosity = 0L
  )
  expect_identical(x$n, c(NA, 5L))
  expect_identical(x$x, c(NA, 0.5))
  expect_identical(x$d, as.Date(c(NA, NA)))
  # A code that reads as another value leaves the cell.
  y <- r8read_table(
    p,
    na_strings_in = list(n = "-9.9", x = "-99.5"),
    descriptor = FALSE,
    verbosity = 0L
  )
  expect_identical(y$n, c(-99L, 5L))
  expect_identical(y$x, c(-99, 0.5))
})

test_that("decimals and clock readings of duckdb read", {
  df <- r8to_data_frame(r8read_table(
    fixture("duck_flat.parquet"),
    verbosity = 0L
  ))
  expect_identical(df$dec, c(2.5, -0.01))
  expect_identical(df$d0, c(7L, NA))
  expect_identical(
    df$ts,
    r8as_civil(c("2020-01-01 10:00:00", NA))
  )
})

test_that("what a Parquet file cannot hold, and the arguments of CSV, are refused", {
  refuses_file(
    r8read_table(fixture("duck_nested.parquet")),
    "`lst`",
    "r8_file_error"
  )
  # Every column that R8 does not read is named with its form, and the
  # suggestion reads with arrow every column whose Arrow type has an R8 kind,
  # INT96 among them, and sets their types.
  e <- refuses_file(
    r8read_table(fixture("arrow_unread.parquet")),
    "holds 3 columns that R8 does not read, and 2 that it reads.",
    "r8_file_error"
  )
  m <- conditionMessage(e)
  for (line in c(
    "`s`   lists or records",
    "`l`   lists or records",
    "`ts`  date-times in the old INT96 form"
  )) {
    expect_match(m, line, fixed = TRUE)
  }
  expect_match(
    m,
    "columns = c(\"id\", \"x\")) reads the other columns",
    fixed = TRUE
  )
  expect_match(
    m,
    "x <- as.data.frame(d[, setdiff(names(d), c(\"s\", \"l\"))]); r8set_types(x, types = )",
    fixed = TRUE
  )

  refuses_file(
    r8read_table(fixture("duck_flat.parquet"), delimiter = ";"),
    "`delimiter` is an argument of a CSV or TSV file",
    "r8_argument_error"
  )
  refuses_file(
    r8read_table(fixture("duck_flat.parquet"), encoding = "latin1"),
    "`encoding` is an argument of a CSV or TSV file",
    "r8_argument_error"
  )
  refuses_file(
    r8read_table(fixture("duck_flat.parquet"), na_quoted = FALSE),
    "`na_quoted` is an argument of a CSV or TSV file",
    "r8_argument_error"
  )
  refuses_file(
    r8read_table(fixture("duck_flat.parquet"), time_zone = "Mars/Olympus"),
    "`time_zone` is \"Mars/Olympus\", which names no time zone of ",
    "r8_error_zone_unknown"
  )
  # A zone near a name of the database is suggested.
  refuses_file(
    r8read_table(fixture("duck_flat.parquet"), time_zone = "America/New_Yrok"),
    "Suggestion: time_zone = \"America/New_York\" in the call names the zone nearest to it",
    "r8_error_zone_unknown"
  )
  f <- file_of("a,b", "1,2")
  refuses_file(
    r8read_table(f, format = "parquet"),
    "does not read",
    "r8_file_error"
  )
})

test_that("a column of Arrow's type Null and one of 16-bit floats read", {
  x <- r8read_table(fixture("pandas_null_half.parquet"), verbosity = 0L)
  expect_identical(x$none, rep(NA, 4L))
  expect_identical(x$half, c(2^-24, NA, 0.0999755859375, -65504))
})

test_that("the call that the refusal of unread columns gives runs as written", {
  for (name in c("arrow_unread.parquet", "duck_nested.parquet")) {
    e <- expect_error(r8read_table(fixture(name)), class = "r8_file_error")
    text <- conditionMessage(e)
    code <- "r8read_table\\(.*\\)(?= reads the other columns)"
    code <- regmatches(text, regexpr(code, text, perl = TRUE))
    x <- suppressMessages(eval(parse(text = code)))
    expect_gt(length(names(x)), 0L)
  }
})

test_that("`columns` reads some columns of a file, in the order given", {
  f <- fixture("arrow_unread.parquet")
  x <- r8read_table(f, columns = c("x", "id"), verbosity = 0L)
  expect_identical(names(x), c("x", "id"))
  expect_identical(x$x, c(1.5, 2.5))
  e <- refuses_file(
    r8read_table(f, columns = c("id", "ts")),
    "`columns` names 1 column of",
    "r8_file_error"
  )
  expect_match(
    conditionMessage(e),
    "`ts`  date-times in the old INT96 form",
    fixed = TRUE
  )

  g <- file_of("id,crp,,crp,n", "a,x,1,2,3", "b,NA,1,2,4")
  y <- r8read_table(g, columns = c("n", "id"), verbosity = 0L)
  expect_identical(names(y), c("n", "id"))
  expect_identical(y$n, 3:4)
  refuses_file(
    r8read_table(g, columns = "idd"),
    "`idd` is not a column",
    "r8_error_unknown_column"
  )
  refuses_file(
    r8read_table(g, columns = c("id", "id")),
    "`columns`",
    "r8_argument_error"
  )
  # The lines of another number of cells are held against the whole header.
  h <- file_of("id,crp", "a,1", "b")
  refuses_file(
    r8read_table(h, columns = "id"),
    "line 3",
    "r8_error_lines_unequal"
  )

  # A column that the type requires and the call leaves out is missing.
  labs <- type_table(columns = list(id = type_character(), n = type_integer()))
  expect_identical(
    names(r8read_table(g, columns = c("n", "id"), type = labs, verbosity = 0L)),
    c("n", "id")
  )
  # A named type puts its own columns in its order.
  Labs <- new_table_type(
    "Labs",
    columns = list(id = type_character(), n = type_integer())
  )
  expect_identical(
    names(r8read_table(g, columns = c("n", "id"), type = Labs, verbosity = 0L)),
    c("id", "n")
  )
  expect_error(
    r8read_table(g, columns = "id", type = labs),
    "`n`",
    fixed = TRUE
  )
  report <- r8check_file(g, labs, columns = c("id", "n"))
  expect_identical(report$columns$column, c("id", "n"))
  expect_identical(nrow(report$unread), 0L)
})

test_that("the code that the refusal of unread columns suggests reads the other columns", {
  skip_if_not_installed("arrow")
  arrow <- function(name) getExportedValue("arrow", name)
  # The code of the suggestion, run as the message gives it.
  suggested <- function(file) {
    e <- expect_error(r8read_table(file), class = "r8_file_error")
    code <- sub(".*then set their types: ", "", conditionMessage(e))
    suppressMessages(eval(parse(text = code), envir = new.env()))
  }
  x <- suggested(fixture("arrow_unread.parquet"))
  expect_identical(names(x), c("id", "x", "ts"))
  expect_identical(x[["x"]], c(1.5, 2.5))
  expect_s3_class(x[["ts"]], "POSIXct")

  # More than ten columns left out: a test of each field's Arrow type keeps
  # the columns of R8's kinds, and INT96 as a date-time.
  Array <- arrow("Array")
  time <- Array[["create"]](c(1L, 2L))[["cast"]](arrow("time32")("s"))
  columns <- stats::setNames(rep(list(time), 11L), paste0("t", 1:11))
  columns[["b"]] <- Array[["create"]](
    list(as.raw(1L), as.raw(2L)),
    type = arrow("binary")()
  )
  columns[["id"]] <- Array[["create"]](c(1L, 2L))
  columns[["at"]] <- Array[["create"]](
    as.POSIXct(c(0, 60), origin = "1970-01-01", tz = "UTC")
  )
  f <- tempfile(fileext = ".parquet")
  on.exit(unlink(f), add = TRUE)
  arrow("write_parquet")(
    do.call(arrow("arrow_table"), columns),
    f,
    use_deprecated_int96_timestamps = TRUE
  )
  e <- expect_error(r8read_table(f), class = "r8_file_error")
  expect_match(
    conditionMessage(e),
    "!inherits(f$type, c(\"Time32\", \"Time64\", \"Binary\", \"LargeBinary\", \"FixedSizeBinary\"))",
    fixed = TRUE
  )
  x <- suggested(f)
  expect_identical(names(x), c("id", "at"))
  expect_identical(as.numeric(x[["at"]]), c(0, 60))

  # Every unread column of an R8 kind through Arrow: the whole file reads.
  g <- tempfile(fileext = ".parquet")
  on.exit(unlink(g), add = TRUE)
  arrow("write_parquet")(
    do.call(arrow("arrow_table"), columns[c("id", "at")]),
    g,
    use_deprecated_int96_timestamps = TRUE
  )
  e <- expect_error(r8read_table(g), class = "r8_file_error")
  expect_match(conditionMessage(e), "x <- arrow::read_parquet(", fixed = TRUE)
  expect_identical(names(suggested(g)), c("id", "at"))

  # No column that a read through Arrow keeps: no suggestion.
  h <- tempfile(fileext = ".parquet")
  on.exit(unlink(h), add = TRUE)
  arrow("write_parquet")(do.call(arrow("arrow_table"), columns["t1"]), h)
  e <- expect_error(r8read_table(h), class = "r8_file_error")
  expect_no_match(conditionMessage(e), "Suggestion", fixed = TRUE)
})

test_that("a CSV date-time without an offset is the clock reading of the zone", {
  f <- file_of(
    "at",
    "2024-06-01 08:15:00",
    "2024-03-10 02:30:00"
  )
  utc <- r8read_table(f, time_zone = "UTC", verbosity = 0L)$at
  expect_identical(
    utc,
    as.POSIXct(c("2024-06-01 08:15:00", "2024-03-10 02:30:00"), tz = "UTC")
  )
  Type <- new_table_type("At", columns = list(at = type_posixct()))
  # New York's clock skips 02:30 on 2024-03-10.
  e <- expect_error(
    r8read_table(f, type = Type, time_zone = "America/New_York"),
    class = "r8_value_error"
  )
  expect_match(conditionMessage(e), "\"2024-03-10 02:30:00\"", fixed = TRUE)
})

test_that("a string of a Parquet file is a text, and its nulls are missing", {
  # A file of nanoparquet, of the texts "", "NA", "NULL", and "x" with a null
  # between.
  f <- fixture("nano_texts.parquet")
  expect_identical(
    r8read_table(f, verbosity = 0L)$s,
    c("", "NA", NA, "NULL", "x")
  )
  expect_identical(
    r8read_table(f, na_strings = c("", "NA", "NULL"), verbosity = 0L)$s,
    c("", "NA", NA, NA, "x")
  )
})
