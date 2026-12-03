# test-101-read.R
# ::R8.io::
# 2026- EDG rtemis.org

# r8read_table(): what is read, what is inferred, and what is refused. The tests of
# the crate rtemis-r8-io have the texts of each type.

test_that("a file without a type has the types that all its cells have", {
  f <- file_of(
    "mrn,age,x,flag,seen,at,note,none",
    "00123,40,1,TRUE,2024-01-31,2024-01-31T10:00:00Z,\"a, b\",",
    "00456,,2.5,false,2024-02-29,2024-01-31 11:00:00+01:00,,NA",
    "00789,NA,,,,,\"\","
  )
  x <- r8read_table(f)
  expect_identical(
    as.list(x),
    list(
      mrn = c("00123", "00456", "00789"),
      age = c(40L, NA, NA),
      x = c(1, 2.5, NA),
      flag = c(TRUE, FALSE, NA),
      seen = as.Date(c("2024-01-31", "2024-02-29", NA)),
      at = as.POSIXct(c(1706695200, 1706695200, NA), tz = "UTC"),
      note = c("a, b", NA, NA),
      none = c(NA, NA, NA)
    )
  )
  # With `na_quoted = FALSE`, a quoted "" is an empty text.
  expect_identical(r8read_table(f, na_quoted = FALSE)$note, c("a, b", NA, ""))
  x <- r8read_table(f, infer_types = "none")
  expect_true(all(vapply(as.list(x), is.character, NA)))
  expect_identical(x$age, c("40", NA, NA))
  # A cell that does not fit leaves the column the text of the file.
  f <- file_of("a,b,c", "1,TRUE,2024-01-31", "2.50,FALSE,2024-02-30", "x,1,")
  x <- r8read_table(f)
  expect_identical(
    as.list(x),
    list(
      a = c("1", "2.50", "x"),
      b = c("TRUE", "FALSE", "1"),
      c = c("2024-01-31", "2024-02-30", NA)
    )
  )
  expect_identical(dim(r8read_table(file_of("a,b"))), c(0L, 2L))
  # 2^53 is a double, and a whole number beyond it is the text of the file.
  x <- r8read_table(file_of("n,big", "9007199254740992,9007199254740993"))
  expect_identical(x$n, 9007199254740992)
  expect_identical(x$big, "9007199254740993")
})

test_that("a raven of a read stores the types of its vectors and no other", {
  f <- file_of(
    "age,x,flag,seen,at,note",
    "40,1,TRUE,2024-01-31,2024-01-31T10:00:00Z,a",
    ",2.5,false,2024-02-29,2024-01-31 11:00:00+01:00,"
  )
  x <- r8read_table(f)
  # A raven of the same vectors has the same metadata: each column of R's own
  # type stores no type, and the date-time stores its zone.
  same <- do.call(R8::Raven, as.list(x))
  expect_identical(serialize(x, NULL), serialize(same, NULL))
  expect_identical(R8::r8hash(x), R8::r8hash(same))
  expect_identical(
    R8::r8columns(x)$type,
    c(
      "optional integer",
      "optional double [-Inf, Inf] or NaN",
      "optional logical",
      "optional date",
      "optional date-time in UTC",
      "optional character"
    )
  )
})

test_that("a file is read as a declared type", {
  T <- labs_type()
  f <- file_of(labs_lines[1:2])
  x <- r8read_table(f, T)
  expect_true(inherits(x, T))
  expect_identical(x$mrn, "00123")
  expect_identical(x$stage, factor("I", c("I", "II")))
  expect_identical(x$lab, 1.5)
  # A declared number reads a text that inference leaves as it is.
  T2 <- R8::new_table_type(
    "T2",
    list(a = R8::type_double(), b = R8::type_integer())
  )
  x <- r8read_table(file_of("a,b", "007,+5", "1e2,40.0"), T2)
  expect_identical(as.list(x), list(a = c(7, 100), b = c(5L, 40L)))
  # The other columns of an open type are inferred.
  T3 <- R8::new_table_type("T3", list(a = R8::type_character()), open = TRUE)
  x <- r8read_table(file_of("a,b", "1,2"), T3)
  expect_identical(as.list(x), list(a = "1", b = 2L))
  expect_identical(
    r8read_table(file_of("a,b", "1,2"), T3, infer_types = "none")$b,
    "2"
  )
  # A type_table() gives a raven that satisfies it.
  x <- r8read_table(
    f,
    R8::type_table(list(lab = R8::type_double()), open = TRUE)
  )
  expect_true(inherits(x, R8::Raven))
  expect_error(
    r8read_table(
      f,
      R8::type_table(list(age = R8::type_double(max = 5)), open = TRUE)
    ),
    class = "r8_error_value_problems"
  )
  expect_error(
    r8read_table(file_of("a,c", "1,2"), T2),
    class = "r8_error_value_problems"
  )
  # A factor of open levels has those of its cells, in code-point order.
  T4 <- R8::new_table_type("T4", list(g = R8::type_factor_open()))
  expect_identical(
    levels(r8read_table(file_of("g", "b", "a", "B"), T4)$g),
    c("B", "a", "b")
  )
})

test_that("a declared date-time column holds the zone of its type, and an open factor its flag", {
  T <- R8::new_table_type(
    "Zoned",
    list(
      tokyo = R8::type_posixct(zone = "Asia/Tokyo"),
      unset = R8::type_posixct(),
      open = R8::type_posixct_open(),
      grade = R8::type_factor_open(ordered = TRUE)
    )
  )
  f <- file_of(
    "tokyo,unset,open,grade",
    "2026-03-01T00:00:00Z,2026-03-01T00:00:00Z,2026-03-01T00:00:00Z,lo",
    "2026-03-02T00:00:00Z,2026-03-02T00:00:00Z,2026-03-02T00:00:00Z,hi"
  )
  x <- r8read_table(f, T)
  instants <- as.POSIXct(c("2026-03-01", "2026-03-02"), tz = "UTC")
  expect_identical(x$tokyo, .POSIXct(as.numeric(instants), tz = "Asia/Tokyo"))
  expect_identical(x$unset, .POSIXct(as.numeric(instants), tz = ""))
  expect_identical(x$open, .POSIXct(as.numeric(instants), tz = ""))
  expect_identical(
    x$grade,
    factor(c("lo", "hi"), levels = c("hi", "lo"), ordered = TRUE)
  )
})

test_that("texts that do not read are listed once, with the call that converts them", {
  T <- labs_type()
  f <- file_of(labs_lines)
  e <- expect_error(r8read_table(f, T), class = "r8_value_error")
  text <- conditionMessage(e)
  expect_match(text, "5 cells of 4 rows", fixed = TRUE)
  expect_match(
    text,
    "lab    \"<0.1\"        2 cells, first in row 2",
    fixed = TRUE
  )
  expect_match(
    text,
    "recode_in = list(seen = c(\"2024-02-30\" = ), stage = c(\"III\" = ), lab = c(\"<0.1\" = , \"hemol\" = ))",
    fixed = TRUE
  )
  expect_match(
    text,
    "Suggestion: r8check_file(f, T) gives a report",
    fixed = TRUE
  )
  expect_true(inherits(e[["report"]], "R8io::FileReport"))
  codes <- list(
    seen = c("2024-02-30" = as.Date("2024-03-01")),
    stage = c("III" = "II"),
    lab = c("<0.1" = 0.1)
  )
  # What reads is then checked against the type.
  expect_error(
    r8read_table(f, T, recode_in = codes, na_strings_in = list(lab = "hemol")),
    class = "r8_error_value_problems"
  )
  x <- r8read_table(
    file_of(labs_lines[-c(4, 5)]),
    T,
    recode_in = codes,
    na_strings_in = list(lab = "hemol")
  )
  expect_identical(x$lab, c(1.5, 0.1))
  expect_identical(x$seen, as.Date(c("2024-01-31", "2024-03-01")))
  # A text of the next file is another decision.
  refuses(
    r8read_table(
      file_of(labs_lines[1:3], "00900,3,,I,<0.2"),
      T,
      recode_in = codes
    ),
    "\"<0.2\"  1 cell, first in row 3"
  )
})

test_that("a value that a text reads as is one that the column admits", {
  T <- labs_type()
  f <- file_of(labs_lines)
  argument <- function(recode, text, ...) {
    refuses(
      r8read_table(f, T, recode_in = recode, ...),
      text,
      "r8_argument_error"
    )
  }
  argument(list(lab = c("<0.1" = -1)), "Expected:   a number at least 0")
  argument(
    list(lab = c("<0.1" = "low")),
    "a value of another type for \"<0.1\""
  )
  argument(list(lab = c("1.5" = 2)), "which reads as it is")
  argument(list(lab = c("<0.1" = NA)), "na_strings_in = list(lab = \"<0.1\")")
  argument(list(lab = c("NA" = 1)), "makes missing")
  argument(
    list(lab = c("hemol" = 1)),
    "makes missing",
    na_strings_in = list(lab = "hemol")
  )
  argument(list(lab = c("x" = 1, "x" = 2)), "two values")
  argument(list(lab = 1), "values named by their texts")
  argument(list(1), "by the names of columns")
  refuses(
    r8read_table(f, T, recode_in = list(labs = c("x" = 1))),
    "`labs` is not a column of the table.",
    "r8_error_unknown_column"
  )
  argument(list(stage = c("III" = "IV")), "another type")
  refuses(
    r8read_table(f, recode_in = list(lab = c("<0.1" = 1))),
    "whose type is not declared",
    "r8_argument_error"
  )
  # A text that does not occur is no error.
  expect_identical(
    nrow(r8read_table(
      file_of(labs_lines[1:2]),
      T,
      recode_in = list(lab = c("x" = 1))
    )),
    1L
  )
})

test_that("missing cells are the texts that are given", {
  f <- file_of("a,s", "-99,x", "1,-99", ",", "NA,NA", "unk,\"NA\"", "2,\"\"")
  x <- r8read_table(
    f,
    na_strings = c("", "NA", "unk"),
    na_strings_in = list(a = "-99")
  )
  expect_identical(x$a, c(NA, 1L, NA, NA, NA, 2L))
  # A missing code makes a quoted cell missing, as read.csv() and readr read it.
  expect_identical(x$s, c("x", "-99", NA, NA, NA, NA))
  x <- r8read_table(f, na_strings = "")
  expect_identical(x$s, c("x", "-99", NA, "NA", "NA", NA))
  # With `na_quoted = FALSE`, a quoted "" and "NA" are texts, unless `na_strings_in`
  # names them.
  x <- r8read_table(f, na_strings = c("", "NA", "unk"), na_quoted = FALSE)
  expect_identical(x$s, c("x", "-99", NA, NA, "NA", ""))
  x <- r8read_table(
    f,
    na_strings_in = list(s = c("NA", "")),
    na_quoted = FALSE
  )
  expect_identical(x$s, c("x", "-99", NA, NA, NA, NA))
  expect_identical(r8read_table(f, na_strings = character())$s[[4]], "NA")
  # A column of missing cells and quoted texts alone holds the texts, with
  # `na_quoted = FALSE`, and is missing otherwise.
  g <- file_of("id,s", "1,", "2,\"\"", "3,NA", "4,\"NA\"")
  expect_identical(r8read_table(g, na_quoted = FALSE)$s, c(NA, "", NA, "NA"))
  expect_identical(r8read_table(g)$s, rep(NA, 4L))
  refuses(r8read_table(g, na_quoted = NA), "TRUE or FALSE", "r8_argument_error")
  T <- R8::new_table_type(
    "M",
    list(a = R8::type_integer(), s = R8::type_option(R8::type_character()))
  )
  expect_error(
    r8read_table(f, T, na_strings_in = list(a = c("-99", "unk"))),
    class = "r8_error_value_problems"
  )
  refuses(
    r8read_table(f, na_strings = NA),
    "`na_strings`",
    "r8_argument_error"
  )
  refuses(
    r8read_table(f, na_strings_in = list(z = "1")),
    "`z` is not a column of the table.",
    "r8_error_unknown_column"
  )
  refuses(
    r8read_table(f, na_strings_in = c(a = "1")),
    "by the names of columns",
    "r8_argument_error"
  )
})

test_that("a malformed file is an error that gives the line", {
  broken <- function(lines, text, ...) {
    refuses(r8read_table(file_of(lines), ...), text, "r8_file_error")
  }
  broken(c("a,b", "1,\"2"), "cell in line 2 is not closed")
  broken(c("a,b", "\"1\"x,2"), "line 2 has characters after its closing quote")
  broken(c("a,a", "1,2"), "two columns are named `a`")
  broken(c("a,", "1,2"), "column 2 has no name")
  broken(character(), "no header")
  refuses(
    r8read_table(file_of("a,b", "1,2", "3", "4,5,6")),
    "2 lines with another number of cells than the 2 of the header: line 3 has 1, line 4 has 3.",
    "r8_error_lines_unequal"
  )
  f <- tempfile(fileext = ".csv")
  on.exit(unlink(f))
  writeBin(c(charToRaw("a\ncaf"), as.raw(0xe9), charToRaw("\n")), f)
  refuses(r8read_table(f), "byte 4 of line 2 is not valid", "r8_file_error")
  expect_identical(r8read_table(f, encoding = "latin1")$a, "café")
  writeBin(
    c(
      as.raw(c(0xff, 0xfe)),
      iconv("a\n€\n", "UTF-8", "UTF-16LE", toRaw = TRUE)[[1]]
    ),
    f
  )
  expect_identical(r8read_table(f)$a, "€")
  writeBin(charToRaw("a\n\x80\n"), f)
  expect_identical(r8read_table(f, encoding = "windows-1252")$a, "€")
})

test_that("the format is the name's, or the argument's", {
  expect_identical(
    dim(r8read_table(file_of("a\tb", "1\t2", ext = ".tsv"))),
    c(1L, 2L)
  )
  f <- file_of("a;b", "1;2", ext = ".txt")
  refuses(
    r8read_table(f),
    "ends in no format that is read",
    "r8_error_format_unknown"
  )
  expect_identical(
    as.list(r8read_table(f, format = "csv", delimiter = ";")),
    list(a = 1L, b = 2L)
  )
  f <- tempfile(fileext = ".csv.gz")
  on.exit(unlink(f))
  con <- gzfile(f, "w")
  writeLines(c("a,b", "1,2"), con)
  close(con)
  expect_identical(as.list(r8read_table(f)), list(a = 1L, b = 2L))
  argument <- function(text, ...) {
    refuses(r8read_table(...), text, "r8_argument_error")
  }
  argument("one ASCII character other than a quote", "x.csv", delimiter = ";;")
  argument("`delimiter`", "x.csv", delimiter = "é")
  argument("`delimiter`", "x.csv", delimiter = "\"")
  argument(
    "`format` fails its declared type.",
    "x.csv",
    format = "xls"
  )
  argument(
    "`infer_types` fails its declared type.",
    "x.csv",
    infer_types = TRUE
  )
  argument("`encoding` fails its declared type.", "x.csv", encoding = "utf8")
  argument("`file` fails its declared type.", c("a", "b"))
  argument("not a table type", "x.csv", type = 1)
  argument("not a table type", "x.csv", type = R8::type_vec(R8::type_double()))
  refuses(r8read_table("no-such.csv"), "is not a file", "r8_file_error")
})

test_that("a long read ends at a time limit", {
  skip_on_cran()
  f <- tempfile(fileext = ".csv")
  on.exit(unlink(f))
  n <- 1e6
  writeLines(c("a,b,c", paste(seq_len(n), "x", stats::runif(n), sep = ",")), f)
  read <- function() {
    setTimeLimit(elapsed = 0.01, transient = TRUE)
    on.exit(setTimeLimit())
    r8read_table(f)
  }
  expect_error(read(), "time limit")
  expect_identical(nrow(r8read_table(f)), as.integer(n))
})

test_that("a date-time reads without seconds and with offsets of two and four digits", {
  f <- file_of(
    "at",
    "2024-03-10 08:15",
    "2024-01-31 10:00:00+01",
    "2024-01-31T10:00:00+0100",
    "2024-01-31 10:00+01:00"
  )
  x <- r8read_table(f)
  expect_identical(
    x$at,
    as.POSIXct(c(1710058500, 1706691600, 1706691600, 1706691600), tz = "UTC")
  )
})

test_that("a declared double refuses a whole number that it does not hold exactly", {
  T <- R8::new_table_type("D", columns = list(x = R8::type_double()))
  f <- file_of("x", "1152921504606846976", "0.1")
  expect_identical(r8read_table(f, T)$x, c(2^60, 0.1))
  refuses(
    r8read_table(file_of("x", "9007199254740993"), T),
    "\"9007199254740993\""
  )
})

test_that("limits that no column reads are refused", {
  f <- file_of("x", "<0.3")
  refuses(
    r8read_table(f, limits = limits(below = 0.5)),
    "no column holds numbers",
    "r8_argument_error"
  )
})

test_that("an inferred column of doubles is finite, and a declared type admits more", {
  f <- tempfile(fileext = ".csv")
  on.exit(unlink(f))
  writeLines(c("x,y", "1,1", "Inf,2", "NaN,3"), f)
  e <- expect_error(r8read_table(f), class = "r8_value_error")
  expect_match(
    conditionMessage(e),
    "type = type_table(columns = list(x = type_option(type_double(infinite = TRUE, nan = TRUE))), open = TRUE)",
    fixed = TRUE
  )
  t <- R8::type_table(
    columns = list(
      x = R8::type_option(R8::type_double(infinite = TRUE, nan = TRUE))
    ),
    open = TRUE
  )
  r <- r8read_table(f, type = t)
  expect_identical(r$x, c(1, Inf, NaN))
  expect_identical(r$y, c(1L, 2L, 3L))
})
