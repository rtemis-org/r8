# test-811-read.R
# ::R8::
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
  x <- r8read_table(f, verbosity = 0L)
  expect_identical(
    as.list(x),
    list(
      mrn = c("00123", "00456", "00789"),
      age = c(40L, NA, NA),
      x = c(1, 2.5, NA),
      flag = c(TRUE, FALSE, NA),
      seen = as.Date(c("2024-01-31", "2024-02-29", NA)),
      at = .POSIXct(c(1706695200, 1706695200, NA), tz = ""),
      note = c("a, b", NA, NA),
      none = c(NA, NA, NA)
    )
  )
  # With `missing_if_quoted = FALSE`, a quoted "" is an empty text.
  expect_identical(
    r8read_table(f, missing_if_quoted = FALSE, verbosity = 0L)$note,
    c("a, b", NA, "")
  )
  x <- r8read_table(f, infer_types = "none", verbosity = 0L)
  expect_true(all(vapply(as.list(x), is.character, NA)))
  expect_identical(x$age, c("40", NA, NA))
  # A cell that does not fit leaves the column the text of the file.
  f <- file_of("a,b,c", "1,TRUE,2024-01-31", "2.50,FALSE,2024-02-30", "x,1,")
  x <- r8read_table(f, verbosity = 0L)
  expect_identical(
    as.list(x),
    list(
      a = c("1", "2.50", "x"),
      b = c("TRUE", "FALSE", "1"),
      c = c("2024-01-31", "2024-02-30", NA)
    )
  )
  expect_identical(dim(r8read_table(file_of("a,b"), verbosity = 0L)), c(0L, 2L))
  # 2^53 is a double, and a whole number beyond it is the text of the file.
  x <- r8read_table(
    file_of("n,big", "9007199254740992,9007199254740993"),
    verbosity = 0L
  )
  expect_identical(x$n, 9007199254740992)
  expect_identical(x$big, "9007199254740993")
})

test_that("a raven of a read stores the types of its vectors and no other", {
  f <- file_of(
    "age,x,flag,seen,at,note",
    "40,1,TRUE,2024-01-31,2024-01-31T10:00:00Z,a",
    ",2.5,false,2024-02-29,2024-01-31 11:00:00+01:00,"
  )
  x <- r8read_table(f, verbosity = 0L)
  # A raven of the same vectors has the same metadata: each column of R's own
  # type stores no type, and the date-time stores its unset zone.
  same <- do.call(Raven, as.list(x))
  expect_identical(serialize(x, NULL), serialize(same, NULL))
  expect_identical(r8hash(x), r8hash(same))
  expect_identical(
    r8columns(x)$type,
    c(
      "integer or NA",
      "double or NA",
      "logical or NA",
      "date or NA",
      "date-time or NA, zone unset",
      "character or NA"
    )
  )
})

test_that("a read writes one message of the file, the value, and its size", {
  f <- file_of("id,lab", "1,0.4", "2,<0.1", "3,12")
  name <- f
  # The messages of `expr`, muffled.
  messages_of <- function(expr) {
    texts <- character()
    withCallingHandlers(
      expr,
      message = function(m) {
        texts <<- c(texts, conditionMessage(m))
        invokeRestart("muffleMessage")
      }
    )
    untimed(texts)
  }
  # Without a type, a raven: one line of the time, the text, and the caller.
  m <- messages_of(r8read_table(f))
  expect_length(m, 1L)
  expect_match(m, "^\\d{4}-\\d{2}-\\d{2} \\d{2}:\\d{2}:\\d{2} Read ")
  expect_true(endsWith(
    m,
    paste0(
      " Read ",
      name,
      " as a raven: 3 rows \u00d7 2 columns. [r8read_table]\n"
    )
  ))
  # With a table type, the value is of the type, by its qualified name.
  Lab <- new_table_type(
    "Lab",
    columns = list(id = type_integer(), lab = type_double())
  )
  m <- messages_of(r8read_table(
    f,
    type = Lab,
    recode_in = list(lab = c("<0.1" = 0.05))
  ))
  expect_true(endsWith(
    m,
    paste0(
      " Read ",
      name,
      " as ",
      attr(Lab, "r8_name"),
      ": 3 rows \u00d7 2 columns. [r8read_table]\n"
    )
  ))
  # A type_table() gives a raven; a column of original texts is a column of it.
  open <- type_table(
    columns = list(id = type_integer(), lab = type_double()),
    open = TRUE
  )
  m <- messages_of(r8read_table(
    f,
    type = open,
    recode_in = list(lab = c("<0.1" = 0.05)),
    keep_text_in = "lab"
  ))
  expect_true(endsWith(
    m,
    " as a raven: 3 rows \u00d7 3 columns. [r8read_table]\n"
  ))
  # A Parquet file, by its name.
  p <- tempfile(fileext = ".parquet")
  on.exit(unlink(p), add = TRUE)
  r8write_table(Raven(id = 1:3, lab = c(0.4, 0.05, 12)), p, verbosity = 0L)
  m <- messages_of(r8read_table(p))
  expect_true(endsWith(
    m,
    paste0(
      " Read ",
      p,
      " as a raven: 3 rows \u00d7 2 columns. [r8read_table]\n"
    )
  ))
  # At verbosity 0, no message.
  expect_silent(r8read_table(f, verbosity = 0L))
  # Through the hook, one event of the end of the read.
  seen <- list()
  op <- options(
    r8.progress = list(message = function(event) {
      seen[[length(seen) + 1L]] <<- event
    })
  )
  on.exit(options(op), add = TRUE)
  # The hook takes the line in place of the console, and a handler sees its
  # condition too.
  expect_length(printed(r8read_table(f)), 0L)
  expect_length(seen, 1L)
  expect_identical(seen[[1L]][["level"]], "info")
  expect_identical(seen[[1L]][["phase"]], "end")
  expect_identical(seen[[1L]][["caller"]], "R8::read_table")
  expect_identical(
    untimed(seen[[1L]][["text"]]),
    paste0("Read ", name, " as a raven: 3 rows \u00d7 2 columns.")
  )
  options(op)
  # A read that does not complete writes no message; its error describes the
  # file by its name, rows, and columns.
  m <- character()
  expect_error(
    withCallingHandlers(
      r8read_table(f, type = Lab),
      message = function(c) m <<- c(m, conditionMessage(c))
    ),
    paste0("  Received: the file `", name, "` of 3 rows and 2 columns"),
    fixed = TRUE,
    class = "r8_value_error"
  )
  expect_length(m, 0L)
})

test_that("a read names its file as the call gave it", {
  dir <- tempfile()
  dir.create(file.path(dir, "a"), recursive = TRUE)
  dir.create(file.path(dir, "b"))
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  old <- setwd(dir)
  on.exit(setwd(old), add = TRUE)
  writeLines(c("id,lab", "1,0.4", "2,<0.1"), "a/x.csv")
  writeLines(c("id,lab", "1,0.4", "2,0.1"), "b/x.csv")
  r8write_table(Raven(id = 1:2), "a/x.parquet", verbosity = 0L)
  r8write_table(Raven(id = 1:2), "b/x.parquet", verbosity = 0L)
  # The message of `expr`, muffled.
  message_of <- function(expr) {
    text <- NULL
    withCallingHandlers(expr, message = function(m) {
      text <<- conditionMessage(m)
      invokeRestart("muffleMessage")
    })
    text
  }
  # Two files of one name in two directories give two lines, in each format.
  expect_match(
    message_of(r8read_table("a/x.csv")),
    " Read a/x.csv as a raven",
    fixed = TRUE
  )
  expect_match(
    message_of(r8read_table("b/x.csv")),
    " Read b/x.csv as a raven",
    fixed = TRUE
  )
  expect_match(
    message_of(r8read_table("a/x.parquet")),
    " Read a/x.parquet as a raven",
    fixed = TRUE
  )
  expect_match(
    message_of(r8read_table("b/x.parquet")),
    " Read b/x.parquet as a raven",
    fixed = TRUE
  )
  # A refusal of the read, and the report of the check.
  Lab <- new_table_type(
    "Lab",
    columns = list(id = type_integer(), lab = type_double())
  )
  refuses_file(
    r8read_table("a/x.csv", type = Lab, verbosity = 0L),
    "Received: the file `a/x.csv` of 2 rows and 2 columns"
  )
  expect_identical(r8check_file("a/x.csv", Lab)[["file"]], "a/x.csv")
  # A path in the home directory is named unexpanded.
  refuses_file(
    r8read_table("~/r8-no-such-dir/x.txt"),
    "The name of `~/r8-no-such-dir/x.txt` must end in .csv, .tsv, or .parquet.",
    class = "r8_argument_error"
  )
  refuses_file(
    r8read_table("~/r8-no-such-dir/x.csv"),
    "There is no file `~/r8-no-such-dir/x.csv`.",
    class = "r8_file_error"
  )
})

test_that("a file is read as a declared type", {
  Type <- labs_type()
  f <- file_of(labs_lines[1:2])
  x <- r8read_table(f, type = Type, verbosity = 0L)
  expect_true(inherits(x, Type))
  expect_identical(x$mrn, "00123")
  expect_identical(x$stage, factor("I", c("I", "II")))
  expect_identical(x$lab, 1.5)
  # A declared number reads a text that inference leaves as it is.
  T2 <- new_table_type(
    "T2",
    columns = list(a = type_double(), b = type_integer())
  )
  x <- r8read_table(
    file_of("a,b", "007,+5", "1e2,40.0"),
    type = T2,
    verbosity = 0L
  )
  expect_identical(as.list(x), list(a = c(7, 100), b = c(5L, 40L)))
  # The other columns of an open type are inferred.
  T3 <- new_table_type(
    "T3",
    columns = list(a = type_character()),
    open = TRUE
  )
  x <- r8read_table(file_of("a,b", "1,2"), type = T3, verbosity = 0L)
  expect_identical(as.list(x), list(a = "1", b = 2L))
  expect_identical(
    r8read_table(
      file_of("a,b", "1,2"),
      type = T3,
      infer_types = "none",
      verbosity = 0L
    )$b,
    "2"
  )
  # A type_table() gives a raven that satisfies it.
  x <- r8read_table(
    f,
    type = type_table(columns = list(lab = type_double()), open = TRUE),
    verbosity = 0L
  )
  expect_true(inherits(x, Raven))
  expect_error(
    r8read_table(
      f,
      type = type_table(
        columns = list(age = type_double(max = 5)),
        open = TRUE
      )
    ),
    class = "r8_error_value_problems"
  )
  expect_error(
    r8read_table(file_of("a,c", "1,2"), type = T2),
    class = "r8_error_value_problems"
  )
  # A factor of open levels has those of its cells, in code-point order.
  T4 <- new_table_type("T4", columns = list(g = type_factor_open()))
  expect_identical(
    levels(
      r8read_table(file_of("g", "b", "a", "B"), type = T4, verbosity = 0L)$g
    ),
    c("B", "a", "b")
  )
})

test_that("a declared date-time column holds the zone of its type, and an open factor its flag", {
  Type <- new_table_type(
    "Zoned",
    columns = list(
      tokyo = type_posixct(zone = "Asia/Tokyo"),
      unset = type_posixct(),
      open = type_posixct_open(),
      grade = type_factor_open(ordered = TRUE)
    )
  )
  f <- file_of(
    "tokyo,unset,open,grade",
    "2026-03-01T00:00:00Z,2026-03-01T00:00:00Z,2026-03-01T00:00:00Z,lo",
    "2026-03-02T00:00:00Z,2026-03-02T00:00:00Z,2026-03-02T00:00:00Z,hi"
  )
  x <- r8read_table(f, type = Type, verbosity = 0L)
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
  Type <- labs_type()
  f <- file_of(labs_lines)
  e <- expect_error(r8read_table(f, type = Type), class = "r8_value_error")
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
    "Suggestion: r8check_file(f, Type) gives a report",
    fixed = TRUE
  )
  expect_true(inherits(e[["report"]], "R8::FileReport"))
  codes <- list(
    seen = c("2024-02-30" = as.Date("2024-03-01")),
    stage = c("III" = "II"),
    lab = c("<0.1" = 0.1)
  )
  # What reads is then checked against the type.
  expect_error(
    r8read_table(
      f,
      type = Type,
      recode_in = codes,
      missing_strings_in = list(lab = "hemol")
    ),
    class = "r8_error_value_problems"
  )
  x <- r8read_table(
    file_of(labs_lines[-c(4, 5)]),
    type = Type,
    recode_in = codes,
    missing_strings_in = list(lab = "hemol"),
    verbosity = 0L
  )
  expect_identical(x$lab, c(1.5, 0.1))
  expect_identical(x$seen, as.Date(c("2024-01-31", "2024-03-01")))
  # A text of the next file is another decision.
  refuses_file(
    r8read_table(
      file_of(labs_lines[1:3], "00900,3,,I,<0.2"),
      type = Type,
      recode_in = codes
    ),
    "\"<0.2\"  1 cell, first in row 3"
  )
})

test_that("a value that a text reads as is one that the column admits", {
  Type <- labs_type()
  f <- file_of(labs_lines)
  argument <- function(recode, text, ...) {
    refuses_file(
      r8read_table(f, type = Type, recode_in = recode, ...),
      text,
      "r8_argument_error"
    )
  }
  argument(list(lab = c("<0.1" = -1)), "  Expected: a number at least 0")
  argument(
    list(lab = c("<0.1" = "low")),
    "a value of another type for \"<0.1\""
  )
  argument(list(lab = c("1.5" = 2)), "which reads as it is")
  argument(
    list(lab = c("<0.1" = NA)),
    "missing_strings_in = list(lab = \"<0.1\")"
  )
  argument(list(lab = c("NA" = 1)), "makes missing")
  argument(
    list(lab = c("hemol" = 1)),
    "makes missing",
    missing_strings_in = list(lab = "hemol")
  )
  argument(list(lab = c("x" = 1, "x" = 2)), "two values")
  argument(list(lab = 1), "must be a named vector, not a number")
  argument(list(1), "by the names of columns")
  refuses_file(
    r8read_table(f, type = Type, recode_in = list(labs = c("x" = 1))),
    "`labs` is not a column of the table.",
    "r8_error_unknown_column"
  )
  argument(list(stage = c("III" = "IV")), "another type")
  refuses_file(
    r8read_table(f, recode_in = list(lab = c("<0.1" = 1))),
    "whose type is not declared",
    "r8_argument_error"
  )
  # A text that does not occur is no error.
  expect_identical(
    nrow(r8read_table(
      file_of(labs_lines[1:2]),
      type = Type,
      recode_in = list(lab = c("x" = 1)),
      verbosity = 0L
    )),
    1L
  )
})

test_that("missing cells are the texts that are given", {
  f <- file_of("a,s", "-99,x", "1,-99", ",", "NA,NA", "unk,\"NA\"", "2,\"\"")
  x <- r8read_table(
    f,
    missing_strings = c("", "NA", "unk"),
    missing_strings_in = list(a = "-99"),
    verbosity = 0L
  )
  expect_identical(x$a, c(NA, 1L, NA, NA, NA, 2L))
  # A missing code makes a quoted cell missing, as read.csv() and readr read it.
  expect_identical(x$s, c("x", "-99", NA, NA, NA, NA))
  x <- r8read_table(f, missing_strings = "", verbosity = 0L)
  expect_identical(x$s, c("x", "-99", NA, "NA", "NA", NA))
  # With `missing_if_quoted = FALSE`, a quoted "" and "NA" are texts, unless `missing_strings_in`
  # names them.
  x <- r8read_table(
    f,
    missing_strings = c("", "NA", "unk"),
    missing_if_quoted = FALSE,
    verbosity = 0L
  )
  expect_identical(x$s, c("x", "-99", NA, NA, "NA", ""))
  x <- r8read_table(
    f,
    missing_strings_in = list(s = c("NA", "")),
    missing_if_quoted = FALSE,
    verbosity = 0L
  )
  expect_identical(x$s, c("x", "-99", NA, NA, NA, NA))
  expect_identical(
    r8read_table(f, missing_strings = character(), verbosity = 0L)$s[[4]],
    "NA"
  )
  # A column of missing cells and quoted texts alone holds the texts, with
  # `missing_if_quoted = FALSE`, and is missing otherwise.
  g <- file_of("id,s", "1,", "2,\"\"", "3,NA", "4,\"NA\"")
  expect_identical(
    r8read_table(g, missing_if_quoted = FALSE, verbosity = 0L)$s,
    c(NA, "", NA, "NA")
  )
  expect_identical(r8read_table(g, verbosity = 0L)$s, rep(NA, 4L))
  refuses_file(
    r8read_table(g, missing_if_quoted = NA),
    "TRUE or FALSE",
    "r8_argument_error"
  )
  Type <- new_table_type(
    "M",
    columns = list(
      a = type_integer(),
      s = type_character(allow_missing = TRUE)
    )
  )
  expect_error(
    r8read_table(
      f,
      type = Type,
      missing_strings_in = list(a = c("-99", "unk"))
    ),
    class = "r8_error_value_problems"
  )
  refuses_file(
    r8read_table(f, missing_strings = NA),
    "`missing_strings`",
    "r8_argument_error"
  )
  refuses_file(
    r8read_table(f, missing_strings_in = list(z = "1")),
    "`z` is not a column of the table.",
    "r8_error_unknown_column"
  )
  refuses_file(
    r8read_table(f, missing_strings_in = c(a = "1")),
    "by the names of columns",
    "r8_argument_error"
  )
})

test_that("a malformed file is an error that gives the line", {
  broken <- function(lines, text, ...) {
    refuses_file(r8read_table(file_of(lines), ...), text, "r8_file_error")
  }
  broken(c("a,b", "1,\"2"), "cell in line 2 is not closed")
  broken(c("a,b", "\"1\"x,2"), "line 2 has characters after its closing quote")
  broken(c("a,a", "1,2"), "names `a` twice. [header_repeated]")
  broken(c("a,", "1,2"), "has no name. [header_unnamed]")
  # Each is a record with its code.
  e <- tryCatch(r8read_table(file_of("a,b,a,b", "1,2,3,4")), error = identity)
  expect_s3_class(e, "r8_error_header_repeated")
  expect_match(conditionMessage(e), "names `a` twice", fixed = TRUE)
  e <- tryCatch(r8read_table(file_of("a,,c", "1,2,3")), error = identity)
  expect_s3_class(e, "r8_error_header_unnamed")
  expect_match(conditionMessage(e), "Column 2 of the header of `", fixed = TRUE)
  broken(character(), "no header")
  refuses_file(
    r8read_table(file_of("a,b", "1,2", "3", "4,5,6")),
    "2 lines with another number of cells than the 2 of the header: line 3 has 1, line 4 has 3.",
    "r8_error_lines_unequal"
  )
  f <- tempfile(fileext = ".csv")
  on.exit(unlink(f))
  writeBin(c(charToRaw("a\ncaf"), as.raw(0xe9), charToRaw("\n")), f)
  refuses_file(
    r8read_table(f),
    "byte 4 of line 2 is not valid",
    "r8_file_error"
  )
  refuses_file(
    r8read_table(f),
    'give the encoding of the file, such as encoding = "latin1"',
    "r8_error_file_unreadable"
  )
  expect_identical(
    r8read_table(f, encoding = "latin1", verbosity = 0L)$a,
    "café"
  )
  writeBin(
    c(
      as.raw(c(0xff, 0xfe)),
      iconv("a\n€\n", "UTF-8", "UTF-16LE", toRaw = TRUE)[[1]]
    ),
    f
  )
  expect_identical(r8read_table(f, verbosity = 0L)$a, "€")
  writeBin(charToRaw("a\n\x80\n"), f)
  expect_identical(
    r8read_table(f, encoding = "windows-1252", verbosity = 0L)$a,
    "€"
  )
})

test_that("the format is the name's, or the argument's", {
  expect_identical(
    dim(r8read_table(file_of("a\tb", "1\t2", ext = ".tsv"), verbosity = 0L)),
    c(1L, 2L)
  )
  f <- file_of("a;b", "1;2", ext = ".txt")
  refuses_file(
    r8read_table(f),
    "must end in .csv, .tsv, or .parquet.",
    "r8_error_format_unknown"
  )
  refuses_file(
    r8read_table("x.r8d"),
    'r8read("x.r8d") reads an R8 data file',
    "r8_error_format_unknown"
  )
  expect_identical(
    as.list(r8read_table(f, format = "csv", delimiter = ";", verbosity = 0L)),
    list(a = 1L, b = 2L)
  )
  # The first two bytes state whether a file is a gzip stream, not its name.
  packed <- function(text) {
    f <- tempfile(fileext = ".gz")
    on.exit(unlink(f))
    con <- gzfile(f, "wb")
    writeBin(charToRaw(text), con)
    close(con)
    readBin(f, "raw", file.size(f))
  }
  bytes <- list(
    charToRaw("a,b\n1,2\n"),
    packed("a,b\n1,2\n"),
    c(packed("a,b\n1"), packed(",2\n"))
  )
  for (ext in c(".csv", ".csv.gz")) {
    f <- tempfile(fileext = ext)
    on.exit(unlink(f), add = TRUE)
    for (b in bytes) {
      writeBin(b, f)
      expect_identical(
        as.list(r8read_table(f, verbosity = 0L)),
        list(a = 1L, b = 2L)
      )
    }
    writeBin(head(bytes[[2L]], -5L), f)
    refuses_file(
      r8read_table(f),
      "does not decompress: it is cut short.",
      "r8_error_file_not_decompressed"
    )
  }
  argument <- function(text, ...) {
    refuses_file(r8read_table(...), text, "r8_argument_error")
  }
  argument("one ASCII character other than a quote", "x.csv", delimiter = ";;")
  argument("`delimiter`", "x.csv", delimiter = "é")
  argument("`delimiter`", "x.csv", delimiter = "\"")
  argument("Received: a numeric vector", "x.csv", delimiter = 5)
  argument("a name that does not end in .gz", "x.parquet.gz")
  # A name without a dot ends in no format, whatever its text.
  argument("must end in .csv, .tsv, or .parquet.", "csv")
  argument(
    "`format` must be one of ",
    "x.csv",
    format = "xls"
  )
  argument(
    "`infer_types` must be a string, not a logical vector.",
    "x.csv",
    infer_types = TRUE
  )
  # The encoding is checked before the format of the name is decided.
  for (file in c("x.csv", "x.txt")) {
    argument("`encoding` must be one of ", file, encoding = "utf8")
  }
  argument("`file` must be one value, not length 2.", c("a", "b"))
  argument("must be a table type, not ", "x.csv", type = 1)
  argument(
    "must be a table type, not ",
    "x.csv",
    type = type_vec(type_double())
  )
  refuses_file(r8read_table("no-such.csv"), "There is no file", "r8_file_error")
})

test_that("a CSV file is read by the delimiter that its first lines show", {
  f <- file_of("id;crp", "a;0,3", "b;1,5")
  line <- "The cells are separated by semicolons (`delimiter = \";\"`)."
  expect_message(x <- r8read_table(f), line, fixed = TRUE)
  expect_identical(as.list(x), list(id = c("a", "b"), crp = c("0,3", "1,5")))
  expect_no_message(r8read_table(f, verbosity = 0L))
  # A comma is not stated.
  said <- capture_messages(r8read_table(file_of("id,crp", "a,0.3")))
  expect_no_match(said, "separated", fixed = TRUE)

  two <- file_of("a,b;c", "1,5;2")
  refuses_file(r8read_table(two), "line 1 has 2", "r8_error_delimiter_unclear")
  expect_identical(
    as.list(r8read_table(two, delimiter = ";", verbosity = 0L)),
    list("a,b" = "1,5", c = 2L)
  )
  Labs <- type_table(
    columns = list(id = type_character(), crp = type_character())
  )
  expect_length(r8check_file(f, Labs)$problems$row, 0L)
})

test_that("a first line that looks like a row is refused with both calls", {
  f <- file_of("p01,63,0.3", "p02,41,1.5")
  line <- "looks like data, not like the names of the columns."
  refuses_file(r8read_table(f), line, "r8_error_header_unclear")
  refuses_file(r8read_table(f), "line 2: p02,41,1.5", "r8_file_error")
  x <- r8read_table(f, header = FALSE, verbosity = 0L)
  expect_identical(
    as.list(x),
    list(x_1 = c("p01", "p02"), x_2 = c(63L, 41L), x_3 = c(0.3, 1.5))
  )
  named <- r8read_table(f, header = TRUE, verbosity = 0L)
  expect_named(as.list(named), c("p01", "63", "0.3"))
  # A column that the call names is in the first line.
  chosen <- r8read_table(f, columns = "p01", verbosity = 0L)
  expect_identical(as.list(chosen), list(p01 = "p02"))
  Row <- type_table(
    columns = list(
      x_1 = type_character(),
      x_2 = type_integer(),
      x_3 = type_double()
    )
  )
  expect_length(r8check_file(f, Row, header = FALSE)$problems$row, 0L)
  expect_error(r8read_table(f, header = NA), class = "r8_argument_error")
  expect_error(r8read_table(f, header = "yes"), class = "r8_argument_error")
  expect_error(
    r8read_table("x.parquet", header = TRUE),
    "`header` is an argument of a CSV or TSV file",
    fixed = TRUE
  )
})

test_that("the message of a read states a file of one line and the forms left as text", {
  expect_message(
    x <- r8read_table(file_of("id,crp")),
    "The file has one line, which was read as the names of the columns",
    fixed = TRUE
  )
  expect_identical(nrow(x), 0L)
  # The calls that the message states, run as it writes them.
  calls_in <- function(said) {
    said <- gsub("\\s+", " ", paste(said, collapse = " "))
    calls <- regmatches(said, gregexpr("`r8set\\([^`]*`", said))[[1L]]
    parse(text = gsub("`", "", calls, fixed = TRUE), keep.source = FALSE)
  }
  f <- file_of("id;crp;visit", "a;0,3;13/02/2024", "b;1,5;01/02/2024")
  said <- capture_messages(x <- r8read_table(f))
  expect_match(said, "holds numbers with a decimal comma", fixed = TRUE)
  expect_match(said, "holds dates written as day/month/year", fixed = TRUE)
  calls <- calls_in(said)
  expect_length(calls, 2L)
  expect_identical(eval(calls[[1L]])$crp, c(0.3, 1.5))
  dates <- as.Date(c("2024-02-13", "2024-02-01"))
  expect_identical(eval(calls[[2L]])$visit, dates)
  # A missing cell, which the type that the call states admits.
  f <- file_of("id;crp;visit", "a;0,3;13/02/2024", "b;NA;NA")
  calls <- calls_in(capture_messages(x <- r8read_table(f)))
  expect_length(calls, 2L)
  expect_identical(eval(calls[[1L]])$crp, c(0.3, NA))
  dates <- as.Date(c("2024-02-13", NA))
  expect_identical(eval(calls[[2L]])$visit, dates)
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
    r8read_table(f, verbosity = 0L)
  }
  expect_error(read(), "time limit")
  expect_identical(nrow(r8read_table(f, verbosity = 0L)), as.integer(n))
})

test_that("a date-time reads without seconds and with offsets of two and four digits", {
  f <- file_of(
    "at",
    "2024-03-10 08:15",
    "2024-01-31 10:00:00+01",
    "2024-01-31T10:00:00+0100",
    "2024-01-31 10:00+01:00"
  )
  x <- r8read_table(f, time_zone = "UTC", verbosity = 0L)
  expect_identical(
    x$at,
    as.POSIXct(c(1710058500, 1706691600, 1706691600, 1706691600), tz = "UTC")
  )
})

test_that("a declared double refuses a whole number that it does not hold exactly", {
  Type <- new_table_type("D", columns = list(x = type_double()))
  f <- file_of("x", "1152921504606846976", "0.1")
  expect_identical(r8read_table(f, type = Type, verbosity = 0L)$x, c(2^60, 0.1))
  refuses_file(
    r8read_table(file_of("x", "9007199254740993"), type = Type),
    "\"9007199254740993\""
  )
})

test_that("limits that no column reads are refused", {
  f <- file_of("x", "<0.3")
  refuses_file(
    r8read_table(f, limits = limits(below = 0.5)),
    "no column holds numbers",
    "r8_argument_error"
  )
})

test_that("the factors of limits keep a value on its side of the limit", {
  # `below` from 0 to 1, and `above` finite and 1 or more, the bounds that the
  # crate's `Limits::new()` checks.
  expect_identical(limits(below = 0, above = 1)[["below"]], 0)
  expect_identical(limits(below = 1)[["below"]], 1)
  for (below in c(-0.5, 1.5)) {
    refuses_file(limits(below = below), "`below` [")
  }
  for (above in c(0, 0.5, Inf)) {
    refuses_file(limits(above = above), "`above` [")
  }
  Type <- new_table_type("Temps", columns = list(t = type_double()))
  f <- file_of("t", "<5", ">1000", "2")
  expect_identical(
    r8read_table(
      f,
      type = Type,
      limits = limits(below = 0, above = 1),
      verbosity = 0L
    )[["t"]],
    c(0, 1000, 2)
  )
})

test_that("a limit of a negative number does not read, and the message and the report give the reason", {
  Type <- new_table_type("Temps", columns = list(t = type_double()))
  f <- file_of("t", "<-5", "<0", "3")
  reason <- "A limit of a negative number does not read, since a factor other than 1 moves its value across the limit: <-5 times 0.5 is -2.5."
  e <- refuses_file(
    r8read_table(f, type = Type, limits = limits(below = 0.5)),
    reason
  )
  expect_false(grepl(
    "`limits` reads a limit",
    conditionMessage(e),
    fixed = TRUE
  ))
  r <- r8check_file(f, Type, limits = limits(below = 0.5))
  expect_identical(r[["unread"]][["text"]], "<-5")
  expect_identical(r[["unread"]][["first_row"]], 1L)
  expect_true(any(grepl(reason, format(r), fixed = TRUE)))
})

test_that("an inferred column of doubles reads NaN and the infinite values", {
  f <- file_of("x,y", "1,1", "Inf,2", "NaN,3", "-Infinity,4")
  r <- r8read_table(f, verbosity = 0L)
  expect_identical(r$x, c(1, Inf, NaN, -Inf))
  expect_identical(r$y, 1:4)
  # The type that the report states admits them, and `r8set_types()` takes it.
  # "smart" decides a column of texts in memory of 10 cells or more.
  raw <- data.frame(
    x = c("1", "Inf", "NaN", NA, as.character(2:11)),
    y = c("1", "-Inf", as.character(2:13))
  )
  rep <- r8infer(raw)
  same_type(rep$types$x, type_double(allow_missing = TRUE))
  same_type(rep$types$y, type_double())
  expect_identical(
    rep$columns$type[[1L]],
    "double or NA"
  )
  expect_identical(
    r8set_types(raw, types = rep$types)$x,
    c(1, Inf, NaN, NA, as.double(2:11))
  )
  # A column of finite doubles states the finite type.
  same_type(
    r8infer(data.frame(z = as.character(c(1.5, 2:11))))$types$z,
    type_double()
  )
})

test_that("a factor keeps its ordered flag, and a factor of no levels is refused", {
  # A declared factor and an open one read with the ordered flag of the type.
  t <- type_table(
    columns = list(
      g = type_factor(c("lo", "hi"), ordered = TRUE),
      h = type_factor_open(ordered = TRUE)
    )
  )
  x <- r8read_table(file_of("g,h", "hi,b", "lo,a"), type = t, verbosity = 0L)
  expect_identical(x$g, factor(c("hi", "lo"), c("lo", "hi"), ordered = TRUE))
  expect_identical(x$h, factor(c("b", "a"), c("a", "b"), ordered = TRUE))
  # A factor of a table in memory keeps its levels and its flag, in the report
  # and in the raven.
  raw <- data.frame(
    g = factor(c("hi", "lo"), c("lo", "hi"), ordered = TRUE),
    n = c("1", "2")
  )
  rep <- r8infer(raw)
  same_type(rep$types$g, type_factor(c("lo", "hi"), ordered = TRUE))
  expect_identical(r8set_types(raw, types = rep$types)$g, raw$g)
  # A factor of no levels admits no value: a column of a table in memory, and an
  # open factor whose cells are all missing.
  none <- data.frame(f = factor(c(NA, NA)), n = c("1", "2"))
  e <- expect_error(r8infer(none), class = "r8_argument_error")
  expect_s3_class(e, "r8_error_factor_no_levels")
  expect_match(
    conditionMessage(e),
    "`f` reads as a factor of no levels",
    fixed = TRUE
  )
  expect_error(
    r8set_types(none, types = list(f = type_factor_open())),
    class = "r8_error_factor_no_levels"
  )
  open <- type_table(
    columns = list(f = type_factor_open(allow_missing = TRUE))
  )
  expect_error(
    r8read_table(file_of("f,n", ",1", ",2"), type = open, verbosity = 0L),
    class = "r8_error_factor_no_levels"
  )
})

test_that("a date-time keeps its zone, and the report states it", {
  at <- as.POSIXct(c("2026-03-01 08:00:00", NA), tz = "Europe/Paris")
  raw <- data.frame(at = at, n = c("1", "2"))
  rep <- r8infer(raw)
  same_type(
    rep$types$at,
    type_posixct(zone = "Europe/Paris", allow_missing = TRUE)
  )
  expect_identical(r8set_types(raw, types = rep$types)$at, at)
  # An inferred column of instants of a file, and of texts in memory, is unset
  # where its texts have an offset, and of the zone `time_zone` where a text
  # has none.
  x <- r8read_table(file_of("at", "2026-03-01T08:00:00Z"), verbosity = 0L)
  expect_identical(attr(x$at, "tzone"), "")
  rep <- r8infer(data.frame(at = rep("2026-03-01T08:00:00Z", 10L)))
  same_type(rep$types$at, type_posixct())
  rep <- r8infer(
    data.frame(at = rep("2026-03-01 08:00", 10L)),
    time_zone = "Asia/Tokyo"
  )
  same_type(rep$types$at, type_posixct(zone = "Asia/Tokyo"))
})

test_that("a raven read with a type_table() keeps the rules of the type", {
  t <- type_table(
    columns = list(
      sbp = type_integer(),
      dbp = type_integer(),
      w = column(type_double(), required = FALSE)
    ),
    rules = list(ORDER = rule(dbp < sbp), rule(w > 0))
  )
  f <- file_of("sbp,dbp,w", "120,80,1.5")
  x <- r8read_table(f, type = t, verbosity = 0L)
  expect_identical(r8rules(x), r8rules(t))
  expect_error(x$dbp <- 130L, class = "r8_value_error")
  expect_error(x$w <- -1, class = "r8_value_error")
  # A rule over an optional column that the file lacks is left, with a message.
  f <- file_of("sbp,dbp", "120,80", "130,85")
  suppressMessages(expect_message(
    x <- r8read_table(f, type = t),
    class = "r8_info_rules_dropped"
  ))
  expect_identical(r8rules(x), r8rules(t)["ORDER"])
  expect_no_message(r8read_table(f, type = t, verbosity = 0L))
  # A file that violates a rule does not read.
  expect_error(
    r8read_table(file_of("sbp,dbp", "80,120"), type = t, verbosity = 0L),
    class = "r8_value_error"
  )
})

test_that("r8set_types() stores the types of the columns it names", {
  raw <- data.frame(n = c("1", "2"), s = c("a", "b"))
  types <- list(n = type_integer(min = 0L))
  x <- r8set_types(raw, types = types)
  cols <- r8columns(x)
  expect_identical(cols$type[cols$name == "n"], "integer [0, Inf)")
  t <- type_table(columns = types, open = TRUE)
  y <- r8read_table(file_of("n,s", "1,a", "2,b"), type = t, verbosity = 0L)
  cols <- r8columns(y)
  expect_identical(cols$type[cols$name == "n"], "integer [0, Inf)")
})

test_that("a read and r8set_types() give each column the facts that its column states", {
  facts <- function(x) {
    cols <- r8columns(x)
    cols[order(cols$name), c("name", "unit", "description")]
  }
  t <- type_table(
    columns = list(
      dose = column(type_double(), unit = "mg", description = "Dose."),
      n = type_integer()
    ),
    open = TRUE
  )
  x <- r8read_table(file_of("dose,n,s", "1.5,1,a"), type = t, verbosity = 0L)
  expect_identical(facts(x)$unit, c("mg", NA, NA))
  expect_identical(facts(x)$description, c("Dose.", NA, NA))
  # A column that the file lacks has none.
  t2 <- type_table(
    columns = list(
      n = type_integer(),
      w = column(
        type_double(allow_missing = TRUE),
        unit = "kg",
        required = FALSE
      )
    )
  )
  expect_identical(
    r8columns(r8read_table(
      file_of("n", "1"),
      type = t2,
      verbosity = 0L
    ))$unit,
    NA_character_
  )
  # The schema of a raven reads its file back with its units.
  r <- r8set(
    Raven(age = c(40L, 52L), sbp = c(120, NA)),
    unit = c(age = "year", sbp = "mmHg")
  )
  f <- tempfile(fileext = ".csv")
  on.exit(unlink(f), add = TRUE)
  r8write_table(r, f, verbosity = 0L)
  back <- r8read_table(f, type = r8schema(r), verbosity = 0L)
  expect_identical(r8columns(back)$unit, c("year", "mmHg"))
  # r8set_types() keeps the facts of each column, and a column() of `types`
  # gives its own.
  y <- r8set_types(
    r8set(
      Raven(dose = c("1.5", "2"), n = c("1", "2")),
      unit = c(dose = "g", n = "count"),
      description = c(n = "Doses.")
    ),
    types = list(
      dose = column(type_double(), unit = "mg"),
      n = type_integer()
    ),
    verbosity = 0L
  )
  expect_identical(r8columns(y)$unit, c("mg", "count"))
  expect_identical(r8columns(y)$description, c(NA, "Doses."))
  expect_identical(y$dose, c(1.5, 2))
})
