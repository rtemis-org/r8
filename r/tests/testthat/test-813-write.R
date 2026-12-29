# test-813-write.R
# ::R8::
# 2026- EDG rtemis.org

# r8write_table(): what is written reads back.

test_that("a table that is written reads back as it was", {
  set.seed(1)
  n <- 200
  hole <- function(x) replace(x, sample(n, 20), NA)
  texts <- c(
    "",
    "NA",
    "a,b",
    "\"q\"",
    "x\ny",
    "\r",
    " s ",
    "café",
    "007",
    "TRUE"
  )
  Type <- new_table_type(
    "Back",
    columns = list(
      d = type_double(allow_missing = TRUE),
      i = type_integer(allow_missing = TRUE),
      l = type_logical(allow_missing = TRUE),
      s = type_character(allow_missing = TRUE),
      f = type_factor(texts, allow_missing = TRUE),
      u = type_date(allow_missing = TRUE),
      t = type_posixct(zone = "UTC", allow_missing = TRUE)
    )
  )
  x <- Type(
    d = hole(c(NaN, Inf, -Inf, -0, 1e300, 1e-300, 1 / 3, stats::rnorm(n - 7))),
    i = hole(sample(
      c(-.Machine$integer.max, .Machine$integer.max, 0L, 7L),
      n,
      TRUE
    )),
    l = hole(sample(c(TRUE, FALSE), n, TRUE)),
    s = hole(sample(texts, n, TRUE)),
    f = factor(hole(sample(texts, n, TRUE)), texts),
    u = hole(as.Date("1900-01-01") + sample(1e5, n)),
    # Whole microseconds: round(x * 1e6) / 1e6 gives the double of each count,
    # which round(x, 6) does not always give.
    t = hole(.POSIXct(
      round(stats::runif(n, -1e9, 4e9) * 1e6) / 1e6,
      tz = "UTC"
    ))
  )
  for (ext in c(".csv", ".tsv", ".parquet")) {
    f <- tempfile(fileext = ext)
    expect_identical(r8write_table(x, f, verbosity = 0L), f)
    # A CSV file keeps a text equal to a missing code where quotes mark texts.
    back <- if (identical(ext, ".parquet")) {
      r8read_table(f, type = Type, verbosity = 0L)
    } else {
      r8read_table(f, type = Type, missing_if_quoted = FALSE, verbosity = 0L)
    }
    expect_true(r8equal(back, x))
    unlink(f)
  }
})

test_that("a file is written as it is read", {
  f <- tempfile(fileext = ".csv")
  on.exit(unlink(f))
  r8write_table(data.frame(a = c(1.5, NA), b = c("x", "NA")), f, verbosity = 0L)
  expect_identical(readLines(f), c("a,b", "1.5,x", ",\"NA\""))
  r8write_table(
    Raven(a = c(1L, NA)),
    f,
    delimiter = ";",
    overwrite = TRUE,
    verbosity = 0L
  )
  expect_identical(r8read_table(f, verbosity = 0L)$a, c(1L, NA))
  latin1 <- "caf\xe9"
  Encoding(latin1) <- "latin1"
  r8write_table(Raven(a = latin1), f, overwrite = TRUE, verbosity = 0L)
  expect_identical(r8read_table(f, verbosity = 0L)$a, "café")
  refuses_file(
    r8write_table(1, f),
    "must be a data frame or an R8 table, not a number",
    "r8_error_not_tabular"
  )
  refuses_file(
    r8write_table(Raven(a = 1), "x.txt"),
    "must end in .csv, .tsv, or .parquet.",
    "r8_error_format_unknown"
  )
  # A file of R8's own format, or of R's, is written by R8's function of it.
  refuses_file(
    r8write_table(Raven(a = 1), "x.r8d"),
    'r8write(Raven(a = 1), file = "x.r8d") writes an R8 data file',
    "r8_error_format_unknown"
  )
  refuses_file(
    r8write_table(Raven(a = 1), "x.rds"),
    'r8write_rds(Raven(a = 1), file = "x.rds")',
    "r8_error_format_unknown"
  )
  refuses_file(
    r8write_table(Raven(a = 1), "x.csv.gz"),
    "compression",
    "r8_argument_error"
  )
  refuses_file(r8write_table(Raven(), f), "no column", "r8_argument_error")
  # A file that is not written is named as the call gave it.
  nowhere <- file.path(tempdir(), "no-such-dir", "x.csv")
  refuses_file(
    r8write_table(Raven(a = 1), nowhere),
    paste0("`", nowhere, "` is not written: "),
    "r8_error_file_not_written"
  )
})

test_that("r8write_table() refuses a file that exists, and replaces it with overwrite = TRUE", {
  dir <- tempfile()
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  files <- function() list.files(dir, all.files = TRUE, no.. = TRUE)
  x <- Raven(id = 1:3, dose = c(2.5, NA, 4))
  for (name in c("v.csv", "v.tsv", "v.parquet")) {
    f <- file.path(dir, name)
    writeLines("before", f)
    refuses_file(
      r8write_table(x, f, verbosity = 0L),
      paste0(
        "`",
        f,
        "` exists, and a write without `overwrite` leaves it as it is. [file_exists]\n",
        "  Suggestion: repeat the call with `overwrite = TRUE` to replace the file"
      ),
      "r8_error_file_exists"
    )
    expect_identical(readLines(f), "before")
    r8write_table(x, f, overwrite = TRUE, verbosity = 0L)
    expect_identical(r8read_table(f, verbosity = 0L), x)
    unlink(f)
  }
  expect_length(files(), 0L)
  f <- file.path(dir, "v.csv")
  for (overwrite in list(NA, "yes", c(TRUE, TRUE), 1)) {
    refuses_file(
      r8write_table(x, f, overwrite = overwrite),
      "`overwrite`",
      "r8_error_value_problems_argument"
    )
  }
  expect_length(files(), 0L)
  # A file that is not written leaves no new file in its directory.
  refuses_file(
    r8write_table(x, dir, format = "csv"),
    "is not written",
    "r8_error_file_not_written"
  )
  expect_length(files(), 0L)
})

test_that("r8write_table() refuses a file that exists before it converts or describes the table", {
  dir <- tempfile()
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  f <- file.path(dir, "v.csv")
  writeLines("before", f)
  x <- Raven(id = 1:3)
  # Neither the columns nor the descriptor is built for a refused write.
  local_mocked_bindings(
    r8to_data_frame = function(...) stop("the columns are built"),
    .descriptor = function(...) stop("the descriptor is built"),
    .package = "R8"
  )
  refuses_file(
    r8write_table(x, f, descriptor = TRUE, verbosity = 0L),
    "exists",
    "r8_error_file_exists"
  )
  expect_identical(readLines(f), "before")
})

test_that("r8write_table() states what it wrote, and returns the file invisibly", {
  dir <- tempfile()
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  x <- Raven(id = 1:3, dose = c(2.5, NA, 4))
  f <- file.path(dir, "v.csv")
  # The size is the file's, read once the write ends.
  m <- expect_message(out <- withVisible(r8write_table(x, f)), "Wrote ")
  expect_identical(out, list(value = f, visible = FALSE))
  expect_match(
    conditionMessage(m),
    paste0(
      "Wrote 3 rows \u00d7 2 columns to ",
      f,
      " (csv, ",
      file.size(f),
      " B)."
    ),
    fixed = TRUE
  )
  p <- file.path(dir, "v.parquet")
  m <- expect_message(r8write_table(x, p), "Wrote ")
  expect_match(
    conditionMessage(m),
    paste0(
      "Wrote 3 rows \u00d7 2 columns to ",
      p,
      " (parquet, ",
      file.size(p),
      " B)."
    ),
    fixed = TRUE
  )
  expect_silent(r8write_table(x, f, overwrite = TRUE, verbosity = 0L))
  # The conversion of a data frame signals its changes under `verbosity` too.
  d <- data.frame(at = .POSIXct(1L, tz = "UTC"))
  write <- function(verbosity) {
    r8write_table(d, tempfile(fileext = ".csv"), verbosity = verbosity)
  }
  expect_length(signaled(write(0L)), 0L)
  expect_length(suppressMessages(signaled(write(1L))), 1L)
  expect_identical(
    list.files(dir, all.files = TRUE, no.. = TRUE),
    c("v.csv", "v.parquet")
  )
})

test_that("r8write_table() writes an R8 table, a data frame, and an object that implements Tabular", {
  f <- tempfile(fileext = ".csv")
  on.exit(unlink(f))
  expect_s3_class(r8write_table, "r8_function")
  lines <- function(x) {
    expect_identical(r8write_table(x, f, overwrite = TRUE, verbosity = 0L), f)
    readLines(f)
  }
  frame <- data.frame(a = 1:2, b = c("x", "y"))
  want <- c("a,b", "1,x", "2,y")
  expect_identical(lines(r8to_raven(frame)), want)
  expect_identical(lines(frame), want)
  declare_in(
    "written_tabular",
    impl(
      Tabular,
      target = host_class("written_assay", package = "written_tabular"),
      methods = list(columns = function(x) unclass(x)[["cells"]])
    )
  )
  assay <- structure(
    list(cells = list(a = 1:2, b = c("x", "y"))),
    class = "written_assay"
  )
  expect_identical(lines(assay), want)
  # The write states the file at verbosity 1, whatever the class of `x`.
  expect_message(
    r8write_table(assay, f, overwrite = TRUE),
    class = "r8_info_file_written"
  )
  expect_error(
    r8write_table(assay, f, overwrite = "yes"),
    class = "r8_error_value_problems_argument"
  )
})

test_that("a file is given by one path, with names or of a class of R", {
  f <- tempfile(fileext = ".csv")
  on.exit(unlink(f))
  x <- Raven(a = 1:2)
  paths <- list(c(csv = f), structure(f, class = c("fs_path", "character")))
  for (path in paths) {
    # The write gives the path as its return type states it.
    written <- r8write_table(x, path, overwrite = TRUE, verbosity = 0L)
    expect_identical(written, f)
    expect_identical(r8read_table(path, verbosity = 0L), x)
    expect_identical(r8read_table(written, verbosity = 0L), x)
  }
  refused <- function(file, text) {
    refuses_file(r8read_table(file), text, "r8_error_value_problems_argument")
    refuses_file(
      r8write_table(x, file),
      text,
      "r8_error_value_problems_argument"
    )
  }
  refused(1, "`file` must be a string, not a numeric vector.")
  refused(c("a.csv", "b.csv"), "`file` must be one value, not length 2.")
  refused(NA_character_, "`file` must be a string, not NA.")
})

test_that("a sensitive column enters no file that other programs read", {
  Labs <- declare_in(
    "writesensitive",
    new_table_type(
      "Labs",
      columns = list(
        id = type_integer(),
        crp = column(type_double(), sensitive = TRUE)
      )
    )
  )
  x <- Labs(id = 1:2, crp = c(7007.25, 7008.25))
  computed <- r8set(r8to_raven(x), list(half = calc(crp / 2)))
  for (ext in c(".csv", ".tsv", ".parquet")) {
    f <- tempfile(fileext = ext)
    for (table in list(x, r8to_raven(x))) {
      refuses_file(
        r8write_table(table, f, descriptor = TRUE),
        "The sensitive column `crp` must be left out",
        "r8_error_columns_sensitive"
      )
    }
    refuses_file(
      r8write_table(computed, f),
      "The sensitive columns `crp` and `half` must be left out",
      "r8_error_columns_sensitive"
    )
    expect_false(file.exists(f))
    # The call that the refusal suggests.
    r8write_table(r8drop(computed, c("crp", "half")), f, verbosity = 0L)
    expect_named(r8read_table(f, verbosity = 0L), "id")
    unlink(f)
    # The other call that it suggests, of a table whose type declares the column.
    text <- conditionMessage(expect_error(r8write_table(x, f)))
    way <- 'r8set(r8to_raven(x), sensitive = c("crp" = FALSE))'
    expect_match(text, way, fixed = TRUE)
    r8write_table(eval(str2lang(way)), f, verbosity = 0L)
    expect_identical(r8read_table(f, verbosity = 0L)$crp, c(7007.25, 7008.25))
    unlink(f)
  }
})
