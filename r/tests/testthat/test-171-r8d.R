# test-171-r8d.R
# ::R8::
# 2026- EDG rtemis.org

# The R8 data file, `.r8d`, of a table: `r8write()` and `r8read()`.
# spec: R8/r8d#files

refuses <- function(expr, code) {
  expect_error(expr, class = paste0("r8_error_", code))
}

# `x` written and read back, the message of the read checked.
round_trip <- function(x, file) {
  r8write(x, file)
  expect_message(y <- r8read(file), "Read ", fixed = TRUE)
  y
}

# A raven of every column kind, with missing cells.
every_kind <- function() {
  ny <- "2024-01-01 10:00:00"
  r8to_raven(
    data.frame(
      int = c(1L, NA, -3L),
      dbl = c(1.5, NA, NaN),
      edge = c(-0, Inf, -Inf),
      txt = c("b", NA, "été"),
      empty = c("", "", NA),
      lgl = c(TRUE, NA, FALSE),
      fct = factor(c("x", NA, "y"), levels = c("y", "x", "z")),
      ord = factor(c("lo", "hi", NA), levels = c("lo", "hi"), ordered = TRUE),
      day = as.Date(c("2024-01-01", NA, "1969-12-31")),
      utc = as.POSIXct(c(ny, NA, "2020-06-01 00:00:01"), tz = "UTC"),
      blank = .POSIXct(c(1, NA, 3.5), tz = ""),
      bare = .POSIXct(c(1, NA, 3.5)),
      tokyo = as.POSIXct(c(ny, NA, ny), tz = "Asia/Tokyo"),
      odd = .POSIXct(c(0, 60, NA), tz = "Mars/Olympus"),
      civil = r8as_civil(c(ny, NA, "1900-02-28 23:59:59.25")),
      open = factor(c("chr2", "chr1", NA), levels = c("chr1", "chr2", "chrX")),
      stringsAsFactors = FALSE
    ),
    types = list(
      tokyo = type_option(type_posixct_open()),
      odd = type_option(type_posixct_open()),
      open = type_option(type_factor_open())
    )
  )
}

test_that("a raven of every column kind reads back identical, column by column", {
  file <- tempfile(fileext = ".r8d")
  on.exit(unlink(file), add = TRUE)
  x <- every_kind()
  y <- round_trip(x, file)
  expect_identical(class(y), class(x))
  expect_identical(names(y), names(x))
  for (n in names(x)) {
    expect_identical(y[[n]], x[[n]], info = n)
  }
  expect_null(attr(y[["bare"]], "tzone"))
  expect_identical(attr(y[["blank"]], "tzone"), "")
  expect_identical(attr(y[["odd"]], "tzone"), "Mars/Olympus")
  expect_true(r8equal(y, x))
  expect_identical(r8hash(y), r8hash(x))
  expect_identical(r8schema(y), r8schema(x))
  expect_identical(r8columns(y), r8columns(x))
})

test_that("a file written again from the value read holds the same bytes", {
  first <- tempfile(fileext = ".r8d")
  on.exit(unlink(first), add = TRUE)
  second <- tempfile(fileext = ".r8d")
  on.exit(unlink(second), add = TRUE)
  x <- every_kind()
  y <- round_trip(x, first)
  r8write(y, second)
  expect_identical(
    readBin(second, "raw", file.size(second)),
    readBin(first, "raw", file.size(first))
  )
})

test_that("tables of no rows and of no columns read back with their shape", {
  file <- tempfile(fileext = ".r8d")
  on.exit(unlink(file), add = TRUE)
  x <- every_kind()
  none <- r8select(x, character())
  for (v in list(x[integer(), ], none, x[integer(), c("int", "open")])) {
    y <- round_trip(v, file)
    expect_identical(dim(y), dim(v))
    expect_true(r8equal(y, v))
  }
})

test_that("a value of a table type reads back with its type, facts, and rules", {
  Visits <- declare_in("r8d_visits", {
    new_table_type(
      "Visits",
      columns = list(
        id = column(type_integer(min = 1L), unique = TRUE),
        site = type_factor(c("north", "south")),
        dose = column(type_option(type_double(min = 0)), unit = "mg"),
        at = type_option(type_posixct(zone = "UTC"))
      ),
      open = TRUE,
      rules = list(cap = rule(dose < 100))
    )
  })
  v <- Visits(
    id = 1:3,
    site = factor(c("north", "south", "north"), levels = c("north", "south")),
    dose = c(1, NA, 50),
    at = .POSIXct(c(0, 1, NA), tz = "UTC"),
    note = c("a", "b", NA)
  )
  file <- tempfile(fileext = ".r8d")
  on.exit(unlink(file), add = TRUE)
  expect_identical(r8write(v, file), file)
  expect_message(
    w <- r8read(file),
    "as r8d_visits::Visits: 3 rows x 5 columns.",
    fixed = TRUE
  )
  expect_identical(class(w), class(v))
  for (n in names(v)) {
    expect_identical(w[[n]], v[[n]], info = n)
  }
  expect_true(r8equal(w, v))
  expect_identical(r8hash(w), r8hash(v))
  expect_identical(r8rules(w), r8rules(v))
  expect_identical(r8columns(w), r8columns(v))
})

test_that("a read of some columns gives what r8select() gives of the whole value", {
  file <- tempfile(fileext = ".r8d")
  on.exit(unlink(file), add = TRUE)
  x <- every_kind()
  r8write(x, file)
  expect_message(
    y <- r8read(file, columns = c("txt", "civil")),
    "3 rows x 2 of 16 columns.",
    fixed = TRUE
  )
  expect_true(r8equal(y, r8select(x, c("txt", "civil"))))
  expect_identical(names(y), c("txt", "civil"))
  # The columns are in the order of the value, as r8select() gives them.
  expect_message(y <- r8read(file, columns = c("civil", "txt")), "Read ")
  expect_true(r8equal(y, r8select(x, c("civil", "txt"))))
  # `columns` is refused as r8select() refuses it.
  refuses(r8read(file, columns = "nope"), "unknown_column")
  for (columns in list(c("txt", "txt"), NA_character_, 1L, factor("txt"))) {
    refuses(r8read(file, columns = columns), "value_problems_argument")
    refuses(r8select(x, columns), "value_problems_argument")
  }
})

test_that("a read of some columns of a table type keeps its type where they satisfy it", {
  Ranges <- declare_in("r8d_ranges", {
    new_table_type(
      "Ranges",
      columns = list(
        start = type_integer(),
        end = type_integer(),
        score = column(type_option(type_double()), required = FALSE)
      ),
      rules = list(order = rule(start <= end))
    )
  })
  r <- Ranges(start = 1:2, end = 3:4, score = c(0.5, NA))
  file <- tempfile(fileext = ".r8d")
  on.exit(unlink(file), add = TRUE)
  r8write(r, file)
  expect_message(kept <- r8read(file, columns = c("start", "end")), "Read ")
  expect_s3_class(kept, "r8d_ranges::Ranges")
  # A read without `end` lacks a required column: a raven, without the rule
  # that reads `end`, which a message names.
  expect_message(
    expect_message(raven <- r8read(file, columns = "start"), "as a raven"),
    class = "r8_rules"
  )
  expect_s3_class(raven, "R8::Raven")
  expect_identical(r8rules(raven), r8rules(r8select(raven, "start")))
})

test_that("the read writes one message, and none at verbosity 0", {
  file <- tempfile(fileext = ".r8d")
  on.exit(unlink(file), add = TRUE)
  r8write(every_kind(), file)
  expect_message(
    r8read(file),
    paste0("Read ", basename(file), " as a raven: 3 rows x 16 columns."),
    fixed = TRUE
  )
  expect_silent(r8read(file, verbosity = 0L))
  refuses(r8read(file, verbosity = -1L), "value_problems_argument")
})

test_that("r8write() refuses what is not an R8 value, and suggests a raven of a data frame", {
  file <- tempfile(fileext = ".r8d")
  on.exit(unlink(file), add = TRUE)
  e <- refuses(r8write(data.frame(a = 1), file), "not_value")
  expect_match(
    conditionMessage(e),
    "r8write(r8to_raven(x), file = file)",
    fixed = TRUE
  )
  refuses(r8write(1:3, file), "not_value")
  refuses(r8write(every_kind(), NA_character_), "value_problems_argument")
  refuses(r8write(every_kind(), ""), "path_empty")
  refuses(
    r8write(every_kind(), file.path(tempfile(), "x.r8d")),
    "r8d_io"
  )
  refuses(r8write(every_kind(), tempdir()), "r8d_not_file")
  expect_false(file.exists(file))
})

test_that("a write replaces a file, and leaves no other file", {
  dir <- tempfile()
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  file <- file.path(dir, "x.r8d")
  writeLines("before", file)
  x <- every_kind()
  r8write(x, file)
  expect_identical(list.files(dir, all.files = TRUE, no.. = TRUE), "x.r8d")
  expect_message(y <- r8read(file), "Read ")
  expect_true(r8equal(y, x))
})

test_that("a civil date-time column refuses NaN, which a file cannot hold", {
  e <- refuses(
    r8to_raven(data.frame(
      t = structure(c(0, NaN), class = "r8_civil_datetime")
    )),
    "value_problems"
  )
  expect_identical(e[["problems"]][["code"]], "nan_value")
})

# The CRC-32C of `bytes` (RFC 3720, appendix B.4), as its 4 bytes in
# little-endian order: the checksum of a buffer and of the footer of `.r8d`.
crc32c <- function(bytes) {
  poly <- as.logical(c(intToBits(0x3B78L)[1:16], intToBits(0x82F6L)[1:16]))
  crc <- rep(TRUE, 32L)
  for (b in as.integer(bytes)) {
    crc[1:8] <- xor(crc[1:8], as.logical(intToBits(b)[1:8]))
    for (k in 1:8) {
      low <- crc[[1L]]
      crc <- c(crc[-1L], FALSE)
      if (low) {
        crc <- xor(crc, poly)
      }
    }
  }
  packBits(as.integer(!crc), "raw")
}

# The bytes of the file `b` with the cells `cells` changed to `new`: the
# checksum of the buffer in the footer's directory and the checksum of the
# footer in the trailer of 20 bytes match them. The footer holds the
# buffer's checksum once.
with_cells <- function(b, cells, new) {
  n <- length(b)
  length_at <- (n - 19L):(n - 12L)
  footer <- (n - 19L - readBin(b[length_at], "integer", endian = "little")):(n -
    20L)
  old <- crc32c(b[cells])
  starts <- which(vapply(
    seq_len(length(footer) - 3L),
    function(i) identical(b[footer[i:(i + 3L)]], old),
    TRUE
  ))
  stopifnot(length(starts) == 1L)
  at <- footer[starts:(starts + 3L)]
  b[cells] <- new
  b[at] <- crc32c(b[cells])
  b[(n - 11L):(n - 8L)] <- crc32c(b[footer])
  b
}

test_that("a file of a value that its declarations refuse is refused with the problems at their rows", {
  expect_identical(
    crc32c(charToRaw("123456789")),
    as.raw(c(0x83, 0x92, 0x06, 0xe3))
  )
  file <- tempfile(fileext = ".r8d")
  on.exit(unlink(file), add = TRUE)
  r8write(
    r8to_raven(data.frame(a = 1:2), types = list(a = type_integer(min = 1L))),
    file
  )
  b <- readBin(file, "raw", file.size(file))
  n <- length(b)
  # The trailer of 20 bytes holds the footer's length and checksum.
  footer <- (n -
    19L -
    readBin(b[(n - 19L):(n - 12L)], "integer", endian = "little")):(n - 20L)
  expect_identical(crc32c(b[footer]), b[(n - 11L):(n - 8L)])
  # The cells of `a`, two integers, follow the head of 16 bytes.
  b <- with_cells(b, 17:24, c(writeBin(0L, raw(), endian = "little"), b[21:24]))
  writeBin(b, file)
  e <- refuses(r8read(file), "value_problems_file")
  expect_s3_class(e, "r8_file_error")
  expect_identical(
    conditionMessage(e),
    paste0(
      "Cannot read `",
      basename(file),
      "`: 1 invalid value in 1 column. [value_problems_file]\n",
      "  `a`: 1 value at row 1 [below_min]\n",
      "    Expected:   an integer at least 1\n",
      "    Received:   0"
    )
  )
})

test_that("a file whose date cell is NaN is refused with nan_value at its row", {
  file <- tempfile(fileext = ".r8d")
  on.exit(unlink(file), add = TRUE)
  r8write(r8to_raven(data.frame(d = as.Date(c(0, 1)))), file)
  b <- readBin(file, "raw", file.size(file))
  # The cells of `d`, two doubles, follow the head of 16 bytes.
  b <- with_cells(
    b,
    17:32,
    c(b[17:24], writeBin(NaN, raw(), endian = "little"))
  )
  writeBin(b, file)
  e <- refuses(r8read(file), "value_problems_file")
  expect_identical(
    conditionMessage(e),
    paste0(
      "Cannot read `",
      basename(file),
      "`: 1 invalid value in 1 column. [value_problems_file]\n",
      "  `d`: 1 value at row 2 [nan_value]\n",
      "    Expected:   a date\n",
      "    Received:   NaN"
    )
  )
})

scenario(
  "C8",
  "a table written as an R8 data file reads back the same",
  situation = "A user writes a raven of every column kind, and a value of a package's table type with units and rules, with `r8write()`, and reads them later with `r8read()`.",
  risk = "A column comes back of another class or storage, a date-time in another zone, a factor with other levels, or the table without its units, stored types, or rules.",
  result = "Each column reads back `identical()` to the column written, and the table has the type, the column types, the facts, and the rules of the table written; a file written again from it holds the same bytes.",
  code = {
    file <- tempfile(fileext = ".r8d")
    on.exit(unlink(file), add = TRUE)
    x <- every_kind()
    y <- round_trip(x, file)
    for (n in names(x)) {
      expect_identical(y[[n]], x[[n]], info = n)
    }
    expect_identical(r8columns(y), r8columns(x))
  }
)

scenario(
  "C9",
  "a file written under an earlier declaration reads as a value made under it",
  situation = "A user writes a value of a table type with `r8write()`; the package then adds a column to the type, and the user reads the file.",
  risk = "The cells are read under the new declaration, which they were not written under, and a value without the new column passes as one of the new type.",
  result = "The value is made under the declaration that the file holds, as `readRDS()` gives a saved value, and the message of the read says so: `r8update()` converts it where a value may lack the new column, and is refused where the new column is required.",
  code = {
    declare_visits <- function(extra) {
      declare_in("r8d_later", {
        new_table_type(
          "Visits",
          columns = c(list(id = type_integer()), extra)
        )
      })
    }
    Visits <- declare_visits(list())
    file <- tempfile(fileext = ".r8d")
    on.exit(unlink(file), add = TRUE)
    r8write(Visits(id = 1:2), file)
    declare_visits(list(
      arm = column(type_option(type_character()), required = FALSE)
    ))
    expect_message(
      v <- r8read(file),
      "`arm` was added as a column that a value may lack; r8update() gives its value under the registered one",
      fixed = TRUE
    )
    expect_true(r8equal(r8update(v), r8update(v)))
    expect_identical(r8update(v)[["id"]], 1:2)
    declare_visits(list(arm = type_option(type_character())))
    expect_message(
      v <- r8read(file),
      "r8update() does not convert it: it lacks a column that the registered declaration requires",
      fixed = TRUE
    )
    refuses(r8update(v), "update_refused")
  }
)

scenario(
  "F32",
  "a damaged or cut R8 data file is refused, whichever byte is damaged",
  situation = "A disk or a transfer changes one byte of a `.r8d` file, or cuts it short, and a user reads it with `r8read()`.",
  risk = "The read gives a table with a wrong cell, or another table, or ends the session.",
  result = "Every damaged byte and every cut is refused with an error of the class `r8_file_error` that names the file and what is damaged.",
  code = {
    file <- tempfile(fileext = ".r8d")
    on.exit(unlink(file), add = TRUE)
    x <- r8to_raven(data.frame(
      n = c(1L, NA),
      t = c("a", NA),
      f = factor(c("u", "v"))
    ))
    r8write(x, file)
    whole <- readBin(file, "raw", file.size(file))
    read <- function(bytes) {
      writeBin(bytes, file)
      tryCatch(r8read(file), r8_file_error = function(e) "refused")
    }
    for (i in seq_along(whole)) {
      bytes <- whole
      bytes[[i]] <- xor(bytes[[i]], as.raw(0x11))
      expect_identical(read(bytes), "refused", info = i)
    }
    for (n in c(0L, 1L, 15L, 16L, length(whole) %/% 2L, length(whole) - 1L)) {
      expect_identical(read(whole[seq_len(n)]), "refused", info = n)
    }
    writeBin(c(whole, as.raw(0)), file)
    refuses(r8read(file), "r8d_truncated")
    writeLines("id,name", file)
    e <- refuses(r8read(file), "r8d_magic")
    expect_match(conditionMessage(e), basename(file), fixed = TRUE)
    refuses(r8read(tempfile()), "r8d_not_file")
  }
)
