# test-135-rds.R
# ::R8::
# 2026- EDG rtemis.org

# Files with a checksum: `r8write_rds()` and `r8read_rds()`.

test_that("an object is read as it was saved, with each compression", {
  Point <- declare_in("rds1", {
    new_struct("Point", fields = list(x = type_double(), y = type_double()))
  })
  file <- tempfile(fileext = ".rds")
  on.exit(unlink(file))
  for (compression in c("gzip", "none", "bzip2", "xz")) {
    for (x in list(
      Point(x = 1, y = 2),
      list(a = 1, Point(x = 3, y = 4)),
      NULL,
      1:1e5
    )) {
      expect_identical(
        r8write_rds(
          x,
          file,
          compression = compression,
          overwrite = TRUE,
          verbosity = 0L
        ),
        file
      )
      expect_identical(r8read_rds(file), x)
      expect_identical(readRDS(file), x)
    }
  }
})

test_that("a file with a damaged byte is an error, whichever byte it is", {
  Point <- declare_in("rds2", {
    new_struct("Point", fields = list(x = type_double(), y = type_double()))
  })
  file <- tempfile(fileext = ".rds")
  on.exit(unlink(file))
  x <- Point(x = 1, y = 2)
  for (compression in c("none", "gzip", "bzip2", "xz")) {
    r8write_rds(
      x,
      file,
      compression = compression,
      overwrite = TRUE,
      verbosity = 0L
    )
    whole <- readBin(file, "raw", file.size(file))
    read <- function(bytes) {
      writeBin(bytes, file)
      tryCatch(r8read_rds(file), r8_file_error = function(e) "refused")
    }
    for (i in seq_along(whole)) {
      bytes <- whole
      bytes[[i]] <- xor(bytes[[i]], as.raw(0x11))
      out <- read(bytes)
      # A byte of a compression's header may have no part in the content.
      expect_true(identical(out, "refused") || identical(out, x), info = i)
    }
    for (n in c(0L, 1L, 20L, length(whole) %/% 2L, length(whole) - 1L)) {
      out <- read(whole[seq_len(n)])
      expect_true(identical(out, "refused") || identical(out, x), info = n)
    }
  }
})

test_that("a file that r8write_rds() did not write is refused, with what reads it", {
  file <- tempfile(fileext = ".rds")
  on.exit(unlink(file))
  saveRDS(list(1), file)
  expect_error(
    r8read_rds(file),
    class = "r8_error_checksum_missing"
  )
  expect_error(r8read_rds(tempfile()), class = "r8_error_path_not_file")
  expect_error(r8read_rds(tempdir()), class = "r8_error_path_not_file")
  expect_error(r8read_rds(1), class = "r8_error_value_problems_argument")
  expect_error(
    r8write_rds(1, NA_character_),
    class = "r8_error_value_problems_argument"
  )
  expect_error(
    r8write_rds(1, file, compression = "zip"),
    class = "r8_error_value_problems_argument"
  )
})

test_that("the compression is one string, gzip by default", {
  file <- tempfile(fileext = ".rds")
  on.exit(unlink(file))
  r8write_rds(1:3, file, verbosity = 0L)
  # The two bytes that begin a gzip stream.
  expect_identical(readBin(file, "raw", 2L), as.raw(c(0x1f, 0x8b)))
  expect_identical(r8read_rds(file), 1:3)
  e <- expect_error(
    r8write_rds(1, file, compression = TRUE),
    class = "r8_error_value_problems_argument"
  )
  expect_identical(
    conditionMessage(e),
    paste0(
      "`compression` must be a string, not a logical vector. [value_problems_argument]\n",
      "  `compression` [type_mismatch]\n",
      "    Expected: a string\n",
      "    Received: a logical vector\n",
      "  Suggestion: compression = \"gzip\" compresses the file"
    )
  )
  e <- expect_error(
    r8write_rds(1, file, compression = FALSE),
    class = "r8_error_value_problems_argument"
  )
  expect_match(
    conditionMessage(e),
    "compression = \"none\" writes",
    fixed = TRUE
  )
})

test_that("r8write_rds() refuses a file that exists, and replaces it with overwrite = TRUE", {
  dir <- tempfile()
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  file <- file.path(dir, "x.rds")
  saveRDS(1, file)
  e <- expect_error(
    r8write_rds(2, file, verbosity = 0L),
    class = "r8_error_file_exists"
  )
  expect_s3_class(e, "r8_file_error")
  expect_identical(
    conditionMessage(e),
    paste0(
      "`",
      file,
      "` exists, and a write without `overwrite` leaves it as it is. [file_exists]\n",
      "  Suggestion: repeat the call with `overwrite = TRUE` to replace the file"
    )
  )
  expect_identical(readRDS(file), 1)
  expect_identical(list.files(dir, all.files = TRUE, no.. = TRUE), "x.rds")
  r8write_rds(2, file, overwrite = TRUE, verbosity = 0L)
  expect_identical(r8read_rds(file), 2)
  expect_identical(list.files(dir, all.files = TRUE, no.. = TRUE), "x.rds")
  for (overwrite in list(NA, "yes", c(TRUE, TRUE))) {
    expect_error(
      r8write_rds(3, file, overwrite = overwrite),
      class = "r8_error_value_problems_argument"
    )
  }
  # A file that is not written is named as the call gave it.
  nowhere <- file.path(dir, "none", "x.rds")
  e <- expect_error(
    r8write_rds(3, nowhere),
    class = "r8_error_file_not_written"
  )
  expect_match(
    conditionMessage(e),
    paste0("`", nowhere, "` is not written: "),
    fixed = TRUE
  )
  expect_error(r8write_rds(3, dir), class = "r8_error_file_not_written")
  expect_identical(list.files(dir, all.files = TRUE, no.. = TRUE), "x.rds")
})

test_that("a write of r8write_rds() that fails leaves the file as it was, and no new file", {
  dir <- tempfile()
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  file <- file.path(dir, "x.rds")
  r8write_rds(1, file, verbosity = 0L)
  before <- readBin(file, "raw", file.size(file))
  # The connection fails after a part of the bytes is written.
  local_mocked_bindings(
    write_parts = function(open, file, parts) {
      writeBin(parts[[1L]][1:4], file)
      stop("the disk is full")
    }
  )
  expect_error(
    r8write_rds(2, file, overwrite = TRUE, verbosity = 0L),
    "the disk is full",
    fixed = TRUE
  )
  expect_identical(readBin(file, "raw", file.size(file)), before)
  expect_identical(list.files(dir, all.files = TRUE, no.. = TRUE), "x.rds")
})

test_that("r8write_rds() states what it wrote, and returns the file invisibly", {
  dir <- tempfile()
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  file <- file.path(dir, "x.rds")
  x <- r8to_raven(data.frame(id = 1:3, dose = c(2.5, NA, 4)))
  # The size is the file's, read once the write ends.
  m <- expect_message(out <- withVisible(r8write_rds(x, file)), "Wrote ")
  expect_identical(out, list(value = file, visible = FALSE))
  expect_match(
    conditionMessage(m),
    paste0(
      "Wrote 3 rows \u00d7 2 columns to ",
      file,
      " (rds, ",
      file.size(file),
      " B)."
    ),
    fixed = TRUE
  )
  expect_s3_class(m, c("r8_info_file_written", "r8_progress"))
  expect_identical(m$function_name, "R8::write_rds")
  m <- expect_message(r8write_rds(list(1, 2, 3), file, overwrite = TRUE))
  expect_match(
    conditionMessage(m),
    paste0(
      "Wrote a list of 3 elements to ",
      file,
      " (rds, ",
      file.size(file),
      " B)."
    ),
    fixed = TRUE
  )
  # The formula's environment is the global one, which serialize() writes as a
  # reference; that of the test holds a copy of R8's functions.
  model <- stats::as.formula("dist ~ speed", env = globalenv())
  expect_message(
    r8write_rds(
      stats::lm(model, datasets::cars),
      file,
      overwrite = TRUE
    ),
    paste0("Wrote an object of class `lm` to ", file, " (rds, "),
    fixed = TRUE
  )
  expect_silent(r8write_rds(x, file, overwrite = TRUE, verbosity = 0L))
  expect_error(
    r8write_rds(x, file, overwrite = TRUE, verbosity = -1L),
    class = "r8_error_value_problems_argument"
  )
})
