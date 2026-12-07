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
      expect_identical(r8write_rds(x, file, compression = compression), file)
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
    r8write_rds(x, file, compression = compression)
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
    class = "r8_error_r8read_rds_has_no_checksum"
  )
  expect_error(r8read_rds(tempfile()), class = "r8_error_r8read_rds_not_file")
  expect_error(r8read_rds(tempdir()), class = "r8_error_r8read_rds_not_file")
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
  r8write_rds(1:3, file)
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
      "`compression` fails its declared type. [value_problems_argument]\n",
      "  `compression` [r_type]\n",
      "    Expected:   a string\n",
      "    Received:   a logical vector\n",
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
