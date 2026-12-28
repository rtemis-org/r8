# test-204-files.R
# ::R8::
# 2026- EDG rtemis.org

# Files and directories as values: `r8file()` and `r8directory()`, the classes `r8_file`
# and `r8_directory`, a character path with the core's record of the value; their members,
# comparison, and print; the types `type_file()` and `type_directory()`; and a field, a
# vector, and a map of them, with the document, the RDS file, and the hash of such a value.

refuses <- function(expr, code, ...) {
  expect_error(expr, ..., class = paste0("r8_error_", code))
}

# The hashes of the files that these tests read stay out of the user's folder of data.
data_dir <- Sys.getenv("R8_DATA_DIR", NA)
Sys.setenv(R8_DATA_DIR = tempfile("r8-data-"))

# A folder with the files `...`, each a text by its name.
folder <- function(...) {
  root <- normalizePath(tempfile("files-"), mustWork = FALSE)
  dir.create(root)
  texts <- c(...)
  for (name in names(texts)) {
    path <- file.path(root, name)
    dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
    writeBin(charToRaw(texts[[name]]), path)
  }
  normalizePath(root)
}

abc <- "sha256:ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"

test_that("r8file() states what the contents of a file are", {
  root <- folder(s1.csv = "abc", s1.csv.bai = "index", s1.dict = "d")
  x <- r8file(file.path(root, "s1.csv"), secondary_files = c("^.dict", ".bai"))
  expect_s3_class(x, "r8_file", exact = TRUE)
  expect_identical(x$basename, "s1.csv")
  expect_identical(x$path, normalizePath(file.path(root, "s1.csv")))
  expect_identical(x$digest, abc)
  expect_identical(x$size, 3)
  expect_null(x$format)
  expect_named(x$secondary_files, c(".bai", "^.dict"))
  expect_identical(
    x$secondary_files[[".bai"]][c("basename", "size")],
    list(basename = "s1.csv.bai", size = 5)
  )
  expect_identical(
    capture.output(print(x)),
    "<r8_file: \"s1.csv\" (3 B, with .bai and ^.dict)>"
  )
  refuses(x$bytes, "unknown_field", "`bytes` is not a field of `r8_file`")
})

test_that("the first bytes of a file state its format", {
  root <- folder(x.parquet = "PAR1....PAR1", y.csv = "id,age\n")
  expect_identical(r8file(file.path(root, "x.parquet"))$format, "parquet")
  expect_null(r8file(file.path(root, "y.csv"))$format)
})

test_that("r8directory() states the files and the directories in one", {
  root <- folder(`run/a.txt` = "abc", `run/logs/b.txt` = "de")
  dir.create(file.path(root, "run", "empty"))
  x <- r8directory(file.path(root, "run"))
  expect_s3_class(x, "r8_directory", exact = TRUE)
  expect_identical(x$basename, "run")
  expect_identical(x$size, 5)
  expect_named(x$entries, c("a.txt", "empty", "logs", "logs/b.txt"))
  expect_identical(
    x$entries[["a.txt"]],
    list(basename = "a.txt", digest = abc, size = 3)
  )
  expect_null(x$entries[["empty"]])
  expect_identical(
    capture.output(print(x)),
    "<r8_directory: \"run\" (2 files, 5 B)>"
  )
})

test_that("R's own readers take the path of a value", {
  root <- folder(visits.csv = "id,age\n1,61\n")
  x <- r8file(file.path(root, "visits.csv"))
  expect_identical(readLines(x), c("id,age", "1,61"))
  expect_identical(utils::read.csv(x), data.frame(id = 1L, age = 61L))
  expect_true(file.exists(x))
  expect_identical(
    as.character(x),
    normalizePath(file.path(root, "visits.csv"))
  )
  expect_identical(format(x), as.character(x))
  expect_identical(list.files(r8directory(root)), "visits.csv")
  expect_equal(nrow(r8read_table(x, verbosity = 0L)), 1L)
})

test_that("two values are equal where their contents are", {
  root <- folder(a.txt = "abc", b.txt = "abc", c.txt = "abd", `d/a.txt` = "abc")
  a <- r8file(file.path(root, "a.txt"))
  expect_true(a == r8file(file.path(root, "b.txt")))
  expect_true(a != r8file(file.path(root, "c.txt")))
  d <- r8directory(file.path(root, "d"))
  expect_true(d == r8directory(file.path(root, "d")))
  expect_false(d == r8directory(root))
  refuses(a < a, "operator_of_file", "`<` is none of them")
  refuses(
    a == "a.txt",
    "value_problems_argument",
    "r8file(\"a.txt\")",
    fixed = TRUE
  )
  refuses(a == d, "value_problems_argument", "must be a directory")
})

test_that("a later change of a file changes no value", {
  root <- folder(a.txt = "abc")
  path <- file.path(root, "a.txt")
  before <- r8file(path)
  writeLines("other", path)
  expect_identical(before$digest, abc)
  expect_false(before == r8file(path))
})

test_that("a path that gives no value is refused", {
  root <- folder(a.txt = "abc")
  refuses(r8file(file.path(root, "b.txt")), "file_missing")
  refuses(r8file(root), "file_missing", "r8directory(", fixed = TRUE)
  refuses(
    r8directory(file.path(root, "a.txt")),
    "directory_missing",
    "r8file(",
    fixed = TRUE
  )
  refuses(
    r8file(file.path(root, "a.txt"), secondary_files = ".bai"),
    "file_missing",
    "a.txt.bai"
  )
  refuses(r8file(""), "path_empty", "`path` is an empty string")
  refuses(r8directory(""), "path_empty", "the path of a directory")
  expect_error(r8file(1), class = "r8_argument_error")
  expect_error(r8file("a", ".bai"), class = "r8_argument_error")
  expect_error(
    r8file(file.path(root, "a.txt"), secondary_files = "bai"),
    class = "r8_error"
  )
})

test_that("a name whose contents are of no such format is a message", {
  root <- folder(a.bam = "abc")
  expect_message(
    r8file(file.path(root, "a.bam")),
    class = "r8_info_format_differs"
  ) |>
    expect_no_error()
})

test_that("a read at `verbosity` 0 signals no condition", {
  root <- folder(a.bam = "abc")
  path <- file.path(root, "a.bam")
  expect_no_condition(x <- r8file(path, verbosity = 0L))
  expect_no_condition(r8directory(root, verbosity = 0L))
  expect_true(x == suppressMessages(r8file(path, verbosity = 2L)))
  for (read in list(r8file, r8directory)) {
    expect_error(read(root, verbosity = -1L), "`verbosity`", class = "r8_error")
    expect_error(read(root, 0L), class = "r8_argument_error")
  }
})

test_that("a long read shows its line, and none at `verbosity` 0", {
  shown <- function(size, verbosity) {
    # A new file of zeros, whose hash R8 does not keep yet.
    path <- file.path(folder(), "large.bin")
    file <- file(path, "wb")
    seek(file, size - 1, rw = "write")
    writeBin(raw(1L), file)
    close(file)
    on.exit(unlink(path))
    paste(
      capture.output(
        x <- r8file(path, verbosity = verbosity),
        type = "message"
      ),
      collapse = ""
    )
  }
  r8_progress_force(80L, FALSE)
  on.exit(r8_progress_force(NULL, FALSE))
  # A line appears after half a second, in which a machine reads a size of its own.
  size <- 2^26
  while (!nzchar(text <- shown(size, 1L)) && size < 2^34) {
    size <- size * 2
  }
  expect_match(text, "Reading `", fixed = TRUE)
  expect_identical(shown(size + 1, 0L), "")
})

test_that("a value whose record or path was changed is refused", {
  root <- folder(a.txt = "abc", b.txt = "abd")
  x <- r8file(file.path(root, "a.txt"))
  other <- x
  other[1L] <- file.path(root, "b.txt")
  refuses(other$digest, "record_damaged", "its path was changed")
  record <- attr(x, "r8_record")
  record[length(record)] <- xor(record[length(record)], as.raw(1L))
  refuses(
    structure(x, r8_record = record)$size,
    "record_damaged",
    "changed or damaged"
  )
  refuses(
    structure(x, r8_record = record) == x,
    "record_damaged",
    "changed or damaged"
  )
  refuses(structure(x, r8_record = record[1:9])$size, "record_damaged")
  refuses(structure(x, r8_record = NULL)$size, "record_format")
  kind <- structure(x, class = "r8_directory")
  refuses(kind$size, "record_damaged", "was made of a file")
  # The version stands after the magic, the format, and its length.
  record <- attr(x, "r8_record")
  record[7L] <- charToRaw("9")
  refuses(
    structure(x, r8_record = record)$size,
    "record_writer_version",
    "read the file again"
  )
  # The path needs no record.
  expect_identical(format(other), file.path(root, "b.txt"))
})

test_that("type_file() and type_directory() state what a value must be", {
  expect_identical(
    unclass(type_file(format = "bam", secondary_files = ".bai")),
    list(kind = "file", format = "bam", secondary_files = list(".bai"))
  )
  expect_identical(
    unclass(type_directory(must_contain = "logs/run.txt")),
    list(kind = "directory", must_contain = list("logs/run.txt"))
  )
  expect_output(print(type_file()), "file")
  refuses(type_file(format = "fa"), "file_format_invalid", "fasta")
  expect_error(type_file("bam"), class = "r8_argument_error")
  expect_error(type_directory(must_contain = "../a"), class = "r8_error")
  expect_error(type_file(secondary_files = 1), class = "r8_error")
})

if (is.na(data_dir)) {
  Sys.unsetenv("R8_DATA_DIR")
} else {
  Sys.setenv(R8_DATA_DIR = data_dir)
}
