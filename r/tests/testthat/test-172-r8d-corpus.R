# test-172-r8d-corpus.R
# ::R8::
# 2026- EDG rtemis.org

# The cases of the operation `r8d_read` of the conformance corpus
# (`conformance/r8d/read.json`), which the crate's tests run too: the bytes of a
# file, read by `r8read()`, refused with the case's code, or read as a value of
# the case's type, which writes again and reads back identical, and of a table,
# of the case's rows and cells. The types of the corpus are not registered, so
# each value has the declarations that its file holds. A source package has no
# corpus, so the test skips outside the repository. spec: R8/r8d#layout

refuses <- function(expr, code) {
  expect_error(expr, class = paste0("r8_error_", code))
}

# The cells of a case's column as R holds them: `null` as `NA`, the texts of
# the doubles that JSON lacks as those doubles, and a whole number beyond the
# range of an integer, which `r8_json_parse()` gives as its text, as a double.
corpus_cells <- function(cells, kind) {
  na <- vapply(cells, is.null, TRUE)
  cells[na] <- NA
  switch(
    kind,
    integer = as.integer(unlist(cells)),
    logical = as.logical(unlist(cells)),
    character = ,
    factor = as.character(unlist(cells)),
    as.double(vapply(
      cells,
      function(x) {
        if (inherits(x, "json_number")) {
          as.double(unclass(x))
        } else if (is.character(x)) {
          switch(x, Infinity = Inf, `-Infinity` = -Inf, `NaN` = NaN)
        } else {
          as.double(x)
        }
      },
      0
    ))
  )
}

# The cells of the column `x` of a value read, in the form of `corpus_cells()`.
read_cells <- function(x, kind) {
  switch(
    kind,
    integer = ,
    logical = ,
    character = x,
    factor = as.character(x),
    as.double(unclass(x))
  )
}

# The R class of each kind of column.
READ_CLASS <- c(
  integer = "integer",
  double = "numeric",
  character = "character",
  logical = "logical",
  factor = "factor",
  date = "Date",
  posixct = "POSIXct",
  civil_datetime = "r8_civil_datetime"
)

test_that("R reads the files of the corpus as the crate reads them", {
  dir <- corpus_dir("r8d")
  skip_if(is.null(dir), "the conformance corpus is not in a source package")
  suite <- corpus_suites(dir)[["read.json"]]
  file <- tempfile(fileext = ".r8d")
  again <- tempfile(fileext = ".r8d")
  on.exit(unlink(c(file, again)), add = TRUE)
  report <- corpus_report("r8d-read", "r8d_read")
  report$run(
    for (case in suite[["cases"]]) {
      report$start("r8d/read.json", case)
      id <- case[["id"]]
      writeBin(corpus_bytes(case[["input"]][["bytes"]]), file)
      expect <- case[["expect"]]
      if (!is.null(expect[["refused"]])) {
        e <- refuses(r8read(file), expect[["refused"]])
        # A code of the file is a file error, and `zone_unknown`, which the
        # refusal carries from the value's problem, an argument error; each
        # names the file.
        zone <- expect[["refused"]] == "zone_unknown"
        expect_s3_class(e, if (zone) "r8_argument_error" else "r8_file_error")
        expect_match(conditionMessage(e), basename(file), fixed = TRUE)
        next
      }
      expect_message(v <- r8read(file), "is not registered", fixed = TRUE)
      expect_s3_class(v, expect[["type"]])
      r8write(v, again, overwrite = TRUE, verbosity = 0L)
      expect_message(w <- r8read(again), "is not registered", fixed = TRUE)
      expect_identical(w, v, info = id)
      columns <- expect[["columns"]]
      if (is.null(columns)) {
        next
      }
      expect_identical(nrow(v), as.integer(expect[["rows"]]), info = id)
      expect_identical(
        names(v),
        as.character(vapply(columns, `[[`, "", "name")),
        info = id
      )
      for (column in columns) {
        x <- v[[column[["name"]]]]
        kind <- column[["kind"]]
        what <- paste(id, column[["name"]])
        expect_true(inherits(x, READ_CLASS[[kind]]), info = what)
        expect_identical(
          read_cells(x, kind),
          corpus_cells(column[["cells"]], kind),
          info = what
        )
        if (!is.null(column[["levels"]])) {
          expect_identical(levels(x), unlist(column[["levels"]]), info = what)
        }
        if (identical(kind, "factor")) {
          expect_identical(
            is.ordered(x),
            isTRUE(column[["ordered"]]),
            info = what
          )
        }
        if (!is.null(column[["zone"]])) {
          expect_identical(attr(x, "tzone"), column[["zone"]], info = what)
        }
      }
    }
  )
  report$close()
})
