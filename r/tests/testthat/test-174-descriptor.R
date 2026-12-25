# test-174-descriptor.R
# ::R8::
# 2026- EDG rtemis.org

# A table's descriptor, for a package that writes and reads the cells of a
# table in a file of another form: `.descriptor()`, `.descriptor_type()`, and
# `.descriptor_value()`, and the record of a large key, which the writer
# raises by `.raise_record()`. Then the cases of the operations `descriptor_write`
# and `descriptor_read` of the conformance corpus
# (`conformance/r8d/descriptor.json`), which the crate's tests run too. A
# source package has no corpus, so those tests skip outside the repository.
# spec: R8/r8d#the-descriptor

refuses <- function(expr, code) {
  expect_error(expr, class = paste0("r8_error_", code))
}

# The value that `bytes` describes, of the cells `columns`, read from the file
# `x.csv` by its descriptor `x.csv.r8h`; the message of the read checked.
read_by <- function(bytes, columns, rows = length(columns[[1L]])) {
  res <- .descriptor_value(bytes, columns, rows, "x.csv", found = "x.csv.r8h")
  expect_match(
    res[["message"]][["headline"]],
    "by its descriptor x.csv.r8h",
    fixed = TRUE
  )
  res[["value"]]
}

test_that("a raven of every column kind reads by its descriptor identical, from its own columns", {
  x <- every_kind()
  d <- .descriptor(x, "x.csv")
  expect_type(d[["bytes"]], "raw")
  y <- read_by(d[["bytes"]], as.list(x), nrow(x))
  expect_identical(y, x)
  expect_identical(r8hash(y), r8hash(x))
  # The descriptor that `.descriptor_type()` decodes reads the same value.
  decoded <- .descriptor_type(d[["bytes"]], "x.csv", found = "x.csv.r8h")[[
    "descriptor"
  ]]
  expect_identical(read_by(decoded, as.list(x), nrow(x)), x)
})

test_that("the columns of a descriptor are those that a reader of files declares", {
  x <- every_kind()
  d <- .descriptor_type(
    .descriptor(x, "x.csv")[["bytes"]],
    "x.csv",
    found = "x.csv.r8h"
  )
  columns <- d[["columns"]]
  expect_identical(d[["type_name"]], "R8::Raven")
  expect_true(d[["open"]])
  expect_identical(columns[["name"]], names(x))
  expect_true(all(columns[["optional"]]))
  expect_false(any(columns[["required"]]))
  kind <- stats::setNames(columns[["kind"]], columns[["name"]])
  expect_identical(
    unname(kind[c("int", "dbl", "txt", "lgl", "fct", "day", "utc", "civil")]),
    c(
      "integer",
      "double",
      "character",
      "logical",
      "factor",
      "date",
      "posixct",
      "civil_datetime"
    )
  )
  at <- match(c("fct", "open", "ord"), columns[["name"]])
  expect_identical(columns[["levels"]][[at[[1L]]]], c("y", "x", "z"))
  expect_identical(columns[["levels"]][[at[[2L]]]], c("chr1", "chr2", "chrX"))
  expect_identical(columns[["ordered"]][at], c(FALSE, FALSE, TRUE))
  zone <- stats::setNames(columns[["zone"]], columns[["name"]])
  expect_identical(
    unname(zone[c("utc", "blank", "tokyo", "odd")]),
    c("UTC", "", "Asia/Tokyo", "Pacific/Chatham")
  )
})

test_that("an open factor and an open date-time read as a reader gives them", {
  x <- every_kind()
  bytes <- .descriptor(x, "x.csv")[["bytes"]]
  columns <- as.list(x)
  # The levels of the cells alone, in code-point order, and a date-time in UTC.
  columns[["open"]] <- factor(c("chr2", "chr1", NA))
  columns[["tokyo"]] <- .POSIXct(unclass(x[["tokyo"]]), tz = "UTC")
  expect_identical(read_by(bytes, columns), x)
  columns[["open"]] <- factor(c("chr2", "chr3", NA))
  e <- refuses(read_by(bytes, columns), "descriptor_cells")
  expect_s3_class(e, "r8_file_error")
  expect_match(
    conditionMessage(e),
    paste(
      "`x.csv` holds other cells than its descriptor `x.csv.r8h`",
      "(the column types that r8write_table() writes with the table)",
      "describes, in the column `open`."
    ),
    fixed = TRUE
  )
  expect_match(conditionMessage(e), "descriptor = FALSE", fixed = TRUE)
})

test_that("cells that differ are refused, by rows, columns, and each column that differs", {
  x <- every_kind()
  bytes <- .descriptor(x, "x.csv")[["bytes"]]
  columns <- as.list(x)
  refuses(read_by(bytes, lapply(columns, `[`, 1:2)), "descriptor_rows")
  refuses(read_by(bytes, rev(columns)), "descriptor_columns")
  refuses(read_by(bytes, columns[-1L]), "descriptor_columns")
  changed <- columns
  changed[["dbl"]][[1L]] <- 2.5
  changed[["txt"]][[1L]] <- "c"
  e <- refuses(read_by(bytes, changed), "descriptor_cells")
  expect_match(conditionMessage(e), "the columns `dbl` and `txt`", fixed = TRUE)
  e <- refuses(
    .descriptor_value(
      bytes,
      columns,
      3L,
      "x.csv",
      found = "x.csv.r8h",
      unread = "lgl"
    ),
    "descriptor_cells"
  )
  expect_match(conditionMessage(e), "in the column `lgl`", fixed = TRUE)
})

test_that("a large key is a record that the writer raises, printed once in a command", {
  labels <- sprintf("level-%06d", seq_len(90000L))
  x <- r8to_raven(
    data.frame(label = factor(labels, levels = labels)),
    types = list(label = type_factor_open())
  )
  k <- .descriptor(x, "v.parquet", key = TRUE, caller = "R8::write_table")
  record <- k[["message"]]
  expect_identical(record[["code"]], "descriptor_large")
  expect_identical(record[["function_name"]], "R8::write_table")
  expect_identical(
    record[["suggestions"]][[1L]][["text"]],
    paste0(
      "type_character() holds `label` as text, without levels in the key, ",
      "where its values are identifiers or free text"
    )
  )
  command_end()
  m <- expect_message(.raise_record(record), class = "r8_cost")
  expect_s3_class(m, "r8_info_descriptor_large")
  expect_null(command_end())
  out <- printed(
    for (i in 1:3) {
      .raise_record(record)
    }
  )
  expect_length(out, 2L)
  expect_match(out[[1L]], "^The descriptor in the key `r8` of `v.parquet` is ")
  expect_identical(
    command_end(),
    paste0(
      "`r8write_table()` wrote a descriptor of 1 MB or more into the key `r8` ",
      "of a Parquet file in 2 further calls. [descriptor_large_repeated]\n"
    )
  )
})

test_that("a descriptor in the key of a Parquet file is its text in base64, named as the key", {
  x <- every_kind()
  bytes <- .descriptor(x, "x.csv")[["bytes"]]
  k <- .descriptor(x, "x.parquet", key = TRUE)
  expect_null(k[["message"]])
  res <- .descriptor_value(k[["key"]], as.list(x), 3L, "x.parquet")
  expect_identical(res[["value"]], x)
  expect_match(
    res[["message"]][["headline"]],
    "by the descriptor in its key `r8`",
    fixed = TRUE
  )
  e <- refuses(
    .descriptor_type(substr(k[["key"]], 1L, 12L), "x.parquet"),
    "r8d_truncated"
  )
  expect_match(conditionMessage(e), "the key `r8` of `x.parquet`", fixed = TRUE)
  expect_identical(
    .descriptor_type(k[["key"]], "x.parquet")[["columns"]],
    .descriptor_type(bytes, "x.csv", found = "x.csv.r8h")[["columns"]]
  )
})

test_that("a read by a descriptor takes the descriptor's type alone", {
  x <- every_kind()
  bytes <- .descriptor(x, "x.csv")[["bytes"]]
  expect_identical(
    .descriptor_type(bytes, "x.csv", found = "x.csv.r8h", type = Raven)[[
      "type_name"
    ]],
    "R8::Raven"
  )
  e <- refuses(
    .descriptor_type(
      bytes,
      "x.csv",
      found = "x.csv.r8h",
      type = type_table(columns = list(int = type_integer()))
    ),
    "descriptor_type"
  )
  expect_s3_class(e, "r8_argument_error")
  expect_match(
    conditionMessage(e),
    paste(
      "`type` must be left out, or be `R8::Raven` as the descriptor `x.csv.r8h`",
      "declares it (the column types that r8write_table() writes with the table),",
      "not a type_table()."
    ),
    fixed = TRUE
  )
  expect_match(
    conditionMessage(e),
    "Expected: `R8::Raven` under the declaration that the descriptor `x.csv.r8h` holds, or no `type`",
    fixed = TRUE
  )
  expect_match(
    conditionMessage(e),
    "Received: a type_table()",
    fixed = TRUE
  )
  refuses(
    .descriptor_type(bytes, "x.csv", found = "x.csv.r8h", type = 1),
    "not_table_type"
  )
  refuses(.descriptor(data.frame(a = 1), "x.csv"), "not_value")
})

# The columns of the cells of a case, as R holds them: a column of doubles
# whose array holds a text of a double that JSON lacks, such as `"Infinity"`,
# as doubles.
case_columns <- function(cells, declared) {
  columns <- as.list(cells)
  double <- declared[["name"]][declared[["kind"]] == "double"]
  for (k in intersect(names(columns), double)) {
    if (is.list(columns[[k]])) {
      columns[[k]] <- vapply(
        columns[[k]],
        function(x) {
          if (is.null(x)) {
            NA_real_
          } else if (is.character(x)) {
            switch(x, Infinity = Inf, `-Infinity` = -Inf, `NaN` = NaN)
          } else {
            as.double(x)
          }
        },
        0
      )
    }
  }
  columns
}

# Whether a case's input holds a date or a date-time stored as integers, which
# R holds as doubles.
holds_integers <- function(x) {
  if (!is.list(x)) {
    return(FALSE)
  }
  identical(x[["storage"]], "integers") ||
    any(vapply(x, holds_integers, NA))
}

# R reads the value of each case of `descriptor_write` from the `.r8d` file of
# the write case of the same type and input (`conformance/r8d/write.json`).
test_that("R writes the descriptors of the corpus as the crate writes them", {
  dir <- corpus_dir("r8d")
  skip_if(is.null(dir), "the conformance corpus is not in a source package")
  suites <- corpus_suites(dir)
  # The bytes of the write case of the type and the input of `case`.
  written <- function(case) {
    for (w in suites[["write.json"]][["cases"]]) {
      same <- identical(w[["type"]], case[["type"]]) &&
        identical(w[["input"]], case[["input"]])
      if (same && !is.null(w[["expect"]][["bytes"]])) {
        return(w[["expect"]][["bytes"]])
      }
    }
    NULL
  }
  file <- tempfile(fileext = ".r8d")
  on.exit(unlink(file), add = TRUE)
  report <- corpus_report("descriptor-write", "descriptor_write")
  report$run(
    for (case in suites[["descriptor.json"]][["cases"]]) {
      if (!identical(case[["op"]], "descriptor_write")) {
        next
      }
      report$start("r8d/descriptor.json", case)
      if (report$skip_listed()) {
        next
      }
      id <- case[["id"]]
      source <- written(case)
      if (is.null(source) || holds_integers(case[["input"]])) {
        report$skip("R reads no file of this value")
        next
      }
      writeBin(corpus_bytes(source), file)
      expect_message(v <- r8read(file), "is not registered", fixed = TRUE)
      expect <- case[["expect"]]
      if (!is.null(expect[["refused"]])) {
        refuses(.descriptor(v, "x.csv"), expect[["refused"]])
        next
      }
      d <- .descriptor(v, "x.csv")
      expect_identical(d[["bytes"]], corpus_bytes(expect[["bytes"]]), info = id)
      k <- .descriptor(v, "x.parquet", key = TRUE)
      expect_identical(k[["key"]], expect[["bytes"]], info = id)
    }
  )
  report$close()
})

test_that("R reads the cells of the corpus by their descriptors as the crate reads them", {
  dir <- corpus_dir("r8d")
  skip_if(is.null(dir), "the conformance corpus is not in a source package")
  suites <- corpus_suites(dir)
  written <- list()
  for (case in suites[["write.json"]][["cases"]]) {
    written[[case[["id"]]]] <- case[["expect"]][["bytes"]]
  }
  # The write case of each hash of a value read, whose file R reads to the
  # value that each read of the same hash gives.
  of_hash <- list()
  for (case in suites[["read.json"]][["cases"]]) {
    hash <- case[["expect"]][["hash"]]
    source <- written[[sub("^read-", "", case[["id"]])]]
    if (
      !is.null(hash) &&
        startsWith(case[["id"]], "read-") &&
        is.null(of_hash[[hash]])
    ) {
      of_hash[[hash]] <- source
    }
  }
  file <- tempfile(fileext = ".r8d")
  on.exit(unlink(file), add = TRUE)
  cells_codes <- c("descriptor_rows", "descriptor_columns", "descriptor_cells")
  report <- corpus_report("descriptor-read", "descriptor_read")
  report$run(
    for (case in suites[["descriptor.json"]][["cases"]]) {
      if (!identical(case[["op"]], "descriptor_read")) {
        next
      }
      report$start("r8d/descriptor.json", case)
      id <- case[["id"]]
      bytes <- corpus_bytes(case[["input"]][["bytes"]])
      cells <- conform_object(case[["input"]][["cells"]])
      columns <- as.list(cells)
      expect <- case[["expect"]]
      code <- expect[["refused"]]
      if (!is.null(code) && !code %in% cells_codes) {
        e <- refuses(
          .descriptor_type(bytes, "x.csv", found = "x.csv.r8h"),
          code
        )
        expect_s3_class(e, "r8_file_error")
        expect_match(conditionMessage(e), "`x.csv.r8h`", fixed = TRUE)
        refuses(read_by(bytes, columns, nrow(cells)), code)
        next
      }
      declared <- .descriptor_type(bytes, "x.csv", found = "x.csv.r8h")[[
        "columns"
      ]]
      columns <- case_columns(cells, declared)
      if (!is.null(code)) {
        e <- refuses(read_by(bytes, columns, nrow(cells)), code)
        expect_s3_class(e, "r8_file_error")
        for (column in expect[["columns"]]) {
          expect_match(
            conditionMessage(e),
            paste0("`", column, "`"),
            fixed = TRUE,
            info = id
          )
        }
        next
      }
      expect_message(
        v <- read_by(bytes, columns, nrow(cells)),
        NA
      )
      expect_s3_class(v, expect[["type"]])
      expect_identical(nrow(v), as.integer(expect[["rows"]]), info = id)
      expect_identical(
        names(v),
        as.character(vapply(expect[["columns"]], `[[`, "", "name")),
        info = id
      )
      expect_identical(
        declared[["kind"]],
        as.character(vapply(expect[["columns"]], `[[`, "", "kind")),
        info = id
      )
      source <- of_hash[[expect[["hash"]]]]
      expect_false(is.null(source), info = id)
      writeBin(corpus_bytes(source), file)
      expect_message(w <- r8read(file), "is not registered", fixed = TRUE)
      expect_identical(v, w, info = id)
    }
  )
  report$close()
})
