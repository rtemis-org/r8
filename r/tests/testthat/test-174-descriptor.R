# test-174-descriptor.R
# ::R8::
# 2026- EDG rtemis.org

# A table's descriptor, which `r8write_table()` writes (`.descriptor()`), and the
# record of a large key, which it raises by `r8_raise()`. Then the cases of the
# operation `descriptor_write` of the conformance corpus
# (`conformance/r8d/descriptor.json`), which the crate's tests run too. A
# source package has no corpus, so that test skips outside the repository.

refuses <- function(expr, code) {
  expect_error(expr, class = paste0("r8_error_", code))
}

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
  m <- expect_message(r8_raise(record), class = "r8_cost")
  expect_s3_class(m, "r8_info_descriptor_large")
  expect_null(command_end())
  out <- printed(
    for (i in 1:3) {
      r8_raise(record)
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

test_that("a descriptor describes a value of a table type", {
  refuses(.descriptor(data.frame(a = 1), "x.csv"), "not_value")
})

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
