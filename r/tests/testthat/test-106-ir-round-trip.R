# test-106-ir-round-trip.R
# ::R8::
# 2026- EDG rtemis.org

# The IR documents of the conformance corpus through jsonlite: each set of IR
# documents that R8 reads, its suite's `ir` and the input of each case of
# `declare`, `refine`, and `update`, written by jsonlite after jsonlite reads
# it, reads to the same typed IR, which every declaration hash reads.
# spec: R8/cleanup#the-json-form-of-a-number-without-a-declared-type

# The sets of IR documents of a suite, each by its place: `ir`, and
# `case:<id>`.
ir_sets <- function(suite) {
  set <- function(x) if (is.null(names(x))) x else list(x)
  sets <- list()
  if (!is.null(suite[["ir"]])) {
    sets[["ir"]] <- set(suite[["ir"]])
  }
  for (case in suite[["cases"]]) {
    if (case[["op"]] %in% c("declare", "refine", "update")) {
      sets[[paste0("case:", case[["id"]])]] <- set(case[["input"]])
    }
  }
  sets
}

test_that("an empty list with names is an empty object of an IR document", {
  # jsonlite and `r8_json_parse()` read `{}` as `named list()`, such as the
  # default of a struct whose fields all have defaults.
  expect_identical(
    r8_ir_json(list(a = stats::setNames(list(), character()), b = list())),
    '{"a":{},"b":[]}'
  )
})

test_that("every IR document of the corpus reads the same after jsonlite writes it", {
  skip_if_not_installed("jsonlite")
  from_json <- getExportedValue("jsonlite", "fromJSON")
  to_json <- getExportedValue("jsonlite", "toJSON")
  # jsonlite's text of `text`: arrays as lists, each number with its 15
  # significant digits or more where it needs them, `null` as `NULL`.
  jsonlite_text <- function(text) {
    as.character(to_json(
      from_json(text, simplifyVector = FALSE),
      auto_unbox = TRUE,
      digits = NA,
      null = "null"
    ))
  }
  dir <- corpus_dir("declare")
  skip_if(is.null(dir), "the conformance corpus is not in a source package")
  dir <- dirname(dir)
  files <- list.files(dir, pattern = "[.]json$", recursive = TRUE)
  files <- setdiff(files, c("corpus.schema.json", "hosts.json"))
  read_sets <- 0L
  differ <- character()
  for (file in files) {
    text <- paste(
      readLines(file.path(dir, file), encoding = "UTF-8", warn = FALSE),
      collapse = "\n"
    )
    # R's strings hold no NUL: the NUL of a case's value, which no IR
    # document holds, reads as U+0001.
    suite <- r8_json_parse(gsub("\\u0000", "\\u0001", text, fixed = TRUE))
    sets <- ir_sets(suite)
    for (place in names(sets)) {
      texts <- vapply(sets[[place]], r8_ir_json, "")
      same <- r8_ir_same(texts, vapply(texts, jsonlite_text, ""))
      if (is.na(same)) {
        next
      }
      read_sets <- read_sets + 1L
      if (!same) {
        differ <- c(differ, paste(file, place))
      }
    }
  }
  expect_gt(read_sets, 100L)
  expect_identical(differ, character())
})
