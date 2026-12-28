# test-205-file-fields.R
# ::R8::
# 2026- EDG rtemis.org

# Files and directories in a field, a vector, and a map: the check of the type, the
# document, the RDS file, and the hash of a value that holds them, and the cases of
# `conformance/decode/files.json` and `conformance/hash/files.json`, each read through its
# document.

refuses <- function(expr, code, ...) {
  expect_error(expr, ..., class = paste0("r8_error_", code))
}

op <- options(r8.namespace = "files205")
data_dir <- Sys.getenv("R8_DATA_DIR", NA)
Sys.setenv(R8_DATA_DIR = tempfile("r8-data-"))

root <- normalizePath(tempfile("files-"), mustWork = FALSE)
dir.create(file.path(root, "run"), recursive = TRUE)
root <- normalizePath(root)
written <- function(name, text) {
  path <- file.path(root, name)
  writeBin(charToRaw(text), path)
  path
}
visits <- r8file(written("visits.csv", "id\n1\n"))
notes <- r8file(written("notes.txt", "abc"))
invisible(written("run/quant.sf", "q"))
run <- r8directory(file.path(root, "run"))

Sample <- new_struct(
  "Sample",
  fields = list(
    visits = type_file(),
    run = optional(type_directory(must_contain = "quant.sf")),
    others = type_vec(type_file()),
    named = type_btree_map(type_file())
  )
)
sample <- Sample(
  visits = visits,
  run = run,
  others = list(notes, visits),
  named = list(a = notes)
)

test_that("a field, a vector, and a map hold files", {
  expect_identical(sample$visits, visits)
  expect_identical(sample$run, run)
  expect_identical(sample$others[[1L]], notes)
  expect_identical(sample$named[["a"]], notes)
  expect_output(print(sample), "visits.csv", fixed = TRUE)
  expect_null(Sample(visits, run = NULL, others = list(), named = list())$run)
})

test_that("a value of another kind, format, or content is refused with its path", {
  Reads <- new_struct(
    "Reads",
    fields = list(
      reads = type_file(format = "bam", secondary_files = ".bai"),
      out = type_directory(must_contain = "logs")
    )
  )
  other <- r8file(written("reads.parquet", "PAR1....PAR1"))
  expect_error(
    new_struct("Bam", fields = list(x = type_file(format = "bam")))(x = other),
    "file_format_differs"
  )
  e <- expect_error(Reads(reads = other, out = run), class = "r8_error")
  expect_setequal(
    paste(e$problems$path, e$problems$code),
    c(
      "/reads secondary_file_missing",
      "/out directory_entry_missing"
    )
  )
  expect_error(Reads(reads = "a.bam", out = run), "r8file(", fixed = TRUE)
  expect_error(Reads(reads = run, out = notes), class = "r8_error")
})

test_that("a document, an RDS file, and a .r8d file give the value back", {
  text <- r8to_json(sample)
  expect_match(text, "\"basename\":\"visits.csv\"", fixed = TRUE)
  back <- r8from_json(Sample, text)
  expect_identical(r8hash(back), r8hash(sample))
  expect_true(back$visits == visits)
  path <- tempfile(fileext = ".rds")
  r8write_rds(sample, path, verbosity = 0L)
  expect_identical(r8read_rds(path), sample)
  path <- tempfile(fileext = ".r8d")
  r8write(sample, path, verbosity = 0L)
  expect_identical(r8read(path, verbosity = 0L), sample)
})

test_that("the hash is that of the contents", {
  same <- r8file(written("renamed.csv", "id\n1\n"))
  other <- r8file(written("other.csv", "id\n2\n"))
  held <- function(x) Sample(x, run = NULL, others = list(), named = list())
  expect_identical(r8hash(held(same)), r8hash(held(visits)))
  expect_false(identical(r8hash(held(other)), r8hash(held(visits))))
})

test_that("R reads the files of the corpus, and gives their hashes", {
  ran <- 0L
  for (area in c("decode", "hash")) {
    dir <- corpus_dir(area)
    skip_if(is.null(dir), "the conformance corpus is not in a source package")
    lines <- readLines(file.path(dir, "files.json"), encoding = "UTF-8")
    suite <- r8_json_parse(paste(lines, collapse = "\n"))
    if (area == "decode") {
      for (t in corpus_ir(suite[["ir"]])[["types"]]) {
        expect_null(r8_declare_type(t, "files", paste0("files::", t[["name"]])))
      }
    }
    for (case in suite[["cases"]]) {
      where <- paste0(area, ":", case[["id"]])
      head <- list(`$type` = "files::T", `$types` = list(`files::T` = 1L))
      text <- r8_ir_json(c(head, case[["input"]]))
      res <- r8_value_from_document(text, "files::T", FALSE)
      want <- case[["expect"]]
      if (is.null(want[["errors"]])) {
        expect_null(res[["errors"]], label = where)
        if (!is.null(want[["hash"]])) {
          expect_identical(
            r8hash(res[["value"]]),
            want[["hash"]],
            label = where
          )
        }
      } else {
        e <- problems_of(res)
        expect_identical(
          sort(paste(e[["path"]], e[["code"]])),
          sort(vapply(
            want[["errors"]],
            function(x) paste(x[["path"]], x[["code"]]),
            ""
          )),
          label = where
        )
      }
      ran <- ran + 1L
    }
  }
  expect_gt(ran, 20L)
})

if (is.na(data_dir)) {
  Sys.unsetenv("R8_DATA_DIR")
} else {
  Sys.setenv(R8_DATA_DIR = data_dir)
}
options(op)
