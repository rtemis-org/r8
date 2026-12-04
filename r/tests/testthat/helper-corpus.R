# helper-corpus.R
# ::R8::
# 2026- EDG rtemis.org

# The directory `area` of the conformance corpus at the root of the repository
# (`conformance/README.md`), or `NULL` outside the repository: a source package
# has no corpus.
corpus_dir <- function(area) {
  dir <- normalizePath(test_path(), mustWork = FALSE)
  repeat {
    if (file.exists(file.path(dir, "conformance", "corpus.schema.json"))) {
      return(file.path(dir, "conformance", area))
    }
    up <- dirname(dir)
    if (identical(up, dir)) {
      return(NULL)
    }
    dir <- up
  }
}

# The suites of the corpus's directory `area`, each read as R8 reads JSON.
corpus_suites <- function(dir) {
  files <- list.files(dir, pattern = "[.]json$", full.names = TRUE)
  stats::setNames(
    lapply(files, function(file) {
      r8_json_parse(paste(
        readLines(file, encoding = "UTF-8", warn = FALSE),
        collapse = "\n"
      ))
    }),
    basename(files)
  )
}
