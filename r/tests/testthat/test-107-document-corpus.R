# test-107-document-corpus.R
# ::R8::
# 2026- EDG rtemis.org

# The `document_read` cases of the conformance corpus: R8 reads the exact
# text of each document, its envelope included, by the declarations of the
# suite's `ir`, which the test registers, as `r8from_json()` reads a document,
# to the hash of the value read or to the errors, each by path and code.

test_that("R reads each document of the corpus to its value or its refusal", {
  dir <- corpus_dir("document")
  skip_if(is.null(dir), "the conformance corpus is not in a source package")
  report <- corpus_report("document", "document_read")
  suites <- corpus_suites(dir)
  expect_setequal(names(suites), "read.json")
  ran <- 0L
  for (file in names(suites)) {
    suite <- suites[[file]]
    for (doc in suite[["ir"]]) {
      for (t in doc[["types"]]) {
        expect_null(r8_declare_type(
          t,
          doc[["namespace"]],
          paste0(doc[["namespace"]], "::", t[["name"]])
        ))
      }
    }
    for (case in suite[["cases"]]) {
      report$start(paste0("document/", file), case)
      if (report$skip_listed()) {
        next
      }
      want <- case[["expect"]]
      where <- paste0(sub("[.]json$", "", file), ":", case[["id"]])
      report$run({
        res <- r8_value_from_document(
          case[["input"]][["text"]],
          case[["type"]],
          FALSE
        )
        if (isTRUE(want[["valid"]])) {
          expect_null(res[["errors"]], label = where)
          expect_identical(
            r8hash(res[["value"]]),
            want[["hash"]],
            label = where
          )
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
      })
      ran <- ran + 1L
    }
  }
  expect_gt(ran, 0L)
  report$close()
})
