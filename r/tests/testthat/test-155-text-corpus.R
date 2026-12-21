# test-155-text-corpus.R
# ::R8::
# 2026- EDG rtemis.org

# The text of a rule in every host: the cases of `conformance/text/`, which R
# writes and reads back.
#
# The cases of the operation `text` of the conformance corpus, at the root of the
# repository (`conformance/README.md`), which the crate's tests run too: the text
# that a print and a message of R write of a rule, R's text where the case gives
# it, and R's reading of that text back to the same expression, compared as the
# typed IR. A source package has no corpus, so the test skips outside the
# repository.
# spec: R8/class-system#notation-of-a-type

test_that("the text of each expression of the corpus is the core's, and R reads it back", {
  dir <- corpus_dir("text")
  skip_if(is.null(dir), "the corpus is in the repository alone")
  skip_if_not(l10n_info()[["UTF-8"]], "the corpus holds names outside ASCII")
  files <- list.files(dir, pattern = "[.]json$", full.names = TRUE)
  expect_gt(length(files), 0L)
  n <- 0L
  report <- corpus_report("text", "text")
  report$run(
    for (file in files) {
      text <- paste(
        readLines(file, encoding = "UTF-8", warn = FALSE),
        collapse = "\n"
      )
      suite <- r8_json_parse(text)
      for (case in suite[["cases"]]) {
        report$start(paste0("text/", basename(file)), case)
        # R's text where it differs from the host-neutral text: an integer
        # literal takes the suffix `L`.
        r_text <- case[["expect"]][["r"]]
        written <- r8_rule_text(corpus_logic(case[["input"]]))
        expect_identical(
          written,
          if (is.null(r_text)) case[["expect"]][["text"]] else r_text,
          info = case[["id"]]
        )
        read <- r8_logic(parse(text = written, keep.source = FALSE)[[1L]])
        expect_false(
          inherits(read, "r8_refused"),
          info = paste(case[["id"]], read[["message"]])
        )
        expect_identical(
          read,
          corpus_logic(case[["input"]]),
          info = case[["id"]]
        )
        n <- n + 1L
      }
    }
  )
  report$close()
  expect_gt(n, 20L)
})
