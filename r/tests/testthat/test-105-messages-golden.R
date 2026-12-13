# test-105-messages-golden.R
# ::R8::
# 2026- EDG rtemis.org

# The golden file of R8's messages: each sample of `fixtures/messages.rds`, a
# key, its facts, and its severity as R8's own calls of `r8_message()` gave
# them in a run of these tests, renders as `fixtures/messages.txt` holds it.
# `R8_UPDATE_MESSAGES=true` writes the file from the current renderings.
# spec: R8/cleanup#the-golden-file-of-messages

# The lines of one sample: its key and severity, then the record's classes,
# kind, and message, and the fields of each suggestion beside its text, or
# the binding's refusal of the call.
message_golden <- function(sample) {
  head <- paste0("## ", sample[["key"]], " (", sample[["severity"]], ")")
  v <- tryCatch(
    r8_message(sample[["key"]], sample[["facts"]], sample[["severity"]]),
    error = function(e) e
  )
  if (inherits(v, "error")) {
    return(c(head, paste0("refused: ", conditionMessage(v)), ""))
  }
  calls <- unlist(lapply(v[["suggestions"]], function(s) {
    rest <- s[setdiff(names(s), c("text", "gloss"))]
    if (length(rest)) {
      paste0(
        "suggestion: ",
        paste(deparse(rest, width.cutoff = 500L), collapse = " ")
      )
    }
  }))
  c(
    head,
    paste0("class: ", paste(v[["class"]], collapse = " ")),
    paste0("kind: ", v[["kind"]] %||% ""),
    strsplit(v[["message"]], "\n", fixed = TRUE)[[1L]],
    calls,
    ""
  )
}

test_that("each sample of R8's messages renders as the golden file holds it", {
  inputs <- test_path("fixtures", "messages.rds")
  golden <- test_path("fixtures", "messages.txt")
  skip_if_not(file.exists(inputs), "the golden file is in the repository")
  text <- unlist(lapply(readRDS(inputs), message_golden))
  if (identical(Sys.getenv("R8_UPDATE_MESSAGES"), "true")) {
    writeLines(text, golden)
  }
  if (!identical(text, readLines(golden))) {
    out <- tempfile("messages-", fileext = ".txt")
    writeLines(text, out)
    fail(paste0(
      "The rendered messages differ from tests/testthat/fixtures/",
      "messages.txt; the rendering is ",
      out,
      "."
    ))
  }
  succeed()
})
