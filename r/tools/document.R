# document.R
# ::R8::
# 2026- EDG rtemis.org

# Run roxygen2 and exit with an error if it reported any problem.
#
# roxygen2 reports links to missing topics, mismatched @param tags and similar
# defects as messages, so roxygenize() succeeds regardless and a problem scrolls
# past. This counts every message roxygen2 marks as an error or warning, and
# every R warning, while printing all output unchanged.

# The sentence of an argument's help that states its words of R8, from the table
# that the declarations read (src/rust/src/words.rs). The help of an argument
# calls it as `words_help("fields")`, in roxygen's inline code.
words_help <- function(argument) {
  words <- getFromNamespace("r8_words_of", "R8")(argument)
  calls <- paste0("[", words, "()]")
  calls[words == "type_*"] <- "a `type_*()` function"
  n <- length(calls)
  if (n > 1L) {
    calls <- paste0(toString(calls[-n]), ", or ", calls[[n]])
  }
  paste0(
    "A call of ",
    calls,
    " written here is R8's, also where another package has ",
    "a function of that name. A function of that name that the caller defined is ",
    "refused (`word_ambiguous`); `R8::",
    words[[1L]],
    "()` states R8's."
  )
}

problems <- 0L
withCallingHandlers(
  roxygen2::roxygenize(),
  message = function(m) {
    text <- conditionMessage(m)
    if (startsWith(text, cli::symbol[["cross"]]) || startsWith(text, "!")) {
      problems <<- problems + 1L
    }
  },
  warning = function(w) {
    problems <<- problems + 1L
  }
)
if (problems > 0L) {
  message("roxygen2 reported ", problems, " problem(s) above. Fix them.")
  quit(status = 1L)
}
