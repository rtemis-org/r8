# meta.R
# ::R8::
# 2026- EDG rtemis.org

# roxygen2 reads this file before the package's code, whose inline code calls
# functions of the global environment.

# The sentence of an argument's help that states its words of R8, from the table
# that the declarations read (src/rust/src/words.rs). The help of an argument
# calls it as `words_help("fields")`, in roxygen's inline code.
assign("words_help", envir = globalenv(), value = function(argument) {
  row <- utils::getFromNamespace("r8_words_of", "R8")(argument)
  words <- row[["words"]]
  calls <- paste0("[", words, "()]")
  calls[words == "type_*"] <- "a `type_*()` function"
  n <- length(calls)
  if (n > 1L) {
    calls <- paste0(toString(calls[-n]), if (n > 2L) ",", " or ", calls[[n]])
  }
  other <- if (row[["plain"]]) {
    " written here is R8's. A function of that name of another package, or that the caller defined, is refused "
  } else {
    " written here is R8's, also where another package has a function of that name. A function of that name that the caller defined is refused "
  }
  own <- paste0("(`word_ambiguous`); `R8::", words[[1L]], "()` states R8's.")
  paste0("A call of ", calls, other, own)
})

# The options of roxygen2 that this file adds: none.
list()
