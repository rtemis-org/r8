# utils.R
# ::R8.io::
# 2026- EDG rtemis.org

# %% io_fail ----
#' Raise an error of R8.io's records
#'
#' The binding words the record of the message `.key` from its facts
#' (`io_record()`), and R8 raises it with the call and the function of the
#' user's call (`R8::.raise()`).
#'
#' @param .key Character: The record's code, such as `"format_unknown"`.
#' @param ... The facts that the record names, by name; `received` is an object
#'   at fault, which R8 describes (`R8::.received()`).
#' @param data List: Further fields of the condition.
#'
#' @return Does not return.
#'
#' @keywords internal
#' @noRd
io_fail <- function(.key, ..., data = list()) {
  facts <- list(...)
  if ("received" %in% names(facts)) {
    facts[["received"]] <- R8::.received(facts[["received"]])
  }
  R8::.raise(io_record(.key, facts), data = data)
} # /R8.io::io_fail


# %% big ----
#' Numbers with marks, and nouns in number
#'
#' @param n Numeric: Counts.
#' @param noun Character: The noun of one.
#'
#' @return Character.
#'
#' @keywords internal
#' @noRd
big <- function(n) format(n, big.mark = ",", trim = TRUE, scientific = FALSE)

counted <- function(n, noun) {
  paste0(big(n), " ", noun, ifelse(n == 1, "", "s"))
} # /R8.io::counted


# %% quoted ----
#' Texts in quotes, cut where they are long
#'
#' @param x Character.
#'
#' @return Character.
#'
#' @keywords internal
#' @noRd
quoted <- function(x) {
  long <- !is.na(x) & nchar(x) > 40L
  x[long] <- paste0(substr(x[long], 1L, 37L), "...")
  encodeString(x, quote = "\"")
} # /R8.io::quoted
