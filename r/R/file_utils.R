# file_utils.R
# ::R8::
# 2026- EDG rtemis.org

# %% io_fail ----
#' Raise an error of the records of table files
#'
#' The binding words the record of the message `.key` from its facts
#' (`io_record()`), and R8 raises it with the call and the function of the
#' user's call (`r8_raise()`).
#'
#' @param .key Character: The record's code, such as `"format_unknown"`.
#' @param ... The facts that the record names, by name; `received` is an object
#'   at fault, which the line Received describes.
#' @param data List: Further fields of the condition.
#'
#' @return Does not return.
#'
#' @keywords internal
#' @noRd
io_fail <- function(.key, ..., data = list()) {
  r8_raise(io_record(.key, list(...)), data = data)
} # /io_fail
