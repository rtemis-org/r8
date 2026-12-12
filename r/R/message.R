# message.R
# ::R8::
# 2026- EDG rtemis.org

# %% .message ----
#' Write a message of R8
#'
#' Writes a message of a function of R8, or of a package built on R8: to the function
#' `message(event)` of the progress hook `r8.progress` where it has one, and
#' otherwise by [message()] as the line `<timestamp> <text> [<caller>]`, so that
#' every message of R8 reaches one channel in one layout. A progress line that
#' a map draws is cleared first, so that the message starts a line of its own;
#' the map's next report draws it again. Where R8's messages
#' show styles (`message_style()`), the timestamp and the caller are gray and
#' each name in backticks teal. The event of the hook is a
#' list of `level` (`"info"`), `phase`, `text`, `caller`, and `time`.
#'
#' @param text Character: The message, which a function of R8 words.
#' @param caller Character: The qualified name of the function that writes it,
#'   such as `"R8io::read_table"`, which the line writes as R names it,
#'   `r8read_table`.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param phase Character \{"start", "end"\}: The moment of the work that the message
#'   marks.
#'
#' @return `NULL`, invisibly.
#'
#' @examples
#' .message("2 columns read.", "R8io::read_table")
#'
#' @keywords internal
#' @export
.message <- function(text, caller, ..., phase = "end") {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  hook <- getOption("r8.progress")
  time <- Sys.time()
  r8_progress_clear()
  if (is.list(hook) && is.function(hook[["message"]])) {
    hook[["message"]](list(
      level = "info",
      phase = phase,
      text = text,
      caller = caller,
      time = time
    ))
  } else {
    message(r8_message_line(
      format(time, "%Y-%m-%d %H:%M:%S"),
      text,
      caller,
      message_style()
    ))
  }
  invisible(NULL)
} # /R8::.message
