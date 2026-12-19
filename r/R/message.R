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


# %% map_line ----
#' Signal the start or end line of a map, and print it under the command's
#' throttle
#'
#' The line `text` of the phase `phase` of a map of `r8map()` is a condition of
#' R8 (`map_condition()`), which every handler sees. Where the progress hook
#' `r8.progress` has `message`, the hook takes every line, as `.message()` gives
#' it. Otherwise a line that no handler muffles prints under the command's
#' throttle (`r8_signal_info()`, `r8_map_throttle()`): the first line of each
#' phase and kind (outer or nested) prints, and the others are counted; R8's
#' task callback writes one line of the counted end lines of each kind, with
#' their count, wall time, and CPU time, when the command ends
#' (`r8_command_end()`).
#'
#' @param text Character: The line, which the core words.
#' @param phase Character \{"start", "end"\}: The line's phase.
#' @param nested Logical: Whether another map was open at the map's start.
#' @param wall Numeric: The map's wall seconds, for an end line.
#' @param cpu Numeric: The CPU seconds of the process over the map, for an end
#'   line.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
map_line <- function(text, phase, nested, wall = 0, cpu = 0) {
  cond <- map_condition(
    text,
    paste0("map_", phase),
    list(phase = phase, nested = nested, wall = wall, cpu = cpu)
  )
  hook <- getOption("r8.progress")
  if (is.list(hook) && is.function(hook[["message"]])) {
    withRestarts(signalCondition(cond), muffleMessage = function() NULL)
    .message(text, "R8::map", phase = phase)
  } else {
    r8_signal_info(cond, function(c) {
      r8_map_throttle(phase, nested, wall, cpu)
    })
  }
  invisible(NULL)
} # /R8::map_line


# %% map_condition ----
#' The condition of a line of a map
#'
#' A condition of the classes `r8_info_<code>`, `r8_progress`, `r8_info`,
#' `message`, and `condition`, whose message is the line
#' `<timestamp> <text> [r8map]` as `.message()` writes it, with the field
#' `text` and the fields `fields`. The codes are `map_start` and `map_end`, of
#' a map's lines, and `map_end_repeated`, of the line of the end lines that a
#' command counted.
#'
#' @param text Character: The text of the line, which the core words.
#' @param code Character: The condition's code.
#' @param fields List: Further fields of the condition.
#'
#' @return A condition.
#'
#' @keywords internal
#' @noRd
map_condition <- function(text, code, fields = list()) {
  line <- r8_message_line(
    format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    text,
    "R8::map",
    message_style()
  )
  structure(
    class = c(
      paste0("r8_info_", code),
      "r8_progress",
      "r8_info",
      "message",
      "condition"
    ),
    c(
      list(message = paste0(line, "\n"), call = NULL, code = code, text = text),
      fields
    )
  )
} # /R8::map_condition
