# message.R
# ::R8::
# 2026- EDG rtemis.org

# %% .message ----
#' Write a message of R8
#'
#' Writes a line of the progress of a function of R8, or of a package built on
#' R8: `x` is a record of a progress line, as a function of R8 gives it, such
#' as the `message` of [.descriptor_value()], or a text of the caller's own.
#' The line goes to the function `message(event)` of the progress hook
#' `r8.progress` where it has one, and otherwise to [message()] as the line
#' `<timestamp> <text> [<caller>]`, so that every message of R8 reaches one
#' channel in one layout. A record is a condition of the classes
#' `r8_info_<code>`, such as `r8_info_file_read`, `r8_progress`, `r8_info`,
#' `message`, and `condition` (`progress_condition()`), whose code names what
#' the line states and whose line holds no code: it is signaled to every
#' handler, also where the hook takes the line, and prints where no handler
#' muffles it. A text is the caller's own line, a `simpleMessage` of no code.
#' Each element of a text is a line of its own, with the caller at the end of the
#' last; a line break within an element is escaped, as `\\n`.
#' A progress line that a map draws is cleared first, so that the message
#' starts a line of its own; the map's next report draws it again. Where R8's
#' messages show styles (`message_style()`), the timestamp and the caller are
#' gray and each name in backticks teal. The event of the hook is a list of
#' `level` (`"info"`), `phase`, `text`, `caller`, and `time`.
#'
#' @param x List or Character: The record of a progress line, as R8's
#'   function gives it, or the lines of a text, which the caller words.
#' @param caller Character: The qualified name of the function that writes it,
#'   such as `"R8::read_table"`, which the line writes as R names it,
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
#' .message("2 columns read.", "R8::read_table")
#'
#' @keywords internal
#' @export
.message <- function(x, caller, ..., phase = "end") {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  if (is.list(x)) {
    return(progress_line(progress_condition(x, caller), phase))
  }
  hook <- getOption("r8.progress")
  time <- Sys.time()
  if (hook_takes_lines(hook)) {
    hook_line(hook, x, caller, phase, time)
  } else {
    r8_progress_clear()
    message(r8_message_line(
      message_time(time),
      x,
      caller,
      message_style()
    ))
  }
  invisible(NULL)
} # /R8::.message


# %% message_time ----
#' The time of a line of R8 as the line writes it
#'
#' @param time POSIXct: The time.
#'
#' @return Character: `<date> <time>`, to the second.
#'
#' @keywords internal
#' @noRd
message_time <- function(time = Sys.time()) {
  format(time, "%Y-%m-%d %H:%M:%S")
} # /R8::message_time


# %% hook_takes_lines ----
#' Whether the value of the option `r8.progress` takes R8's lines
#'
#' @param hook The value of the option.
#'
#' @return Logical: Whether it is a list whose `message` is a function.
#'
#' @keywords internal
#' @noRd
hook_takes_lines <- function(hook) {
  is.list(hook) && is.function(hook[["message"]])
} # /R8::hook_takes_lines


# %% hook_line ----
#' Give a line of R8 to the `message` of the progress hook
#'
#' @param hook List: The hook (`hook_takes_lines()`).
#' @param text Character: The lines of the text, which the event joins with
#'   line breaks.
#' @param caller Character: The qualified name of the function that writes it.
#' @param phase Character \{"start", "end"\}: The line's phase.
#' @param time POSIXct: The line's time.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
hook_line <- function(hook, text, caller, phase, time = Sys.time()) {
  r8_progress_clear()
  hook[["message"]](list(
    level = "info",
    phase = phase,
    text = paste(text, collapse = "\n"),
    caller = caller,
    time = time
  ))
  invisible(NULL)
} # /R8::hook_line


# %% map_line ----
#' Signal the start or end line of a map, and print it under the command's
#' throttle
#'
#' The line `record` of the phase `phase` of a map of `r8map()`, of the code
#' `map_started` or `map_completed`, is a progress line (`progress_line()`).
#' Without a hook that takes it, a line that no handler muffles prints under
#' the command's throttle (`r8_map_throttle()`): the first line of each phase
#' and kind (outer or nested) prints, and the others are counted; R8's task
#' callback writes one line of the counted end lines of each kind, of the code
#' `map_completed_repeated`, with their count, wall time, and CPU time, when
#' the command ends (`r8_command_end()`).
#'
#' @param record List: The line's record, which the core words.
#' @param phase Character \{"start", "end"\}: The line's phase.
#' @param nested Logical: Whether another map was open at the map's start.
#' @param wall Numeric: The map's wall seconds, for an end line.
#' @param cpu Numeric: The CPU seconds of the process over the map, for an end
#'   line.
#' @param hook The option `r8.progress` as the map read it.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
map_line <- function(record, phase, nested, wall, cpu, hook) {
  fields <- list(phase = phase, nested = nested, wall = wall, cpu = cpu)
  progress_line(
    progress_condition(record, "R8::map", fields),
    phase,
    function(c) r8_map_throttle(phase, nested, wall, cpu),
    hook
  )
} # /R8::map_line


# %% progress_line ----
#' Signal a progress line, and print it
#'
#' The condition `cond` of a progress line (`progress_condition()`) is
#' signaled to every handler. Where the progress hook `r8.progress` has
#' `message`, the hook takes the line, as `.message()` gives a text of the
#' condition's function. Otherwise a line that no handler muffles prints where
#' `throttle` answers 1 or 2 (`r8_signal_info()`), at every call by default.
#'
#' @param cond A condition of `progress_condition()`.
#' @param phase Character \{"start", "end"\}: The line's phase.
#' @param throttle Function: The answer for a line that no handler took, as
#'   `r8_signal_info()` takes it.
#' @param hook The value of the option `r8.progress`.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
progress_line <- function(
  cond,
  phase,
  throttle = function(c) 1L,
  hook = getOption("r8.progress")
) {
  if (hook_takes_lines(hook)) {
    r8_signal_info(cond, function(c) 0L)
    hook_line(hook, progress_text(cond), cond[["function_name"]], phase)
  } else {
    r8_signal_info(cond, throttle)
  }
} # /R8::progress_line


# %% progress_text ----
#' The lines of the text of a progress line
#'
#' @param record List: The record of the line, or its condition.
#'
#' @return Character: The headline, then each line of the detail, which the core
#'   joins with line breaks and whose own line breaks it escapes.
#'
#' @keywords internal
#' @noRd
progress_text <- function(record) {
  detail <- record[["detail"]]
  c(
    record[["headline"]],
    if (!is.null(detail)) strsplit(detail, "\n", fixed = TRUE)[[1L]]
  )
} # /R8::progress_text


# %% progress_condition ----
#' The condition of a progress line
#'
#' A condition of the classes of `record`, `r8_info_<code>`, `r8_progress`,
#' `r8_info`, `message`, and `condition`, whose message is the line
#' `<timestamp> <text> [<caller>]` as `.message()` writes it, without the code,
#' with the field `function_name`, `caller`, the record's fields `code`,
#' `kind`, `severity`, `headline`, the line's text, and `detail`, its further
#' lines or `NULL`, and the fields `fields`. The codes are those of the core's progress lines
#' (`rtemis_r8::diagnostic::progress::Progress`): `file_read`,
#' `file_written`, `descriptor_stays`, `types_set`, `map_started`,
#' `map_completed`, and `map_completed_repeated`.
#'
#' @param record List: The record of the line, which the core words.
#' @param caller Character: The qualified name of the function that writes the
#'   line, such as `"R8::map"`.
#' @param fields List: Further fields of the condition.
#'
#' @return A condition.
#'
#' @keywords internal
#' @noRd
progress_condition <- function(record, caller, fields = list()) {
  line <- r8_message_line(
    message_time(),
    progress_text(record),
    caller,
    message_style()
  )
  out <- c(record[c("code", "kind", "severity", "headline", "detail")], fields)
  out[["message"]] <- paste0(line, "\n")
  out[["function_name"]] <- caller
  structure(out, class = record[["class"]])
} # /R8::progress_condition
