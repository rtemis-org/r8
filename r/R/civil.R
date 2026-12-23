# civil.R
# ::R8::
# 2026- EDG rtemis.org

# Civil date-times in R: R8's S3 class `r8_civil_datetime`, a double of whole
# microseconds from the civil reading 1970-01-01 00:00:00, `NA_real_` for a
# missing value, and the conversions between civil date-times and instants,
# which take a zone of the IANA database that R8 bundles. The binding converts,
# formats, and words every refusal (`src/rust/src/civil.rs`); the methods below
# keep the class through R's subsetting, combination, and comparison.
# spec: R8/class-system#values-in-r

# %% civil_result ----
#' Return the result of a conversion, or raise its refusal
#'
#' The refusal of a date-time below the microsecond suggests the ways to round
#' it, `round_to_microsecond = TRUE` among them.
#'
#' @param res The binding's result: the vector, a refusal of class
#'   `r8_refused`, or problems of class `r8_problems`.
#'
#' @return `res`, where it is no refusal.
#'
#' @keywords internal
#' @noRd
civil_result <- function(res) {
  unwrap(res)
  if (inherits(res, "r8_problems")) {
    value_abort(
      res[["errors"]],
      key = "value_problems_argument",
      input_hints = "not_microsecond" %in% r8_value_error_codes(res[["errors"]])
    )
  }
  res
} # /R8::civil_result


# %% civil_values ----
#' The microseconds of civil date-times given to a method
#'
#' @param value An `r8_civil_datetime`, or a vector of `NA`.
#' @param argument Character: The argument that gives `value`.
#'
#' @return Double, without a class; raises `not_civil_datetime` otherwise.
#'
#' @keywords internal
#' @noRd
civil_values <- function(value, argument) {
  unwrap(r8_civil_values(value, argument))
} # /R8::civil_values


# %% new_civil ----
#' A civil date-time vector of microseconds
#'
#' @param micros Double: Whole microseconds, `NA` for a missing value.
#'
#' @return An `r8_civil_datetime`.
#'
#' @keywords internal
#' @noRd
new_civil <- function(micros) {
  structure(micros, class = "r8_civil_datetime")
} # /R8::new_civil


# %% r8as_civil ----
#' Civil date-times
#'
#' A civil date-time is a calendar date and a time of day without a zone, the
#' same reading in every zone ([type_civil_datetime()]). R8 holds it in the
#' class `r8_civil_datetime`, a double of whole microseconds from the civil
#' reading 1970-01-01 00:00:00, `NA` for a missing value.
#'
#' A character vector reads as the texts of civil date-times: a date
#' `YYYY-MM-DD`, `T` or a space, and a time of day `HH:MM`, with seconds `:SS`
#' and a fraction of at most six digits optional, without an offset or a zone,
#' such as `"2026-01-31 10:00"` or `"2026-01-31T10:00:00.25"`. A text that reads
#' as no civil date-time is refused, with its position.
#'
#' A `POSIXct` reads as the civil date-times that the clocks of `zone` show at
#' its instants, whatever its own `tzone`, or of its own zone where `zone` is
#' `NULL`; an instant whose zone is unset, `tzone = ""`, requires `zone`, and
#' an instant whose `tzone` the IANA database does not name is refused unless
#' `zone` is given. An instant between two microseconds, which
#' `Sys.time()` may give, is refused, as construction refuses it, unless
#' `round_to_microsecond = TRUE`. An `r8_civil_datetime` is returned as given.
#' A zone applies to instants alone: `zone` given for text or for civil
#' date-times is refused. Names are
#' kept.
#'
#' The methods of the class format, print, subset, combine, repeat, order, and
#' compare civil date-times; `min()`, `max()`, and `range()` keep the class,
#' and `as.Date()` gives their dates. Arithmetic is refused: [r8as_instant()]
#' gives instants, whose arithmetic counts seconds.
#'
#' @param x Character, `POSIXct`, or `r8_civil_datetime`: The values.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param zone Optional Character: A name of the IANA time zone database, such
#'   as `"America/New_York"`, for a `POSIXct`; `NULL` for the zone of each
#'   instant.
#' @param round_to_microsecond Logical: If TRUE, an instant below the
#'   microsecond is rounded to the nearest microsecond, a tie to the even
#'   count, which a message states (`datetime_rounded`); otherwise it is
#'   refused (`not_microsecond`).
#' @param verbosity Integer: 0 for no message, 1 for one message of the changes
#'   that the call makes, by kind, and 2 and above for each change.
#'
#' @return An `r8_civil_datetime`.
#'
#' @seealso [r8as_instant()], the instants of civil date-times in a zone;
#'   [r8with_zone()], instants with another zone.
#'
#' @examples
#' x <- r8as_civil(c("2026-01-31 10:00", "2026-07-01T08:30:00.5", NA))
#' x
#' x[2] > x[1]
#' r8as_civil(as.POSIXct("2026-01-31 15:00:00", tz = "UTC"), zone = "Asia/Tokyo")
#'
#' @export
r8as_civil <- function(
  x,
  ...,
  zone = NULL,
  round_to_microsecond = FALSE,
  verbosity = 1L
) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  check_flag(round_to_microsecond, "round_to_microsecond")
  mode <- .Call(
    .r8_c_enter,
    verbosity,
    TRUE, # explicit
    FALSE, # reorder_levels
    round_to_microsecond,
    FALSE, # remove_attributes
    FALSE # drop_members
  )
  on.exit(.Call(.r8_c_leave, mode), add = TRUE)
  out <- civil_result(r8_as_civil(x, zone))
  .Call(.r8_c_inform, verbosity)
  out
} # /R8::r8as_civil


# %% r8as_instant ----
#' Instants of civil date-times in a zone
#'
#' The instants at which the clocks of `zone` show the civil date-times `x`, a
#' `POSIXct` whose `tzone` is `zone`. A reading that the zone's clocks skip,
#' such as 02:30 on the day that daylight saving time begins, or show twice,
#' such as 01:30 on the day that it ends, names no single instant and is
#' refused, with its position and the zone's offsets.
#'
#' @param x An `r8_civil_datetime`: The civil date-times.
#' @param zone Character: A name of the IANA time zone database, such as
#'   `"America/New_York"`.
#'
#' @return A `POSIXct`.
#'
#' @seealso [r8as_civil()], the civil date-times of instants in a zone.
#'
#' @examples
#' x <- r8as_civil("2026-07-01 12:00")
#' r8as_instant(x, zone = "America/New_York")
#' try(r8as_instant(r8as_civil("2026-03-08 02:30"), zone = "America/New_York"))
#'
#' @export
r8as_instant <- function(x, zone) {
  civil_result(r8_as_instant(x, zone))
} # /R8::r8as_instant


# %% r8with_zone ----
#' Instants with another zone
#'
#' The instants `x` with the zone `zone` as their `tzone`: the same instants,
#' which read as other dates and times of day in the new zone. `zone = NULL`
#' gives the unset zone, `tzone = ""`, which base R prints in the machine's
#' zone and R8 holds as [type_posixct()] without a zone. `x` may hold any
#' `tzone`, one that the IANA database does not name included, which R8's types
#' refuse: `r8with_zone()` states a zone of the database for it.
#'
#' @param x A `POSIXct`: The instants.
#' @param zone Optional Character: A name of the IANA time zone database;
#'   `NULL` for the unset zone.
#'
#' @return A `POSIXct`.
#'
#' @examples
#' x <- as.POSIXct("2026-01-31 15:00:00", tz = "UTC")
#' r8with_zone(x, "Asia/Tokyo")
#' attr(r8with_zone(x, NULL), "tzone")
#' # A zone that the database does not name, which R8's types refuse.
#' tokio <- .POSIXct(0, tz = "Asia/Tokio")
#' r8with_zone(tokio, "Asia/Tokyo")
#'
#' @export
r8with_zone <- function(x, zone) {
  civil_result(r8_with_zone(x, zone))
} # /R8::r8with_zone


# %% format.r8_civil_datetime ----
#' Methods of civil date-times
#'
#' The methods of the class `r8_civil_datetime` ([r8as_civil()]). `format()`
#' and `as.character()` give `YYYY-MM-DD HH:MM:SS`, with the fraction of a
#' second where it is not zero, and `NA` for a missing value. A replacement and
#' `c()` take civil date-times, or `NA`. `as.list()` gives each value as a civil
#' date-time of its own, so that a function given to `lapply()` or `sapply()`
#' takes civil date-times. Comparisons take two civil
#' date-times; any other operator, `mean()`, and the functions of the groups
#' `Math` and `Summary` other than `min()`, `max()`, and `range()` are refused.
#' `is.numeric()` is `FALSE`, as for a `Date` and a `POSIXct`.
#'
#' `as.POSIXct(x, tz)` is [r8as_instant()] in the zone `tz`, which it
#' requires, and `as.Date()` gives the calendar date of each civil date-time.
#'
#' @param x,e1,e2 Civil date-times.
#' @param value Civil date-times, or `NA`; of `length<-`, the new length.
#' @param tz Character: A name of the IANA time zone database.
#' @param ...,incomparables,na.rm Passed to the method of the double vector,
#'   or unused.
#'
#' @return `format()` and `as.character()`: Character; comparisons and
#'   `is.numeric()`: Logical; `xtfrm()`: Double; `as.data.frame()`: A data
#'   frame of one column; `as.list()`: A list of civil date-times of length one,
#'   with the names of `x`; `as.POSIXct()`: A `POSIXct`; `as.Date()`: A `Date`;
#'   `print()`: `x`, invisibly; otherwise an `r8_civil_datetime`.
#'
#' @name r8_civil_datetime
#' @keywords internal
NULL

#' @rdname r8_civil_datetime
#' @export
format.r8_civil_datetime <- function(x, ...) {
  out <- r8_civil_format(x)
  names(out) <- names(x)
  out
} # /R8::format.r8_civil_datetime

#' @rdname r8_civil_datetime
#' @export
as.character.r8_civil_datetime <- function(x, ...) {
  r8_civil_format(x)
} # /R8::as.character.r8_civil_datetime

#' @rdname r8_civil_datetime
#' @export
print.r8_civil_datetime <- function(x, ...) {
  if (length(x) == 0L) {
    cat("<r8_civil_datetime[0]>\n")
  } else {
    print(format(x), quote = FALSE)
  }
  invisible(x)
} # /R8::print.r8_civil_datetime

#' @rdname r8_civil_datetime
#' @export
`[.r8_civil_datetime` <- function(x, ...) {
  new_civil(NextMethod("["))
} # /R8::[.r8_civil_datetime

#' @rdname r8_civil_datetime
#' @export
`[[.r8_civil_datetime` <- function(x, ...) {
  new_civil(NextMethod("[["))
} # /R8::[[.r8_civil_datetime

#' @rdname r8_civil_datetime
#' @export
`[<-.r8_civil_datetime` <- function(x, ..., value) {
  value <- civil_values(value, "value")
  new_civil(NextMethod("[<-"))
} # /R8::[<-.r8_civil_datetime

#' @rdname r8_civil_datetime
#' @export
`[[<-.r8_civil_datetime` <- function(x, ..., value) {
  value <- civil_values(value, "value")
  new_civil(NextMethod("[[<-"))
} # /R8::[[<-.r8_civil_datetime

#' @rdname r8_civil_datetime
#' @export
`length<-.r8_civil_datetime` <- function(x, value) {
  new_civil(NextMethod("length<-"))
} # /R8::length<-.r8_civil_datetime

#' @rdname r8_civil_datetime
#' @export
as.list.r8_civil_datetime <- function(x, ...) {
  lapply(unclass(x), new_civil)
} # /R8::as.list.r8_civil_datetime

#' @rdname r8_civil_datetime
#' @export
c.r8_civil_datetime <- function(...) {
  items <- list(...)
  arguments <- paste0("..", seq_along(items))
  new_civil(unlist(
    Map(civil_values, items, arguments),
    use.names = TRUE
  ))
} # /R8::c.r8_civil_datetime

#' @rdname r8_civil_datetime
#' @export
rep.r8_civil_datetime <- function(x, ...) {
  new_civil(rep(unclass(x), ...))
} # /R8::rep.r8_civil_datetime

#' @rdname r8_civil_datetime
#' @export
unique.r8_civil_datetime <- function(x, incomparables = FALSE, ...) {
  new_civil(unique(unclass(x), incomparables = incomparables, ...))
} # /R8::unique.r8_civil_datetime

#' @rdname r8_civil_datetime
#' @export
xtfrm.r8_civil_datetime <- function(x) {
  unclass(x)
} # /R8::xtfrm.r8_civil_datetime

#' @rdname r8_civil_datetime
#' @export
as.data.frame.r8_civil_datetime <- function(x, ...) {
  as.data.frame.vector(x, ...)
} # /R8::as.data.frame.r8_civil_datetime

#' @rdname r8_civil_datetime
#' @export
as.POSIXct.r8_civil_datetime <- function(x, tz = "", ...) {
  r8as_instant(x, if (nzchar(tz)) tz)
} # /R8::as.POSIXct.r8_civil_datetime

#' @rdname r8_civil_datetime
#' @export
as.Date.r8_civil_datetime <- function(x, ...) {
  structure(floor(unclass(x) / 86400e6), class = "Date")
} # /R8::as.Date.r8_civil_datetime

#' @rdname r8_civil_datetime
#' @export
Ops.r8_civil_datetime <- function(e1, e2) {
  if (!.Generic %in% c("==", "!=", "<", "<=", ">", ">=") || nargs() == 1L) {
    r8_fail("operator_of_civil", what = .Generic)
  }
  get(.Generic)(civil_values(e1, "e1"), civil_values(e2, "e2"))
} # /R8::Ops.r8_civil_datetime

#' @rdname r8_civil_datetime
#' @export
is.numeric.r8_civil_datetime <- function(x) {
  FALSE
} # /R8::is.numeric.r8_civil_datetime

#' @rdname r8_civil_datetime
#' @export
mean.r8_civil_datetime <- function(x, ...) {
  r8_fail("operator_of_civil", what = "mean")
} # /R8::mean.r8_civil_datetime

#' @rdname r8_civil_datetime
#' @export
Math.r8_civil_datetime <- function(x, ...) {
  r8_fail("operator_of_civil", what = .Generic)
} # /R8::Math.r8_civil_datetime

#' @rdname r8_civil_datetime
#' @export
Summary.r8_civil_datetime <- function(..., na.rm = FALSE) {
  if (!.Generic %in% c("min", "max", "range")) {
    r8_fail("operator_of_civil", what = .Generic)
  }
  items <- list(...)
  values <- unlist(Map(civil_values, items, paste0("..", seq_along(items))))
  new_civil(get(.Generic)(values, na.rm = na.rm))
} # /R8::Summary.r8_civil_datetime
