# types.R
# ::R8::
# 2026- EDG rtemis.org

# Each constructor returns an `r8_field_type`: a list in the form of the IR's
# field type (`kind` and its members), which `r8_ir_json()` writes as JSON.
# Members that are JSON arrays are lists, so that a length-one array stays an
# array. The constructors with arguments build in Rust (`fieldtype.rs`, through
# `rtemis_r8::ir::build`), which checks the arguments; a routine returns what
# refuses them, which type_result() raises from the constructor's call.

# %% type_result ----
#' A field type built in Rust, or the refusal of its arguments
#'
#' @param x An `r8_field_type`, or what refuses the arguments: the problems of
#'   arguments that fail their declared types or the rules over them
#'   (`r8_problems`), the record of any other refusal, such as an argument of
#'   the wrong kind, a pattern that does not compile, or a fault of a rule's
#'   expression, or the refusal `declaration_failed` of a declaration that
#'   does not read (`r8_refused`).
#'
#' @return `x`; otherwise raises the refusal.
#'
#' @keywords internal
#' @noRd
type_result <- function(x) {
  if (inherits(x, "r8_problems")) {
    value_abort(
      x[["errors"]],
      key = "value_problems_argument",
      input_hints = FALSE
    )
  }
  unwrap(x)
} # /R8::type_result

# %% check_flag ----
#' Check that an argument is TRUE or FALSE
#'
#' @param x The argument.
#' @param arg Character: Its name.
#'
#' @return `x`; any other value than `TRUE` or `FALSE` is refused as an argument
#'   of the type `type_logical()` (`argument_value()`).
#'
#' @keywords internal
#' @noRd
check_flag <- function(x, arg) {
  # The test of `isTRUE(x) || isFALSE(x)` in primitives alone.
  if (is.logical(x) && length(x) == 1L && !is.na(x)) {
    return(x)
  }
  argument_value(x, arg, "flag")
} # /R8::check_flag

# %% type_call_of ----
#' The call of a function that builds a field type
#'
#' @param f Function.
#'
#' @return Character: The call, such as `"type_double()"`, or
#'   `"type_vec(...)"` for one with a required argument; NULL for a function
#'   that is no `type_*()` of R8.
#'
#' @keywords internal
#' @noRd
type_call_of <- function(f) {
  own <- grep("^type_", getNamespaceExports("R8"), value = TRUE)
  name <- Find(\(n) identical(f, getExportedValue("R8", n)), own)
  if (is.null(name)) {
    return(NULL)
  }
  given <- formals(f)[names(formals(f)) != "..."]
  required <- vapply(
    names(given),
    \(n) identical(given[[n]], quote(expr = )),
    NA
  )
  deparse(as.call(c(as.name(name), if (any(required)) quote(...))))
} # /R8::type_call_of

# %% type_logical ----
#' Logical field type
#'
#' One logical value, `TRUE` or `FALSE`: a logical vector of length 1 in R.
#' R8's types are scalars: `type_vec(type_logical())` declares a vector of
#' logical values, and `type_logical(allow_missing = TRUE)` admits the missing value, `NA`.
#'
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param allow_missing Logical: If TRUE, admit the missing value, `NA`.
#'
#' @return An `r8_field_type`.
#'
#' @examples
#' type_logical()
#' type_logical(allow_missing = TRUE)
#'
#' @export
type_logical <- function(..., allow_missing = FALSE) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  type_result(r8_ft_atomic("logical", allow_missing))
} # /R8::type_logical


# %% type_integer ----
#' Integer field type
#'
#' One integer from -2147483647 to 2147483647: an integer vector of length 1 in
#' R. R8's types are scalars: `type_vec(type_integer())` declares a vector of
#' integers, and `type_integer(allow_missing = TRUE)` admits the missing value,
#' `NA_integer_`. A double that is finite, whole, and in range is stored as an
#' integer, and the change prints an `r8_conversion` message
#' (`stored_as_integer`); a double of another value is refused. `whole_doubles = TRUE` declares the conversion, which
#' is then made without a message: the type of a count that R code often
#' writes as `10` rather than `10L`. `-0` is stored as `0L`, and `NA_real_` as
#' `NA_integer_` where the type admits a missing value. So is `NaN`, and an
#' `r8_conversion` message counts the values that are `NaN`
#' (`stored_as_missing`).
#'
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param min Optional Integer: Smallest admitted value, included; `NULL` for
#'   no lower bound. An integer above `k` is `min = k + 1L`.
#' @param max Optional Integer: Largest admitted value, included; `NULL` for
#'   no upper bound. An integer below `k` is `max = k - 1L`.
#' @param values Optional Integer: The admitted values.
#' @param whole_doubles Logical: If TRUE, a double of whole numbers in range
#'   is a form of the value, stored as integers without a message.
#' @param allow_missing Logical: If TRUE, admit the missing value, `NA_integer_`.
#'
#' @return An `r8_field_type`.
#'
#' @examples
#' type_integer(min = 1L)
#' type_integer(min = 0L, whole_doubles = TRUE)
#' type_integer(min = 0L, allow_missing = TRUE)
#'
#' @export
type_integer <- function(
  ...,
  min = NULL,
  max = NULL,
  values = NULL,
  whole_doubles = FALSE,
  allow_missing = FALSE
) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  type_result(r8_ft_integer(min, max, values, whole_doubles, allow_missing))
} # /R8::type_integer


# %% type_position ----
#' Position field type
#'
#' The position of an element in a sequence, such as a row of a table: an
#' integer vector of length 1 in R, counted from 1, so that `x[p]` reads the
#' element. R8 holds a position counted from 0, in a file, a JSON document,
#' and the hash, and Python reads it from 0, so one value has one record in
#' every language: R writes `c(1L, 4L, 5L)` as `[0, 3, 4]`. A position from 1
#' is at least 1; 0, a negative number, and, without `allow_missing = TRUE`, `NA` are
#' refused. A whole double is stored as an integer, and the change prints an
#' `r8_conversion` message (`stored_as_integer`). With `allow_missing = TRUE`, a
#' `NaN` is stored as `NA`, with a message (`stored_as_missing`).
#'
#' The type takes no bounds. A rule bounds positions by a count:
#' `in_bounds(p, n)` holds when each position of `p` names one of `n`
#' elements, and `disjoint(a, b)` when no element of `a` is in `b`. A rule
#' compares a position with a position only; a comparison with a number, such
#' as `max(p) <= n`, and arithmetic, such as `p + 1L`, are refused with the
#' suggestion of `in_bounds()`. A table column and a matrix hold no positions.
#'
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param allow_missing Logical: If TRUE, admit the missing value, `NA_integer_`.
#'
#' @return An `r8_field_type`.
#'
#' @seealso [rule()], whose rules `in_bounds()` and `disjoint()` bound
#'   positions.
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' Resample <- new_struct(
#'   "Resample",
#'   fields = list(
#'     n = type_integer(min = 0L),
#'     train = type_vec(type_position()),
#'     test = type_vec(type_position(), unique = TRUE)
#'   ),
#'   rules = list(
#'     TRAIN_IN = rule(in_bounds(train, n)),
#'     TEST_IN = rule(in_bounds(test, n)),
#'     APART = rule(disjoint(train, test))
#'   )
#' )
#' r <- Resample(n = 150L, train = c(1L, 4L, 5L), test = c(2L, 3L))
#' r$train
#' r8to_json(r)
#' try(Resample(n = 150L, train = c(1L, 151L), test = 2L))
#' options(op)
#'
#' @export
type_position <- function(..., allow_missing = FALSE) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  type_result(r8_ft_atomic("position", allow_missing))
} # /R8::type_position


# %% type_double ----
#' Double field type
#'
#' One double within the bounds, a double vector of length 1 in R. R8's types
#' are scalars: `type_vec(type_double())` declares a vector of doubles. `Inf`
#' and `-Inf` are numbers, which the bounds admit or exclude: `type_double(min =
#' 0)` is `[0, Inf]`, `type_double(min = 0, exclusive_max = Inf)` is `[0, Inf)`,
#' and `type_double(exclusive_min = -Inf, exclusive_max = Inf)` admits every
#' finite number. `allow_missing = TRUE` admits the missing value, `NA_real_`,
#' as for every atomic type, and `NaN`, the result of a calculation that is
#' undefined, which is a missing value too. An integer is stored as a double,
#' and the change prints an `r8_conversion` message (`stored_as_double`);
#' `integers = TRUE` declares the conversion, which is then made without a
#' message.
#'
#' A calculation on a value's field is R's and has no type. Its result is checked
#' where it enters a field, a column, an argument, or a result that declares one.
#'
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param min Optional Numeric: Smallest admitted value; `NULL` or `-Inf` for
#'   no lower bound.
#' @param max Optional Numeric: Largest admitted value; `NULL` or `Inf` for no
#'   upper bound.
#' @param exclusive_min Optional Numeric: The value must be above it, and
#'   `-Inf` excludes `-Inf` alone; `NULL` for no such bound. Given with `min`, it
#'   breaks the rule `min_side` and raises `value_problems_argument`.
#' @param exclusive_max Optional Numeric: The value must be below it, and
#'   `Inf` excludes `Inf` alone; `NULL` for no such bound. Given with `max`, it
#'   breaks the rule `max_side` and raises `value_problems_argument`.
#' @param values Optional Numeric: The admitted values.
#' @param integers Logical: If TRUE, an integer vector is a form of the value,
#'   stored as doubles without a message.
#' @param allow_missing Logical: If TRUE, admit the missing value, `NA_real_`, and `NaN`,
#'   whatever the bounds and `values` are.
#'
#' @return An `r8_field_type`.
#'
#' @examples
#' type_double(exclusive_min = 0)
#' type_double(min = 0, exclusive_max = Inf)
#' type_double(min = 0, integers = TRUE)
#' type_double(min = 0, allow_missing = TRUE)
#'
#' @export
type_double <- function(
  ...,
  min = NULL,
  max = NULL,
  exclusive_min = NULL,
  exclusive_max = NULL,
  values = NULL,
  integers = FALSE,
  allow_missing = FALSE
) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  type_result(r8_ft_double(
    min,
    max,
    exclusive_min,
    exclusive_max,
    values,
    integers,
    allow_missing
  ))
} # /R8::type_double


# %% type_character ----
#' Character field type
#'
#' One string without U+0000: a character vector of length 1 in R. R8's types
#' are scalars: `type_vec(type_character())` declares a vector of strings, and
#' `type_character(allow_missing = TRUE)` admits the missing value, `NA_character_`.
#'
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param pattern Optional Character: A regular expression in Rust `regex`
#'   syntax that the string matches; `NULL` for any string.
#' @param values Optional Character: The admitted values.
#' @param allow_missing Logical: If TRUE, admit the missing value, `NA_character_`.
#'
#' @return An `r8_field_type`.
#'
#' @examples
#' type_character(values = c("gaussian", "binomial"))
#'
#' @export
type_character <- function(
  ...,
  pattern = NULL,
  values = NULL,
  allow_missing = FALSE
) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  type_result(r8_ft_character(pattern, values, allow_missing))
} # /R8::type_character


# %% type_raw ----
#' Raw field type
#'
#' Bytes, a raw vector in R and canonical padded base64 in JSON.
#'
#' @return An `r8_field_type`.
#'
#' @examples
#' type_raw()
#'
#' @export
type_raw <- function() {
  structure(list(kind = "raw"), class = "r8_field_type")
} # /R8::type_raw


# %% type_file ----
#' File field type
#'
#' One file, an `r8_file`, which [r8file()] reads. The value states the contents of the file,
#' and R8 reads no drive to check it. A path given for it is refused with the call that reads
#' it. A document holds the name, the digest, the size, and the format, and no path; a `.r8d`
#' file holds the path too, relative to its own folder for a file inside it.
#'
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param format Optional Character: The format that the contents or the name of the file must
#'   state, such as `"bam"`, `"vcf.gz"`, or `"csv"`.
#' @param secondary_files Optional Character: The endings of the files that must have been read
#'   with it: `".bai"` for `s1.bam.bai` beside `s1.bam`, and `"^.dict"` for `genome.dict`
#'   beside `genome.fa`.
#'
#' @return An `r8_field_type`.
#'
#' @seealso [type_directory()].
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' Reads <- new_struct("Reads", fields = list(visits = type_file(format = "csv")))
#' path <- tempfile(fileext = ".csv")
#' writeLines(c("id,age", "a,61"), path)
#' Reads(visits = r8file(path))
#' options(op)
#'
#' @export
type_file <- function(..., format = NULL, secondary_files = NULL) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  type_result(r8_ft_file(format, secondary_files))
} # /R8::type_file


# %% type_directory ----
#' Directory field type
#'
#' One directory, an `r8_directory`, which [r8directory()] reads. The value states the
#' contents, as that of a file does ([type_file()]).
#'
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param must_contain Optional Character: The paths of the files and the directories that must
#'   be in it, relative to it, with `/` between the names, such as `"logs/run.txt"`.
#'
#' @return An `r8_field_type`.
#'
#' @seealso [type_file()].
#'
#' @examples
#' type_directory(must_contain = "logs/run.txt")
#'
#' @export
type_directory <- function(..., must_contain = NULL) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  type_result(r8_ft_directory(must_contain))
} # /R8::type_directory


# %% type_date ----
#' Date field type
#'
#' One calendar date from 0000-01-01 to 9999-12-31, a `Date` of length 1 in R;
#' `type_vec(type_date())` declares a vector of dates. A `Date` of a
#' subclass, such as `data.table`'s `IDate`, is stored as a `Date`, with a
#' message that names the classes given (`class_dropped`). `NA` is a missing
#' value, which `allow_missing = TRUE` admits; `NaN`, such as the `mean()` of
#' no dates, is stored as `NA`, with a message (`stored_as_missing`).
#'
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param allow_missing Logical: If TRUE, admit the missing value, `as.Date(NA)`.
#'
#' @return An `r8_field_type`.
#'
#' @examples
#' type_date()
#'
#' @export
type_date <- function(..., allow_missing = FALSE) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  type_result(r8_ft_atomic("date", allow_missing))
} # /R8::type_date


# %% type_posixct ----
#' Date-time field type
#'
#' One instant, a `POSIXct` of length 1 in R, in whole microseconds from
#' 1827-04-16T00:06:12.629505Z to 2112-09-17T23:53:47.370495Z, the range in
#' which a double of seconds holds each microsecond.
#'
#' The zone is part of the type. `zone = NULL` declares an instant whose zone
#' is unset: R's `tzone = ""` or no `tzone`, which R8 keeps as given and base R
#' prints in the machine's zone. A name of the IANA time zone database that R8
#' bundles, spelled as the database spells it, such as `"Asia/Tokyo"` or
#' `"UTC"`, declares an instant whose `tzone` is that name. A value of another
#' zone is refused, and the refusal names both zones; `"UTC"` and an unset zone
#' are two types. A value whose `tzone` the database does not name, such as
#' `"Asia/Tokio"`, the abbreviation `"JST"`, or the offset `"+05:30"`, is
#' refused in every type, before its zone is compared (`zone_unknown`). The
#' refusal names the database's version and, where a name of the database is
#' near, gives two repairs: `r8with_zone(x, zone = "Asia/Tokyo")` keeps the
#' instants, and `r8as_instant(r8as_civil(x, zone = "UTC"), zone =
#' "Asia/Tokyo")` keeps the clock times that they show in UTC, which are the
#' clock times of a text that base R read in such a zone. The instant is the same in every zone, and the zone decides
#' how it reads as a date and a time of day. No type, value, or display of R8
#' reads the session's zone.
#'
#' A `POSIXct` of a subclass, or of the classes `c("POSIXt", "POSIXct")`, is
#' stored with the classes `c("POSIXct", "POSIXt")`, with a message that names
#' the classes given (`class_dropped`, `class_reordered`). `NA` is a missing
#' value, which `allow_missing = TRUE` admits; `NaN` is stored as `NA`, with a
#' message (`stored_as_missing`).
#'
#' A double of seconds that is not a whole number of microseconds, such as
#' some results of `t + 0.001`, is refused with `not_microsecond`.
#' `round_to_microsecond = TRUE` declares that such a value is read as the
#' nearest whole number of microseconds, a tie to the even number, without a
#' message. The rounding is lossy: the stored value differs from the given one
#' by up to half a microsecond, which `==` detects.
#'
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param zone Optional Character: A name of the IANA time zone database;
#'   `NULL` for an unset zone.
#' @param round_to_microsecond Logical: If TRUE, a date-time below the
#'   microsecond is rounded to the nearest microsecond without a message.
#' @param allow_missing Logical: If TRUE, admit the missing value, `NA`, as a `POSIXct`.
#'
#' @return An `r8_field_type`.
#'
#' @seealso [type_posixct_open()], an instant in any zone;
#'   [type_civil_datetime()], a date and a time of day without a zone.
#'
#' @examples
#' type_posixct()
#' type_posixct(zone = "Asia/Tokyo")
#' type_posixct(zone = "UTC", round_to_microsecond = TRUE)
#' try(type_posixct(zone = "Asia/Tokio"))
#'
#' @export
type_posixct <- function(
  ...,
  zone = NULL,
  round_to_microsecond = FALSE,
  allow_missing = FALSE
) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  type_result(r8_ft_posixct(zone, round_to_microsecond, allow_missing))
} # /R8::type_posixct


# %% type_posixct_open ----
#' Date-time field type of any zone
#'
#' One instant of a stated or an unset zone: the declaration states that the
#' zone is not part of the type. A value of any zone of the IANA time zone
#' database that R8 bundles is accepted with its instants and its `tzone`
#' unchanged, or no `tzone` where the value has none; a `tzone` that the
#' database does not name is refused, as in [type_posixct()]. The type is
#' declared, never inferred: [r8to_raven()] gives a column of date-times the
#' type of its zone.
#' Equality and the hash compare the instants without the zone, and `rbind()`
#' of open columns of two zones is refused, as it is for stated zones. A
#' [type_btree_map()] of open date-times is stored as one vector, so a list of
#' date-times given for it keeps the zone of its items, and a list of items in
#' two zones is refused (`zones_differ`). In a dispatched position,
#' `type_vec(type_posixct_open())` names the class `POSIXct`, and the scalar
#' type is refused with that form as its suggestion.
#'
#' A JSON document states the zone beside the instant, which it writes in UTC:
#' `{"zone": "Europe/Athens", "instant": "2026-12-28T07:30:00.000000Z"}`, with
#' `null` for an unset zone. A vector, a [type_btree_map()], and a column that a
#' table type declares state their one zone once, with `instants`. A text alone,
#' which names no zone, is refused.
#'
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param round_to_microsecond Logical: If TRUE, a date-time below the
#'   microsecond is rounded to the nearest microsecond without a message, as
#'   for [type_posixct()].
#' @param allow_missing Logical: If TRUE, admit the missing value, `NA`, as a `POSIXct`.
#'
#' @return An `r8_field_type`.
#'
#' @seealso [type_posixct()], an instant of one zone.
#'
#' @examples
#' type_posixct_open()
#'
#' @export
type_posixct_open <- function(
  ...,
  round_to_microsecond = FALSE,
  allow_missing = FALSE
) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  type_result(r8_ft_posixct_open(round_to_microsecond, allow_missing))
} # /R8::type_posixct_open


# %% type_civil_datetime ----
#' Civil date-time field type
#'
#' One calendar date and time of day without a zone, the same reading in every
#' zone, such as the time printed on a form or a clock reading in a file without
#' an offset. R holds it in R8's class `r8_civil_datetime` ([r8as_civil()]), a
#' double of whole microseconds from the civil reading 1970-01-01 00:00:00, `NA`
#' for a missing value, which `allow_missing = TRUE` admits, from 1827-04-16
#' 00:06:12.629505 to 2112-09-17 23:53:47.370495, the range of [type_posixct()]
#' read as civil readings; `NaN` is stored as `NA`, with a message (`stored_as_missing`). A document
#' writes it as `YYYY-MM-DDTHH:MM:SS.ffffff`, without a zone. An instant reads
#' as a civil date-time in a zone ([r8as_civil()]), and a civil date-time as an
#' instant in a zone ([r8as_instant()]); a `POSIXct` given for this type is
#' refused. In a dispatched position, `type_vec(type_civil_datetime())` names
#' the class `r8_civil_datetime`, and the scalar type is refused with that form
#' as its suggestion.
#'
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param allow_missing Logical: If TRUE, admit the missing value, `NA`.
#'
#' @return An `r8_field_type`.
#'
#' @seealso [type_posixct()], an instant.
#'
#' @examples
#' type_civil_datetime()
#'
#' @export
type_civil_datetime <- function(..., allow_missing = FALSE) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  type_result(r8_ft_atomic("civil_datetime", allow_missing))
} # /R8::type_civil_datetime


# %% type_factor ----
#' Factor field type
#'
#' A factor whose levels, in order, unused ones included, and ordered flag are
#' part of its type. `levels` is required and holds at least one level, each
#' distinct. A factor whose levels each value carries is [type_factor_open()],
#' and a column of any texts is [type_character()].
#'
#' `allow_missing = TRUE` admits `NA` among the factor's codes, in a field, a parameter, a
#' result, and a column of a table, as `allow_missing = TRUE` of [type_double()] admits a
#' missing number. A parameter that takes the cells of a factor column with
#' missing cells, as a typed function in [calc()] does, is of a factor type
#' with `allow_missing = TRUE`. R's logical `NA`, one or several, given for such a type is
#' stored as missing cells of the type's levels, as an `NA` given for a double
#' is stored as `NA_real_`: `x$stage <- NA`, and `default = NA` in [field()].
#' `logical(0)` is the empty factor of the declared levels for either value of
#' `allow_missing`. [type_factor_open()] takes a factor, whose levels it holds.
#' A factor is one value, as a vector is: [optional()] of
#' a factor admits `NULL` for the whole factor. A column has no `NULL`, and
#' refuses `optional()` of a factor type (`table_column`).
#'
#' A character vector whose texts name levels of a factor type, ordered or
#' not, is stored as the factor of the type's levels, at construction, at a
#' typed argument and result, and at every write, with a message
#' (`stored_as_factor`); a text that names no level is refused (`not_a_level`)
#' with the levels and the nearest one. [type_factor_open()] takes a factor
#' alone.
#'
#' @param levels Character: The levels, in order.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param ordered Logical: An ordered factor.
#' @param allow_missing Logical: If TRUE, admit `NA` among the factor's codes.
#'
#' @return An `r8_field_type`.
#'
#' @examples
#' type_factor(levels = c("+", "-", "*"))
#' type_factor(levels = c("low", "mid", "high"), ordered = TRUE)
#' type_factor(levels = c("a", "b"), allow_missing = TRUE)
#' try(type_factor())
#'
#' @export
type_factor <- function(levels, ..., ordered = FALSE, allow_missing = FALSE) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  if (missing(levels)) {
    levels <- NULL
  }
  type_result(r8_ft_factor(levels, ordered, allow_missing))
} # /R8::type_factor


# %% type_factor_open ----
#' Factor field type of open levels
#'
#' A factor whose levels each value carries, at least one, with the declared
#' ordered flag: a struct field, a parameter, an item of [type_vec()], or a
#' column of a table whose levels differ from value to value, such as the
#' sequence names of genomic ranges. In a table, each value's column has its
#' own levels, and `rbind()` of two tables combines them in the order of R's
#' `c()` of factors: the first table's levels in their order, then each level
#' of a later table that is not yet among them, in that table's order. The
#' codes of each table are mapped to the combined levels. `rbind()` refuses an
#' ordered column whose levels differ, and names both sets of levels. In a
#' dispatched position, `type_vec(type_factor_open())` names the class
#' `factor`, and the scalar type is refused with that form as its suggestion.
#'
#' `allow_missing = TRUE` admits `NA` among the codes, as for [type_factor()]: a
#' parameter of `type_factor_open(allow_missing = TRUE)` takes the cells of any
#' factor column with missing cells.
#'
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param ordered Logical: An ordered factor.
#' @param allow_missing Logical: If TRUE, admit `NA` among the factor's codes.
#'
#' @return An `r8_field_type`.
#'
#' @seealso [type_factor()], a factor of stated levels.
#'
#' @examples
#' type_factor_open()
#' type_factor_open(allow_missing = TRUE)
#' op <- options(r8.namespace = "demo")
#' Ranges <- new_table_type("Ranges", columns = list(
#'   seqnames = type_factor_open(),
#'   start = type_integer()
#' ))
#' a <- Ranges(seqnames = factor(c("chr1", "chr2")), start = c(1L, 10L))
#' b <- Ranges(seqnames = factor(c("chr2", "chr3")), start = c(20L, 30L))
#' levels(rbind(a, b)$seqnames)
#' options(op)
#'
#' @export
type_factor_open <- function(..., ordered = FALSE, allow_missing = FALSE) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  type_result(r8_ft_factor_open(ordered, allow_missing))
} # /R8::type_factor_open


# %% type_semi_structured ----
#' Semi-structured field type
#'
#' A semi-structured value, which holds no declared type, of seven kinds:
#' `NULL`; a length-one logical, integer, double, or character vector; an
#' unnamed list of such values; and a named list, a map from names to such
#' values.
#'
#' @details
#' An integer and a double are distinct: `list(n = 12L)` and `list(n = 12)`
#' are two values, unequal, with two hashes. A double is finite, and `-0`
#' keeps its sign and equals `0`. The names of a map are distinct and non-empty, and are
#' stored in code-point order: a named list in another order is put into it
#' with an `r8_conversion` message (`names_sorted`), and `r8conform()` puts
#' it into that order without one. R8's JSON form writes an integer as
#' `{"$integer": n}` and a double as a plain number, so a map whose only name
#' is `$integer` is refused (`map_name_reserved`). `NA`, a non-finite double,
#' an atomic vector of a length other than one, and attributes beyond a
#' list's names are refused.
#'
#' @return An `r8_field_type`.
#'
#' @examples
#' type_semi_structured()
#' op <- options(r8.namespace = "demo")
#' Doc <- new_struct("Doc", fields = list(meta = type_semi_structured()))
#' d <- Doc(meta = list(author = "A", tags = list("x", "y"), year = 2026L))
#' r8to_json(d)
#' r8conform(list(meta = list(year = 2026, author = "A")), Doc)$meta
#' options(op)
#'
#' @export
type_semi_structured <- function() {
  structure(list(kind = "semi_structured"), class = "r8_field_type")
} # /R8::type_semi_structured


# %% type_dyn ----
#' A field of any implementor of a trait
#'
#' `type_dyn(Trait)` holds a value of any R8 type that implements `Trait`, or
#' that extends a type that does, as Rust's `dyn Trait`. Its JSON form names
#' the type in the trait's tag member, or else in `"$type"`. `type_dyn(generic)`,
#' for a generic from [generic()] that dispatches on one argument, holds a
#' value of any type with a method of the generic. A parameter of `type_dyn()`, of
#' a typed function or a generic, also takes an object of a class of another
#' class system whose class has an impl of the trait, as it is. A field of
#' `type_dyn()` holds R8 values alone, since a document holds its fields;
#' [r8convert()] through a `From` impl turns such an object into an R8 value. A
#' struct and the structs that extend it are [type_subtype()].
#'
#' @param trait A trait object from [new_trait()], or a generic from
#'   [generic()] that dispatches on one argument.
#'
#' @return An `r8_field_type`.
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' Planar <- new_trait("Planar", methods = list(area = trait_method(params(x))))
#' Square <- new_struct("Square", fields = list(side = type_double()))
#' impl(Planar, target = Square, methods = list(area = function(x) x$side^2))
#' Drawing <- new_struct("Drawing", fields = list(shape = type_dyn(Planar)))
#' Drawing(shape = Square(side = 2))
#' options(op)
#'
#' @export
type_dyn <- function(trait) {
  if (inherits(trait, "r8_generic")) {
    if (length(attr(trait, "r8_dispatch")) > 1L) {
      r8_fail(
        "dyn_generic_dispatch",
        method = attr(trait, "r8_method"),
        n = length(attr(trait, "r8_dispatch")),
        received = trait
      )
    }
    return(structure(
      list(kind = "dyn", `trait` = attr(trait, "r8_trait")),
      class = "r8_field_type"
    ))
  }
  if (inherits(trait, "r8_trait")) {
    return(structure(
      list(kind = "dyn", `trait` = unclass(trait)[["name"]]),
      class = "r8_field_type"
    ))
  }
  if (inherits(trait, "r8_struct_type")) {
    r8_fail(
      "dyn_of_struct",
      name = attr(trait, "r8_name"),
      received = trait
    )
  }
  if (inherits(trait, "r8_enum_type")) {
    r8_fail(
      "dyn_of_enum",
      name = attr(trait, "r8_name"),
      received = trait
    )
  }
  r8_fail("dyn_of_invalid", received = trait)
} # /R8::type_dyn


# %% type_subtype ----
#' A field of a struct or of any struct that extends it
#'
#' `type_subtype(Struct)` holds a value of `Struct` or of a struct that extends a
#' subtype of it: a type is a subtype of itself and of every ancestor
#' through `extends`. Such a value has the struct's fields and satisfies its
#' rules, and [r8upcast()] gives its value of `Struct`. A plain struct type
#' holds exactly that struct. Its JSON form names the value's type in
#' `"$type"`. Any implementor of a trait, related by `extends` or not, is
#' [type_dyn()].
#'
#' @param struct An R8 struct type object.
#'
#' @return An `r8_field_type`.
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' Range <- new_struct("Range", fields = list(lo = type_double(), hi = type_double()))
#' Window <- new_struct("Window", fields = list(label = type_character()), extends = Range)
#' Plot <- new_struct("Plot", fields = list(x = type_subtype(Range)))
#' Plot(x = Window(lo = 0, hi = 1, label = "w"))
#' options(op)
#'
#' @export
type_subtype <- function(struct) {
  if (inherits(struct, "r8_trait") || inherits(struct, "r8_generic")) {
    r8_fail("subtype_of_trait", received = struct)
  }
  if (!inherits(struct, "r8_struct_type")) {
    r8_fail("subtype_of_invalid", received = struct)
  }
  ensure_registered(struct)
  name <- attr(struct, "r8_name")
  a <- ancestry(name)
  if (isTRUE(a[["stale"]])) {
    stale_abort(name, "type_stale_declaration")
  }
  structure(list(kind = "subtype", of = name), class = "r8_field_type")
} # /R8::type_subtype


# %% type_vec ----
#' Vector field type
#'
#' `Vec<T>`: a vector of values of `T`, of any length; an atomic vector for a
#' scalar `T`, such as [type_double()], and a list otherwise. Each of R8's
#' types describes one value, so a vector is declared with `type_vec()`:
#' `type_double()` is one double, and `type_vec(type_double())` a vector of
#' doubles, whose elements may be `NA` where it is `type_vec(type_double(allow_missing =
#' TRUE))`.
#'
#' @param type An `r8_field_type` or an R8 type: The element type.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param min_length Optional Integer: Fewest elements, from 0 to 4,294,967,295;
#'   `NULL` for no fewest.
#' @param max_length Optional Integer: Most elements, from 0 to 4,294,967,295;
#'   `NULL` for no most.
#' @param unique Logical: Elements are distinct.
#'
#' @return An `r8_field_type`.
#'
#' @examples
#' type_vec(type_double(min = 0), min_length = 1L)
#'
#' @export
type_vec <- function(
  type,
  ...,
  min_length = NULL,
  max_length = NULL,
  unique = FALSE
) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  type_result(r8_ft_vec(type, min_length, max_length, unique))
} # /R8::type_vec


# %% optional ----
#' A value of a type, or `NULL`
#'
#' `optional(T)` states that a field, a parameter, a result, or an element
#' takes a value of the type `T` or `NULL`, where the value of `T` is a whole
#' object, such as a vector, a factor, a matrix, a table, or a struct. A field
#' or a parameter of `optional(T)` that a call leaves out is `NULL`, and `NULL`
#' is the one default that it takes. A field may declare who fills an absent
#' value, with [field()]'s `compute` or `context`. Where another attached
#' package exports a function `optional()`, the call is `R8::optional()`.
#'
#' One value of an atomic type, a logical, an integer, a double, a character, a
#' date, a date-time, or a civil date-time, is missing as R's typed `NA`, such
#' as `NA_real_`, which `allow_missing = TRUE` in the type's constructor admits:
#' `type_double(min = 0, allow_missing = TRUE)`. A logical `NA` given for it is stored as
#' the typed `NA`. `optional()` of an atomic type is refused with that call
#' (`option_atomic`). The elements of a vector, the values of a map, and the
#' cells of a table's column of such a type may be `NA`, and
#' `type_factor(levels, allow_missing = TRUE)` admits `NA` among a factor's codes.
#'
#' @param type An `r8_field_type` or an R8 type other than an atomic type: The
#'   type when present.
#'
#' @return An `r8_field_type`.
#'
#' @examples
#' optional(type_vec(type_double()))
#' type_integer(min = 1L, allow_missing = TRUE)
#' try(optional(type_integer(min = 1L)))
#'
#' @export
optional <- function(type) {
  type_result(r8_ft_option(type))
} # /R8::optional


# %% type_r ----
#' R's own column types
#'
#' The type that a raven's column of R's vector of each kind has when no type
#' is given ([r8to_raven()]): a logical, an integer, a double that admits `Inf`,
#' a character of any text, or a date, each with `allow_missing = TRUE`. A
#' column of one of these types stores no type, so
#' `r8to_raven(x, types = list(v = type_r_double()))` is `r8to_raven(x)`.
#' A factor's type states its levels ([type_factor()]) and a date-time's its
#' zone ([type_posixct()]), so neither kind has a constructor here. Messages,
#' prints, and the R source that R8 writes state the type itself, such as
#' `double or NA`. Each is a field type like any other:
#' `type_r_double()` admits a missing value, `type_double()` does not.
#'
#' @return An `r8_field_type`.
#'
#' @examples
#' type_r_double()
#' d <- data.frame(x = c(1, NA, Inf))
#' r8equal(r8to_raven(d, types = list(x = type_r_double())), r8to_raven(d))
#'
#' @name type_r
NULL

#' @rdname type_r
#' @export
type_r_logical <- function() {
  r8_ft_r("logical")
} # /R8::type_r_logical

#' @rdname type_r
#' @export
type_r_integer <- function() {
  r8_ft_r("integer")
} # /R8::type_r_integer

#' @rdname type_r
#' @export
type_r_double <- function() {
  r8_ft_r("double")
} # /R8::type_r_double

#' @rdname type_r
#' @export
type_r_character <- function() {
  r8_ft_r("character")
} # /R8::type_r_character

#' @rdname type_r
#' @export
type_r_date <- function() {
  r8_ft_r("date")
} # /R8::type_r_date


# %% type_btree_map ----
#' Sorted map field type
#'
#' `BTreeMap<String, T>`: unique string keys in code-point order, a named
#' vector or list in R. A named vector or list in another order is put into
#' code-point order with an `r8_conversion` message (`names_sorted`), and
#' `r8conform()` puts it into that order without one. Two maps with the same
#' keys and values are equal in any order of construction. Canonical JSON writes the keys in RFC 8785's
#' UTF-16 order, which differs from code-point order only for keys that mix
#' characters above U+FFFF with characters from U+E000 to U+FFFF.
#'
#' @param type An `r8_field_type` or an R8 type: The value type.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param keys Optional `r8_field_type`: A `type_character()` constraining
#'   the keys.
#'
#' @return An `r8_field_type`.
#'
#' @examples
#' type_btree_map(type_integer())
#'
#' @export
type_btree_map <- function(type, ..., keys = NULL) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  type_result(r8_ft_map(type, keys, FALSE))
} # /R8::type_btree_map


# %% type_index_map ----
#' Insertion-ordered map field type
#'
#' `IndexMap<String, T>`: unique string keys in insertion order, a named
#' list in R and an array of `{"name", "value"}` pairs in JSON. Order is part
#' of the value, its equality, and its hash.
#'
#' @param type An `r8_field_type` or an R8 type: The value type.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param keys Optional `r8_field_type`: A `type_character()` constraining
#'   the keys.
#'
#' @return An `r8_field_type`.
#'
#' @examples
#' type_index_map(type_double())
#'
#' @export
type_index_map <- function(type, ..., keys = NULL) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  type_result(r8_ft_map(type, keys, TRUE))
} # /R8::type_index_map


# %% type_matrix ----
#' Matrix field type
#'
#' A dense matrix of a scalar type, an atomic vector with `dim` in R; with
#' `of`, a matrix whose columns are the fields of a struct, all of one scalar
#' type. Without arguments, a matrix of any element, which a dispatched
#' position of [implement()] takes, after a matrix of one element type.
#'
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param type An `r8_field_type` of an atomic type, with `allow_missing = TRUE` for
#'   missing cells; `NULL` for any element, in a dispatched position.
#' @param nrow Optional Integer: The number of rows; `NULL` for any number.
#' @param ncol Optional Integer: The number of columns; `NULL` for any number.
#' @param of Optional R8 struct type: The struct whose fields are the
#'   columns, in place of `type`, `nrow`, and `ncol`. A matrix keeps no mark, so
#'   a field of a struct with a sensitive field is refused
#'   (`field_matrix_sensitive`), unless the whole field is `sensitive`.
#'
#' @return An `r8_field_type`.
#'
#' @examples
#' type_matrix(type = type_double(allow_missing = TRUE), nrow = 2L)
#' type_matrix()
#'
#' @export
type_matrix <- function(..., type = NULL, nrow = NULL, ncol = NULL, of = NULL) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  if (is.null(type) && is.null(nrow) && is.null(ncol) && is.null(of)) {
    return(structure(list(kind = "matrix"), class = "r8_field_type"))
  }
  if (!is.null(of)) {
    return(struct_columns(
      "matrix_of",
      of,
      "R8::matrix",
      is.null(type) && is.null(nrow) && is.null(ncol)
    ))
  }
  if (inherits(type, "r8_struct_type")) {
    r8_fail(
      "matrix_of_struct",
      name = attr(type, "r8_name")
    )
  }
  type_result(r8_ft_matrix(type, nrow, ncol, NULL, "matrix"))
} # /R8::type_matrix


# %% struct_columns ----
#' The field type of a matrix or table whose columns are a struct's fields
#'
#' @param kind Character: `"matrix_of"` or `"table_of"`.
#' @param of An R8 struct type object.
#' @param fn Character: The qualified name of the declaring function, for
#'   messages.
#' @param alone Logical: `of` is given without the arguments it replaces.
#'
#' @return An `r8_field_type`.
#'
#' @keywords internal
#' @noRd
struct_columns <- function(kind, of, fn, alone) {
  if (!inherits(of, "r8_struct_type")) {
    refuse_argument("of", of, "struct_columns")
  }
  if (!alone) {
    r8_fail(
      "of_with_arguments",
      fn = fn
    )
  }
  ensure_registered(of)
  structure(
    list(kind = kind, of = attr(of, "r8_name")),
    class = "r8_field_type"
  )
} # /R8::struct_columns


# %% type_array ----
#' Array field type
#'
#' A dense array of a scalar type, an atomic vector with `dim` in R. Without
#' arguments, an array of any element, which a dispatched position of
#' [implement()] takes, after an array of one element type.
#'
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param type An `r8_field_type` of an atomic type, with `allow_missing = TRUE` for
#'   missing cells; `NULL` for any element, in a dispatched position.
#' @param dim Optional Integer: The dimensions.
#'
#' @return An `r8_field_type`.
#'
#' @examples
#' type_array(type = type_integer(), dim = c(2L, 3L, 4L))
#'
#' @export
type_array <- function(..., type = NULL, dim = NULL) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  if (is.null(type) && is.null(dim)) {
    return(structure(list(kind = "array"), class = "r8_field_type"))
  }
  type_result(r8_ft_matrix(type, NULL, NULL, dim, "array"))
} # /R8::type_array


# %% type_sparse_matrix ----
#' Sparse matrix field type
#'
#' A matrix in compressed sparse column form, a `dgCMatrix` (package Matrix)
#' in R. The value keeps the names of its rows and of its columns, which are
#' part of its equality, its hash, and its documents, as those of a
#' [type_matrix()] are; the names of the `dimnames` themselves are refused, and
#' the cached factorizations of the slot `factors` are left out.
#'
#' With `type = type_double(allow_missing = TRUE)`, a stored value may be `NA` or `NaN`,
#' two values that equality and the hash tell apart. An entry that the matrix
#' does not store is 0 and never missing.
#'
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param type An `r8_field_type`: `type_double()` or `type_logical()`, with
#'   `allow_missing = TRUE` for missing stored values.
#' @param nrow Optional Integer: The number of rows; `NULL` for any number.
#' @param ncol Optional Integer: The number of columns; `NULL` for any number.
#'
#' @return An `r8_field_type`.
#'
#' @examples
#' type_sparse_matrix()
#'
#' # A rule reads the names of the rows
#' op <- options(r8.namespace = "demo")
#' n_cells <- new_function(
#'   "n_cells",
#'   function(a = arg(type_sparse_matrix()), b = arg(type_sparse_matrix())) {
#'     nrow(a)
#'   },
#'   rules = list(rule(rownames(a) == rownames(b)))
#' )
#' options(op)
#'
#' @export
type_sparse_matrix <- function(
  ...,
  type = type_double(),
  nrow = NULL,
  ncol = NULL
) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  type_result(r8_ft_matrix(type, nrow, ncol, NULL, "sparse_matrix"))
} # /R8::type_sparse_matrix


# %% type_table ----
#' Table field type
#'
#' A `data.frame` of equal-length columns, each of an atomic type or a factor
#' type, with `allow_missing = TRUE` where a cell may be missing, with automatic
#' row names. An open table also accepts columns its declaration does not name.
#' A table's rules run once per row and read the row's columns by name. With
#' `of`, a table whose columns are the fields of a struct. [new_table_type()]
#' declares a table type with a name, whose values are tables.
#'
#' A field of a table type stores a plain `data.frame`. A tibble, a grouped
#' or rowwise tibble, a table that readr read, and a `data.table` are stored
#' as a `data.frame` of their columns, with a message of the class
#' `r8_conversion` (`stored_as_data_frame`) that names the groups or the key
#' it drops; [r8conform()] makes the change without a message. Any other
#' attribute, and a class of another kind of table, are refused
#' (`unknown_attributes`). A raven that holds its vectors alone is stored the same
#' way (`stored_as_data_frame`); a raven that holds rules, facts of its
#' columns, or column types that neither its vectors nor the field state is
#' refused (`table_field_metadata`), and so is a value of a table type that
#' [new_table_type()] declares (`table_field_type`); [r8to_data_frame()] gives
#' its columns. A document's table field holds no `"$rules"` (`table_form`).
#' A field of `optional(host_class("data.table"))` holds the object as
#' given, unchecked ([host_class()]).
#'
#' A data frame keeps no mark of a sensitive column, so a field of a type with
#' one is refused (`field_table_sensitive`). A table type of
#' [new_table_type()] keeps the mark, and so does the whole field,
#' `field(type_table(...), sensitive = TRUE)`.
#'
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param columns Named list of fields or field types. A table type given here
#'   is refused (`table_of_table_type`): the table type is itself the type, and
#'   `new_table_type(name, like = )` declares a named table type of its
#'   columns.
#'   `r words_help("columns")`
#' @param open Logical: If `TRUE`, a value of the type may hold columns besides
#'   the declared ones.
#' @param rules List of [rule()]: The rules over a row's columns. A rule that a
#'   table type of [new_table_type()] refuses, such as one that reads a whole
#'   column with `mean()`, is refused here too (`declaration_failed`).
#'   `r words_help("rules")`
#' @param of Optional R8 struct type: The struct whose fields are the columns,
#'   in place of `columns`, `open`, and `rules`.
#'
#' @return An `r8_field_type`.
#'
#' @examples
#' type_table(
#'   columns = list(start = type_integer(), width = type_integer(min = 0L)),
#'   rules = list(rule(
#'     as_double(start) + width - 1 <= 2147483647,
#'     description = "The end fits in an integer.",
#'     id = "END_FITS"
#'   ))
#' )
#'
#' @export
type_table <- function(
  ...,
  columns = list(),
  open = FALSE,
  rules = list(),
  of = NULL
) {
  if (...length() > 0L) {
    # A type name written first, as for new_table_type(), is the first entry of
    # `...`, unnamed.
    first <- as.list(substitute(list(...)))[[2L]]
    tags <- ...names()
    if (
      (is.null(tags) || !nzchar(tags[[1L]])) &&
        is.character(first) &&
        length(first) == 1L
    ) {
      r8_fail("type_table_named", first = first)
    }
    .refuse_dots(...)
  }
  .Call(.r8_c_own_words, environment(), c("columns", "rules"))
  if (!is.null(of)) {
    return(struct_columns(
      "table_of",
      of,
      "R8::table",
      length(columns) == 0L && isFALSE(open) && length(rules) == 0L
    ))
  }
  if (inherits(columns, "r8_struct_type")) {
    r8_fail(
      "table_of_struct",
      name = attr(columns, "r8_name")
    )
  }
  # A table type is refused with itself and new_table_type(like = ) as the
  # suggestions, another type object as no list of column types; the core
  # words both.
  if (inherits(columns, "r8_type") || inherits(columns, "r8_field_type")) {
    given <- substitute(columns)
    r8_raise(r8_columns_refusal(
      columns,
      if (is.name(given)) as.character(given) else NULL
    ))
  }
  if (
    length(columns) > 0L &&
      (is.null(names(columns)) || any(!nzchar(names(columns))))
  ) {
    r8_fail("table_fields_unnamed")
  }
  check_flag(open, "open")
  type_result(r8_ft_table(columns, open, as_rules(rules)))
} # /R8::type_table
