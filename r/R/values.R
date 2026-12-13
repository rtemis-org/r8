# values.R
# ::R8::
# 2026- EDG rtemis.org

# The installed packages that declare each R8 namespace, by the library
# paths read, for the message of an unknown type.
.r8_providers <- new.env(parent = emptyenv())

# An R8 value in R is a named list of its fields, an ALTREP object
# (`src/value.c`) whose data slots hold the fields and the identity of the
# value: its type, its variant, and its declaration. Its attributes are `names`
# and `class`, c("ns::Type", "r8_value"), with "ns::Type@Variant" first for an
# enum value, which S3 methods read and R8 does not. Values are immutable:
# `$<-`, `[[<-`, and `[<-` return a new value, validated.

# The native symbols of the C routines `type`, `variant_of`, `is_value`,
# `names`, and `require`, bound when the package loads.
.r8_c_type <- NULL
.r8_c_variant_of <- NULL
.r8_c_is_value <- NULL
.r8_c_names <- NULL
.r8_c_require <- NULL

# The native symbols of the C routines `get` and `fields`, which read fields,
# and `set`, which replaces one.
.r8_c_get <- NULL
.r8_c_fields <- NULL
.r8_c_set <- NULL


# %% is_value ----
#' Whether an object is an R8 value
#'
#' The identity decides, which R code does not reach; `inherits(x,
#' "r8_value")` reads the class vector, which any object can have.
#'
#' @param x An object.
#'
#' @return Logical.
#'
#' @keywords internal
#' @noRd
is_value <- function(x) .Call(.r8_c_is_value, x)


# %% value_type ----
#' The type of an R8 value, its variant, and the names of its fields
#'
#' @param x An object.
#'
#' @return `value_type()`: Character, the qualified name. `value_variant()`:
#'   Character, the variant of an enum value. `value_names()`: Character. Each
#'   is `NULL` for an object that is not an R8 value, and `value_variant()` for
#'   a struct's value.
#'
#' @keywords internal
#' @noRd
value_type <- function(x) .Call(.r8_c_type, x)

value_variant <- function(x) .Call(.r8_c_variant_of, x)

value_names <- function(x) .Call(.r8_c_names, x)


# %% require_current ----
#' Check that a value is of the registered declaration of its type
#'
#' @param x An R8 value.
#'
#' @return `NULL`, invisibly; a value of another declaration raises
#'   `r8_other_declaration_error`.
#'
#' @keywords internal
#' @noRd
require_current <- function(x) invisible(.Call(.r8_c_require, x))


# %% other_abort ----
#' Signal that a value is of another declaration than the registered one
#'
#' Called by the C routine `require`.
#'
#' @param x The value.
#' @param ... Not used.
#' @param trait_name,method Optional Character: The qualified name of the
#'   generic or the trait, and the method, of a dispatched call whose argument
#'   `x` is; `NULL` for a value that a call reads.
#'
#' @return `NULL` for a value whose type is not registered; otherwise does not
#'   return: signals `declaration_changed` for a value that a call reads, and
#'   `declaration_changed_dispatch` for an argument of a dispatched call.
#'
#' @keywords internal
#' @noRd
other_abort <- function(x, ..., trait_name = NULL, method = NULL) {
  other <- r8_value_other(x)
  if (is.null(other)) {
    return(invisible(NULL))
  }
  if (is.null(trait_name)) {
    r8_fail(
      "declaration_changed",
      subject = "value",
      message = other[["message"]]
    )
  }
  r8_fail(
    "declaration_changed_dispatch",
    trait_name = trait_name,
    method = method,
    message = other[["message"]]
  )
} # /R8::other_abort


# %% r8update ----
#' Convert a value to the registered declaration of its type
#'
#' A value belongs to the declaration of its type that it was made under, which
#' it carries with it. After the declaration changes, when a package is updated
#' or a type is declared again at the console, a value made before, such as one
#' read from a file, can be looked at. It prints, gives its fields, and is refused
#' where it is used: as a field or an argument, in a method call, and in an assignment,
#' comparison, hash, or document. `r8update()` gives its value under the
#' registered declaration where its fields mean the same under both, validated.
#'
#' The fields mean the same when each is declared under the same name, as the
#' same kind of type, in the same unit, and with its factor levels in the same
#' order, and every field that the registered declaration adds is optional or has
#' a default, which it takes. A change of bounds, of rules, or of the order of
#' fields, and a factor level that is added or removed, do not change the meaning; a
#' value that the registered declaration
#' does not admit is an error that lists its problems. A value of another
#' version of its type is refused, since raising a version states that the
#' meaning changed. The values that the fields hold are converted in the same
#' way.
#'
#' A type whose values Rust holds (`storage = "rust"`) reads a value from a file
#' under the declaration it was saved with; such a value is made again from its
#' source.
#'
#' `r8update()` is a conversion to the types that the values name: the stored
#' forms of their fields and the codes of a factor, re-coded by label, change
#' without a message. At `verbosity = 2` and above it writes what differs between
#' the declarations that the values were made under and the registered ones, a
#' line for each difference, in a message of the class `r8_info_updated`.
#'
#' @param x An R8 value, or a list that holds R8 values.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param verbosity Integer [0, Inf): 0 and 1 write no message on success, and 2
#'   and above the differences between the declarations.
#'
#' @return The value or the list, in which every R8 value is of the registered
#'   declaration of its type; `x` itself when each is. A value whose fields may
#'   mean something else raises `r8_other_declaration_error`.
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' Visit <- new_struct("Visit", fields = list(age = type_integer()))
#' v <- Visit(age = 40L)
#' Visit <- new_struct("Visit", fields = list(
#'   age = type_integer(min = 0L),
#'   site = type_option(type_character())
#' ))
#' try(r8to_json(v))
#' r8update(v)
#' options(op)
#'
#' @export
r8update <- function(x, ..., verbosity = 1L) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  if (!is_value(x) && (!is.list(x) || inherits(x, "r8_value"))) {
    refuse_non_value(x)
  }
  mode <- .Call(
    .r8_c_enter,
    verbosity,
    TRUE, # explicit
    FALSE, # reorder_levels
    FALSE, # round_to_microsecond
    FALSE, # remove_attributes
    FALSE, # drop_members
    FALSE # sort_names
  )
  on.exit(.Call(.r8_c_leave, mode), add = TRUE)
  res <- r8_update_value(x, verbosity >= 2L)
  if (!is.null(res[["record"]])) {
    r8_raise(res[["record"]])
  }
  if (!is.null(res[["message"]])) {
    r8_fail("update_refused", message = res[["message"]])
  }
  if (!is.null(res[["errors"]])) {
    value_abort("Cannot update to", res[["of"]], res[["errors"]])
  }
  if (!is.null(res[["differences"]])) {
    message(r8_condition(res[["differences"]]))
  }
  .Call(.r8_c_inform, verbosity)
  res[["value"]]
} # /R8::r8update


# %% refuse_non_value ----
#' Signal that an argument is not an R8 value
#'
#' @param x The argument, `x` of the caller.
#' @param fun Character: The caller, for the message.
#'
#' @return Does not return; signals `r8_type_error`.
#'
#' @keywords internal
#' @noRd
refuse_non_value <- function(x) {
  if (inherits(x, "r8_value")) {
    r8_fail("value_without_identity", received = x)
  }
  refuse_argument("x", x, "value")
} # /R8::refuse_non_value


# %% refuse_argument ----
#' Signal that a function does not take an argument of this kind of object
#'
#' The record, worded in the binding (`r8_argument_refusal()`), names what the
#' argument is, what the function takes, and, for a common mistake, the call that
#' gives it; `r8_raise()` names the function of the user's call.
#'
#' @param arg Character: The argument.
#' @param x The argument's value.
#' @param expected Character: The kind of object that the function takes, such
#'   as `"struct_type"`.
#'
#' @return Does not return; signals the error of the code `not_<expected>`, of
#'   the kind of what the function takes.
#'
#' @keywords internal
#' @noRd
refuse_argument <- function(arg, x, expected) {
  r8_raise(r8_argument_refusal(arg, x, expected))
} # /R8::refuse_argument

# %% argument_value ----
#' Check an argument that holds one value against its declared type
#'
#' The core's validator checks `x` against the declared type of the key `key`
#' (`r8_argument_value()`), as it checks a typed function's parameter; a value
#' that the type does not take is refused with the record of a call's
#' arguments, with the suggestions of the site that the binding words for the
#' key. A caller passes here a value that its own test refused.
#'
#' @param x The argument.
#' @param arg Character: The argument's name.
#' @param key Character or `r8_field_type`: The key of its type
#'   (`rtemis_r8::arguments`), such as `"flag"`, or the type.
#' @param facts Optional list: The facts of the key's suggestions: `of`, the
#'   table's name in the call, for `"column_names"`.
#' @param hints Optional character: Suggestions of a package of R8's runtime,
#'   each beginning with its action, after those of the key.
#'
#' @return `x` in its stored form, where the type takes it; otherwise signals
#'   `value_problems_argument`.
#'
#' @keywords internal
#' @noRd
argument_value <- function(x, arg, key, facts = NULL, hints = NULL) {
  res <- r8_argument_value(x, arg, key, facts)
  if (!inherits(res, "r8_problems")) {
    return(res)
  }
  refuse_argument_problems(arg, res, hints)
} # /R8::argument_value


# %% refuse_argument_problems ----
#' Refuse an argument whose value is not of its declared type
#'
#' @param arg Character: The argument's name.
#' @param res The problems, of class `r8_problems`, with `suggestions`, as
#'   `r8_argument_value()` gives them.
#' @param hints Optional character: Suggestions of a package of R8's runtime,
#'   each beginning with its action, after those of `res`.
#'
#' @return Does not return; signals `value_problems_argument`.
#'
#' @keywords internal
#' @noRd
refuse_argument_problems <- function(arg, res, hints = NULL) {
  # The type is R8's own: the hints of the inputs, which change a declared
  # type, do not apply.
  value_abort(
    "Invalid",
    arg,
    res[["errors"]],
    key = "value_problems_argument",
    closing = c(res[["suggestions"]], hints),
    input_hints = FALSE
  )
} # /R8::refuse_argument_problems


# %% option_value ----
#' Check an option or an environment variable of one value against its type
#'
#' The core's validator checks the value of the option or the environment
#' variable `name` against the declared type of the key `key`
#' (`r8_argument_value()`); a value that the type does not take is refused with
#' the record of options, `value_problems_option`.
#'
#' @param name Character: The option, such as `"r8.math"`, or the environment
#'   variable, such as `"R8_OUTPUT_TYPE"`.
#' @param key Character: The key of its type (`rtemis_r8::arguments`).
#' @param value The value of the option or the environment variable.
#'
#' @return The value in its stored form, where the type takes it; otherwise
#'   signals `value_problems_option`.
#'
#' @keywords internal
#' @noRd
option_value <- function(name, key, value = getOption(name)) {
  res <- r8_argument_value(value, name, key, NULL)
  if (!inherits(res, "r8_problems")) {
    return(res)
  }
  value_abort(
    "Invalid",
    name,
    res[["errors"]],
    key = "value_problems_option",
    closing = res[["suggestions"]],
    input_hints = FALSE
  )
} # /R8::option_value


# %% argument_rules ----
#' Check a function's arguments against the rules over them
#'
#' The core checks the arguments `values` against the rules that the function
#' declares over its arguments (`r8_argument_rules()`), as a typed function's
#' rules over its parameters; a rule that they break is refused with the record
#' of a call's arguments, with the suggestions that the binding words for the
#' rule. A caller passes arguments that its own test refused.
#'
#' @param fun Character: The function's qualified name, such as
#'   `"R8::to_raven"`.
#' @param values Named list: The arguments that the rules read.
#'
#' @return `NULL`, invisibly, where every rule holds; otherwise signals
#'   `value_problems_argument`.
#'
#' @keywords internal
#' @noRd
argument_rules <- function(fun, values) {
  res <- r8_argument_rules(fun, values)
  if (inherits(res, "r8_problems")) {
    value_abort(
      "Invalid",
      fun,
      res[["errors"]],
      key = "value_problems_argument",
      closing = res[["suggestions"]]
    )
  }
  invisible(NULL)
} # /R8::argument_rules


# %% .argument_value ----
#' Check an argument of one value against its declared type
#'
#' For packages of R8's runtime: checks the argument `x` against the field type
#' `type` with R8's validator, as a typed function's parameter is checked, and
#' refuses another value with the record `value_problems_argument`, whose
#' function is that of the user's call. The caller passes a value that its own
#' test refused.
#'
#' @param x The argument.
#' @param arg Character: The argument's name.
#' @param type `r8_field_type`: Its declared type, such as
#'   `type_character(values = c("csv", "tsv"))`.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param hints Optional Character: Suggestions of the argument, each beginning
#'   with its action.
#'
#' @return `x` in its stored form, where the type takes it; otherwise signals
#'   `r8_error_value_problems_argument`.
#'
#' @examples
#' .argument_value(2, "n", type_integer(min = 1L))
#' tryCatch(.argument_value(0, "n", type_integer(min = 1L)), error = conditionMessage)
#'
#' @keywords internal
#' @export
.argument_value <- function(x, arg, type, ..., hints = NULL) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  argument_value(x, arg, type, hints = hints)
} # /R8::.argument_value


# %% .refuse_argument ----
#' Signal that a function does not take an argument of this kind of object
#'
#' For packages of R8's runtime: the record `not_<expected>` of an argument of
#' the wrong kind of object, as R8's functions raise it.
#'
#' @param arg Character: The argument.
#' @param x The argument's value.
#' @param expected Character: The kind of object that the function takes, such
#'   as `"table_type"` or `"tabular"`.
#'
#' @return Does not return; signals `r8_error_not_<expected>`.
#'
#' @examples
#' tryCatch(.refuse_argument("type", 1, "table_type"), error = conditionMessage)
#'
#' @keywords internal
#' @export
.refuse_argument <- function(arg, x, expected) {
  refuse_argument(arg, x, expected)
} # /R8::.refuse_argument


# %% .fail ----
#' Raise an error of R8's catalog
#'
#' For packages of R8's runtime: raises the error of the message `.key` of R8's
#' catalog, worded from its facts, as R8's functions raise it, with the call and
#' the function of the user's call.
#'
#' @param .key Character: The message, by its key, such as `"unknown_column"`.
#' @param ... The facts that the message names, by name.
#' @param data List: Further fields of the condition.
#'
#' @return Does not return.
#'
#' @examples
#' tryCatch(
#'   .fail("unknown_column", name = "agee", fields = c("age", "sex")),
#'   error = conditionMessage
#' )
#'
#' @keywords internal
#' @export
.fail <- function(.key, ..., data = list()) {
  r8_raise(r8_message(.key, list(...), "error"), data = data)
} # /R8::.fail


# %% .raise ----
#' Raise the condition of a record in its JSON form
#'
#' For packages of R8's runtime that word their own records: raises the record
#' that `json` holds (`rtemis_r8::diagnostic::Diagnostic::to_json()`), with the
#' classes of its code and kind, the call and the function of the user's call.
#' A record of the severity `info`, such as `memory_share`, is signaled to every
#' handler and printed at the first call of its function and code in the
#' top-level command, as R8's own messages are, and counted at the others.
#'
#' @param json Character: The record's JSON text.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param data List: Further fields of the condition.
#'
#' @return `NULL`, invisibly, for a warning and a message; an error does not
#'   return.
#'
#' @examples
#' json <- paste0(
#'   "{\"code\": \"no_columns\", \"kind\": \"argument\", ",
#'   "\"severity\": \"error\", \"headline\": \"`x` has no column.\"}"
#' )
#' tryCatch(.raise(json), error = conditionMessage)
#'
#' @keywords internal
#' @export
.raise <- function(json, ..., data = list()) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  r8_raise(r8_record_from_json(json), data = data)
} # /R8::.raise


# %% .raise_record ----
#' Raise the condition of a record of R8
#'
#' For packages of R8's runtime that raise a record that one of R8's functions
#' gives, such as the message `descriptor_large` of [.descriptor()]: raises
#' `record` with the classes of its code and kind, the call and the function of
#' the user's call. A record of the severity `info` is signaled to every handler
#' and printed at the first call of its function and code in the top-level
#' command, as R8's own messages are, and counted at the others.
#'
#' @param record List: The record, as R8's function gives it.
#'
#' @return `NULL`, invisibly, for a warning and a message; an error does not
#'   return.
#'
#' @examples
#' labels <- sprintf("level-%06d", seq_len(90000L))
#' x <- R8::r8to_raven(
#'   data.frame(label = factor(labels, levels = labels)),
#'   types = list(label = type_factor_open())
#' )
#' d <- .descriptor(x, "x.parquet", key = TRUE)
#' .raise_record(d[["message"]])
#'
#' @keywords internal
#' @export
.raise_record <- function(record) {
  r8_raise(record)
} # /R8::.raise_record

# %% r8diagnostic ----
#' The record of an R8 error or warning
#'
#' Returns the record that an R8 condition carries as a value of the declared
#' type `R8::Diagnostic`, which mirrors the record's JSON form member for
#' member, so that `r8to_json(r8diagnostic(cnd))` is the record that the shell
#' and an agent read: `code`; `kind` and `severity`; `function_name`, the
#' qualified name of the function that refused; `headline`; `detail`;
#' `expected`; `received`, the description of the object received, whose
#' sizes are whole numbers and whose `at`, the position of one element of the
#' argument, counts from 1 in R and from 0 in the JSON form; each
#' suggestion's call as R's line, which `str2lang()` reads, or `NA` for a
#' suggestion in words, and its gloss; `cause`; and `problems`, the problems
#' of a value by code, path as a JSON Pointer, rule, and sentence.
#'
#' @param cnd The condition of an R8 error or warning, such as
#'   `tryCatch(f(), error = identity)` gives.
#'
#' @return A value of `R8::Diagnostic`.
#'
#' @author EDG
#' @export
#'
#' @examples
#' cnd <- tryCatch(r8to_raven(1), error = identity)
#' d <- r8diagnostic(cnd)
#' d$code
#' r8to_json(d)
r8diagnostic <- function(cnd) {
  if (!inherits(cnd, c("r8_error", "r8_warning")) || is.null(cnd[["code"]])) {
    refuse_argument("cnd", cnd, "r8_condition")
  }
  r <- cnd[["received"]]
  received <- if (!is.null(r)) {
    type_diagnostic_received(
      kind = r[["kind"]],
      class = r[["class"]],
      length = r[["length"]],
      rows = r[["rows"]],
      columns = r[["columns"]],
      text = r[["text"]],
      at = r[["at"]]
    )
  }
  suggestions <- lapply(cnd[["suggestions"]], function(x) {
    type_diagnostic_suggestion(call = x[["call"]], gloss = x[["gloss"]] %||% "")
  })
  cause <- cnd[["cause"]]
  p <- cnd[["problems"]]
  given <- !is.null(p) && !is.null(p[["neutral_message"]])
  column <- function(name, empty) if (given) p[[name]] else empty
  type_diagnostic(
    code = cnd[["code"]],
    kind = cnd[["kind"]],
    severity = cnd[["severity"]],
    function_name = cnd[["function_name"]],
    headline = cnd[["headline"]],
    detail = cnd[["detail"]],
    expected = cnd[["expected"]],
    received = received,
    suggestions = suggestions,
    cause = if (!is.null(cause)) {
      type_diagnostic_cause(
        code = cause[["code"]],
        headline = cause[["headline"]]
      )
    },
    problems = type_diagnostic_problems(
      code = column("code", character()),
      path = column("path", character()),
      rule = column("rule", character()),
      rule_index = column("rule_index", integer()),
      message = column("neutral_message", character()),
      suggestion = column("suggestion", character())
    )
  )
} # /R8::r8diagnostic


# %% declare_diagnostic ----
#' Declare the types of a record
#'
#' `R8::Diagnostic` and its members' types, which `.onLoad()` declares:
#' `R8::DiagnosticReceived`, `R8::DiagnosticSuggestion`,
#' `R8::DiagnosticCause`, and the table type `R8::DiagnosticProblems`.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
declare_diagnostic <- function() {
  ns <- topenv()
  text <- type_option(type_character())
  count <- type_option(type_integer(min = 0L))
  # A size of an object, which passes R's integers for a long vector, as
  # length() gives it.
  size <- type_option(type_double(min = 0, integers = TRUE))
  assign(
    "type_diagnostic_received",
    new_struct(
      "DiagnosticReceived",
      fields = list(
        kind = type_character(values = r8_received_kinds()),
        class = text,
        length = size,
        rows = size,
        columns = size,
        text = text,
        at = type_option(type_position())
      ),
      description = "The object that a call received, as a record describes it: its kind, class, and sizes, a whole number each; its text; and the position of one element in its argument."
    ),
    envir = ns
  )
  assign(
    "type_diagnostic_suggestion",
    new_struct(
      "DiagnosticSuggestion",
      fields = list(
        call = type_option(type_character()),
        gloss = type_character()
      ),
      description = "An action of a record: its call as the line of the host that wrote it, missing for an action in words, and its gloss."
    ),
    envir = ns
  )
  assign(
    "type_diagnostic_cause",
    new_struct(
      "DiagnosticCause",
      fields = list(code = text, headline = type_character()),
      description = "The error that caused an error of a function that R8 called."
    ),
    envir = ns
  )
  assign(
    "type_diagnostic_problems",
    new_table_type(
      "DiagnosticProblems",
      columns = list(
        code = type_character(),
        path = type_character(),
        rule = text,
        rule_index = count,
        message = type_character(),
        suggestion = text
      ),
      description = "The problems of a value, by code, path, rule, and sentence."
    ),
    envir = ns
  )
  assign(
    "type_diagnostic",
    new_struct(
      "Diagnostic",
      fields = list(
        code = type_character(),
        kind = type_character(values = r8_record_kinds()),
        severity = type_character(values = c("error", "warning")),
        function_name = text,
        headline = type_character(),
        detail = text,
        expected = text,
        received = type_option(type_diagnostic_received),
        suggestions = type_vec(type_diagnostic_suggestion),
        cause = type_option(type_diagnostic_cause),
        problems = type_diagnostic_problems
      ),
      description = "The record of an R8 error or warning, as its JSON form holds it."
    ),
    envir = ns
  )
  invisible(NULL)
} # /R8::declare_diagnostic


# %% the types of a record ----
# The types of a record, which declare_diagnostic() declares at load.
type_diagnostic <- NULL
type_diagnostic_received <- NULL
type_diagnostic_suggestion <- NULL
type_diagnostic_cause <- NULL
type_diagnostic_problems <- NULL


# %% .received_json ----
#' The description of an R object in a record
#'
#' For packages of R8's runtime: the line Received of an object as R8
#' describes it, in its JSON form (`rtemis_r8::diagnostic::Received`).
#'
#' @param x Object.
#'
#' @return Character: The JSON text: `kind`, and `class`, `length`, `rows`,
#'   `columns`, and `text` where they apply.
#'
#' @examples
#' .received_json(iris)
#'
#' @keywords internal
#' @export
.received_json <- function(x) {
  r8_received_json(x)
} # /R8::.received_json


# %% logic_at ----
#' The subexpression at a JSON Pointer
#'
#' @param x A JSONLogic expression, as the lists `rule()` builds.
#' @param pointer Character: A JSON Pointer into `x`, such as `"/<=/0"`.
#'
#' @return The subexpression.
#'
#' @keywords internal
#' @noRd
logic_at <- function(x, pointer) {
  for (seg in strsplit(sub("^/", "", pointer), "/", fixed = TRUE)[[1L]]) {
    seg <- gsub("~1", "/", gsub("~0", "~", seg, fixed = TRUE), fixed = TRUE)
    x <- if (grepl("^[0-9]+$", seg) && is.null(names(x))) {
      x[[as.integer(seg) + 1L]]
    } else {
      x[[seg]]
    }
  }
  x
} # /R8::logic_at


# %% problems_data ----
#' The problems of a value error, for its condition object
#'
#' @param errors List: The problems, as the binding gives them, with `hint`.
#'
#' @return A data frame: `code`, `path`, `rule`, `rule_index`, `message`,
#'   `neutral_message` (the sentence under the neutral syntax, which
#'   `r8diagnostic()` reads), `where` (the path in R), `suggestion`, and
#'   `hint`, and, unless
#'   the option `r8.show_values` is `FALSE`, the list column `diagnosis`.
#'
#' @keywords internal
#' @noRd
problems_data <- function(errors) {
  n <- length(errors[["code"]])
  out <- list(
    code = errors[["code"]] %||% character(),
    path = errors[["path"]] %||% character(),
    rule = errors[["rule"]] %||% rep(NA_character_, n),
    rule_index = errors[["rule_index"]] %||% rep(NA_integer_, n),
    message = errors[["message"]] %||% character(),
    neutral_message = errors[["neutral_message"]] %||%
      (errors[["message"]] %||% character()),
    expected = errors[["expected"]] %||% rep(NA_character_, n),
    where = errors[["where"]] %||% rep(NA_character_, n),
    suggestion = errors[["suggestion"]] %||% rep(NA_character_, n),
    hint = errors[["hint"]] %||% rep(NA_character_, n)
  )
  if (
    !isFALSE(getOption("r8.show_values")) && !is.null(errors[["diagnosis"]])
  ) {
    out[["diagnosis"]] <- errors[["diagnosis"]]
  }
  # The columns are of length n; the frame is built without data.frame(),
  # which takes about 100 microseconds.
  structure(out, class = "data.frame", row.names = .set_row_names(n))
} # /R8::problems_data


# %% value_abort ----
#' Signal a value's problems
#'
#' The binding words the record (`value_problems()` in
#' `r/src/rust/src/errors.rs`): its suggestions of the inputs
#' (`r8_input_hints()`), the rules that invalid fields kept from running, and
#' the closings that the problems decide.
#'
#' @param what Character: The failed operation, such as `"Invalid"`.
#' @param label Character: The type, or the type and variant.
#' @param errors List: The problems, as the binding gives them (`errors_list()`
#'   in `r/src/rust/src/values.rs`).
#' @param inputs Optional named list: The R objects given for the fields,
#'   whose conversions the hints suggest.
#' @param table Logical: Whether `inputs` are the columns of a table.
#' @param assign_op Optional character: The operator of the assignment that
#'   caused the problems, `"$"`, `"[["`, or `"["`, or the function, such as
#'   `"r8set"`.
#' @param assign_names Optional character: The names that the assignment
#'   replaces.
#' @param type_name Optional character: The qualified type, whose rules a
#'   line reports as not evaluated when fields are invalid.
#' @param variant Character: The enum variant, or `""`.
#' @param source Optional character: Where the value comes from, after the
#'   label.
#' @param key Character: The key of the error: `"value_problems"` for a value,
#'   `"value_problems_argument"` for the arguments of a call,
#'   `"value_problems_option"` for options, and `"value_problems_result"` for a
#'   result.
#' @param closing Optional character: Suggestions of the site, each beginning
#'   with its action, after those that the problems decide.
#' @param flags Optional character \{"raven", "calc"\}: Where a table's extra
#'   columns of doubles took a type that refuses non-finite values, which a
#'   closing admits: `r8to_raven(x, types = )` or `calc(type = )`.
#' @param column,column_of Optional character: The column that an assignment
#'   replaces, and the type of its table, whose declared column a closing
#'   names.
#' @param fun Optional character: The qualified name of the function that
#'   refused, the condition's `function`.
#' @param wrong_kind Optional list: `argument` and `value`, an argument of a
#'   typed call refused at its root as no R8 table, whose record names its class
#'   and size.
#' @param input_hints Logical: Whether the problems take the suggestions that
#'   change the object given or its declared type (`r8_input_hints()`); an
#'   argument or an option of R8's own functions, whose type the user does not
#'   declare, takes none.
#' @param conform Logical: Whether `r8conform()` gave the fields, whose
#'   permission arguments the suggestions name.
#' @param own_type Logical: Whether the type is that of an argument of R8's own
#'   functions, which the user does not declare: the suggestions that change
#'   the type are left out.
#'
#' @return Does not return; signals the error of `key`, whose field `problems`
#'   holds `problems_data(errors)`.
#'
#' @keywords internal
#' @noRd
value_abort <- function(
  what,
  label,
  errors,
  inputs = NULL,
  table = FALSE,
  assign_op = NULL,
  assign_names = NULL,
  type_name = NULL,
  variant = "",
  source = NULL,
  key = "value_problems",
  closing = NULL,
  flags = NULL,
  column = NULL,
  column_of = NULL,
  fun = NULL,
  wrong_kind = NULL,
  input_hints = TRUE,
  conform = FALSE,
  own_type = FALSE
) {
  errors[["hint"]] <- hints <- if (input_hints) {
    r8_input_hints(errors, inputs, table, conform, own_type)
  } else {
    rep(NA_character_, length(errors[["code"]]))
  }
  r8_fail(
    key,
    what = what,
    label = label,
    assign_op = assign_op,
    assign_names = assign_names,
    source = source,
    items = errors,
    hide_values = isFALSE(getOption("r8.show_values")),
    hints = hints,
    type_name = type_name,
    variant = variant,
    flags = flags,
    column = column,
    column_of = column_of,
    closing = closing,
    `function` = fun,
    wrong_kind = wrong_kind,
    data = list(problems = problems_data(errors))
  )
} # /R8::value_abort


# %% r8_construct ----
#' Construct a value
#'
#' @param type_name Character: The qualified type name.
#' @param fields Named list: The fields.
#' @param variant Character: The enum variant, or `""` for a struct.
#'
#' @return An R8 value.
#'
#' @keywords internal
#' @noRd
r8_construct <- function(type_name, fields, variant = "", verbosity = 1L) {
  res <- r8_new_value(fields, type_name, variant)
  if (inherits(res, "r8_problems")) {
    construct_error(res, type_name, variant)
  }
  .Call(.r8_c_inform, verbosity)
  res
} # /R8::r8_construct


# %% construct_error ----
#' Signal the problems of a construction
#'
#' @param res The `r8_problems` list that `r8_new_value()` returned.
#' @param type_name Character: The qualified type name.
#' @param variant Character: The enum variant, or `""` for a struct.
#' @param inputs Optional named list: The R objects given for the fields.
#' @param assign_op,assign_names Optional character: The assignment that caused
#'   the problems, as `value_abort()` takes it.
#' @param flags,column,column_of Optional character: The closings that the
#'   problems decide, as `value_abort()` takes them.
#' @param table Logical: Whether `inputs` are the columns of a table.
#' @param fun Optional character: The qualified name of the function that
#'   refused, such as the constructor's.
#' @param conform Logical: Whether `r8conform()` gave the fields.
#'
#' @return Does not return; signals `r8_value_error`.
#'
#' @keywords internal
#' @noRd
construct_error <- function(
  res,
  type_name,
  variant,
  inputs = NULL,
  assign_op = NULL,
  assign_names = NULL,
  flags = NULL,
  column = NULL,
  column_of = NULL,
  table = FALSE,
  fun = NULL,
  conform = FALSE
) {
  label <- if (nzchar(variant)) paste0(type_name, "@", variant) else type_name
  value_abort(
    "Invalid",
    label,
    res[["errors"]],
    inputs = inputs,
    table = table,
    assign_op = assign_op,
    assign_names = assign_names,
    type_name = type_name,
    variant = variant,
    flags = flags,
    column = column,
    column_of = column_of,
    fun = fun,
    conform = conform
  )
} # /R8::construct_error


# %% constructor_body ----
#' The body of a constructor
#'
#' One `.Call()` of R8's C routine `construct` with the call's frame, passed as
#' a closure made in it (`frame_closure()`), whose environment the routine reads,
#' the field names, and which fields are required, constant vectors: the routine
#' forces the arguments in the order of the formals, an error raised while
#' forcing one propagates, a formal's default (a field's declared default)
#' applies to an argument not supplied, and a missing required argument
#' reaches construction as an absent field. The constructor's environment is
#' R8's namespace, where `.r8_native` is bound.
#'
#' @param qname Character: The qualified type name.
#' @param formals List: The constructor's formals, one per field in
#'   declaration order; a formal without a default is a required field.
#' @param variant Character: The enum variant, or `""` for a struct.
#' @param rust_stored Logical: The type is Rust-stored, whose codec is checked
#'   first.
#' @param package Character: The package that declares a Rust-stored type.
#' @param required Optional Logical: Which fields are required, one per
#'   formal; `NULL` reads them from `formals`, where a required field has no
#'   default argument.
#'
#' @return The body, a call.
#'
#' @keywords internal
#' @noRd
constructor_body <- function(
  qname,
  formals,
  variant = "",
  rust_stored = FALSE,
  package = "",
  required = NULL
) {
  fields <- names(formals)
  if (is.null(required)) {
    required <- fields %in% required_formals(formals)
  }
  steps <- list(
    call(
      "<-",
      quote(.r8_value_),
      call(
        ".Call",
        quote(.r8_native[["construct"]]),
        frame_closure(),
        as.character(fields),
        required,
        qname,
        variant
      )
    ),
    call(
      "if",
      quote(inherits(.r8_value_, "r8_problems")),
      call(
        "handle_construct_problems",
        quote(.r8_value_),
        quote(environment()),
        quote(sys.function()),
        qname,
        variant
      ),
      quote(.r8_value_)
    )
  )
  if (rust_stored) {
    steps <- c(list(call("check_codec", qname, package)), steps)
  }
  as.call(c(list(as.name("{")), steps))
} # /R8::constructor_body


# %% handle_construct_problems ----
#' Handle a construction that returned problems
#'
#' A type declared outside a package registers its own record, which its
#' constructor carries, when the registry lacks it, then constructs again
#' from the same frame, whose promises are already forced; any other problem
#' raises the construction error.
#'
#' @param res The problems, of class `r8_problems`.
#' @param env Environment: The constructor's frame.
#' @param fn Function: The constructor.
#' @param qname Character: The qualified type name.
#' @param variant Character: The enum variant, or `""`.
#'
#' @return The value constructed on the second attempt; otherwise signals
#'   `r8_value_error`.
#'
#' @keywords internal
#' @noRd
handle_construct_problems <- function(res, env, fn, qname, variant) {
  if (
    identical(res[["errors"]][["code"]][1L], "type_unregistered") &&
      ensure_registered(fn)
  ) {
    f <- formals(fn)
    res <- .Call(
      .r8_native[["construct"]],
      env,
      names(f),
      names(f) %in% required_formals(f),
      qname,
      variant
    )
    if (!inherits(res, "r8_problems")) {
      return(res)
    }
  }
  # The arguments given, for hints; a missing argument is skipped.
  given <- names(formals(fn))
  inputs <- tryCatch(
    mget(given, envir = env, ifnotfound = list(NULL)),
    error = function(e) NULL
  )
  construct_error(
    res,
    qname,
    variant,
    inputs = inputs,
    fun = if (!nzchar(variant)) qname
  )
} # /R8::handle_construct_problems


# %% check_codec ----
#' Check that the codec of a Rust-stored type is registered
#'
#' @param qname Character: The qualified type name.
#'
#' @return `NULL`, invisibly; signals `r8_codec_missing_error` when the codec is
#'   not registered.
#'
#' @keywords internal
#' @noRd
check_codec <- function(qname, package = "") {
  if (is.null(.r8_codecs[[qname]])) {
    r8_fail(
      "codec_missing",
      qname = qname,
      package = package
    )
  }
  invisible(NULL)
} # /R8::check_codec


# %% new_dgc ----
#' A dgCMatrix from its compressed sparse column parts
#'
#' @param i Integer: Row indices, 0-based.
#' @param p Integer: Column offsets.
#' @param x Numeric: Values.
#' @param dim Integer: The shape.
#'
#' @return A `dgCMatrix`.
#'
#' @keywords internal
#' @noRd
new_dgc <- function(i, p, x, dim) {
  if (!requireNamespace("Matrix", quietly = TRUE)) {
    r8_fail("package_not_installed", package = "Matrix", received = "Matrix")
  }
  methods::new("dgCMatrix", i = i, p = p, x = x, Dim = dim)
} # /R8::new_dgc


# %% $.r8_value ----
#' Fields of an R8 value
#'
#' `x$name` and `x[["name"]]` read a field by its exact name, and
#' `x[c("a", "b")]` several, as a plain named list; an unknown name is an
#' error. `as.list(x)` gives every field as a plain named list, in declaration
#' order and with `NULL` for an absent field, so that `lapply()`, `vapply()`,
#' and `Filter()` take a value.
#'
#' `x$name <- v` and `x[["name"]] <- v` return a new value, validated; `x` is
#' unchanged. `x[c("a", "b")] <- list(v, w)` replaces several fields: each is
#' validated, then the rules that read any of them run once, on the new value,
#' so a rule between the fields holds for the result and not for each step.
#' The list has one element per name, and its own names, when it has them, are
#' the fields'.
#'
#' @section Tables:
#' `x[[i]]` of a table also reads a column by its position, one whole number
#' from 1 to the number of columns: `x[[1]]` is the first column, as a plain
#' vector. The vector carries no name; `x[, 1]` gives the column with its name
#' and its type. A write to a column takes its name.
#'
#' A write to a table, a value of a [new_table_type()] or a [Raven], replaces
#' the cells of columns that the table has, each checked against the column's
#' type, which the column keeps: a column that the type declares, against its
#' declaration; any other, against the type that the table holds for it, the
#' type that `r8to_raven(types = )` or `calc(type = )` gave it, or else the
#' type of the vector that made the column. A written column has no unit and
#' no description but its declaration's, as a column that [r8set()] replaces. A whole double written to a column of integers is
#' stored as integers, and an integer to a column of doubles as doubles, with a
#' message; a factor of other levels, a date-time of another zone, and a vector
#' of another kind are refused, and the table is unchanged. A column of
#' `type_factor_open()` takes the levels written, and one of
#' `type_posixct_open()` the instants, in any zone. [r8set()] replaces a column
#' and its type, adds a column, and [r8drop()] removes one: a write of a name
#' that the table lacks and a write of `NULL` are refused.
#'
#' @param x An R8 value.
#' @param name Character: The field name.
#' @param i Character: The field name, or, for `x[[i]]` of a table, the name or
#'   the position of a column; for `x[i]`, one name or more, each once in an
#'   assignment.
#' @param value The new field value; for `x[i]`, a list of new field values.
#' @param ... Not used.
#'
#' @return The field's value, a named list of fields, or the new R8 value.
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' Interval <- new_struct(
#'   "Interval",
#'   fields = list(lo = type_double(), hi = type_double())
#' )
#' x <- Interval(lo = 0, hi = 2)
#' x$lo
#' x[c("lo", "hi")]
#' vapply(x, class, "")
#' x$lo <- 1
#' x
#' x[c("lo", "hi")] <- list(5, 9)
#' x
#' options(op)
#'
#' @name r8_value_fields
#' @export
`$.r8_value` <- function(x, name) {
  v <- .Call(.r8_c_get, x, name)
  if (is.null(v)) field_get(x, name) else v
} # /R8::$.r8_value


# %% [[.r8_value ----
#' @rdname r8_value_fields
#' @export
`[[.r8_value` <- function(x, i, ...) {
  if (!is.character(i) || length(i) != 1L) {
    if (
      is.numeric(i) &&
        length(i) == 1L &&
        !is.object(i) &&
        inherits(x, "r8_table")
    ) {
      i <- .Call(wrap__r8_column_at, attr(x, "names", exact = TRUE), i)
      if (inherits(i, "r8_refused")) {
        r8_raise(i[["record"]])
      }
    } else {
      not_by_name(x, i, substitute(x), "[[")
    }
  }
  v <- .Call(.r8_c_get, x, i)
  if (is.null(v)) field_get(x, i) else v
} # /R8::[[.r8_value


# %% [.r8_value ----
#' @rdname r8_value_fields
#' @export
`[.r8_value` <- function(x, i, ...) {
  if (missing(i) || !is.character(i) || ...length() > 0L) {
    not_by_name(x, if (!missing(i) && ...length() == 0L) i, substitute(x), "[")
  }
  at <- match(i, attr(x, "names", exact = TRUE))
  unknown <- is.na(at)
  if (any(unknown)) {
    unknown_field_abort(x, i[unknown][[1L]])
  }
  .Call(.r8_c_fields, x, at)
} # /R8::[.r8_value


# %% as.list.r8_value ----
#' @rdname r8_value_fields
#' @export
as.list.r8_value <- function(x, ...) {
  .Call(.r8_c_fields, x, NULL)
} # /R8::as.list.r8_value


# %% $<-.r8_value ----
#' @rdname r8_value_fields
#' @export
`$<-.r8_value` <- function(x, name, value) {
  .Call(.r8_c_set, x, name, value, "$")
} # /R8::$<-.r8_value


# %% [[<-.r8_value ----
#' @rdname r8_value_fields
#' @export
`[[<-.r8_value` <- function(x, i, value) {
  if (!is.character(i) || length(i) != 1L) {
    not_by_name(x, i, NULL, "[[", " <- value")
  }
  .Call(.r8_c_set, x, i, value, "[[")
} # /R8::[[<-.r8_value


# %% [<-.r8_value ----
#' @rdname r8_value_fields
#' @export
`[<-.r8_value` <- function(x, i, value) {
  if (missing(i)) {
    refuse_fields(x, NULL, value)
  }
  if (!is_value(x)) {
    r8_fail("value_without_identity", received = x)
  }
  res <- .Call(wrap__r8_set_fields, x, i, value)
  if (inherits(res, "r8_refused")) {
    r8_raise(res[["record"]])
  }
  if (!is_value(res)) {
    refuse_fields(x, i, value, res)
  }
  .Call(.r8_c_inform, 1L)
  res
} # /R8::[<-.r8_value


# %% not_by_name ----
#' Signal that fields are read and replaced by name
#'
#' The message gives the call by name that the positions ask for.
#'
#' @param x An R8 value.
#' @param i The index as the caller gave it, or `NULL` for a call with none or
#'   with several.
#' @param at Expression: The value in the caller's code, written in the message
#'   when it is a name.
#' @param op Character {"[[", "["}: The operator.
#' @param then Character: The rest of the call.
#'
#' @return Does not return.
#'
#' @keywords internal
#' @noRd
not_by_name <- function(x, i, at, op, then = "") {
  of <- if (is.name(at) && make.names(at) == as.character(at)) {
    as.character(at)
  } else {
    "x"
  }
  r8_fail(
    "not_by_name",
    of = of,
    then = then,
    fields = attr(x, "names", exact = TRUE),
    op = op,
    i = i,
    table = inherits(x, "r8_table")
  )
} # /R8::not_by_name


# %% field_get ----
#' Read a field that the C routine `get` gives as `NULL`
#'
#' @param x An R8 value.
#' @param name Character: The field name.
#'
#' @return `NULL` for a field of `x`; an unknown name raises `r8_value_error`.
#'
#' @keywords internal
#' @noRd
field_get <- function(x, name) {
  # `names()` dispatches; the attribute does not.
  if (is.na(match(name, attr(x, "names", exact = TRUE)))) {
    unknown_field_abort(x, name)
  }
  NULL
} # /R8::field_get


# %% unknown_field_abort ----
#' Signal that a value has no field of a name
#'
#' @param x An R8 value.
#' @param name Character: The name.
#'
#' @return Does not return; signals `r8_value_error`.
#'
#' @keywords internal
#' @noRd
unknown_field_abort <- function(x, name) {
  variant <- value_variant(x)
  fields <- attr(x, "names", exact = TRUE)
  if (inherits(x, "r8_table")) {
    r8_fail(
      "unknown_column",
      name = name,
      fields = fields
    )
  }
  r8_fail(
    "unknown_field",
    name = name,
    type_name = paste0(
      value_type(x),
      if (!is.null(variant)) paste0("@", variant)
    ),
    fields = fields,
    received = name
  )
} # /R8::unknown_field_abort


# %% field_set ----
#' Replace a field, returning a new value
#'
#' @param x An R8 value.
#' @param name Character: The field name.
#' @param value The new field value.
#' @param op Character \{"$", "[["\}: The operator of the assignment, which
#'   its refusal writes: `x$n <- value` or `x[["n"]] <- value`.
#'
#' @return The new R8 value.
#'
#' @keywords internal
#' @noRd
field_set <- function(x, name, value, op = "$") {
  if (!is_value(x)) {
    r8_fail("value_without_identity", received = x)
  }
  res <- .Call(wrap__r8_set_field, x, name, value)
  if (is.null(res)) {
    unknown_field_abort(x, name)
  }
  if (inherits(res, "r8_refused")) {
    r8_raise(res[["record"]])
  }
  if (inherits(res, "r8_problems")) {
    variant <- value_variant(x)
    construct_error(
      res,
      value_type(x),
      if (is.null(variant)) "" else variant,
      inputs = structure(list(value), names = name),
      assign_op = op,
      assign_names = name,
      column = if (inherits(x, "r8_table")) name,
      column_of = value_type(x)
    )
  }
  .Call(.r8_c_inform, 1L)
  res
} # /R8::field_set


# %% refuse_fields ----
#' Signal why an assignment of several fields is refused
#'
#' @param x An R8 value.
#' @param fields The index of the assignment.
#' @param values The new values.
#' @param res Optional `r8_problems`: The problems of the new value, for an
#'   assignment of fields by name from a list.
#'
#' @return Does not return; signals `r8_value_error`.
#'
#' @keywords internal
#' @noRd
refuse_fields <- function(x, fields, values, res = NULL) {
  refuse <- function(key, ...) r8_fail(key, ...)
  if (!is.character(fields)) {
    argument_value(fields, "i", "field_names")
  }
  unknown <- is.na(match(fields, attr(x, "names", exact = TRUE)))
  # A table may take a column that it does not have.
  if (
    any(unknown) && !(inherits(x, "r8_table") && inherits(res, "r8_problems"))
  ) {
    unknown_field_abort(x, fields[unknown][[1L]])
  }
  if (anyDuplicated(fields)) {
    refuse(
      "name_repeated",
      argument = "i",
      name = fields[[anyDuplicated(fields)]],
      received = fields[[anyDuplicated(fields)]]
    )
  }
  if (!is.vector(values, "list")) {
    refuse_argument("value", values, "plain_list")
  }
  if (length(values) != length(fields)) {
    refuse(
      "values_count",
      fields = length(fields),
      values = length(values),
      received = values
    )
  }
  if (!is.null(names(values)) && !identical(names(values), fields)) {
    refuse("values_names", fields = fields, received = values)
  }
  construct_error(
    res,
    value_type(x),
    value_variant(x) %||% "",
    inputs = structure(values, names = fields),
    assign_op = "[",
    assign_names = fields,
    column = if (inherits(x, "r8_table") && length(fields) == 1L) fields,
    column_of = value_type(x)
  )
} # /R8::refuse_fields


# %% @.r8_value ----
#' `@` on an R8 value
#'
#' `@` reads the associated items of a type, not the fields of a value.
#'
#' @param object An R8 value.
#' @param name The name.
#'
#' @return Does not return.
#'
#' @rdname r8_value_fields
#' @export
`@.r8_value` <- function(object, name) {
  r8_fail("at_of_value", name = as.character(substitute(name)))
} # /R8::@.r8_value


# %% guards ----
# Replacement functions that would change a value without validation.
guard <- function(what) {
  force(what)
  function(x, ..., value) {
    r8_fail("attr_set_of_value", what = what)
  }
}

#' Guards on R8 values
#'
#' `names<-`, `length<-`, `dim<-`, and `levels<-` would change a value without
#' validation, so they abort; `[[` and `[` with a number abort, as fields are
#' read by name.
#'
#' `c()` and `unlist()` of a value would give its fields as a plain list or
#' vector, so they abort (`combine_of_value`, `flatten_of_value`);
#' `append(x, v)` calls `c(x, v)`. `list(x, y)` collects values, and
#' `as.list(x)` reads a value's fields. A type's own `c` or `unlist` method
#' precedes these, by the order of the class vector. `c()` dispatches on its
#' first argument alone: a value after the first argument, as in
#' `c(list(0), x)` and `append(list(0), x)`, and a value inside a list, as in
#' `unlist(list(x, y))`, reaches no method of its class, and base R splices
#' its fields.
#'
#' @param x An R8 value.
#' @param value Not used.
#' @param recursive,use.names Not used.
#' @param ... Not used.
#'
#' @return Does not return.
#'
#' @name r8_value_guards
#' @export
`names<-.r8_value` <- guard("names<-")

#' @rdname r8_value_guards
#' @export
`length<-.r8_value` <- guard("length<-")

#' @rdname r8_value_guards
#' @export
`dim<-.r8_value` <- guard("dim<-")

#' @rdname r8_value_guards
#' @export
`levels<-.r8_value` <- guard("levels<-")

#' @rdname r8_value_guards
#' @export
c.r8_value <- function(...) {
  r8_fail("combine_of_value")
} # /R8::c.r8_value

#' @rdname r8_value_guards
#' @usage \method{unlist}{r8_value}(x, recursive = TRUE, use.names = TRUE)
#' @exportS3Method unlist r8_value
unlist.r8_value <- function(x, recursive = TRUE, use.names = TRUE) {
  r8_fail("flatten_of_value")
} # /R8::unlist.r8_value


# %% value_attributes_abort ----
#' Signal that a value carries attributes beyond those of R8's values
#'
#' The refusal of a value that carries attributes beyond its names and class,
#' or the S4 bit, which the upcast in C raises before it builds the new value.
#'
#' @param x An R8 value.
#'
#' @return Does not return for such a value; signals `r8_value_error`.
#'
#' @keywords internal
#' @noRd
value_attributes_abort <- function(x) {
  res <- .Call(wrap__r8_value_attributes, x, value_type(x))
  if (inherits(res, "r8_problems")) {
    value_abort("Invalid", value_type(x), res[["errors"]])
  }
  invisible(NULL)
} # /R8::value_attributes_abort


# %% r8to_json ----
#' Write an R8 value or declaration as JSON
#'
#' Writes the JSON form of `x`. A value's form is its document: `"$type"`,
#' `"$types"` (the version of every type it contains), `"$declarations"` (the hash
#' of what the declaration of each says about a value), then its fields in
#' declaration order; [r8from_json()] reads it back. A type's and a typed
#' function's form is its IR document, its namespace and declaration, and a field
#' type's is its IR, such as the schema of a table that [r8schema()]
#' gives. [r8to_json_schema()] writes the standard JSON Schema of a type.
#'
#' @param x An R8 value, an R8 type, a field type, or a typed function of
#'   [new_function()].
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param declarations Logical: Write the declarations of the types too, as IR
#'   documents in `"$ir"`, so that [r8from_json()] can tell what differs after a
#'   declaration changes, and read the document where its fields mean the same.
#'   Applies to a value.
#'
#' @return Character: The JSON text.
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' Point <- new_struct("Point", fields = list(x = type_double(), y = type_double()))
#' r8to_json(Point(x = 1, y = 2))
#' r8to_json(Point)
#' r8to_json(r8schema(Raven(a = 1:2, b = c("x", "y"))))
#' options(op)
#'
#' @export
r8to_json <- function(x, ..., declarations = FALSE) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  check_flag(declarations, "declarations")
  if (inherits(x, "r8_function")) {
    return(r8_function_document(names(call_functions(list(x)))))
  }
  if (inherits(x, "r8_type")) {
    ensure_registered(x)
    return(r8_type_document(attr(x, "r8_name", exact = TRUE)))
  }
  if (inherits(x, "r8_field_type")) {
    return(r8_field_type_json(unclass(x)))
  }
  if (!is_value(x)) {
    if (inherits(x, "r8_value")) {
      r8_fail("value_without_identity", received = x)
    }
    refuse_argument("x", x, "json")
  }
  res <- r8_value_to_document(x, declarations)
  if (!is.null(res[["errors"]])) {
    value_abort("Cannot write", value_type(x), res[["errors"]])
  }
  res[["json"]]
} # /R8::r8to_json


# %% r8from_json ----
#' Read an R8 value from JSON
#'
#' Reads a document of `type`: checks `"$type"`, the versions in `"$types"`, and
#' the declarations in `"$declarations"`, validates the value, and returns it. A type the document names
#' is looked up among the registered types only; the document never selects code
#' to load.
#'
#' @param type An R8 type object.
#' @param json Character: The JSON document.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param load Optional Character: Packages to load, with `loadNamespace()`,
#'   before the read, such as the package that declares an implementor of a
#'   `type_dyn()` field.
#' @param declaration Character \{"registered", "any"\}: `"registered"` refuses a
#'   document that was written under another declaration of a type than the
#'   registered one, unless it holds the declarations
#'   (`r8to_json(declarations = TRUE)`) and its fields mean the same under both, as
#'   [r8update()] states. `"any"` reads it as one of the registered declaration.
#'   A document without `"$declarations"`, as one written by hand, claims none.
#'
#' @return An R8 value. A document that names types no loaded package declares
#'   raises `r8_unknown_type_error`, which names each namespace and the
#'   installed packages that declare it.
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' Point <- new_struct("Point", fields = list(x = type_double(), y = type_double()))
#' r8from_json(Point, r8to_json(Point(x = 1, y = 2)))
#' options(op)
#'
#' @export
r8from_json <- function(
  type,
  json,
  ...,
  load = NULL,
  declaration = "registered"
) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  if (!inherits(type, "r8_type")) {
    refuse_argument("type", type, "type")
  }
  if (!identical(declaration, "registered") && !identical(declaration, "any")) {
    argument_value(declaration, "declaration", "declaration")
  }
  json <- document_text(json)
  load_packages(load)
  ensure_registered(type)
  if (identical(attr(type, "r8_storage"), "rust")) {
    check_codec(attr(type, "r8_name"), attr(type, "r8_package") %||% "")
  }
  res <- r8_value_from_document(
    json,
    attr(type, "r8_name"),
    identical(declaration, "any")
  )
  if (!is.null(res[["errors"]])) {
    if ("unknown_type" %in% res[["errors"]][["code"]]) {
      unknown_type_abort(json)
    }
    value_abort(
      "Cannot read",
      attr(type, "r8_name"),
      res[["errors"]]
    )
  }
  res[["value"]]
} # /R8::r8from_json


# %% document_text ----
#' The text of a document
#'
#' @param json Character: The document, or its lines.
#'
#' @return Character: One string, in UTF-8; another object, and a text that is not
#'   valid UTF-8, raise `r8_type_error`.
#'
#' @keywords internal
#' @noRd
document_text <- function(json) {
  if (!is.character(json) || anyNA(json)) {
    json <- argument_value(json, "json", "strings")
  }
  json <- if (length(json) == 1L) {
    enc2utf8(as.vector(json))
  } else {
    paste(enc2utf8(as.vector(json)), collapse = "\n")
  }
  if (!validUTF8(json)) {
    r8_fail("json_not_utf8", received = json)
  }
  json
} # /R8::document_text


# %% load_packages ----
#' Load the packages that `load =` names
#'
#' @param load Optional Character: Package names.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
load_packages <- function(load) {
  if (is.null(load)) {
    return(invisible(NULL))
  }
  if (!is.character(load) || anyNA(load)) {
    load <- argument_value(load, "load", "strings")
  }
  for (p in load) {
    if (!requireNamespace(p, quietly = TRUE)) {
      r8_fail("package_not_installed", package = p, received = p)
    }
  }
  invisible(NULL)
} # /R8::load_packages


# %% unknown_type_abort ----
#' Signal the unregistered types a document names
#'
#' Reads the document's `"$type"` and `"$types"`, and names, for each
#' unregistered type, its namespace and the installed packages that declare
#' it (`Config/R8/namespace`, or the package name for a package that imports
#' R8).
#'
#' @param json Character: The JSON document.
#'
#' @return Does not return; signals `r8_unknown_type_error`.
#'
#' @keywords internal
#' @noRd
unknown_type_abort <- function(json) {
  doc <- r8_json_parse(paste(json, collapse = "\n"))
  named <- unique(c(
    if (is.character(doc[["$type"]])) doc[["$type"]],
    names(doc[["$types"]])
  ))
  missing <- named[!vapply(named, r8_is_registered, logical(1))]
  if (length(missing) == 0L) {
    return(invisible(NULL))
  }
  namespaces <- unique(sub("::.*$", "", missing))
  providers <- r8_namespace_providers()
  lines <- vapply(
    namespaces,
    function(ns) {
      types <- missing[startsWith(missing, paste0(ns, "::"))]
      owner <- r8_namespace_owner(ns)
      pkgs <- providers[[ns]] %||% character()
      what <- paste0("`", types, "`", collapse = ", ")
      if (nzchar(owner)) {
        paste0(
          what,
          ": package '",
          owner,
          "' ",
          utils::packageVersion(owner),
          " is loaded and declares no such type."
        )
      } else if (length(pkgs) > 0L) {
        paste0(
          what,
          ": namespace `",
          ns,
          "` is declared by the installed ",
          if (length(pkgs) == 1L) "package " else "packages ",
          paste0("'", pkgs, "'", collapse = ", "),
          "; read with load = \"",
          pkgs[[1L]],
          "\"."
        )
      } else {
        paste0(what, ": no installed package declares namespace `", ns, "`.")
      }
    },
    ""
  )
  cond <- structure(
    class = c(
      "r8_unknown_type_error",
      "r8_value_error",
      "r8_error",
      "error",
      "condition"
    ),
    list(
      message = paste0(
        "The document names types that no loaded package declares:\n",
        paste0("- ", lines, collapse = "\n")
      ),
      call = NULL,
      namespace = namespaces,
      packages = providers[namespaces]
    )
  )
  stop(cond)
} # /R8::unknown_type_abort


# %% r8_namespace_providers ----
#' The installed packages that declare each R8 namespace
#'
#' Reads the `DESCRIPTION` of every installed package once per library path
#' set: a package declares the namespace of its `Config/R8/namespace` field,
#' or its own name when it imports or depends on R8.
#'
#' @return Named list: By namespace, the package names.
#'
#' @keywords internal
#' @noRd
r8_namespace_providers <- function() {
  key <- paste(.libPaths(), collapse = "\n")
  cached <- .r8_providers[[key]]
  if (!is.null(cached)) {
    return(cached)
  }
  out <- list()
  for (lib in .libPaths()) {
    for (pkg in list.files(lib)) {
      d <- file.path(lib, pkg, "DESCRIPTION")
      if (!file.exists(d)) {
        next
      }
      f <- tryCatch(
        read.dcf(
          d,
          fields = c("Package", "Config/R8/namespace", "Imports", "Depends")
        ),
        error = function(e) NULL
      )
      if (is.null(f)) {
        next
      }
      ns <- f[1L, "Config/R8/namespace"]
      # The package R8 by its name, not R8.io.
      uses_r8 <- any(grepl(
        "(^|[,[:space:]])R8([[:space:]]*\\(|[[:space:]]*,|[[:space:]]*$)",
        c(f[1L, "Imports"], f[1L, "Depends"])
      ))
      if (is.na(ns)) {
        if (!uses_r8) {
          next
        }
        ns <- f[1L, "Package"]
      }
      out[[ns]] <- unique(c(out[[ns]], f[1L, "Package"]))
    }
  }
  assign(key, out, envir = .r8_providers)
  out
} # /R8::r8_namespace_providers


# %% r8schema ----
#' The schema of a value, a type, or a typed function
#'
#' The R8 type object that states what `x` is. A type and a typed function are
#' their own schemas. A value of a struct or an enum has the schema of its type.
#' A table has a table type object of the columns it holds, [type_table()], with
#' each column's exact type, unit, and description, and the rules of its type:
#' the columns of a raven, extra columns, and units set by [r8set()] are in
#' it, which its type does not state. [new_table_type()] takes it as `like`,
#' which declares a table type of a table's columns; [r8to_json()] writes it in
#' R8's IR. [r8columns()] gives the same columns as a table, with the facts of
#' the value.
#'
#' @param x An R8 type, an R8 value, or a typed function of [new_function()].
#'
#' @return An R8 type object: `x` for a type or a typed function, the type of a
#'   struct or enum value, and an `r8_field_type` of a table.
#'
#' @examples
#' r8schema(r8to_raven(iris))
#' Iris <- new_table_type("Iris", like = r8schema(r8to_raven(iris)))
#' Iris
#' cat(r8to_json(r8schema(r8to_raven(head(iris, 2L)))))
#'
#' @export
r8schema <- function(x) {
  if (
    inherits(x, "r8_type") ||
      inherits(x, "r8_function") ||
      inherits(x, "r8_field_type")
  ) {
    return(x)
  }
  if (!is_value(x)) {
    if (inherits(x, "r8_value")) {
      r8_fail("value_without_identity", received = x)
    }
    refuse_argument("x", x, "schema")
  }
  require_current(x)
  if (inherits(x, "r8_table")) {
    return(r8_table_schema(x))
  }
  type_object(value_type(x))
} # /R8::r8schema


# %% r8to_json_schema ----
#' The JSON Schema of a type's values, or of a function's arguments
#'
#' Writes the JSON Schema (draft 2020-12) that the documents of a type
#' satisfy, for tools outside R8: each named type it reaches is in `$defs`,
#' and the root admits the document envelope. R8's facts that JSON Schema
#' cannot state, such as rules and units, are annotations under `x-r8`.
#'
#' For a typed function of [new_function()], the schema is that of the
#' arguments object of a document of a call ([r8call_from_json()]), which a
#' tool's input schema takes: one property per parameter, with its
#' description, and `additionalProperties: false`. A parameter without a
#' default is required, and one of type `type_option()` admits `null`. A default
#' written as a constant is `default`; a default written in R is optional,
#' annotated `x-r8.host_default` with its text, which the function evaluates
#' when it runs. The function's name, rules, and return type are annotations
#' under `x-r8`. A function with a parameter without a type, `...`, or a
#' parameter of type `host_class()` has no schema, and raises
#' `r8_type_error`, which names them.
#'
#' [r8schema()] gives the schema of a value or a type as R8's type object, and
#' [r8to_json()] writes that in R8's IR.
#'
#' @param x An R8 type object, or a typed function of [new_function()].
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param closed Logical: Write each `type_dyn()` field as the closed list of the
#'   implementors registered in the session, each with its tag value as a
#'   constant, and each `type_subtype()` field as the struct and its registered
#'   descendants, each with `"$type"` as a constant, in place of an object
#'   that names its type. The annotation `x-r8.closed` is then
#'   `"registered"`.
#'
#' @return Character: The schema as JSON text.
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' Point <- new_struct("Point", fields = list(x = type_double(), y = type_double()))
#' cat(r8to_json_schema(Point))
#' clip <- new_function(
#'   "clip",
#'   function(
#'     x = arg(type_vec(type_double()), description = "The values."),
#'     lo = arg(type_double(), 0, description = "The lower bound.")
#'   ) {
#'     pmax(x, lo)
#'   }
#' )
#' cat(r8to_json_schema(clip))
#' options(op)
#'
#' @export
r8to_json_schema <- function(x, ..., closed = FALSE) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  check_flag(closed, "closed")
  if (inherits(x, "r8_function")) {
    fs <- call_functions(list(x))
    return(r8_function_schema(names(fs), closed)[["schema"]])
  }
  if (!inherits(x, "r8_type")) {
    refuse_argument("x", x, "json_schema")
  }
  ensure_registered(x)
  r8_type_schema(attr(x, "r8_name"), closed)
} # /R8::r8to_json_schema


# %% type_object ----
#' The type object of a qualified name
#'
#' @param qname Character: The qualified type name.
#'
#' @return The type object, from the session's types or from a loaded
#'   namespace; an `r8_type_error` where neither holds it.
#'
#' @keywords internal
#' @noRd
type_object <- function(qname) {
  found <- get0(qname, envir = .r8_types, inherits = FALSE)
  if (!is.null(found)) {
    return(found)
  }
  for (ns in loadedNamespaces()) {
    env <- asNamespace(ns)
    for (n in ls(env, all.names = TRUE)) {
      obj <- get0(n, envir = env, inherits = FALSE)
      if (
        inherits(obj, "r8_type") &&
          identical(attr(obj, "r8_name", exact = TRUE), qname)
      ) {
        return(obj)
      }
    }
  }
  r8_fail("type_object_not_loaded", type_name = qname)
} # /R8::type_object
