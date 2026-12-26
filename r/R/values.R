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

# The native symbols of the C routines `get` and `fields`, which read fields and
# refuse a sensitive one, `expose`, which reads that, `set`, which replaces one, `set_cells`, which writes cells of a table, and
# `get_cells`, which reads a table's rows and columns; `exit`, which refuses a table with a
# sensitive column, and `sensitive`, which gives the positions of such fields and columns.
.r8_c_get <- NULL
.r8_c_fields <- NULL
.r8_c_expose <- NULL
.r8_c_exit <- NULL
.r8_c_sensitive <- NULL
.r8_c_set <- NULL
.r8_c_set_cells <- NULL
.r8_c_get_cells <- NULL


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
#' A value that a codec on which it depends has not checked, such as one that
#' `readRDS()` gave, is checked here, once.
#'
#' @param x An R8 value.
#'
#' @return `NULL`, invisibly; a value of another declaration raises
#'   `r8_other_declaration_error`, and one that a codec refuses the codec's
#'   refusal (`codec_state_build_failed`).
#'
#' @keywords internal
#' @noRd
require_current <- function(x) invisible(.Call(.r8_c_require, x))


# %% other_abort ----
#' Signal that a value is of another declaration, or that a codec refuses it
#'
#' Called by the C routine `require` for a value that is not known to be one to
#' use: `r8_value_other()` checks one that no codec has checked.
#'
#' @param x The value.
#' @param ... Not used.
#' @param trait_name,method Optional Character: The qualified name of the
#'   generic or the trait, and the method, of a dispatched call whose argument
#'   `x` is; `NULL` for a value that a call reads.
#'
#' @return `NULL` for a value that its codecs admit and for one whose type is
#'   not registered; otherwise does not return: signals `declaration_changed` for
#'   a value that a call reads, `declaration_changed_dispatch` for an argument of
#'   a dispatched call, and the refusal of a codec for either, which names the
#'   generic and the method of a dispatched call.
#'
#' @keywords internal
#' @noRd
other_abort <- function(x, ..., trait_name = NULL, method = NULL) {
  other <- r8_value_other(x, trait_name = trait_name, method = method)
  if (is.null(other)) {
    return(invisible(NULL))
  }
  if (!is.null(other[["record"]])) {
    r8_raise(other[["record"]])
  }
  if (is.null(trait_name)) {
    r8_fail(
      "declaration_changed",
      subject = if (inherits(x, "r8_table")) "table" else "value",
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
#'   site = field(type_character(na = TRUE), default = NA)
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
    FALSE, # convert_zones
    FALSE, # remove_attributes
    FALSE # drop_members
  )
  on.exit(.Call(.r8_c_leave, mode), add = TRUE)
  res <- r8_update_value(x, verbosity >= 2L)
  if (!is.null(res[["record"]])) {
    r8_raise(res[["record"]])
  }
  unwrap(res[["refused"]])
  if (!is.null(res[["message"]])) {
    r8_fail("update_refused", message = res[["message"]])
  }
  if (!is.null(res[["errors"]])) {
    value_abort(
      res[["errors"]],
      res[["of"]],
      attempt = "update",
      units = res[["units"]],
      descriptions = res[["descriptions"]]
    )
  }
  # The changes first: R code that hears a message may call R8.
  .Call(.r8_c_inform, verbosity)
  if (!is.null(res[["differences"]])) {
    message(r8_condition(res[["differences"]]))
  }
  res[["value"]]
} # /R8::r8update


# %% refuse_non_value ----
#' Signal that an argument is not an R8 value
#'
#' @param x The argument, `x` of the caller.
#' @param expected Character: The kind of value that the caller takes, as
#'   `refuse_argument()` takes it.
#'
#' @return Does not return; signals `r8_type_error`.
#'
#' @keywords internal
#' @noRd
refuse_non_value <- function(x, expected = "value") {
  if (inherits(x, "r8_value")) {
    r8_fail("value_without_identity", received = x)
  }
  refuse_argument("x", x, expected)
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
#' @param column Optional character: The column whose entry of `arg`, a list by
#'   column, `x` is; the message names the entry, such as `` `types$age` ``.
#'
#' @return Does not return; signals the error of the code `not_<expected>`, of
#'   the kind of what the function takes.
#'
#' @keywords internal
#' @noRd
refuse_argument <- function(arg, x, expected, column = NULL) {
  r8_raise(r8_argument_refusal(arg, x, expected, column))
} # /R8::refuse_argument

# %% argument_value ----
#' Check an argument that holds one value against its declared type
#'
#' The core's validator checks `x` against the declared type of the key `key`
#' (`r8_argument_value()`), as it checks a typed function's parameter; a value
#' that the type does not take is refused with the record of a call's
#' arguments, with the suggestions of the site that the binding finds for the
#' key and the core words. A caller passes here a value that its own test refused.
#'
#' @param x The argument.
#' @param arg Character: The argument's name.
#' @param key Character or `r8_field_type`: The key of its type
#'   (`rtemis_r8::arguments`), such as `"flag"`, or the type.
#' @param facts Optional list: The facts of the key's suggestions: `of`, the
#'   parameter that takes the table, for `"column_names"`.
#'
#' @return `x` in its stored form, where the type takes it; otherwise signals
#'   `value_problems_argument`.
#'
#' @keywords internal
#' @noRd
argument_value <- function(x, arg, key, facts = NULL) {
  res <- r8_argument_value(x, arg, key, facts)
  if (!inherits(res, "r8_problems")) {
    return(res)
  }
  refuse_argument_problems(arg, res)
} # /R8::argument_value


# %% refuse_argument_problems ----
#' Refuse an argument whose value is not of its declared type
#'
#' @param arg Character: The argument's name.
#' @param res The problems, of class `r8_problems`, which hold the suggestions
#'   of the site, as `r8_argument_value()` gives them.
#'
#' @return Does not return; signals `value_problems_argument`.
#'
#' @keywords internal
#' @noRd
refuse_argument_problems <- function(arg, res) {
  # The type is R8's own: the hints of the inputs, which change a declared
  # type, do not apply.
  value_abort(
    res[["errors"]],
    key = "value_problems_argument",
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
    res[["errors"]],
    key = "value_problems_option",
    input_hints = FALSE
  )
} # /R8::option_value


# %% argument_rules ----
#' Check a function's arguments against the rules over them
#'
#' The core checks the arguments `values` against the rules that the function
#' declares over its arguments (`r8_argument_rules()`), as a typed function's
#' rules over its parameters; a rule that they break is refused with the record
#' of a call's arguments, with the suggestions that the binding finds for the
#' rule and the core words. A caller passes arguments that its own test refused.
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
      res[["errors"]],
      key = "value_problems_argument"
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
.argument_value <- function(x, arg, type, ...) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  argument_value(x, arg, type)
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
#' type `R8::Diagnostic`, which holds the record member for member, so that
#' `r8to_json(r8diagnostic(cnd))` is the record that the shell and an agent
#' read: `code`; `kind` and `severity`; `function_name`, the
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


# %% the types of a record ----
# The types of a record, which `.onLoad()` binds (`bind_own_types()`).
type_diagnostic <- NULL
type_diagnostic_received <- NULL
type_diagnostic_suggestion <- NULL
type_diagnostic_cause <- NULL
type_diagnostic_problems <- NULL


# %% value_abort ----
#' Signal a value's problems
#'
#' The binding words the record (`value_problems()` in
#' `r/src/rust/src/errors.rs`): the suggestions that each problem's code or
#' the object given decides, which the core words from the facts of the
#' objects given and the context of the call
#' (`rtemis_r8::diagnostic::given`), the rules that invalid fields kept from
#' running, and the closings that the problems decide.
#'
#' @param errors The problems, of class `r8_value_errors`, as the binding
#'   gives them (`value_errors()` in `r/src/rust/src/value_errors.rs`), which R
#'   passes unread.
#' @param label Optional character: What the headline names: the value, the
#'   file, or the function of a result. A value without one is named by
#'   `type_name` and `variant`; the arguments of a call and options take none.
#' @param attempt Optional character \{"read", "write", "update",
#'   "resolve"\}: The operation that failed, which opens the headline of a
#'   value or a file; `NULL` for a check (`Attempt` in
#'   `rust/crates/rtemis-r8/src/diagnostic/problems/record.rs`).
#' @param inputs Optional named list: The R objects given for the fields,
#'   whose conversions the hints suggest; or the frame of a typed call, from
#'   which the binding reads the arguments that hold a problem, every other
#'   argument left unforced, and whose argument of the wrong kind of object,
#'   refused at its root as no R8 table, the record names by its class and
#'   size.
#' @param table Logical: Whether `inputs` are the columns of a table.
#' @param assign_op Optional character: The operator of the assignment that
#'   caused the problems, `"$"`, `"[["`, or `"["`, or the function, such as
#'   `"r8set"`.
#' @param assign_names Optional character: The names that the assignment
#'   replaces.
#' @param type_name Optional character: The qualified type, whose rules a
#'   line reports as not evaluated when fields are invalid.
#' @param variant Character: The enum variant, or `""`.
#' @param tuple Optional character: The types of the impl whose method gave a
#'   result, by position; `NULL` for the trait's default implementation and
#'   for the result of a function.
#' @param trait_default Logical: Whether the trait's default implementation of
#'   a method gave the result.
#' @param key Character: The key of the error: `"value_problems"` for a value,
#'   `"value_problems_argument"` for the arguments of a call,
#'   `"value_problems_option"` for options, and `"value_problems_result"` for a
#'   result.
#' @param flags Optional character \{"raven", "calc"\}: Where a table's extra
#'   columns of doubles took a type that refuses non-finite values, which a
#'   closing admits: `r8to_raven(x, types = )` or `calc(type = )`.
#' @param column,column_of Optional character: The column that an assignment
#'   replaces, and the type of its table, whose declared column a closing
#'   names.
#' @param fun Optional character: The qualified name of the function that
#'   refused, the condition's `function`.
#' @param input_hints Logical: Whether the problems take the suggestions that
#'   change the object given or its declared type; an
#'   argument or an option of R8's own functions, whose type the user does not
#'   declare, takes none.
#' @param conform Logical: Whether `r8conform()` gave the fields, whose
#'   permission arguments the suggestions name.
#' @param converts_zones Optional character: The qualified name of the function
#'   of the call where it takes `convert_zones`, which the suggestions name.
#' @param own_type Logical: Whether the type is that of an argument of R8's own
#'   functions, which the user does not declare: the suggestions that change
#'   the type are left out.
#' @param hide_values Logical: Whether the content of every value found is
#'   hidden, as `options(r8.show_values = FALSE)` hides it.
#' @param units,descriptions Character: The columns that the type does not
#'   declare whose unit or description a data frame of the columns does not hold.
#'
#' @return Does not return; signals the error of `key`, whose field `problems`
#'   holds the data frame of the problems.
#'
#' @keywords internal
#' @noRd
value_abort <- function(
  errors,
  label = NULL,
  attempt = NULL,
  inputs = NULL,
  table = FALSE,
  assign_op = NULL,
  assign_names = NULL,
  type_name = NULL,
  variant = "",
  tuple = NULL,
  trait_default = FALSE,
  key = "value_problems",
  flags = NULL,
  column = NULL,
  column_of = NULL,
  fun = NULL,
  input_hints = TRUE,
  conform = FALSE,
  own_type = FALSE,
  converts_zones = NULL,
  hide_values = FALSE,
  units = character(),
  descriptions = character()
) {
  facts <- list(
    attempt = attempt,
    label = label,
    assign_op = assign_op,
    assign_names = assign_names,
    trait_default = trait_default,
    errors = errors,
    inputs = inputs,
    hide_values = hide_values || isFALSE(getOption("r8.show_values")),
    input_hints = input_hints,
    table = table,
    conform = conform,
    own_type = own_type,
    converts_zones = converts_zones,
    units = units,
    descriptions = descriptions,
    type_name = type_name,
    variant = variant,
    flags = flags,
    column = column,
    column_of = column_of,
    `function` = fun
  )
  # The fact is present only for an impl's method.
  facts[["tuple"]] <- tuple
  r8_raise(r8_message(key, facts, "error"))
} # /R8::value_abort


# %% r8_construct ----
#' Construct a value
#'
#' @param type_name Character: The qualified type name.
#' @param fields Named list: The fields.
#' @param variant Character: The enum variant, or `""` for a struct.
#'
#' @return An R8 value; the refusal of a Rust-stored type's codec is raised
#'   as `compiled_error` of the codec's code.
#'
#' @keywords internal
#' @noRd
r8_construct <- function(type_name, fields, variant = "", verbosity = 1L) {
  res <- unwrap(r8_new_value(fields, type_name, variant))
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
#' @param hide_values Logical: As `value_abort()` takes it.
#' @param label,attempt Optional character: As `value_abort()` takes them.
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
  conform = FALSE,
  hide_values = FALSE,
  label = NULL,
  attempt = NULL,
  converts_zones = NULL
) {
  value_abort(
    res[["errors"]],
    label = label,
    attempt = attempt,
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
    conform = conform,
    converts_zones = converts_zones,
    hide_values = hide_values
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
#' from the same frame, whose promises are already forced. A type without a
#' record is one of a package that did not register it, which is refused as
#' `unknown_type`; any other problem raises the construction error.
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
  if (r8_own_type_unknown(res[["errors"]])) {
    require_registered(fn, qname)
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
  # The arguments given, for hints, or NULL where one is a missing argument
  # passed through, which the C routine marks from R 4.6 (`r8_passed_through`):
  # R8 forces no such promise, which mget() would force, so that a promise that
  # failed is not evaluated again.
  inputs <- if (isTRUE(attr(res, "r8_passed_through"))) {
    NULL
  } else {
    tryCatch(
      mget(names(formals(fn)), envir = env, ifnotfound = list(NULL)),
      error = function(e) NULL
    )
  }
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
#' @param dimnames Optional List: The names of the rows and of the columns,
#'   each a character vector or `NULL`; `NULL` for a matrix without names.
#'
#' @return A `dgCMatrix`.
#'
#' @keywords internal
#' @noRd
new_dgc <- function(i, p, x, dim, dimnames = NULL) {
  if (!requireNamespace("Matrix", quietly = TRUE)) {
    r8_fail("package_not_installed", package = "Matrix", received = "Matrix")
  }
  methods::new(
    "dgCMatrix",
    i = i,
    p = p,
    x = x,
    Dim = dim,
    Dimnames = dimnames %||% list(NULL, NULL)
  )
} # /R8::new_dgc


# %% $.r8_value ----
#' Fields of an R8 value
#'
#' `x$name` and `x[["name"]]` read a field by its exact name, and
#' `x[c("a", "b")]` several, as a plain named list; an unknown name is an
#' error. `as.list(x)` gives every field as a plain named list, in declaration
#' order and with `NULL` for an absent field, so that `lapply()`, `vapply()`,
#' and `Filter()` take a value. `with(x, expr)` evaluates `expr` over the fields.
#'
#' `x$name <- v` and `x[["name"]] <- v` return a new value, validated; `x` is
#' unchanged. `x[c("a", "b")] <- list(v, w)` replaces several fields: each is
#' validated, then the rules that read any of them run once, on the new value,
#' so a rule between the fields holds for the result and not for each step.
#' The list has one element per name, and its own names, when it has them, are
#' the fields'.
#'
#' @section Sensitive fields:
#' A field declared with `sensitive = TRUE` ([field()]) is read by [r8expose()]
#' alone. `x$token`, `x[["token"]]`, and `x["token"]` refuse it, and `as.list(x)`,
#' `with(x, expr)`, `as.character(x)`, and `paste(x)` refuse a value that has one
#' (`field_sensitive`). A write takes it: `x$token <- v`. A field that holds
#' another value gives it, and that value refuses its own sensitive fields.
#'
#' The mark guards against showing the content by accident, and not against a person
#' who means to read it. The refusals are methods of the class of `x`: a function of R that reads the
#' list under a value, such as `unclass()`, `do.call()`, `eval()`, `list2env()`,
#' `as.numeric()`, `rapply()`, and `dput()`, gives the content, and so does
#' compiled code.
#'
#' A sensitive column of a table ([column()]) is refused in the same way:
#' `x$crp` and `x[["crp"]]` refuse the column (`column_sensitive`), and
#' `as.list(x)` and `with(x, expr)` refuse the table (`columns_sensitive`).
#' `x[, "crp"]` gives a table of the column, which keeps the mark.
#' `r8set(x, sensitive = c(crp = FALSE))` removes the mark from a column that no
#' type declares, and from a declared one after [r8to_raven()].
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
#' @param data An R8 value.
#' @param expr Expression: Code over the fields of `data`.
#' @param ... Not used.
#'
#' @return The field's value, a named list of fields, the value of `expr`, one
#'   string for each field, or the new R8 value.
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
      # Inline in place of unwrap(), whose call adds 6 to 9% to `[[`.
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
  .Call(.r8_c_exit, x, "list")
  .Call(.r8_c_fields, x, NULL)
} # /R8::as.list.r8_value


# %% with.r8_value ----
#' @rdname r8_value_fields
#' @export
with.r8_value <- function(data, expr, ...) {
  eval(substitute(expr), as.list(data), enclos = parent.frame())
} # /R8::with.r8_value


# %% as.character.r8_value ----
#' @rdname r8_value_fields
#' @export
as.character.r8_value <- function(x, ...) {
  as.character(as.list(x), ...)
} # /R8::as.character.r8_value


# %% r8expose ----
#' Read a sensitive field
#'
#' Gives the content of a field declared with `sensitive = TRUE` ([field()]),
#' which `x$name` and the other reads of a value refuse
#' ([`$`][r8_value_fields]). The content is a plain R object: a print, a message,
#' and a file show it as any other.
#'
#' The call takes a sensitive field alone, so a search of the code for
#' `r8expose` finds each place that reads one. The name of another field is
#' refused with the read to write in its place (`field_not_sensitive`).
#'
#' @param x A value of an R8 struct or of a variant of an enum.
#' @param name Character: The name of a sensitive field.
#'
#' @return The field's value, `NULL` for an absent one.
#'
#' @seealso [field()], which marks a field `sensitive`.
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' Login <- new_struct("Login", fields = list(
#'   user = type_character(),
#'   token = field(type_character(), sensitive = TRUE)
#' ))
#' x <- Login(user = "ana", token = "abc")
#' x
#' try(x$token)
#' nchar(r8expose(x, "token"))
#' options(op)
#'
#' @export
r8expose <- function(x, name) {
  if (!is_value(x)) {
    refuse_non_value(x, "struct_value")
  }
  if (inherits(x, "r8_table")) {
    refuse_argument("x", x, "struct_value")
  }
  if (!is.character(name) || length(name) != 1L || is.na(name)) {
    name <- argument_value(name, "name", "string")
  }
  at <- unwrap(r8_exposed_field(x, name))
  if (is.null(at)) {
    other_abort(x)
  }
  .Call(.r8_c_expose, x, at)
} # /R8::r8expose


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
  # Inline in place of unwrap(), whose call adds 5 to 7% to a write of fields.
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


# %% refuse_field ----
#' Signal why the replacement of a field is refused
#'
#' @param x The object of the assignment.
#' @param name Character: The field name.
#' @param value The new field value.
#' @param op Character \{"$", "[["\}: The operator of the assignment, which
#'   its refusal writes: `x$n <- value` or `x[["n"]] <- value`.
#' @param res The result of `r8_set_field()` for `x`, other than a value:
#'   `NULL` for a name that is not a field, an `r8_refused`, or the
#'   `r8_problems` of the new value; unread where `x` is not an R8 value.
#'
#' @return Does not return; signals `r8_value_error`.
#'
#' @keywords internal
#' @noRd
refuse_field <- function(x, name, value, op, res) {
  if (!is_value(x)) {
    r8_fail("value_without_identity", received = x)
  }
  if (is.null(res)) {
    unknown_field_abort(x, name)
  }
  unwrap(res)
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
} # /R8::refuse_field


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
    not_by_name(x, fields, NULL, "[", " <- value")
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
    refuse_attr(what)
  }
}

# The refusal of the function `what`, with the facts `...` of its call.
refuse_attr <- function(what, ...) {
  r8_fail("attr_set_of_value", what = what, ...)
}

# The refusal of the names `to` of the fields or the columns of `x`, given to
# the function `what`.
refuse_names <- function(x, to, what) {
  refuse_attr(
    what,
    table = if (inherits(x, "r8_table")) value_type(x),
    from = names(x),
    to = as.character(to)
  )
}

#' Guards on R8 values
#'
#' `names<-`, `dimnames<-`, `length<-`, `dim<-`, and `levels<-` would change a
#' value without validation, so they abort; `[[` and `[` with a number abort, as
#' fields are read by name. The error of `names(x) <-` and `colnames(x) <-` of a
#' table gives the call of [r8rename()] that renames the columns.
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
#' @examples
#' op <- options(r8.namespace = "demo")
#' Point <- new_struct("Point", fields = list(x = type_double(), y = type_double()))
#' p <- Point(x = 1, y = 2)
#' try(p[[1]])
#' try(names(p) <- c("a", "b"))
#' try(c(p, p))
#' as.list(p)
#' options(op)
#'
#' @name r8_value_guards
#' @export
`names<-.r8_value` <- function(x, value) {
  refuse_names(x, value, "names")
}

#' @rdname r8_value_guards
#' @export
`dimnames<-.r8_value` <- function(x, value) {
  to <- if (is.list(value) && length(value) == 2L) value[[2L]]
  # `colnames<-` and `rownames<-` of base R call `dimnames<-`, whose own frame
  # may stand between theirs and this one.
  what <- "dimnames"
  for (k in seq_len(min(2L, sys.nframe() - 1L))) {
    above <- sys.function(-k)
    if (identical(above, base::`colnames<-`)) {
      what <- "colnames"
    } else if (identical(above, base::`rownames<-`)) {
      what <- "rownames"
    }
  }
  refuse_names(x, to, what)
}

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
    value_abort(res[["errors"]], value_type(x))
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
#' @param sensitive Character \{"refuse", "write"\}: `"refuse"` refuses a value with
#'   a field declared with `sensitive = TRUE`, in `x` or in a value that
#'   it holds (`json_field_sensitive`), since the text shows its content. `"write"`
#'   writes the content. A table with a sensitive column is refused under both
#'   (`json_columns_sensitive`). Applies to a value.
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
r8to_json <- function(x, ..., declarations = FALSE, sensitive = "refuse") {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  check_flag(declarations, "declarations")
  writes <- writes_sensitive(sensitive)
  if (inherits(x, "r8_function")) {
    return(r8_function_document(names(call_functions(list(x)))))
  }
  if (inherits(x, "r8_type")) {
    ensure_registered(x)
    return(unwrap(r8_type_document(attr(x, "r8_name", exact = TRUE))))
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
  res <- unwrap(r8_value_to_document(x, declarations, writes))
  if (!is.null(res[["errors"]])) {
    value_abort(res[["errors"]], value_type(x), attempt = "write")
  }
  res[["json"]]
} # /R8::r8to_json


# %% writes_sensitive ----
#' Whether a document holds the content of sensitive fields
#'
#' @param sensitive Character \{"refuse", "write"\}: The argument `sensitive` of
#'   `r8to_json()` and `r8call_to_json()`.
#'
#' @return Logical; another value raises `r8_argument_error`.
#'
#' @keywords internal
#' @noRd
writes_sensitive <- function(sensitive) {
  if (!identical(sensitive, "refuse") && !identical(sensitive, "write")) {
    sensitive <- argument_value(sensitive, "sensitive", "json_sensitive")
  }
  identical(sensitive, "write")
} # /R8::writes_sensitive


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
#'   raises `r8_error_document_types_unregistered`, an `r8_value_error`, which
#'   names each namespace and the installed packages that declare it.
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
  unwrap(res[["refused"]])
  if (!is.null(res[["errors"]])) {
    if (length(res[["unregistered"]]) > 0L) {
      unknown_types_fail(res[["unregistered"]], res[["namespaces"]])
    }
    value_abort(res[["errors"]], attr(type, "r8_name"), attempt = "read")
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


# %% unknown_types_fail ----
#' Refuse a document that names unregistered types
#'
#' Gives the core the facts of each namespace of `types` that R holds: its
#' loaded owner and the owner's version, and the installed packages that
#' declare it (`Config/R8/namespace`, or the package name for a package that
#' imports R8). The core words the refusal `document_types_unregistered`.
#'
#' @param types Character: The qualified names of the unregistered types.
#' @param namespaces Character: Their namespaces, each once, in the order of
#'   `types`, as the core reads them.
#'
#' @return Does not return; raises `r8_error_document_types_unregistered`, an
#'   `r8_value_error`.
#'
#' @keywords internal
#' @noRd
unknown_types_fail <- function(types, namespaces) {
  owners <- vapply(namespaces, r8_namespace_owner, "", USE.NAMES = FALSE)
  versions <- vapply(
    owners,
    function(o) if (nzchar(o)) as.character(utils::packageVersion(o)) else "",
    "",
    USE.NAMES = FALSE
  )
  providers <- r8_namespace_providers()[namespaces]
  r8_fail(
    "document_types_unregistered",
    types = types,
    namespaces = namespaces,
    owners = owners,
    owner_versions = versions,
    provider_namespaces = rep(namespaces, lengths(providers)),
    providers = as.character(unlist(providers, use.names = FALSE)),
    data = list(namespace = namespaces, packages = providers)
  )
} # /R8::unknown_types_fail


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
      # The package R8 by its whole name, not a longer name such as R8.shiny.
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


# %% unregistered_package ----
#' The loaded package that declares a type and did not register it
#'
#' A package holds the declarations of its installation in the table that
#' `r8register()` reads when it loads (`record_declaration()`).
#'
#' @param qname Character: The qualified type name.
#'
#' @return Character: The package, or `NULL` where a package owns the type's
#'   namespace or no loaded package declares the type.
#'
#' @keywords internal
#' @noRd
unregistered_package <- function(qname) {
  declares <- function(pkg) {
    entries <- asNamespace(pkg)[[".__r8__"]][["entries"]]
    any(vapply(entries, function(e) identical(e[["name"]], qname), NA))
  }
  if (!nzchar(r8_namespace_owner(sub("::.*$", "", qname)))) {
    Find(declares, loadedNamespaces())
  }
} # /R8::unregistered_package


# %% r8schema ----
#' The schema of a value, a type, or a typed function
#'
#' The R8 type object that states what `x` is. A type and a typed function are
#' their own schemas. A value of a struct or an enum has the schema of its type.
#' A table has a table type object of the columns it holds, [type_table()], with
#' each column's exact type, unit, and description, whether it is sensitive, and
#' the rules of its type: the columns of a raven, extra columns, and the units
#' and the marks `sensitive` set by [r8set()] are in it, which its type does not
#' state. [new_table_type()] takes it as `like`,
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
#' For a typed function of [new_function()], the schema is that of the arguments
#' object of a document of a call ([r8call_from_json()]), which a tool's input
#' schema takes: one property per parameter, with its description, and
#' `additionalProperties: false`. A parameter without a default is required, and
#' one that admits an absent value admits `null`. A default written as a
#' constant is `default`; a default written in R is optional, annotated
#' `x-r8.host_default` with its text, which the function evaluates when it runs.
#' The function's name, rules, return type, and guarantees are annotations
#' under `x-r8`. A function with a parameter without a type, `...`, or a
#' parameter of type `host_class()` has no schema, and raises `r8_type_error`,
#' which names them.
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
#' A type that this session declared is in the session's types. A type of an
#' installed package is a binding of the package that owns the type's
#' namespace, which the registry records (`bound_type()`); no other package is
#' searched, and none is loaded.
#'
#' @param qname Character: The qualified type name.
#'
#' @return The type object; signals `type_object_not_loaded` where neither the
#'   session's types nor the loaded package that owns the namespace holds it.
#'
#' @keywords internal
#' @noRd
type_object <- function(qname) {
  found <- get0(qname, envir = .r8_types, inherits = FALSE)
  if (is.null(found)) {
    owner <- r8_namespace_owner(sub("::.*$", "", qname))
    if (nzchar(owner) && isNamespaceLoaded(owner)) {
      found <- bound_type(qname, asNamespace(owner))
    }
  }
  found %||% r8_fail("type_object_not_loaded", type_name = qname)
} # /R8::type_object


# %% bound_type ----
#' The type object of a qualified name among the bindings of an environment
#'
#' Reads the binding of the type's own name first, and the others only where
#' that one holds something else, since a read loads an installed package's
#' object from disk. An active binding is skipped: a read would run its
#' function.
#'
#' @param qname Character: The qualified type name.
#' @param env Environment: The bindings.
#'
#' @return The type object, or `NULL` where no binding holds it.
#'
#' @keywords internal
#' @noRd
bound_type <- function(qname, env) {
  holds <- function(name) {
    !bindingIsActive(name, env) &&
      inherits(obj <- env[[name]], "r8_type") &&
      identical(attr(obj, "r8_name", exact = TRUE), qname)
  }
  own <- sub("^.*::", "", qname)
  if (exists(own, envir = env, inherits = FALSE) && holds(own)) {
    return(env[[own]])
  }
  name <- Find(holds, ls(env, all.names = TRUE, sorted = FALSE))
  if (!is.null(name)) env[[name]]
} # /R8::bound_type
