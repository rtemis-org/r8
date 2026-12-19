# declare.R
# ::R8::
# 2026- EDG rtemis.org

# Declared types, by qualified name, for this session. The registry of
# declarations lives in R8's shared object; this environment holds the R
# type objects that refer to it.
.r8_types <- new.env(parent = emptyenv())

# Each enum's variants, by qualified name: a unit variant's value and a
# struct or newtype variant's constructor, built on first access and cleared
# whenever a declaration changes the registry (`clear_variants()`).
.r8_variants <- new.env(parent = emptyenv())

# The registered codecs of Rust-stored types: qualified name to the package
# whose exports carry the codec.
.r8_codecs <- new.env(parent = emptyenv())


# %% field ----
#' Declare a field
#'
#' The facts of one field of a struct, a struct variant, or a table. A bare
#' field type is the short form of `field(type)`.
#'
#' @param type An `r8_field_type` or an R8 type: The field's type.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param default Optional: The default value, used when the field is absent.
#' @param description Character: What the field holds.
#' @param sensitive Logical: Mask the value in printing, events, errors, and
#'   differences.
#' @param unit Optional Character: A unit code, by convention UCUM, such as
#'   `"mg"`; `NULL` for no unit.
#' @param compute Optional `r8_calc`: For a field of type `type_option()`, its
#'   value as an expression over the other fields, a [calc()], which
#'   `r8resolve()` fills.
#' @param context Logical: For a field of type `type_option()`, `r8resolve(x,
#'   context)` fills the value from `context`. At most one of `compute` and
#'   `context` is given.
#' @param extensions Optional named list: Namespaced extensions, such as
#'   `list("rtemis:tunable" = TRUE)`, which R8 stores and does not interpret.
#'   Each value is a value of [type_semi_structured()]: `NULL`, a length-one
#'   logical, integer, double, or character vector without `NA`, or a list of
#'   such values with or without names; an integer stays an integer and a double
#'   a double.
#'
#' @return An `r8_field`.
#'
#' @examples
#' field(type_double(exclusive_min = 0), default = 1, description = "Cost.")
#' field(type_option(type_double()), compute = calc(dose_mg / 1000))
#' field(type_option(type_integer(min = 1L)), context = TRUE)
#'
#' @export
field <- function(
  type,
  ...,
  default = NULL,
  description = "",
  sensitive = FALSE,
  unit = NULL,
  compute = NULL,
  context = FALSE,
  extensions = NULL
) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  type_result(r8_field(
    type,
    default,
    !missing(default),
    description,
    sensitive,
    unit,
    calc_call(substitute(compute), parent.frame(), "compute"),
    context,
    extensions
  ))
} # /R8::field


# %% calc_call ----
#' The expression of a calc() argument
#'
#' @param e The unevaluated argument.
#' @param env Environment: Where the function that takes it is called.
#' @param arg Character: The argument's name, for the message.
#'
#' @return The R expression that the `calc()` value holds, or `NULL`.
#'
#' @keywords internal
#' @noRd
calc_call <- function(e, env, arg) {
  if (is.null(e)) {
    return(NULL)
  }
  given <- NULL
  if (is.call(e) && is_rule_fn(e[[1L]], "calc")) {
    given <- eval(e, env)
  } else if (is.name(e)) {
    given <- tryCatch(eval(e, env), error = function(cnd) NULL)
  }
  if (!inherits(given, "r8_calc")) {
    r8_fail(
      "argument_not_calc",
      arg = arg,
      expr = paste(deparse(e), collapse = " ")
    )
  }
  unclass(given)[["call"]]
} # /R8::calc_call


# %% column ----
#' Declare a table column
#'
#' The facts of one column of [type_table()]: those of a field, and whether
#' the column's values are distinct and whether every table holds it. A
#' column that may be absent differs from a present column with missing
#' cells, which is `type_option()`. A bare field type or a [field()] is the short
#' form of a column that is required and not unique.
#'
#' @param type An `r8_field_type`: The column's type, a scalar, a factor, or
#'   `type_option()` of one.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param default Optional: The default value.
#' @param description Character: What the column holds.
#' @param sensitive Logical: Mask the values in printing, events, errors,
#'   and differences.
#' @param unit Optional Character: A unit code, by convention UCUM, such as
#'   `"mg"`; `NULL` for no unit.
#' @param unique Logical: The column's values are distinct.
#' @param required Logical: Every table holds the column.
#' @param extensions Optional named list: Namespaced extensions, which R8
#'   stores and does not interpret. Each value is a value of
#'   [type_semi_structured()]: `NULL`, a length-one logical, integer, double, or
#'   character vector without `NA`, or a list of such values with or without
#'   names; an integer stays an integer and a double a double.
#'
#' @return An `r8_column`.
#'
#' @examples
#' type_table(columns = list(
#'   id = column(type_character(), unique = TRUE),
#'   note = column(type_option(type_character()), required = FALSE)
#' ))
#'
#' @export
column <- function(
  type,
  ...,
  default = NULL,
  description = "",
  sensitive = FALSE,
  unit = NULL,
  unique = FALSE,
  required = TRUE,
  extensions = NULL
) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  f <- type_result(r8_field(
    type,
    default,
    !missing(default),
    description,
    sensitive,
    unit,
    NULL,
    FALSE,
    extensions
  ))
  structure(
    c(
      unclass(f),
      list(
        unique = check_flag(unique, "unique"),
        required = check_flag(required, "required")
      )
    ),
    class = c("r8_column", "r8_field")
  )
} # /R8::column


# %% result_columns ----
#' Columns of a table type of R8's own results
#'
#' Declares every column of `columns` optional, so that a selection of any of
#' them keeps the type of R8's result, such as `R8::Columns` or
#' `R8::ReportRules`, and signals no `type_changed`.
#'
#' @param columns List: Field types and `column()` declarations, named by column.
#'
#' @return The list of `r8_column` declarations, each with `required = FALSE`.
#'
#' @keywords internal
#' @noRd
result_columns <- function(columns) {
  lapply(columns, function(c) {
    if (!inherits(c, "r8_column")) {
      c <- column(c)
    }
    c[["required"]] <- FALSE
    c
  })
} # /R8::result_columns


# %% json_ir ----
#' IR as JSON text
#'
#' Declaration vocabulary, without the `r8_` prefix of operations on values:
#' JSON text that a declaration carries into its IR as written: a rule's
#' `invariant` or `when` as JSONLogic, or a field's `default` as the value's
#' JSON form. It holds what the R forms do not express, such as an `and` of
#' three operands, and a default that is an enum variant with fields, a
#' struct, or a number that a double does not hold exactly. `r8document_rust()`
#' writes it where a Rust declaration has no R form. The text is R8's JSON
#' form: where no declared type decides a number's kind, as in a rule, a plain
#' number is a double and `{"$integer": n}` an integer. A rule reads its text
#' as a rule of an IR document, each operation's operands an array, and
#' `rule()` refuses another form with the code of the document's rule, such
#' as `rule_operands_form`.
#'
#' @param text Character: One JSON text.
#'
#' @return An `r8_json_ir`: the text, of that class.
#'
#' @examples
#' rule(json_ir('{"and": [{">": [{"val": ["cost"]}, 0]},
#'   {"<=": [{"val": ["cost"]}, 100]}, {"!==": [{"val": ["name"]}, ""]}]}'),
#'   description = "cost is in (0, 100] and name is not empty.", id = "COST_RANGE")
#' field(type_double(), default = json_ir("0.5"))
#'
#' @export
json_ir <- function(text) {
  # spec: R8/cleanup#the-json-form-of-a-number-without-a-declared-type
  problem <- r8_json_ir_problem(text)
  if (!is.null(problem)) {
    r8_raise(problem[["record"]])
  }
  structure(text, class = "r8_json_ir")
} # /R8::json_ir


# %% int64 ----
#' An integer beyond R's range
#'
#' Declaration vocabulary, without the `r8_` prefix of operations on values:
#' an integer of more than 2^53 in magnitude, which neither an R integer nor a
#' double holds exactly, given as its decimal digits, for a default. R8 writes
#' such an integer of a declaration in this form. A rule's integers are R's,
#' from -2147483647 to 2147483647: `int64()` in a rule reads as the integer
#' within them, and `rule()` refuses one beyond them as `rule_number`.
#'
#' @param text Character: The decimal digits of one integer of 64 bits, with
#'   an optional leading `-`.
#'
#' @return An `r8_int64`: the text, of that class.
#'
#' @examples
#' int64("9007199254740993")
#'
#' @export
int64 <- function(text) {
  problem <- r8_int64_problem(text)
  if (!is.null(problem)) {
    r8_raise(problem[["record"]])
  }
  structure(text, class = "r8_int64")
} # /R8::int64


# %% print.r8_int64 ----
#' Print an integer beyond R's range
#'
#' @param x An `r8_int64`.
#' @param ... Passed to `print()` of the text: `output_type` and `theme`.
#'
#' @return `x`, invisibly.
#'
#' @export
print.r8_int64 <- function(x, ...) {
  print(new_r8_text(r8_literal_text("int64", unclass(x))), ...)
  invisible(x)
} # /R8::print.r8_int64


# %% print.r8_json_ir ----
#' Print IR as JSON text
#'
#' @param x An `r8_json_ir`.
#' @param ... Passed to `print()` of the text: `output_type` and `theme`.
#'
#' @return `x`, invisibly.
#'
#' @export
print.r8_json_ir <- function(x, ...) {
  print(new_r8_text(r8_literal_text("json_ir", unclass(x))), ...)
  invisible(x)
} # /R8::print.r8_json_ir


# %% check_members ----
#' Checks a named list of members
#'
#' @param x List: The members.
#' @param what Character: The argument name.
#' @param owner Optional Character: The name of the declaration the members
#'   belong to, as its call gives it, for messages; `NULL` for a variant and an
#'   impl.
#' @param owner_kind Character: The kind of the declaration, for messages:
#'   `"named"`, `"variant"`, or `"impl"`.
#'
#' @return `x`, invisibly.
#'
#' @keywords internal
#' @noRd
check_members <- function(x, what, owner, owner_kind = "named") {
  if (!is.list(x)) {
    r8_fail(
      "members_not_list",
      what = what,
      owner = owner,
      owner_kind = owner_kind
    )
  }
  if (length(x) > 0L) {
    n <- names(x)
    if (is.null(n) || any(!nzchar(n))) {
      r8_fail(
        "members_unnamed",
        what = what,
        owner = owner,
        owner_kind = owner_kind
      )
    }
    dup <- unique(n[duplicated(n)])
    if (length(dup) > 0L) {
      r8_fail(
        "members_named_twice",
        what = what,
        owner = owner,
        owner_kind = owner_kind,
        dup = dup
      )
    }
  }
  invisible(x)
} # /R8::check_members


# %% ctor_formals ----
#' The formals of a constructor, from the IR fields
#'
#' A required field, neither an option nor with a default, has no default
#' argument; an option of a scalar type without a default shows its missing
#' value, such as `NA_real_` (`r8_missing_formal()`); every other field
#' defaults to `NULL`, which construction reads as the field's default or as
#' none.
#'
#' @param fields List: The IR fields.
#'
#' @return List: The formals.
#'
#' @keywords internal
#' @noRd
ctor_formals <- function(fields) {
  names <- vapply(fields, function(f) f[["name"]], character(1))
  out <- stats::setNames(rep(list(NULL), length(fields)), names)
  for (f in fields) {
    option <- identical(f[["type"]][["kind"]], "option")
    if (!option && is.null(f[["default"]])) {
      out[f[["name"]]] <- list(quote(expr = ))
    } else if (option && is.null(f[["default"]])) {
      out[f[["name"]]] <- list(r8_missing_formal(f[["type"]]))
    }
  }
  out
} # /R8::ctor_formals


# %% required_formals ----
#' The names of formals without a default
#'
#' @param formals List: Formals.
#'
#' @return Character.
#'
#' @keywords internal
#' @noRd
required_formals <- function(formals) {
  names(formals)[vapply(
    formals,
    function(a) identical(a, quote(expr = )),
    logical(1)
  )]
} # /R8::required_formals


# %% declare ----
#' Check and register a declaration, and make its type object
#'
#' @param ir List: The IR declaration.
#' @param namespace Character: The namespace.
#' @param class Character: The type object's class.
#' @param formals List: The constructor's formals.
#' @param rust_stored Logical: A Rust-stored type.
#'
#' @return The type object.
#'
#' @keywords internal
#' @noRd
declare <- function(
  kind,
  name,
  description,
  version,
  tag,
  members,
  rules,
  env,
  class,
  rust_stored = FALSE,
  extends = NULL,
  defaults = list()
) {
  namespace <- declaring_namespace(env)
  package <- declaring_package(env)
  qname <- paste0(namespace, "::", name)
  out <- unwrap(r8_declare(
    kind,
    name,
    description,
    as.integer(version),
    tag,
    members,
    rules,
    namespace,
    package,
    if (is.null(extends)) "" else attr(extends, "r8_name"),
    defaults,
    if (is.null(extends)) list() else as.list(formals(extends))
  ))
  if (nzchar(out[["owner"]])) {
    namespace_abort(namespace, package, out[["owner"]])
  }
  if (length(out[["problems"]][["code"]]) > 0L) {
    declaration_failed(
      qname,
      out[["problems"]],
      list(rules = rules, members = members)
    )
  }
  clear_variants()
  clear_dispatch()
  stale <- out[["stale"]]
  if (length(stale) > 0L && !nzchar(package)) {
    stale_warning(qname, stale)
  }
  # A struct's formals and its required fields come from r8_declare(); an
  # enum's constructor takes no arguments.
  formals <- out[["formals"]] %||% list()
  ctor <- as.function(
    if (class == "r8_table_type") {
      c(
        alist(... = ),
        call("table_value", qname, quote(list(...)), quote(sys.function()))
      )
    } else {
      c(
        formals,
        constructor_body(
          qname,
          formals,
          rust_stored = rust_stored,
          package = package,
          required = out[["required"]]
        )
      )
    },
    envir = asNamespace("R8")
  )
  # In a package, the record goes to the package's table and the type object
  # carries its name; outside a package, the type object carries the record,
  # so that another process registers the type on first use.
  record <- out[["record"]]
  recorded <- record_declaration(
    env,
    list(
      kind = "type",
      record = record,
      namespace = namespace,
      name = qname,
      rust_stored = if (rust_stored) TRUE
    )
  )
  type <- structure(
    ctor,
    class = c(class, "r8_type", "function"),
    r8_name = qname,
    r8_record = if (!recorded) record,
    r8_storage = if (rust_stored) "rust",
    r8_package = if (rust_stored) package
  )
  assign(qname, type, envir = .r8_types)
  type
} # /R8::declare


# %% register_records ----
#' Register the declarations of records
#'
#' @param records List: Raw vectors, each a declaration record.
#' @param source Character: The package the records come from, or `""` for a
#'   type object's own record.
#' @param check Logical: Check each declaration; `FALSE` at package load,
#'   where `check_namespaces()` checks the package's namespaces whole.
#'
#' @return `NULL`, invisibly. A record that does not read is an error of the
#'   kind `file`, of the code `record_format`, `record_writer_version`, or
#'   `record_damaged`, which names the package to reinstall.
#'
#' @keywords internal
#' @noRd
register_records <- function(records, source = "", check = TRUE) {
  if (length(records) == 0L) {
    return(invisible(NULL))
  }
  problems <- unwrap(r8_declare_records(records, source, check))
  if (length(problems[["code"]]) > 0L) {
    declaration_failed(problems[["name"]][[1L]], problems)
  }
  clear_variants()
  clear_ancestry()
  invisible(NULL)
} # /R8::register_records


# %% ensure_registered ----
#' Register a type object's own record when the registry lacks its type
#'
#' A type declared outside a package carries its record, so that a process
#' that did not declare it, such as a `future` or `mirai` worker, registers it
#' on first use.
#'
#' @param type An R8 type object.
#'
#' @return Logical: `TRUE` when the type is registered, invisibly.
#'
#' @keywords internal
#' @noRd
ensure_registered <- function(type) {
  qname <- attr(type, "r8_name")
  if (is.null(qname)) {
    return(invisible(FALSE))
  }
  if (r8_is_registered(qname)) {
    return(invisible(TRUE))
  }
  record <- attr(type, "r8_record")
  if (is.null(record)) {
    return(invisible(FALSE))
  }
  register_records(list(record))
  invisible(r8_is_registered(qname))
} # /R8::ensure_registered


# %% declaration_failed ----
#' Signal the problems of a failed declaration
#'
#' @param qname Character: The qualified name of the declaration.
#' @param problems List: `code`, `path`, and `message` of each problem, and
#'   optionally `variable`, the name that a rule reads and that is no field in
#'   scope, no typed parameter, or no column of the table, `""` for another
#'   problem.
#' @param decl Optional list: The declaration's `rules` and `members`, from
#'   which a problem in a rule shows the R expression at its path.
#'
#' @return Does not return; signals `r8_declaration_error`.
#'
#' @keywords internal
#' @noRd
declaration_failed <- function(qname, problems, decl = NULL) {
  r8_fail(
    "declaration_failed",
    qname = qname,
    messages = problems[["message"]],
    codes = problems[["code"]],
    paths = problems[["path"]],
    wheres = vapply(problems[["path"]], problem_expr, "", decl = decl),
    variables = problems[["variable"]] %||%
      character(length(problems[["path"]]))
  )
} # /R8::declaration_failed


# %% problem_expr ----
#' The R expression at the path of a problem in a rule
#'
#' @param path Character: The problem's JSON Pointer into the declaration,
#'   such as `/rules/0/invariant/>/0` or `/variants/1/rules/0/when`.
#' @param decl Optional list: The declaration's `rules` and `members`.
#'
#' @return Character: The R expression at the path, or `""` for a path
#'   outside a rule's expression and for no declaration.
#'
#' @keywords internal
#' @noRd
problem_expr <- function(path, decl) {
  m <- regmatches(
    path,
    regexec(
      "^(?:/variants/([0-9]+))?/rules/([0-9]+)(/(?:invariant|when)(?:/.*)?)$",
      path,
      perl = TRUE
    )
  )[[1L]]
  if (length(m) == 0L || is.null(decl)) {
    return("")
  }
  rules <- if (nzchar(m[[2L]])) {
    decl[["members"]][[as.integer(m[[2L]]) + 1L]][["rules"]]
  } else {
    decl[["rules"]]
  }
  r <- rules[[as.integer(m[[3L]]) + 1L]]
  # A path ending at an operator names the operation: its operands' list
  # sits under the operator's key.
  pointer <- m[[4L]]
  # A field shows with the operation that reads it.
  if (grepl("/[0-9]+/val$", pointer)) {
    pointer <- sub("/[^/]+/[0-9]+/val$", "", pointer)
  }
  last <- sub("^.*/", "", pointer)
  if (!grepl("^[0-9]+$", last) && !last %in% c("invariant", "when")) {
    pointer <- sub("/[^/]*$", "", pointer)
  }
  x <- tryCatch(logic_at(r, pointer), error = function(e) NULL)
  if (is.null(x)) "" else r8_rule_text(x)
} # /R8::problem_expr


# %% clear_variants ----
#' Clear the variants built for enum types
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
clear_variants <- function() {
  rm(list = ls(.r8_variants, all.names = TRUE), envir = .r8_variants)
  invisible(NULL)
} # /R8::clear_variants


# %% type_ir ----
#' The declaration of a registered type
#'
#' @param type An R8 type object.
#'
#' @return List: The declaration, in the form the declaration functions build,
#'   from the registry.
#'
#' @keywords internal
#' @noRd
type_ir <- function(type) {
  ensure_registered(type)
  r8_type_ir(attr(type, "r8_name"))
} # /R8::type_ir


# %% check_copied_parts ----
#' Check a type object given to a declaration
#'
#' `like` of [new_table_type()] is a table type, whose columns the new type
#' takes, and no rule and no openness of it: a rule that the object holds, or
#' a table open to other columns, is stated in the call, so that none is left
#' out without a word, and a name of the call's `columns` that `like` declares
#' is refused. `columns` of [new_table_type()] and `fields` of [new_struct()]
#' are named lists, and a type object given as either is refused. The binding
#' checks the object, and the core words the refusal
#' (`r8_copied_parts_problem()`).
#' spec: R8/class-system#declaring-types
#'
#' @param x The type object.
#' @param arg Character \{"like", "columns", "fields"\}: The argument that
#'   holds `x`.
#' @param no_rules Logical: The call does not state `rules`.
#' @param no_open Logical: The call does not state `open`.
#' @param name Character: The declared type's name.
#' @param columns Character: The names of the call's `columns`, for `like`.
#'
#' @return `NULL`, invisibly; an `r8_declaration_error` otherwise.
#'
#' @keywords internal
#' @noRd
check_copied_parts <- function(
  x,
  arg,
  no_rules,
  no_open,
  name,
  columns = character()
) {
  if (inherits(x, "r8_type")) {
    ensure_registered(x)
  }
  problem <- r8_copied_parts_problem(x, arg, no_rules, no_open, name, columns)
  if (!is.null(problem)) {
    r8_raise(problem[["record"]])
  }
  invisible(NULL)
} # /R8::check_copied_parts


# %% new_struct ----
#' Declare a struct
#'
#' A product type: named fields, each with a type and per-field facts, and
#' rules over them. The type object constructs values, `Svm(cost = 2)`, and
#' `inherits(x, Svm)` tests for a value of the type or of a struct that extends
#' it. Types declared in a package belong to its namespace (the `DESCRIPTION`
#' field `Config/R8/namespace`, or the package name); types declared at the
#' console belong to the option `r8.namespace`, `"global"` by default.
#'
#' @param name Character: The type name, an R8 name such as `"Svm"`.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param fields Named list: The fields, `field(...)` calls or bare field
#'   types. `extends` gives the new struct the fields of another.
#' @param description Character: What the type is.
#' @param version Integer: The type's version, from 1.
#' @param rules List of [rule()]: The rules over the fields, such as
#'   `list(rule(lo <= hi))`. A child's rules add to the rules it inherits. A
#'   rule that reads no required field is checked against the fields' defaults
#'   at the declaration (`default_violates_rule`).
#' @param extends Optional R8 struct type: The parent. The child holds the
#'   parent's fields, then its own `fields`, and the parent's rules, then its
#'   own `rules`; its values belong to the parent's class, and impls of the
#'   parent apply to them where the child has none.
#' @param defaults Named list: The child's defaults of inherited fields, by
#'   field name. `NULL` removes the default of a `type_option()` field.
#' @param storage Character \{"r", "rust"\}: Where values hold their fields.
#'   `"rust"`: a Rust-stored type, whose values the codec in the package's
#'   compiled exports builds and holds. Its constructor signals
#'   `r8_codec_missing_error` until the codec is registered, and `r8register()`
#'   checks that the exports carry the codec. A package whose types are declared
#'   in Rust generates these declarations with `r8document_rust()`.
#'
#' @section Changing a type that other packages use:
#' An exported type is part of its package's interface. Do not change it without
#' coordinating the change with the packages that use it: R does not reinstall
#' them when the declaring package is updated, and a user may have any
#' combination of versions.
#'
#' - A field that is removed or renamed, another type or unit, a loosened bound,
#'   a removed rule, and another `version` stop compiled code of other packages
#'   from reading values of the type ([r8register()], section "Types that other
#'   packages use"). A new required field and a tightened bound or rule break
#'   code that constructs values. Every change of a struct's fields or rules
#'   requires the structs that extend it to be built again.
#' - A new field of type `type_option()` is the change that breaks the least. For a
#'   change of another kind, consider a new type, with a conversion
#'   ([r8convert()]), and leave the published one as it is.
#' - When a published type has to change, raise the package's version, and the
#'   type's `version` when its values take another meaning or its earlier
#'   documents do not read; state the change in `NEWS`, run the checks of the
#'   reverse dependencies, and give their maintainers time to release. The CRAN
#'   Repository Policy asks for at least two weeks.
#' - A value carries the declaration that it was made under. One made before a
#'   change, such as a saved one, is refused where it is used until [r8update()]
#'   gives its value under the new declaration, which it does for a new optional
#'   field and for another order of fields, and does not for another unit, kind
#'   of type, or `version`, and for a removed field.
#' - A package that depends on the new declaration requires it: a minimum version
#'   in the `DESCRIPTION` field `Imports`, such as `Imports: pa (>= 2.0.0)`, and,
#'   for a package with Rust code, the same version of the crate in `Cargo.toml`,
#'   vendored again and rebuilt.
#'
#' @return The type object, of class `r8_struct_type`.
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' Point <- new_struct("Point", fields = list(x = type_double(), y = type_double()),
#'   description = "A point.")
#' Range <- new_struct("Range", fields = list(lo = type_double(), hi = type_double()),
#'   rules = list(rule(lo <= hi, description = "lo is at most hi.")))
#' Window <- new_struct("Window", fields = list(label = type_character()),
#'   extends = Range)
#' w <- Window(lo = 1, hi = 2, label = "w")
#' w
#' inherits(w, Range)
#' options(op)
#'
#' @export
new_struct <- function(
  name,
  ...,
  fields = list(),
  description = "",
  version = 1L,
  rules = list(),
  extends = NULL,
  defaults = list(),
  storage = c("r", "rust")
) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  rust_stored <- identical(match.arg(storage), "rust")
  if (!is_name(name)) {
    r8_fail("type_name_invalid", name = name, example = "Svm")
  }
  if (inherits(fields, "r8_type") || inherits(fields, "r8_field_type")) {
    check_copied_parts(fields, "fields", missing(rules), TRUE, name)
  }
  check_members(fields, "fields", name)
  if (length(defaults) > 0L) {
    check_members(defaults, "defaults", name)
  }
  if (!is.null(extends)) {
    if (!inherits(extends, "r8_struct_type")) {
      r8_fail(
        "extends_invalid",
        name = name
      )
    }
    ensure_registered(extends)
    parent_rust <- identical(attr(extends, "r8_storage"), "rust")
    if (!identical(rust_stored, parent_rust)) {
      r8_fail(
        "storage_differs",
        name = name,
        parent = attr(extends, "r8_name"),
        parent_rust = parent_rust
      )
    }
  } else if (length(defaults) > 0L) {
    r8_fail(
      "defaults_without_extends",
      name = name
    )
  }
  declare(
    "struct",
    name,
    description,
    version,
    "type",
    fields,
    as_rules(rules),
    parent.frame(),
    "r8_struct_type",
    rust_stored = rust_stored,
    extends = extends,
    defaults = defaults
  )
} # /R8::new_struct


# %% stale_warning ----
#' Warn that a declaration leaves structs stale
#'
#' @param qname Character: The qualified name of the declared type.
#' @param stale Character: The qualified names of the stale structs.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
stale_warning <- function(qname, stale) {
  r8_warn(
    "warn_declaration_leaves_stale",
    qname = qname,
    stale = stale
  )
} # /R8::stale_warning


# %% variant ----
#' Declare an enum variant
#'
#' A unit variant has no fields; a struct variant has named fields; a newtype
#' variant holds one value of a struct, `variant(of = GRanges)`.
#'
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param fields Named list: The fields of a struct variant.
#' @param description Character: What the variant is.
#' @param rules List of [rule()]: The rules over the variant's fields.
#' @param of Optional R8 struct type: The struct a newtype variant holds.
#'
#' @return An `r8_variant`.
#'
#' @examples
#' variant(fields = list(
#'   gamma = field(type_double(exclusive_min = 0), description = "Kernel width.")
#' ))
#'
#' @export
variant <- function(
  ...,
  fields = list(),
  description = "",
  rules = list(),
  of = NULL
) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  check_members(fields, "fields", NULL, "variant")
  rules <- as_rules(rules)
  problem <- r8_variant_problem(
    !is.null(of),
    length(fields) > 0L,
    length(rules) > 0L
  )
  if (!is.null(problem)) {
    r8_raise(problem[["record"]])
  }
  structure(
    list(
      fields = fields,
      description = description,
      rules = rules,
      of = of
    ),
    class = "r8_variant"
  )
} # /R8::variant


# %% new_enum ----
#' Declare an enum
#'
#' A sum type of unit, struct, and newtype variants. An enum of unit variants
#' is written as the variant name; an enum with another variant as an object
#' whose `tag` member names the variant. `Kernel@Linear` is a unit variant's
#' value. An exported enum changes as an exported struct does: see the section
#' "Changing a type that other packages use" of [new_struct()].
#'
#' @param name Character: The type name.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param variants Named list: The variants, `variant()` calls.
#' @param description Character: What the type is.
#' @param tag Character: The member of an object variant's JSON form that
#'   holds the variant's name. A trait's `tag` is another member, which holds
#'   an implementor's type.
#' @param version Integer: The type's version, from 1.
#' @param storage Character \{"r", "rust"\}: Where values hold their fields.
#'   `"rust"`: a Rust-stored type, whose values, unit variants included, the
#'   codec in the package's compiled exports builds and holds. Its
#'   variant constructors and unit variants signal `r8_codec_missing_error`
#'   until the codec is registered.
#'
#' @return `new_enum()`: the type object, of class `r8_enum_type`.
#'   `Kernel@Linear`: the unit variant's value, an R8 value. `Kernel@Rbf`: the
#'   constructor of a variant with fields, whose text is the variant's
#'   declaration.
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' Kernel <- new_enum("Kernel", variants = list(
#'   Linear = variant(),
#'   Rbf = variant(fields = list(gamma = type_double(exclusive_min = 0)))
#' ))
#' Kernel@Linear
#' Kernel@Rbf
#' Kernel@Rbf(gamma = 0.5)
#' options(op)
#'
#' @export
new_enum <- function(
  name,
  ...,
  variants = list(),
  description = "",
  tag = "type",
  version = 1L,
  storage = c("r", "rust")
) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  rust_stored <- identical(match.arg(storage), "rust")
  if (!is_name(name)) {
    r8_fail("type_name_invalid", name = name, example = "Kernel")
  }
  check_members(variants, "variants", name)
  if (
    length(variants) == 0L ||
      is.null(names(variants)) ||
      any(!nzchar(names(variants)))
  ) {
    r8_fail("variants_unnamed")
  }
  declare(
    "enum",
    name,
    description,
    version,
    tag,
    variants,
    list(),
    parent.frame(),
    "r8_enum_type",
    rust_stored = isTRUE(rust_stored)
  )
} # /R8::new_enum


# %% @.r8_enum_type ----
#' @param object An enum type object.
#' @param name The variant's name.
#'
#' @rdname new_enum
#' @export
`@.r8_enum_type` <- function(object, name) {
  name <- as.character(substitute(name))
  # `from` is a reserved variant name.
  if (identical(name, "from")) {
    return(r8converter(object))
  }
  qname <- attr(object, "r8_name")
  variants <- .r8_variants[[qname]] %||% enum_variants(qname, type_ir(object))
  v <- variants[[name]]
  if (is.null(v)) {
    unknown_variant_abort(name, qname)
  }
  if (!inherits(v, "r8_variant_spec")) {
    return(v)
  }
  built <- build_variant(
    v,
    qname,
    name,
    identical(attr(object, "r8_storage"), "rust"),
    attr(object, "r8_package") %||% ""
  )
  variants[[name]] <- built
  built
} # /R8::@.r8_enum_type


# %% enum_variants ----
#' The variants of an enum, to be built on first access
#'
#' @param qname Character: The enum's qualified name.
#' @param ir List: The enum's declaration.
#'
#' @return Environment: Each variant's declaration, of class
#'   `r8_variant_spec`, by name; kept in `.r8_variants`.
#'
#' @keywords internal
#' @noRd
enum_variants <- function(qname, ir) {
  env <- new.env(parent = emptyenv())
  for (v in ir[["variants"]]) {
    env[[v[["name"]]]] <- structure(v, class = "r8_variant_spec")
  }
  .r8_variants[[qname]] <- env
  env
} # /R8::enum_variants


# %% build_variant ----
#' Build a variant: a unit variant's value, or a variant's constructor
#'
#' @param v The variant's declaration, of class `r8_variant_spec`.
#' @param qname Character: The enum's qualified name.
#' @param name Character: The variant's name.
#' @param rust_stored Logical: The enum is Rust-stored.
#' @param package Character: The package that declares a Rust-stored enum.
#'
#' @return The unit variant's value, or the constructor of a struct or
#'   newtype variant, of class `r8_variant_constructor`, whose attributes
#'   `r8_enum` and `r8_variant` name the enum and the variant.
#'
#' @keywords internal
#' @noRd
build_variant <- function(v, qname, name, rust_stored, package = "") {
  v <- unclass(v)
  if (v[["kind"]] == "unit") {
    if (rust_stored) {
      check_codec(qname, package)
    }
    return(r8_construct(qname, list(), name))
  }
  # A struct or newtype variant: its constructor, with the fields as formals;
  # a field with a default receives NULL, which construction fills.
  formals <- if (v[["kind"]] == "struct") {
    ctor_formals(v[["fields"]])
  } else {
    ctor_formals(r8_type_ir(v[["of"]])[["fields"]])
  }
  structure(
    as.function(
      c(
        formals,
        constructor_body(
          qname,
          formals,
          name,
          rust_stored = rust_stored,
          package = package
        )
      ),
      envir = asNamespace("R8")
    ),
    class = c("r8_variant_constructor", "function"),
    r8_enum = qname,
    r8_variant = name
  )
} # /R8::build_variant


# %% nameOfClass.r8_type ----
#' The class of a type's values
#'
#' `inherits(x, Type)` calls it: a value's classes are its type's qualified
#' name, then those of its type's ancestors.
#'
#' @param x An R8 type object.
#'
#' @return Character: The qualified name of the type.
#'
#' @exportS3Method base::nameOfClass
#' @keywords internal
#' @noRd
nameOfClass.r8_type <- function(x) {
  attr(x, "r8_name", exact = TRUE)
} # /R8::nameOfClass.r8_type
