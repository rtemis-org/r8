# report.R
# ::R8::
# 2026- EDG rtemis.org

# Checks: r8check() looks and reports, and r8validate() requires.
#
# spec: R8/raven#checks

# %% r8check ----
#' Check a table against a type and rules
#'
#' `r8check()` holds every row of a table against the columns and the rules of a
#' table type, against rules, or against both, and reports what it finds. It refuses
#' nothing: data that were read from a file are checked as they are, before they are
#' converted or cleaned. [r8validate()] requires, and raises an error.
#'
#' @section The report:
#' The report is an R8 value of two tables. `rules` has a row for each rule, or each
#' declared column: the rows that were checked, those that failed, those where a rule
#' has no answer since a cell is missing, and those where it is an error, such as a
#' division by zero. The counts are exact. `problems` has a row for each rule and row
#' that failed, with the columns, the values found in them, and the explanation, for at
#' most `limit` rows of each rule. A rule that names a column that the table does not
#' have is not checked: its `checked` is 0, and `problems` says why.
#'
#' @section Rules:
#' A rule ([rule()]) reads the cells of a row by the names of the columns. A rule
#' that reads whole columns only, such as `rule(mean(age) > 18)`, is checked once. A
#' name in the list is the rule's ID, as in a declaration. A list of rules is saved
#' as any R object, and is checked against any table with the columns it names.
#' With a type, the report lists its columns and rules, then the rules given. A
#' column of an R8 table in another unit than the type declares is a problem of the
#' column as a whole (`unit_differs`), as [r8convert()] refuses it.
#'
#' @param x A value of `type_dyn(Tabular)`: a data frame or an R8 table.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param type Optional: A table type, an R8 table type object or [type_table()].
#' @param rules Optional List of [rule()]: Rules, such as
#'   `list(adult = rule(age >= 18))`.
#' @param limit Integer: The problems listed for each rule.
#' @param n_threads Optional Integer [1, Inf): The threads that the work in Rust may
#'   use; `NULL` takes the setting `n_threads` ([r8setting()]), the option
#'   `r8.n_threads` or the built-in count. A result is the same for any number
#'   of threads.
#'
#' @return A value of the struct `R8::Report`, with the fields `type`, the type that the
#'   table was held against or `NULL`, `rows`, `rules`, and `problems`.
#'
#' @examples
#' visits <- data.frame(
#'   age = c(40, 152, 61),
#'   dbp = c(80, 85, 130),
#'   sbp = c(120, NA, 118)
#' )
#' report <- r8check(
#'   visits,
#'   rules = list(pressures = rule(dbp < sbp), age = rule(age <= 130))
#' )
#' report
#' report$problems
#' r8filter(report$problems, rule(rule == "age"))
#'
#' @export
r8check <- function(
  x,
  ...,
  type = NULL,
  rules = NULL,
  limit = 1000L,
  n_threads = NULL
) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  threads_of(n_threads)
  if (
    !is.numeric(limit) ||
      length(limit) != 1L ||
      is.na(limit) ||
      limit < 0 ||
      limit != round(limit) ||
      limit > .Machine[["integer.max"]]
  ) {
    limit <- argument_value(limit, "limit", "count")
  }
  against <- type_and_rules(type, rules, "r8check")
  type <- against[["type"]]
  if (!is.null(type) && !is_table_type(type)) {
    refuse_argument("type", type, "table_type")
  }
  table <- table_columns_and_value(x)
  res <- r8_report(
    table[["columns"]],
    table[["value"]],
    against[["rules"]],
    type,
    as.integer(limit)
  )
  if (inherits(res, "r8_refused")) {
    r8_raise(res[["record"]])
  }
  table_report(res, against)
} # /R8::r8check


# %% r8validate ----
#' Require that a value is valid
#'
#' `r8validate(x)` checks an R8 value against its own type again, rules included: a
#' value built by its constructor is valid, and one that other code changed in place
#' may not be. With `type`, any object is held against a type, and with `rules`, a
#' table against rules, with a table type too. What does not satisfy them is an
#' error; [r8check()] reports it instead.
#'
#' @param x An R8 value; with `type`, any object; with `rules`, a value of
#'   `type_dyn(Tabular)`.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param type Optional: A field type, such as `type_table(...)` or
#'   `type_vec(type_double())`, or an R8 type object.
#' @param rules Optional List of [rule()]: Rules over the rows of a table.
#' @param complete Logical: Require every context and computed field of an R8 value to
#'   be present.
#'
#' @return `x`, invisibly; raises `r8_value_error` with the problems.
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' Fit <- new_struct("FitSettings", fields = list(
#'   mtry = field(type_option(type_integer(min = 1L)), context = TRUE)
#' ))
#' r8validate(Fit())
#' try(r8validate(Fit(), complete = TRUE))
#' try(r8validate(c(1, -1), type = type_vec(type_double(min = 0))))
#' try(r8validate(data.frame(lo = 2, hi = 1), rules = list(rule(lo <= hi))))
#' options(op)
#'
#' @export
r8validate <- function(x, ..., type = NULL, rules = NULL, complete = FALSE) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  check_flag(complete, "complete")
  if (!is.null(type) || !is.null(rules)) {
    name <- substitute(x)
    name <- if (is.symbol(name)) as.character(name) else "x"
    held <- type_and_rules(type, rules, "r8validate")
    if (!is.null(held[["rules"]])) {
      if (!is.null(held[["type"]]) && !is_table_type(held[["type"]])) {
        refuse_argument("type", held[["type"]], "table_type")
      }
      if (!is_tabular(x)) {
        refuse_argument("x", x, "tabular")
      }
      report <- r8check(
        x,
        type = held[["type"]],
        rules = held[["rules"]],
        limit = 5L
      )
      if (!report_holds(report)) {
        r8_fail(
          "report_invalid",
          name = name,
          report = report,
          received = x,
          data = list(report = report)
        )
      }
      return(invisible(x))
    }
    table <- if (is_table_type(held[["type"]]) && is_tabular(x)) {
      table_columns_and_value(x)
    }
    res <- r8_check_object(x, table[["columns"]], held[["type"]], name)
    if (!is.null(res)) {
      value_abort(
        "Invalid",
        name,
        res[["errors"]],
        inputs = stats::setNames(list(x), name)
      )
    }
    return(invisible(x))
  }
  if (!is_value(x)) {
    refuse_non_value(x)
  }
  res <- r8_value_check(x)
  if (!is.null(res)) {
    value_abort("Invalid", value_type(x), res[["errors"]])
  }
  if (complete) {
    pending <- pending_fields(x)
    if (length(pending) > 0L) {
      r8_fail(
        "pending_fields",
        type_name = value_type(x),
        fields = names(pending),
        policies = unname(pending),
        received = x
      )
    }
  }
  invisible(x)
} # /R8::r8validate


# %% type_and_rules ----
#' What an object is held against
#'
#' @param type Optional: An R8 type object or a field type.
#' @param rules Optional List: Rules.
#' @param fun Character: The function, for messages.
#'
#' @return List: `type` and `rules`, each `NULL` when not given; signals
#'   `r8_argument_error`.
#'
#' @keywords internal
#' @noRd
type_and_rules <- function(type, rules, fun) {
  if (is.list(rules) && !is.object(rules) && length(rules) == 0L) {
    rules <- NULL
  }
  if (is.null(type) && is.null(rules)) {
    r8_fail("type_and_rules_null", fun = fun, received = type)
  }
  if (inherits(type, "r8_type")) {
    ensure_registered(type)
  } else if (!is.null(type) && !inherits(type, "r8_field_type")) {
    refuse_argument("type", type, "table_type")
  }
  if (is.null(rules)) {
    return(list(type = type, rules = NULL))
  }
  if (!inherits(rules, "r8_rule") && (!is.list(rules) || is.object(rules))) {
    refuse_argument("rules", rules, "rules")
  }
  rules <- as_rules(rules, "rules")
  # The IDs of the type's rules and of the rules given are one set.
  own <- if (inherits(type, "r8_table_type")) {
    r8_type_ir(attr(type, "r8_name"))[["rules"]]
  } else if (inherits(type, "r8_field_type")) {
    type[["rules"]]
  }
  ids <- unlist(lapply(c(own, rules), `[[`, "id"))
  if (anyDuplicated(ids) > 0L) {
    r8_fail(
      "rule_id_repeated",
      id = ids[[anyDuplicated(ids)]],
      received = ids[[anyDuplicated(ids)]]
    )
  }
  list(type = type, rules = rules)
} # /R8::type_and_rules


# %% is_table_type ----
#' Whether a type is one of tables
#'
#' @param type An R8 type object, or a field type.
#'
#' @return Logical.
#'
#' @keywords internal
#' @noRd
is_table_type <- function(type) {
  inherits(type, "r8_table_type") ||
    (inherits(type, "r8_field_type") && identical(type[["kind"]], "table"))
} # /R8::is_table_type


# %% table_columns_and_value ----
#' The columns of a table given to a check
#'
#' @param x Object: A value of `type_dyn(Tabular)`.
#'
#' @return List with `columns`, a list by name, and `value`, an R8 table or
#'   `NULL`; an object without an impl of `Tabular` raises `r8_argument_error`.
#'
#' @keywords internal
#' @noRd
table_columns_and_value <- function(x) {
  if (inherits(x, "r8_table") && is_value(x)) {
    return(list(columns = as.list(x), value = x))
  }
  list(columns = tabular_value(x)[["columns"]], value = NULL)
} # /R8::table_columns_and_value


# %% table_report ----
#' The report of a table's check
#'
#' @param res List: What `r8_report()` gives.
#' @param against List: As `type_and_rules()` gives it.
#'
#' @return A value of `R8::Report`.
#'
#' @keywords internal
#' @noRd
table_report <- function(res, against) {
  lines <- res[["lines"]]
  type <- against[["type"]]
  rules <- against[["rules"]]
  if (!is.null(type)) {
    own <- if (inherits(type, "r8_type")) {
      r8_type_ir(attr(type, "r8_name"))[["rules"]]
    } else {
      type[["rules"]]
    }
    rules <- c(own, rules)
  }
  labels <- vapply(
    seq_along(rules),
    function(k) rules[[k]][["id"]] %||% paste("rule", k),
    ""
  )
  texts <- vapply(rules, r8_rule_line_text, "")
  said <- vapply(rules, function(r) r[["description"]] %||% "", "")
  of_rule <- !is.na(lines[["rule"]])
  at <- lines[["rule"]]
  name <- ifelse(of_rule, labels[at], lines[["column"]])
  requirement <- ifelse(of_rule, texts[at], column_requirement(type, lines))
  found <- res[["problems"]]
  k <- found[["line"]]
  found[["found"]] <- with_operands(found, rules, at)
  message <- found[["message"]]
  # A violation is explained by the rule's description, or else by the rule.
  plain <- found[["code"]] == "rule_violation"
  message[plain] <- ifelse(
    nzchar(said[at[k[plain]]]),
    said[at[k[plain]]],
    texts[at[k[plain]]]
  )
  failed <- found[["code"]] == "rule_error" & nzchar(found[["found"]])
  message[failed] <- paste0(texts[at[k[failed]]], ": ", message[failed])
  type_report(
    type = if (!is.null(type)) type_label(type),
    rows = as.integer(res[["rows"]]),
    rules = report_rules_type(
      rule = as.character(name),
      requirement = as.character(requirement),
      checked = as.integer(lines[["checked"]]),
      failed = as.integer(lines[["failed"]]),
      missing = as.integer(lines[["missing"]]),
      errors = as.integer(lines[["errors"]])
    ),
    problems = report_problems_type(
      rule = as.character(name[k]),
      row = as.integer(found[["row"]]),
      columns = as.character(found[["columns"]]),
      found = as.character(found[["found"]]),
      code = as.character(found[["code"]]),
      message = as.character(message)
    )
  )
} # /R8::table_report


# %% with_operands ----
#' The values found by a report, with the computed operands of its rules
#'
#' @param found List: The problems of `r8_report()`.
#' @param rules List: The rules.
#' @param at Integer: The rule of each line.
#'
#' @return Character: `"x = 10, mean(x) = 4"`, one per problem.
#'
#' @keywords internal
#' @noRd
with_operands <- function(found, rules, at) {
  out <- found[["found"]]
  of <- found[["operand_of"]]
  if (length(of) == 0L) {
    return(out)
  }
  rule <- at[found[["line"]][of]]
  place <- found[["operand_at"]]
  key <- paste(rule, place)
  first <- which(!duplicated(key))
  text <- vapply(
    first,
    function(i) {
      r8_rule_text(logic_at(rules[[rule[[i]]]][["invariant"]], place[[i]]))
    },
    ""
  )
  values <- paste0(text[match(key, key[first])], " = ", found[["operand"]])
  joined <- vapply(split(values, of), paste, "", collapse = ", ")
  i <- as.integer(names(joined))
  out[i] <- paste0(out[i], ifelse(nzchar(out[i]), ", ", ""), joined)
  out
} # /R8::with_operands


# %% column_requirement ----
#' What a type requires of each column of a report
#'
#' @param type A table type, or `NULL`.
#' @param lines List: The lines of the report.
#'
#' @return Character: The notation of each column's type, `""` for a column that the
#'   type does not declare.
#'
#' @keywords internal
#' @noRd
column_requirement <- function(type, lines) {
  out <- rep("", length(lines[["column"]]))
  if (is.null(type)) {
    return(out)
  }
  columns <- if (inherits(type, "r8_type")) {
    r8_type_ir(attr(type, "r8_name"))[["columns"]]
  } else {
    type[["columns"]]
  }
  names <- if (is.null(names(columns))) {
    vapply(columns, `[[`, "", "name")
  } else {
    names(columns)
  }
  at <- match(lines[["column"]], names)
  for (i in which(!is.na(at))) {
    of <- columns[[at[[i]]]][["type"]]
    out[[i]] <- plain_notation(r8_type_notation(unclass(of)))
  }
  out
} # /R8::column_requirement


# %% type_label ----
#' A type in words
#'
#' @param type An R8 type object, or a field type.
#'
#' @return Character.
#'
#' @keywords internal
#' @noRd
type_label <- function(type) {
  if (inherits(type, "r8_type")) {
    return(attr(type, "r8_name"))
  }
  plain_notation(r8_type_notation(unclass(type)))
} # /R8::type_label


# %% report_types ----
# The types of a report, which .onLoad() declares.
type_report <- NULL
report_rules_type <- NULL
report_problems_type <- NULL

declare_report <- function() {
  ns <- topenv()
  count <- type_integer(min = 0L)
  assign(
    "report_rules_type",
    new_table_type(
      "ReportRules",
      columns = result_columns(list(
        rule = type_character(),
        requirement = type_character(),
        checked = count,
        failed = count,
        missing = count,
        errors = count
      )),
      description = "The rules of a report, with the rows by what each is in them."
    ),
    envir = ns
  )
  assign(
    "report_problems_type",
    new_table_type(
      "ReportProblems",
      columns = result_columns(list(
        rule = type_character(),
        row = type_option(type_integer(min = 1L)),
        columns = type_character(),
        found = type_character(),
        code = type_character(),
        message = type_character()
      )),
      description = "The problems of a report, by rule and row."
    ),
    envir = ns
  )
  assign(
    "type_report",
    new_struct(
      "Report",
      fields = list(
        type = type_option(type_character()),
        rows = type_integer(min = 0L),
        rules = report_rules_type,
        problems = report_problems_type
      ),
      description = "What a check of a table found."
    ),
    envir = ns
  )
} # /R8::declare_report


# %% report_holds ----
#' Whether every rule of a report holds
#'
#' @param x A value of `R8::Report`.
#'
#' @return Logical.
#'
#' @keywords internal
#' @noRd
report_holds <- function(x) {
  nrow(x[["problems"]]) == 0L &&
    sum(x[["rules"]][["failed"]], x[["rules"]][["errors"]]) == 0
} # /R8::report_holds


# %% report_text ----
#' A report as styled text
#'
#' The core writes the lines (`rtemis_r8::report::summary_lines()`): the rows
#' checked and the rules or checks that hold, a line for each rule with what it
#' found, and the number of the problems listed.
#'
#' @param x A value of `R8::Report`.
#'
#' @return An `r8_text` object.
#'
#' @keywords internal
#' @noRd
report_text <- function(x) {
  new_r8_text(r8_report_text(x))
} # /R8::report_text


# %% .report_types ----
#' The types of a report
#'
#' For a package that reports what it found in data of another form, such as a file:
#' its report is a struct that extends `R8::Report`.
#'
#' @return Named list of types: `report`, `R8::Report`, and its tables, `rules` and
#'   `problems`.
#'
#' @examples
#' names(.report_types())
#'
#' @keywords internal
#' @export
.report_types <- function() {
  list(
    report = type_report,
    rules = report_rules_type,
    problems = report_problems_type
  )
} # /R8::.report_types


# %% .table_type ----
#' The columns of a table type
#'
#' For a package that makes tables of data of another form, such as a file.
#'
#' @param type An R8 table type, or a `type_table()`.
#'
#' @return List: `columns`, a data frame with the variables `name`, `kind` (`"logical"`,
#'   `"integer"`, `"double"`, `"character"`, `"date"`, `"posixct"`,
#'   `"posixct_open"`, `"civil_datetime"`, `"factor"`, or `"factor_open"`),
#'   `optional`, whether cells
#'   may be missing, `required`, whether a table has the column, the list
#'   `levels`, `ordered`, whether a factor is ordered, and `zone`, the `tzone` of a
#'   date-time column: its stated zone, or `""` for an unset or an open zone;
#'   `types`, the field types by name; `facts`, the facts that the type states of
#'   its columns, by name, each a list of `unit` and `description` where the
#'   column states them, as [.tabular_facts()] gives a table's; and `open`,
#'   whether a table has other columns.
#'   `NULL` for an object that is no table type.
#'
#' @examples
#' .table_type(type_table(columns = list(age = type_double(), sex = type_factor(c("f", "m")))))
#'
#' @keywords internal
#' @export
.table_type <- function(type) {
  if (!is_table_type(type)) {
    return(NULL)
  }
  ir <- if (inherits(type, "r8_type")) {
    ensure_registered(type)
    r8_type_ir(attr(type, "r8_name"))
  } else {
    type
  }
  columns <- ir[["columns"]]
  of <- lapply(columns, function(c) {
    t <- c[["type"]]
    optional <- identical(t[["kind"]], "option")
    list(base = if (optional) t[["inner"]] else t, optional = optional)
  })
  names <- if (is.null(names(columns))) {
    vapply(columns, `[[`, "", "name")
  } else {
    names(columns)
  }
  out <- data.frame(
    name = as.character(names),
    kind = vapply(of, function(c) c[["base"]][["kind"]], ""),
    optional = vapply(of, `[[`, NA, "optional"),
    required = vapply(columns, function(c) !isFALSE(c[["required"]]), NA),
    row.names = NULL
  )
  out[["levels"]] <- lapply(of, function(c) {
    as.character(unlist(c[["base"]][["levels"]]))
  })
  out[["ordered"]] <- vapply(
    of,
    function(c) isTRUE(c[["base"]][["ordered"]]),
    NA
  )
  out[["zone"]] <- vapply(
    of,
    function(c) {
      zone <- c[["base"]][["zone"]]
      if (is.null(zone)) "" else zone
    },
    ""
  )
  types <- lapply(columns, function(c) {
    structure(unclass(c[["type"]]), class = "r8_field_type")
  })
  names(types) <- out[["name"]]
  facts <- lapply(columns, function(c) {
    f <- list(unit = c[["unit"]], description = c[["description"]])
    f[vapply(f, function(v) is.character(v) && nzchar(v), NA)]
  })
  names(facts) <- out[["name"]]
  list(
    columns = out,
    types = types,
    facts = facts[lengths(facts) > 0L],
    open = isTRUE(ir[["open"]])
  )
} # /R8::.table_type


# %% .column_types ----
#' The column types of a record
#'
#' For a package that decides the types of a table's columns in its own build of
#' the crate `rtemis-r8`, such as R8.io's reader of files: gives the types that a
#' record of column types holds (`rtemis_r8::record::encode_column_types()`), each
#' with its column's name, in the record's order.
#'
#' @param record Raw: The record.
#'
#' @return Named list of field types. A record that does not read is an error of
#'   the kind `file`: `record_format` for bytes of another format, such as one
#'   of another build, `record_writer_version` for a record that rtemis-r8 of
#'   another major or minor version wrote, and `record_damaged` for one that
#'   does not decode.
#'
#' @examples
#' tryCatch(.column_types(charToRaw("R8K")), error = conditionMessage)
#'
#' @keywords internal
#' @export
.column_types <- function(record) {
  unwrap(r8_column_types_of_record(record))
} # /R8::.column_types
