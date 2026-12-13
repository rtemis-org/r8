# dry_run.R
# ::R8::
# 2026- EDG rtemis.org

# What a call of a table function would change, before it runs.
# spec: R8/io#a-dry-run-of-a-call

# %% dry_run_stop ----
#' Stop a call with what it would change
#'
#' @param x An R8 table: the call's table.
#' @param result Optional List: The columns of the result, in its order: `name`;
#'   `from`, the column of `x` that each comes from, `NA` for a new one; `type`,
#'   as `r8columns()` writes it; and `replaced`, whether its values are new.
#'   `NULL` for a join or an unpivot, whose `join` or `unpivot` holds its
#'   columns.
#' @param rows_after Optional Integer: The rows of the result, `NULL` where the
#'   call would read cells to know them.
#' @param selections Optional List: The columns that each `each()` of the call
#'   considers, as `each_selections()` in `r/src/rust/src/table.rs` gives
#'   them: `entry`, `each`, `column`, `selected`, and `left_out`; `NULL` for a
#'   call without `each()`.
#' @param join Optional List: The description of a join's result, as the
#'   dry-run body of `r8join()` gives it (`join_dry_run_body()` in
#'   `r/src/rust/src/table/join.rs`); `NULL` for another call.
#' @param unpivot Optional List: The description of an unpivot's result, as
#'   the dry-run body of `r8unpivot()` gives it (`unpivot_dry_run()` in
#'   `r/src/rust/src/table/reshape.rs`); `NULL` for another call.
#' @param pivot Optional List: The description of a pivot's result, as the
#'   dry-run body of `r8pivot()` gives it (`pivot_dry_run()` in
#'   `r/src/rust/src/table/pivot.rs`); `NULL` for another call.
#' @param facts Optional List: The facts of columns that a call of `r8set()`
#'   changes, as its dry-run body gives them (`facts_list()` in
#'   `r/src/rust/src/table/set.rs`): `column`, `fact`, `from`, and `to`; `NULL`
#'   for another call, or where no fact changes.
#'
#' @return No return; signals a condition of class `r8_dry_run`.
#'
#' @keywords internal
#' @noRd
dry_run_stop <- function(
  x,
  result,
  rows_after,
  selections = NULL,
  join = NULL,
  unpivot = NULL,
  pivot = NULL,
  facts = NULL
) {
  stop(structure(
    class = c("r8_dry_run", "condition"),
    list(
      message = "r8dry_run(): the changes of the call.",
      call = NULL,
      x = x,
      result = result,
      rows_after = rows_after,
      selections = selections,
      join = join,
      unpivot = unpivot,
      pivot = pivot,
      facts = facts
    )
  ))
} # /R8::dry_run_stop


# %% dry_run_stop_from ----
#' Stop a call with the description of a dry-run body
#'
#' The routine `companion` calls it with what the dry-run body of a function of
#' R8 whose body is in Rust gives, and the call's first argument.
#'
#' @param description List: `result`, `rows_after`, `selections`, `join`,
#'   `unpivot`, `pivot`, and `facts`, as `dry_run_stop()` takes them; a member
#'   that a body does not give is `NULL`.
#' @param x An R8 table: the call's table.
#'
#' @return No return; signals a condition of class `r8_dry_run`.
#'
#' @keywords internal
#' @noRd
dry_run_stop_from <- function(description, x) {
  dry_run_stop(
    x,
    description[["result"]],
    description[["rows_after"]],
    description[["selections"]],
    join = description[["join"]],
    unpivot = description[["unpivot"]],
    pivot = description[["pivot"]],
    facts = description[["facts"]]
  )
} # /R8::dry_run_stop_from


# %% dry_run_columns ----
#' The columns of a result, for dry_run_stop()
#'
#' @param name Character: The names.
#' @param from Character: The column of `x` that each comes from, `NA` for a new
#'   one.
#' @param type Character: The types, as `r8columns()` writes them.
#' @param replaced Logical: Whether the values of each are new.
#'
#' @return List.
#'
#' @keywords internal
#' @noRd
dry_run_columns <- function(name, from = name, type, replaced = FALSE) {
  list(
    name = name,
    from = from,
    type = type,
    replaced = rep_len(replaced, length(name))
  )
} # /R8::dry_run_columns


# %% declare_changes ----
#' Declare R8's type of the changes of a call
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
declare_changes <- function() {
  ns <- topenv()
  assign(
    "changes_columns_type",
    new_table_type(
      "ChangedColumns",
      columns = result_columns(list(
        table = type_option(type_character(values = c("x", "y"))),
        column = type_option(type_character()),
        to = type_option(type_character()),
        change = type_character(
          values = c(
            "kept",
            "renamed",
            "added",
            "replaced",
            "dropped",
            "retyped",
            "merged",
            "stacked",
            "names",
            "spread",
            "read"
          )
        ),
        type = type_option(type_character()),
        type_to = type_option(type_character())
      )),
      description = "The columns of a table before and after a call."
    ),
    envir = ns
  )
  assign(
    "changes_selections_type",
    new_table_type(
      "Selections",
      columns = result_columns(list(
        entry = type_option(type_integer(min = 1L)),
        each = type_character(),
        column = type_character(),
        selected = type_logical(),
        left_out = type_option(type_character())
      )),
      description = paste(
        "The columns that each each() of a call considers, whether it selects",
        "each, and the argument of each() that leaves a column out, or \"key\"."
      )
    ),
    envir = ns
  )
  assign(
    "changes_facts_type",
    new_table_type(
      "ChangedFacts",
      columns = result_columns(list(
        column = type_character(),
        fact = type_character(
          values = c("unit", "description", "of", "source_name")
        ),
        from = type_option(type_character()),
        to = type_option(type_character())
      )),
      description = "The facts of columns that a call changes, each before and after."
    ),
    envir = ns
  )
  assign(
    "join_keys_type",
    new_table_type(
      "JoinKeys",
      columns = result_columns(list(
        x = type_character(),
        y = type_character(),
        type_x = type_character(),
        type_y = type_character()
      )),
      description = "The keys of a join: each key of `x`, the key of `y` that it pairs with, and their types."
    ),
    envir = ns
  )
  assign(
    "join_rules_type",
    new_table_type(
      "JoinRules",
      columns = result_columns(list(
        table = type_character(values = c("x", "y")),
        position = type_integer(min = 1L),
        id = type_option(type_character()),
        kept = type_logical(),
        id_to = column(
          type_option(type_character()),
          description = "The rule's ID in the result."
        ),
        equal_to = column(
          type_option(type_integer(min = 1L)),
          description = "The position of the rule of `x` as which the result holds a rule of `y`."
        )
      )),
      description = "The rules of the tables of a join, each with whether the result keeps it."
    ),
    envir = ns
  )
  assign(
    "kept_rules_type",
    new_table_type(
      "KeptRules",
      columns = result_columns(list(
        position = type_integer(min = 1L),
        id = type_option(type_character()),
        kept = type_logical()
      )),
      description = "The rules of the table of a reshape, each with whether the result keeps it."
    ),
    envir = ns
  )
  assign(
    "type_unpivot_changes",
    new_struct(
      "UnpivotChanges",
      fields = list(
        levels = type_vec(type_character()),
        rules = kept_rules_type
      ),
      description = "What an unpivot would give: the levels of its names column, and its rules."
    ),
    envir = ns
  )
  count <- type_integer(min = 0L)
  assign(
    "type_pivot_changes",
    new_struct(
      "PivotChanges",
      fields = list(
        names = type_vec(type_character()),
        cells = type_double(min = 0),
        cells_absent = type_double(min = 0),
        by_default = type_logical(),
        rules = kept_rules_type
      ),
      description = "What a pivot would give: the names of its new columns, its cells and those that no row gives, whether it took its id columns by default, and its rules."
    ),
    envir = ns
  )
  assign(
    "type_ordered_join_changes",
    new_struct(
      "OrderedJoinChanges",
      fields = list(
        x = type_vec(type_character()),
        y = type_vec(type_character()),
        condition = type_character(),
        max_distance = type_option(type_character()),
        x_missing = count,
        y_missing = count
      ),
      description = "The ordered match of an as-of or an overlap join: the ordered columns of `x` and of `y`, the match, its greatest distance, and the rows of each table that hold a missing ordered value."
    ),
    envir = ns
  )
  assign(
    "type_join_changes",
    new_struct(
      "JoinChanges",
      fields = list(
        keys = join_keys_type,
        by_default = type_logical(),
        rows_y = count,
        x_unmatched = count,
        x_several = count,
        y_unmatched = count,
        y_several = count,
        relationship_found = type_character(
          values = c("one_to_one", "many_to_one", "one_to_many", "many_to_many")
        ),
        result_type = type_character(),
        rules = join_rules_type,
        ordered = type_option(type_ordered_join_changes)
      ),
      description = "What a join would give: its keys, its matches, its result's type, its rules, and the ordered match of an as-of or an overlap join."
    ),
    envir = ns
  )
  assign(
    "type_changes",
    new_struct(
      "Changes",
      fields = list(
        call = type_character(),
        rows = type_integer(min = 0L),
        rows_after = type_option(type_integer(min = 0L)),
        columns = changes_columns_type,
        selections = type_option(changes_selections_type),
        facts = type_option(changes_facts_type),
        join = type_option(type_join_changes),
        unpivot = type_option(type_unpivot_changes),
        pivot = type_option(type_pivot_changes)
      ),
      description = "What a call of a table function would change."
    ),
    envir = ns
  )
  invisible(NULL)
} # /R8::declare_changes


# %% r8dry_run ----
#' The dry run of a call of a table function: what it would change
#'
#' `r8dry_run(call)` takes a call of a table function, unevaluated, runs its checks,
#' and returns what the call would change, without building its result: the rows
#' before and after, each column of the table before and after, with its name and
#' its type, and the columns that each [each()] of the call selects. It evaluates
#' the call's arguments in the caller's frame, runs the function's checks, and stops
#' before the function builds its result. A table function in an argument runs,
#' and only the call itself is dry run. [r8explain()] gives the plan of how a
#' call runs, which numbers the groups of the rows by reading the keys' cells.
#'
#' The changes are complete for [r8rename()], [r8clean_names()], [r8select()], and
#' [r8drop()], whose results read no cell. For [r8set()], [r8map()], and
#' [r8summarize()], the columns and their types come from the expressions, compiled
#' against the types of the table's columns; the rows of a summary by keys are
#' the groups of its keys' cells, which the call numbers and the dry run leaves
#' to it: `rows_after` is `NA`, printed `unknown`. For [r8filter()], the columns
#' are those of the table, and the rule is evaluated over the rows, which are not
#' gathered: the rows after are those where it is true. The dry run of `r8set()` checks each
#' vector that the call takes as the call checks it, against the table's rows, the
#' type of a declared column, and the rules that read it, those that read a
#' computed column left to the call, and writes no message. `facts` lists the
#' units, the descriptions, and the `of` that the call changes, those that a
#' column loses with its values included.
#'
#' For [r8join()], the dry run reads and matches the keys, and runs every check of
#' the call, those of `relationship`, of `must_match`, and of the size of the
#' result included: a call that the join refuses is refused with the same error.
#' The rows after are exact, the columns are those of `x`, then those of `y`, and
#' `join` describes the keys, the matches, the result's type, and the rules. The
#' dry run of [r8join_asof()] and [r8join_overlap()] also reads the ordered
#' columns, and `join` states the ordered match and the rows of each table that
#' hold a missing ordered value.
#'
#' For [r8unpivot()], the description follows from the call and the table's
#' types, and the dry run runs every check of the call: a call that the unpivot
#' refuses is refused with the same error. It reads the stacked columns only to
#' count the rows that `drop_missing` keeps. The rows after are exact, the
#' columns are those of `x`, each kept or stacked into its value column, then the
#' names column and the value columns, added, and `unpivot` holds the names
#' column's levels and the rules. The dry run writes no message.
#'
#' For [r8pivot()], the dry run reads the id columns and the names column and
#' runs every check of the call: a call that the pivot refuses is refused with
#' the same error. The rows after are exact, the columns are those of `x`, each
#' kept as an id column, the names column, spread into new columns, read by the
#' aggregates, or dropped, then the new columns, added, and `pivot` holds the
#' names, the cells, and the rules. The dry run writes no message.
#'
#' A value of `R8::Changes` prints the call, the rows before and after
#' (`150 -> 1`), and the count of the columns by change; a grid of the columns
#' that change, and of every column of `y` in a join, each type in short
#' notation and written `a -> b` where it changes; and a line for each `each()`
#' of the call, each fact that changes, and each part of a join, an unpivot, or
#' a pivot. A part without content writes no line, and the grid shows the first
#' and the last 5 of more than 12 columns. The members, such as `columns`, hold
#' every column.
#'
#' @param call Call: A call of `r8rename()`, `r8clean_names()`, `r8select()`,
#'   `r8drop()`, `r8set()`, `r8map()`, `r8summarize()`, `r8filter()`,
#'   `r8join()`, `r8unpivot()`, or `r8pivot()`.
#'
#' @return A value of `R8::Changes`: `call`, the call's text; `rows`, the table's
#'   rows; `rows_after`, the result's rows, or `NA` where the dry run does not
#'   count them; `columns`, a table of
#'   `table`, the table that holds a column before, `"x"`, or `"y"` for the
#'   second table of a join, missing for a column added; `column`, its name
#'   before; `to`, its name after; `change`, one of `"kept"`, `"renamed"`,
#'   `"added"`, `"replaced"`, `"dropped"`, `"retyped"`, `"merged"`, a key of `y`
#'   whose cells the key of `x` takes, `"stacked"`, a column of `x` whose
#'   cells the value column `to` holds, and, for a pivot, `"names"`, the names
#'   column, `"spread"`, a value column, and `"read"`, a column that the
#'   aggregates read; and `type` and `type_to`, its types
#'   before and after, as [r8columns()] writes them; a column added has no
#'   `column` and no `type`, and one dropped no `to` and no `type_to`;
#'   `selections`, a table of one row for each `each()` of the call and each
#'   column it considers: `entry`, the position of its entry among the call's
#'   values or aggregates, or among the entries of the list `columns` of
#'   `r8unpivot()`, missing for `r8select()`, `r8drop()`, and the one group of
#'   `r8unpivot()`; `each`, the
#'   `each()` as written; `column`; `selected`; and `left_out`, the argument of
#'   `each()` that leaves the column out, or `"key"` for a key of a grouped call,
#'   missing for a column selected; `NULL` for a call without `each()`;
#'   `facts`, a table of one row for each fact of a column that a call of
#'   `r8set()` changes: `column`; `fact`, `"unit"`, `"description"`, `"of"`, or
#'   `"source_name"` ([r8columns()]); and `from` and `to`, the fact before and
#'   after, missing for none; `NULL` where no fact changes, and for another
#'   function; and `join`, a value of `R8::JoinChanges` for a call of `r8join()`,
#'   `r8join_asof()`, and `r8join_overlap()`, `NULL` for another: `keys`, a table of `x`, `y`, `type_x`, and `type_y`, each key of
#'   `x` with the key of `y` that it pairs with and their types; `by_default`,
#'   whether the keys are the names that both tables share; `rows_y`, the rows of
#'   `y`; `x_unmatched` and `x_several`, the rows of `x` that match no row of `y`
#'   and that match two or more; `y_unmatched` and `y_several`, the rows of `y`
#'   that no row of `x` matches and that two or more match; `relationship_found`,
#'   the strictest `relationship` that the matches satisfy; `result_type`, the
#'   qualified name of the result's type; `rules`, a table of `table`,
#'   `position`, `id`, and `kept`, each rule of both tables with whether the
#'   result keeps it; and `ordered`, a value of `R8::OrderedJoinChanges` for an
#'   as-of and an overlap join, `NULL` for another: `x` and `y`, the ordered
#'   columns of each table; `condition`, the match, such as
#'   `"visit_date >= lab_date"`; `max_distance`, the greatest distance of an
#'   as-of match as the call gives it, such as `"30 days"`, `NA` for none;
#'   and `x_missing` and `y_missing`, the rows of each table that hold a
#'   missing ordered value, an endpoint included, and match no row; `unpivot`, a value of `R8::UnpivotChanges` for a call
#'   of `r8unpivot()`, `NULL` for another: `levels`, the levels of the names
#'   column, and `rules`, a table of `position`, `id`, and `kept`, each rule of
#'   `x` with whether the result keeps it; and `pivot`, a value of
#'   `R8::PivotChanges` for a call of `r8pivot()`, `NULL` for another: `names`,
#'   the names, in order; `cells`, the cells of the result's rows and names, and
#'   `cells_absent`, those that no row gives; `by_default`, whether the call took
#'   its id columns by default; and `rules`, as for an unpivot.
#'
#' @examples
#' r <- Raven(`Age (years)` = c(40, 52), sex = c("f", "m"), sbp = c(120, 135))
#' r8dry_run(r8clean_names(r))
#' r8dry_run(r8set(r, calcs(high = sbp > 130, sbp = sbp / 10)))
#' r8dry_run(r8set(r, unit = c(sbp = "mm[Hg]")))
#' r8dry_run(r8summarize(r, calcs(n = n(), mean(each(base_type = "double"))), by = "sex"))
#' visits <- Raven(patient_id = c(1L, 1L, 2L, 4L), sbp = c(120, 135, 118, 141))
#' patients <- Raven(patient_id = 1:3, age = c(40L, 52L, 61L))
#' r8dry_run(r8join(visits, patients))
#' bp <- Raven(id = 1:2, sbp_v1 = c(120, 135), sbp_v2 = c(118, NA))
#' r8dry_run(r8unpivot(bp, c("sbp_v1", "sbp_v2"), drop_missing = TRUE))
#' labs <- Raven(id = c(1L, 1L, 2L), test = c("a", "b", "a"), value = c(1, 2, 3))
#' r8dry_run(r8pivot(labs, "test", values_from = "value", by = "id"))
#'
#' @export
r8dry_run <- function(call) {
  e <- substitute(call)
  ended <- companion_run(e, parent.frame(), "dry_run")
  text <- paste(deparse(e, width.cutoff = 500L), collapse = " ")
  if (!is.null(ended[["join"]])) {
    return(join_changes_of(ended[["join"]], text))
  }
  if (!is.null(ended[["unpivot"]])) {
    return(unpivot_changes_of(
      ended[["unpivot"]],
      ended[["selections"]],
      text
    ))
  }
  if (!is.null(ended[["pivot"]])) {
    return(pivot_changes_of(ended[["pivot"]], text))
  }
  changes_of(
    ended[["x"]],
    ended[["result"]],
    ended[["rows_after"]],
    ended[["selections"]],
    ended[["facts"]],
    text
  )
} # /R8::r8dry_run


# %% changes_of ----
#' The value of R8::Changes of a call
#'
#' @param x An R8 table: the call's table.
#' @param result List: The columns of the result (`dry_run_columns()`).
#' @param rows_after Optional Integer: The result's rows.
#' @param selections Optional List: The columns that each `each()` of the call
#'   considers (`dry_run_stop()`).
#' @param facts Optional List: The facts of columns that the call changes
#'   (`dry_run_stop()`).
#' @param text Character: The call's text.
#'
#' @return A value of `R8::Changes`.
#'
#' @keywords internal
#' @noRd
changes_of <- function(x, result, rows_after, selections, facts, text) {
  about <- r8_table_columns(x)
  cols <- r8_table_changes(
    as.character(about[["name"]]),
    as.character(about[["type"]]),
    as.character(result[["name"]]),
    as.character(result[["from"]]),
    as.character(result[["type"]]),
    as.logical(result[["replaced"]])
  )
  type_changes(
    call = text,
    rows = nrow(x),
    rows_after = if (!is.null(rows_after)) as.integer(rows_after),
    columns = changes_columns_type(
      table = cols[["table"]],
      column = cols[["column"]],
      to = cols[["to"]],
      change = cols[["change"]],
      type = cols[["type"]],
      type_to = cols[["type_to"]]
    ),
    selections = if (!is.null(selections)) {
      changes_selections_type(
        entry = as.integer(selections[["entry"]]),
        each = selections[["each"]],
        column = selections[["column"]],
        selected = selections[["selected"]],
        left_out = selections[["left_out"]]
      )
    },
    facts = if (!is.null(facts)) do.call(changes_facts_type, facts),
    join = NULL,
    unpivot = NULL,
    pivot = NULL
  )
} # /R8::changes_of


# %% join_changes_of ----
#' The value of R8::Changes of a call of r8join()
#'
#' @param d List: The description of the result, as the dry-run body of
#'   `r8join()` gives it.
#' @param text Character: The call's text.
#'
#' @return A value of `R8::Changes`.
#'
#' @keywords internal
#' @noRd
join_changes_of <- function(d, text) {
  cols <- d[["columns"]]
  keys <- d[["keys"]]
  rules <- d[["rules"]]
  count <- function(name) as.integer(d[[name]])
  type_changes(
    call = text,
    rows = count("rows"),
    rows_after = count("rows_after"),
    columns = changes_columns_type(
      table = cols[["table"]],
      column = cols[["column"]],
      to = cols[["to"]],
      change = cols[["change"]],
      type = cols[["type"]],
      type_to = cols[["type_to"]]
    ),
    selections = NULL,
    facts = NULL,
    join = type_join_changes(
      keys = join_keys_type(
        x = keys[["x"]],
        y = keys[["y"]],
        type_x = keys[["type_x"]],
        type_y = keys[["type_y"]]
      ),
      by_default = d[["by_default"]],
      rows_y = count("rows_y"),
      x_unmatched = count("x_unmatched"),
      x_several = count("x_several"),
      y_unmatched = count("y_unmatched"),
      y_several = count("y_several"),
      relationship_found = d[["relationship_found"]],
      result_type = d[["result_type"]],
      rules = join_rules_type(
        table = rules[["table"]],
        position = as.integer(rules[["position"]]),
        id = rules[["id"]],
        kept = rules[["kept"]],
        id_to = rules[["id_to"]],
        equal_to = as.integer(rules[["equal_to"]])
      ),
      ordered = if (!is.null(d[["ordered"]])) {
        do.call(type_ordered_join_changes, d[["ordered"]])
      }
    ),
    unpivot = NULL,
    pivot = NULL
  )
} # /R8::join_changes_of


# %% unpivot_changes_of ----
#' The value of R8::Changes of a call of r8unpivot()
#'
#' @param d List: The description of the result, as the dry-run body of
#'   `r8unpivot()` gives it.
#' @param selections Optional List: The columns that each `each()` of the call
#'   considers, as the dry-run body of `r8unpivot()` gives them, with `entry`,
#'   the position of its entry in a list, `NA` for one group.
#' @param text Character: The call's text.
#'
#' @return A value of `R8::Changes`.
#'
#' @keywords internal
#' @noRd
unpivot_changes_of <- function(d, selections, text) {
  cols <- d[["columns"]]
  rules <- d[["rules"]]
  type_changes(
    call = text,
    rows = as.integer(d[["rows"]]),
    rows_after = as.integer(d[["rows_after"]]),
    columns = changes_columns_type(
      table = ifelse(is.na(cols[["column"]]), NA_character_, "x"),
      column = cols[["column"]],
      to = cols[["to"]],
      change = cols[["change"]],
      type = cols[["type"]],
      type_to = cols[["type_to"]]
    ),
    selections = if (!is.null(selections)) {
      changes_selections_type(
        entry = as.integer(selections[["entry"]]),
        each = selections[["each"]],
        column = selections[["column"]],
        selected = selections[["selected"]],
        left_out = selections[["left_out"]]
      )
    },
    facts = NULL,
    join = NULL,
    unpivot = type_unpivot_changes(
      levels = d[["levels"]],
      rules = kept_rules_type(
        position = as.integer(rules[["position"]]),
        id = rules[["id"]],
        kept = rules[["kept"]]
      )
    ),
    pivot = NULL
  )
} # /R8::unpivot_changes_of


# %% pivot_changes_of ----
#' The value of R8::Changes of a call of r8pivot()
#'
#' @param d List: The description of the result, as the dry-run body of
#'   `r8pivot()` gives it.
#' @param text Character: The call's text.
#'
#' @return A value of `R8::Changes`.
#'
#' @keywords internal
#' @noRd
pivot_changes_of <- function(d, text) {
  cols <- d[["columns"]]
  rules <- d[["rules"]]
  type_changes(
    call = text,
    rows = as.integer(d[["rows"]]),
    rows_after = as.integer(d[["rows_after"]]),
    columns = changes_columns_type(
      table = ifelse(is.na(cols[["column"]]), NA_character_, "x"),
      column = cols[["column"]],
      to = cols[["to"]],
      change = cols[["change"]],
      type = cols[["type"]],
      type_to = cols[["type_to"]]
    ),
    selections = NULL,
    facts = NULL,
    join = NULL,
    unpivot = NULL,
    pivot = type_pivot_changes(
      names = d[["names"]],
      cells = d[["cells"]],
      cells_absent = d[["cells_absent"]],
      by_default = d[["by_default"]],
      rules = kept_rules_type(
        position = as.integer(rules[["position"]]),
        id = rules[["id"]],
        kept = rules[["kept"]]
      )
    )
  )
} # /R8::pivot_changes_of


# %% changes_text ----
#' The text of a value of R8::Changes
#'
#' The core reads the value and composes its text
#' (`rtemis_r8::table::changes::text`): the call, the rows before and after,
#' the count of the columns by change, a grid of the columns that change, and
#' a line for each `each()`, each fact that changes, and each part of a join,
#' an unpivot, or a pivot. A value that the core does not read as one of
#' `R8::Changes` takes the default layout.
#'
#' @param x A value of `R8::Changes`.
#' @param table_style Optional character: The style of the grid, `NULL` for
#'   the setting `table_style`.
#'
#' @return An `r8_text` object.
#'
#' @keywords internal
#' @noRd
changes_text <- function(x, table_style = NULL) {
  parts <- r8_changes_text(
    x,
    as.integer(getOption("width", 80L)),
    shows_unicode(),
    table_style(table_style)
  )
  if (is.null(parts)) {
    return(layout_value(x, table_style = table_style))
  }
  new_r8_text(parts)
} # /R8::changes_text
