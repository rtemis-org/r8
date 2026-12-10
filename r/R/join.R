# join.R
# ::R8::
# 2026- EDG rtemis.org

# %% r8join ----
#' Join two tables by the values of key columns
#'
#' `r8join()` pairs the rows of `x` and `y` whose key columns hold equal
#' values. `by` names the keys of `x`, and `by_y` the keys of `y` in the same
#' order, where their names differ; without `by`, the keys are the columns
#' whose names both tables share. `how` chooses the rows of the result:
#'
#' - `"left"`: every row of `x`, with its matches, and missing cells of `y`
#'   where it has none.
#' - `"inner"`: the rows of `x` that match, with their matches.
#' - `"right"`: the rows of an inner join, then the rows of `y` that match no
#'   row of `x`.
#' - `"full"`: the rows of a left join, then the rows of `y` that match no row
#'   of `x`.
#' - `"semi"`: the rows of `x` that match a row of `y`, each once, with the
#'   columns of `x` alone.
#' - `"anti"`: the rows of `x` that match no row of `y`, with the columns of
#'   `x` alone.
#'
#' @section Keys:
#' Without `by`, the keys are the columns whose names `x` and `y` share, in
#' the order of `x`, and a message names them, counts the rows of `x` that
#' match, and gives the call that states them (`join_by_default`, of the
#' condition class `r8_default`). Every shared name is a key, a measurement
#' such as `sbp` that both tables hold included. Tables that share no name,
#' `by_y` without `by`, and `suffix_y` without `by` are errors.
#'
#' A missing key matches none, and `NaN` matches `NaN`. Keys compare by value
#' where the comparison is exact: an integer against a double, texts and
#' factors by label, and date-times by instant. A text against a number, a
#' logical against a number, a date against a date-time, and keys whose units
#' differ are errors. In a right and a full join, whose rows that only `y`
#' has take the key of `y`, the two keys are of one kind and, for factors, of
#' the same levels in the same order.
#'
#' @section Matches:
#' `relationship` states how many rows of the other table each row may
#' match: `"many_to_one"`, the default, lets each row of `x` match one row of
#' `y` at most, as a lookup of `y` by its key does; `"one_to_one"`,
#' `"one_to_many"`, and `"many_to_many"` state the others. `must_match`
#' requires every row of `x`, of `y`, or of both to match. A call whose
#' matches break either is an error that names the rows. A semi and an anti
#' join take the defaults of both.
#'
#' @section Rows and columns:
#' The rows of the result are in the order of `x`, each row's matches in the
#' order of `y`, and the rows that only `y` has last, for any number of
#' threads. The columns are those of `x`, with the keys in their places under
#' the names of `x`, then those of `y` outside its keys, in the order of `y`.
#' A column of `y` whose name `x` holds is an error unless `suffix_y` gives
#' it a name of its own, such as `sbp_y` for `suffix_y = "_y"`.
#'
#' @section Result type:
#' The result is a value of the type of `x` where the call guarantees that
#' each of its rows is a row of `x`, at most once, and the type admits the
#' columns of `y` that it adds: a semi and an anti join; a left and an inner
#' join whose `relationship` is `"many_to_one"` or `"one_to_one"`; and a right
#' and a full join with such a `relationship` and a `must_match` of `"y"` or
#' `"both"`. The type admits the columns of `y` where it is open and declares
#' none of their names. A semi and an anti join keep the identity of `x`.
#' Every other result is a [Raven], whose columns keep the declared types,
#' units, and descriptions of the columns of a named type.
#'
#' The columns of a table that the join fills with missing cells, those of
#' `y` in a left join, of `x` in a right join, and of both in a full join,
#' take the optional form of their types, `type_double(min = 0)` becoming
#' `type_option(type_double(min = 0))`, unless `must_match` requires the
#' other table's rows to match. The key of a right and a full join stores the
#' least type that admits the cells of both keys. Each column keeps the unit
#' and the description of its table, and a key those of `x`. The types follow
#' from the call and the two tables' types alone: a join whose rows all match
#' changes them too. After a join that changes a column's type, one message
#' lists each such column with its two types and counts the rows that match
#' none (`join_types`, of the condition class `r8_types`); `must_match` and
#' `how = "inner"` keep the types.
#'
#' @section Rules:
#' The result keeps, unchecked, the rules of each table whose rows it holds
#' whole: those of `x` in a left, a semi, and an anti join, those of `y` in a
#' right join, both tables' in an inner join, and none in a full join, unless
#' `must_match` requires the other table's rows to match. The rules of `y`
#' read its columns under their names in the result.
#'
#' The IDs of a table's rules are distinct. A rule of `y` whose ID another rule
#' of the result has takes a number after its ID, such as `BP_2`, and a rule of
#' `y` that equals a rule of `x` is held once.
#'
#' After a join of tables with rules, one message names the rules kept, with
#' their new IDs, held once, and left (`join_rules`, of the condition class
#' `r8_rules`); [r8rules()] lists the result's rules, and [r8set_rules()] sets
#' them, checked on every row.
#'
#' @section Dry run:
#' [r8dry_run()] of a call of `r8join()` reads and matches the keys, runs
#' every check of the call, and gathers no cell: it gives the rows of the
#' result, each column of both tables before and after, the keys, the rows of
#' each table that match none and that match several rows of the other, the
#' strictest `relationship` that the matches satisfy, the result's type, and
#' the rules that the result keeps and leaves. A call that the join refuses
#' is refused with the same error.
#'
#' @section Plan:
#' [r8explain()] of a call of `r8join()` reads and matches the keys and runs
#' every check of the call, as the dry run does, and gives the plan of the
#' call: the stages `check`, `encode`, `match`, `verify` where the call checks
#' a match, `pair`, `gather`, and `assemble`, with the rows of each table and
#' of the result, the rows of `x` that match none, and the kind of the index
#' of `y`. [r8bench()] records the plan of each join that its expression runs,
#' with the times of its stages.
#'
#' @param x A value of a table.
#' @param y A value of a table.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param by Optional Character: The key columns of `x`, by name; `NULL`
#'   takes the names that `x` and `y` share.
#' @param by_y Optional Character: The key columns of `y`, by name, in the
#'   order of `by`; `NULL` takes the names of `by`.
#' @param how Character \{"left", "inner", "right", "full", "semi", "anti"\}:
#'   The kind of join.
#' @param relationship Character \{"many_to_one", "one_to_one", "one_to_many",
#'   "many_to_many"\}: How many rows of the other table each row may match.
#' @param must_match Character \{"none", "x", "y", "both"\}: The tables whose
#'   every row matches a row of the other.
#' @param suffix_y Optional Character: The suffix of the names of the columns
#'   of `y` outside its keys whose names `x` holds.
#' @param n_threads Optional Integer [1, Inf): The threads that the work in
#'   Rust may use; `NULL` takes the setting `n_threads` ([r8setting()]), the
#'   option `r8.n_threads` or the built-in count. A result is the same for any
#'   number of threads.
#' @param verbosity Integer [0, Inf): 0 writes no message and signals none,
#'   and 1 the messages of the keys taken by default (`join_by_default`), of
#'   the rules that the result keeps and leaves (`join_rules`), and of the
#'   column types that it changes (`join_types`).
#'
#' @return A value of the type of `x` or a [Raven] (see Result type).
#'
#' @examples
#' visits <- Raven(
#'   patient_id = c(1L, 1L, 2L, 3L, NA),
#'   sbp = c(120, 135, 118, 141, 125)
#' )
#' patients <- Raven(
#'   patient_id = 1:3,
#'   sex = factor(c("f", "m", "f"))
#' )
#' # The keys are the names that both tables share, here `patient_id`.
#' r8join(visits, patients)
#' r8join(visits, patients, by = "patient_id", how = "inner")
#' r8join(patients, visits, by = "patient_id", how = "semi")
#' # What the join gives, before it runs: its rows, columns, and matches.
#' r8dry_run(r8join(visits, patients))
#' # How the join runs: its stages, in Rust and in R.
#' r8explain(r8join(visits, patients))
#' # The visit without a patient is an error.
#' try(r8join(visits, patients, by = "patient_id", must_match = "x"))
#'
#' @export
r8join <- function(
  x = arg(type_dyn(Table), description = "An R8 table."),
  y = arg(type_dyn(Table), description = "An R8 table."),
  ...,
  by = arg(
    type_vec(type_character()),
    NULL,
    description = "The key columns of `x`, by name; `NULL` takes the names that `x` and `y` share.",
    columns_of = "x"
  ),
  by_y = arg(
    type_vec(type_character()),
    NULL,
    description = "The key columns of `y`, in the order of `by`; `NULL` takes the names of `by`.",
    columns_of = "y"
  ),
  how = arg(
    type_character(
      values = c("left", "inner", "right", "full", "semi", "anti")
    ),
    "left",
    description = "The kind of join."
  ),
  relationship = arg(
    type_character(
      values = c("many_to_one", "one_to_one", "one_to_many", "many_to_many")
    ),
    "many_to_one",
    description = "How many rows of the other table each row may match."
  ),
  must_match = arg(
    type_character(values = c("none", "x", "y", "both")),
    "none",
    description = "The tables whose every row matches a row of the other."
  ),
  suffix_y = arg(
    type_character(),
    NULL,
    description = "The suffix of the names of the columns of `y` that `x` holds; `NULL` adds none."
  ),
  n_threads = arg(
    type_integer(min = 1L),
    NULL,
    description = paste(
      "The threads that the work in Rust may use; `NULL` takes the setting",
      "`n_threads` (`r8setting()`), the option `r8.n_threads` or the",
      "built-in count."
    )
  ),
  verbosity = arg(
    type_integer(min = 0L, whole_doubles = TRUE),
    1L,
    description = "0 writes no message; 1 the keys taken by default, the rules that the result keeps and leaves, and the column types that it changes."
  )
) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  rust()
} # /R8::r8join


# %% merge.r8_table ----
#' @export
merge.r8_table <- function(x, y, ...) {
  r8_fail("merge_of_table")
}
