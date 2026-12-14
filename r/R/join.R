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
#' `r8_rules`); [r8rules()] lists the result's rules, and `r8to_raven(x, rules = )` sets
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
#' @param x An R8 table.
#' @param y An R8 table.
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
#'   of `y` outside its keys whose names `x` holds; `NULL` adds none.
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
  x = arg(type_dyn(Table), description = TABLE_DESCRIPTIONS[["table"]]),
  y = arg(type_dyn(Table), description = TABLE_DESCRIPTIONS[["table"]]),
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
    description = TABLE_DESCRIPTIONS[["by_y"]],
    columns_of = "y"
  ),
  how = arg(
    type_character(
      values = c("left", "inner", "right", "full", "semi", "anti")
    ),
    "left",
    description = TABLE_DESCRIPTIONS[["how"]]
  ),
  relationship = arg(
    type_character(
      values = c("many_to_one", "one_to_one", "one_to_many", "many_to_many")
    ),
    "many_to_one",
    description = TABLE_DESCRIPTIONS[["relationship"]]
  ),
  must_match = arg(
    type_character(values = c("none", "x", "y", "both")),
    "none",
    description = TABLE_DESCRIPTIONS[["must_match"]]
  ),
  suffix_y = arg(
    type_character(),
    NULL,
    description = TABLE_DESCRIPTIONS[["suffix_y"]]
  ),
  n_threads = arg(
    type_integer(min = 1L),
    NULL,
    description = TABLE_DESCRIPTIONS[["n_threads"]]
  ),
  verbosity = arg(
    type_integer(min = 0L, whole_doubles = TRUE),
    1L,
    description = TABLE_DESCRIPTIONS[["verbosity_join"]]
  )
) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  rust()
} # /R8::r8join


# %% r8join_asof ----
#' Join each row to the nearest row before or after it
#'
#' `r8join_asof()` pairs each row of `x` with the rows of `y` of the same
#' keys whose ordered value is the nearest at or before its own, or at or
#' after it: each visit with the last lab before it. `asof` names the ordered
#' column of `x`, and `asof_y` that of `y` where its name differs. The keys
#' `by` and `by_y`, `how`, `relationship`, `must_match`, and `suffix_y` are
#' those of [r8join()].
#'
#' @section Ordered match:
#' `search_direction = "backward"` matches the row of `y` whose ordered value
#' is the greatest at or before that of `x`, and `"forward"` the least at or
#' after it. `allow_exact_matches = FALSE` leaves out a row of `y` whose
#' value equals that of `x`. `max_distance` bounds the distance, inclusive: a
#' number for columns of numbers, and a `difftime` for dates and date-times,
#' which converts to whole days for dates and to whole microseconds for
#' date-times where its decimal names a whole number of them, as
#' `as.difftime(0.1, units = "hours")` names 6 minutes, and is refused
#' otherwise. The rows of `y` tied at the matched value all
#' match, in the order of `y`, and `relationship` counts them. A missing or
#' `NaN` ordered value matches no row.
#'
#' The ordered columns are numbers, dates, date-times, or civil date-times, of
#' one kind and one unit in both tables. A column of `y` outside its keys,
#' its ordered column included, whose name `x` holds is an error unless
#' `suffix_y` gives it a name of its own.
#'
#' @section Keys:
#' Without `by`, the keys are the columns whose names `x` and `y` share other
#' than the ordered columns, and a message names them (`join_by_default`).
#' `by = character()` matches by the ordered columns alone.
#'
#' @section Dry run and plan:
#' [r8dry_run()] and [r8explain()] of a call of `r8join_asof()` read and match
#' the keys, as for [r8join()]. The plan's stage `match` states the ordered
#' match, such as `visit_date >= lab_date`, and the kind of its search.
#'
#' @section Memory:
#' The join sorts the rows of each group of `y` by the ordered column, a
#' group of 65,536 rows or more by R8's radix sort, which copies its rows and
#' their keys: 20 bytes a row where the keys differ in their lowest 32 bits
#' alone, as integers of one sign do, and 48 bytes a row otherwise. Where
#' those copies do not fit within the setting `memory_limit` ([r8setting()]),
#' the join sorts each such group in place, which copies nothing: a group of
#' 33,554,432 rows of random integers sorted in place in about 800 ms on one
#' thread of an Apple M5, about 1 to 6 times the time of the radix sort on 4
#' threads. Where the sizes of the tables call for a sorted merge, the join
#' sorts the rows of `x` by key and ordered value; where that sort does not
#' fit, the join searches `y` for each row of `x`. Each gives the same rows,
#' and a message states each sort that memory refused, its need and the
#' limit, and the path taken in its place, with the time that the sorts in
#' place took (`join_sort_memory`, of the condition class `r8_cost`). A table
#' in the order of its keys and its ordered column takes no sort.
#'
#' @param x An R8 table.
#' @param y An R8 table.
#' @param asof Character: The ordered column of `x`.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param by Optional Character: The key columns of `x`, by name; `NULL`
#'   takes the names that `x` and `y` share other than the ordered columns,
#'   and `character()` none.
#' @param by_y Optional Character: The key columns of `y`, by name, in the
#'   order of `by`; `NULL` takes the names of `by`.
#' @param asof_y Optional Character: The ordered column of `y`; `NULL` takes
#'   the name of `asof`.
#' @param search_direction Character \{"backward", "forward"\}: Whether each
#'   row matches the nearest row of `y` at or before its value, or at or after
#'   it.
#' @param allow_exact_matches Logical: Whether a row of `y` whose ordered
#'   value equals that of `x` matches.
#' @param max_distance Optional Numeric or `difftime`: The greatest distance
#'   of a match, inclusive: a number for columns of numbers, a `difftime` for
#'   dates and date-times; `NULL` bounds none.
#' @param how Character \{"left", "inner", "right", "full", "semi", "anti"\}:
#'   The kind of join.
#' @param relationship Character \{"many_to_one", "one_to_one", "one_to_many",
#'   "many_to_many"\}: How many rows of the other table each row may match.
#' @param must_match Character \{"none", "x", "y", "both"\}: The tables whose
#'   every row matches a row of the other.
#' @param suffix_y Optional Character: The suffix of the names of the columns
#'   of `y` outside its keys whose names `x` holds; `NULL` adds none.
#' @param n_threads Optional Integer [1, Inf): The threads that the work in
#'   Rust may use; `NULL` takes the setting `n_threads` ([r8setting()]), the
#'   option `r8.n_threads` or the built-in count. A result is the same for any
#'   number of threads.
#' @param verbosity Integer [0, Inf): 0 writes no message and signals none,
#'   and 1 the messages of [r8join()] and of a sort that memory refused
#'   (`join_sort_memory`).
#'
#' @return A value of the type of `x` or a [Raven], as for [r8join()].
#'
#' @examples
#' visits <- Raven(
#'   patient_id = c(1L, 1L, 2L),
#'   visit_date = as.Date(c("2026-01-10", "2026-03-02", "2026-02-15"))
#' )
#' labs <- Raven(
#'   patient_id = c(1L, 1L, 2L, 2L),
#'   lab_date = as.Date(c("2026-01-05", "2026-01-20", "2026-02-01", "2026-02-20")),
#'   hba1c = c(6.1, 6.4, 7.2, 7.0)
#' )
#' # Each visit with the last lab on or before its day.
#' r8join_asof(
#'   visits, labs,
#'   by = "patient_id", asof = "visit_date", asof_y = "lab_date"
#' )
#' # The last lab within 30 days before the visit.
#' r8join_asof(
#'   visits, labs,
#'   by = "patient_id", asof = "visit_date", asof_y = "lab_date",
#'   max_distance = as.difftime(30, units = "days")
#' )
#' # The first lab after the visit.
#' r8join_asof(
#'   visits, labs,
#'   by = "patient_id", asof = "visit_date", asof_y = "lab_date",
#'   search_direction = "forward", allow_exact_matches = FALSE
#' )
#'
#' @export
r8join_asof <- function(
  x = arg(type_dyn(Table), description = TABLE_DESCRIPTIONS[["table"]]),
  y = arg(type_dyn(Table), description = TABLE_DESCRIPTIONS[["table"]]),
  asof = arg(
    type_character(),
    description = "The ordered column of `x`.",
    columns_of = "x"
  ),
  ...,
  by = arg(
    type_vec(type_character()),
    NULL,
    description = "The key columns of `x`, by name; `NULL` takes the names that `x` and `y` share other than the ordered columns.",
    columns_of = "x"
  ),
  by_y = arg(
    type_vec(type_character()),
    NULL,
    description = TABLE_DESCRIPTIONS[["by_y"]],
    columns_of = "y"
  ),
  asof_y = arg(
    type_character(),
    NULL,
    description = "The ordered column of `y`; `NULL` takes the name of `asof`.",
    columns_of = "y"
  ),
  search_direction = arg(
    type_character(values = c("backward", "forward")),
    "backward",
    description = "Whether each row matches the nearest row of `y` at or before its value, or at or after it."
  ),
  allow_exact_matches = arg(
    type_logical(),
    TRUE,
    description = "Whether a row of `y` whose ordered value equals that of `x` matches."
  ),
  max_distance = arg(
    default = NULL,
    description = "The greatest distance of a match, inclusive: a number for columns of numbers, and a `difftime` for dates and date-times; `NULL` bounds none."
  ),
  how = arg(
    type_character(
      values = c("left", "inner", "right", "full", "semi", "anti")
    ),
    "left",
    description = TABLE_DESCRIPTIONS[["how"]]
  ),
  relationship = arg(
    type_character(
      values = c("many_to_one", "one_to_one", "one_to_many", "many_to_many")
    ),
    "many_to_one",
    description = TABLE_DESCRIPTIONS[["relationship"]]
  ),
  must_match = arg(
    type_character(values = c("none", "x", "y", "both")),
    "none",
    description = TABLE_DESCRIPTIONS[["must_match"]]
  ),
  suffix_y = arg(
    type_character(),
    NULL,
    description = TABLE_DESCRIPTIONS[["suffix_y"]]
  ),
  n_threads = arg(
    type_integer(min = 1L),
    NULL,
    description = TABLE_DESCRIPTIONS[["n_threads"]]
  ),
  verbosity = arg(
    type_integer(min = 0L, whole_doubles = TRUE),
    1L,
    description = TABLE_DESCRIPTIONS[["verbosity_join"]]
  )
) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  rust()
} # /R8::r8join_asof


# %% r8join_overlap ----
#' Join each point to the intervals that hold it
#'
#' `r8join_overlap()` pairs a point of one table with each interval of the
#' other, of the same keys, that holds it: each event with the hospital stay
#' during which it happened. `point` names the column of the points of `x`
#' and `endpoints_y` the columns of the start and the end of the intervals of
#' `y`; or `endpoints` names the start and the end of the intervals of `x` and
#' `point_y` the points of `y`. `bounds` states whether each end of an
#' interval is in it, and has no default. The keys `by` and `by_y`, `how`,
#' `relationship`, `must_match`, and `suffix_y` are those of [r8join()].
#'
#' @section Ordered match:
#' `bounds = "[]"` holds both ends, `"[)"` the start and not the end, `"(]"`
#' the end and not the start, and `"()"` neither. Each row matches the rows of
#' the other table that hold it, or that it holds, in the order of `y`, and
#' `relationship` counts them. An interval whose start is after its end is an
#' error that names its rows. An interval of a missing or `NaN` endpoint
#' matches no row, and a message counts its rows (`join_endpoints_missing`,
#' of the condition class `r8_cost`). A missing or `NaN` point matches no row.
#'
#' The point and the endpoints are numbers, dates, date-times, or civil
#' date-times, of one kind and one unit in both tables.
#'
#' @section Keys:
#' Without `by`, the keys are the columns whose names `x` and `y` share other
#' than the point and the endpoints, and a message names them
#' (`join_by_default`). `by = character()` matches by the point and the
#' interval alone.
#'
#' @section Dry run and plan:
#' [r8dry_run()] and [r8explain()] of a call of `r8join_overlap()` read and
#' match the keys, as for [r8join()]. The plan's stage `match` states the
#' ordered match, such as `event_date in [admitted, discharged]`.
#'
#' @section Memory:
#' The join sorts the rows of each group of `y` by the start of its
#' intervals, or by its points where `y` holds the points, a group of 65,536
#' rows or more by R8's radix sort, which copies its rows and their keys, as
#' for [r8join_asof()]. Where those copies do not fit within the setting
#' `memory_limit` ([r8setting()]), the join sorts each such group in place,
#' which copies nothing: a group of 33,554,432 rows of random integers sorted
#' in place in about 800 ms on one thread of an Apple M5, about 1 to 6 times
#' the time of the radix sort on 4 threads. The join gives the same rows, and
#' a message states the sort in place, the time it took, the need, and the
#' limit (`join_sort_memory`, of the condition class `r8_cost`). A `y` in the
#' order of its keys and its start or point takes no sort.
#'
#' @inheritParams r8join_asof
#' @param point Optional Character: The column of the points of `x`, with
#'   `endpoints_y`.
#' @param point_y Optional Character: The column of the points of `y`, with
#'   `endpoints`.
#' @param endpoints Optional Character: The columns of the start and the end
#'   of the intervals of `x`, in that order, with `point_y`.
#' @param endpoints_y Optional Character: The columns of the start and the
#'   end of the intervals of `y`, in that order, with `point`.
#' @param bounds Character \{"[]", "[)", "(]", "()"\}: Whether the start and
#'   the end of an interval are in it. A call that omits it is refused
#'   (`join_bounds_missing`).
#' @param by Optional Character: The key columns of `x`, by name; `NULL`
#'   takes the names that `x` and `y` share other than the point and the
#'   endpoints, and `character()` none.
#' @param verbosity Integer [0, Inf): 0 writes no message and signals none,
#'   and 1 the messages of [r8join()], of the intervals of a missing endpoint
#'   (`join_endpoints_missing`), and of a sort that memory refused
#'   (`join_sort_memory`).
#'
#' @return A value of the type of `x` or a [Raven], as for [r8join()].
#'
#' @examples
#' stays <- Raven(
#'   patient_id = c(1L, 1L, 2L),
#'   admitted = as.Date(c("2026-01-01", "2026-02-10", "2026-01-15")),
#'   discharged = as.Date(c("2026-01-08", "2026-02-14", "2026-01-20"))
#' )
#' events <- Raven(
#'   patient_id = c(1L, 1L, 2L),
#'   event_date = as.Date(c("2026-01-08", "2026-01-09", "2026-01-15"))
#' )
#' # The stay that holds each event, its days of admission and discharge
#' # included.
#' r8join_overlap(
#'   events, stays,
#'   by = "patient_id", point = "event_date",
#'   endpoints_y = c("admitted", "discharged"), bounds = "[]"
#' )
#' # Each stay with the events during it, the day of discharge left out.
#' r8join_overlap(
#'   stays, events,
#'   by = "patient_id", endpoints = c("admitted", "discharged"),
#'   point_y = "event_date", bounds = "[)", relationship = "one_to_many"
#' )
#'
#' @export
r8join_overlap <- function(
  x = arg(type_dyn(Table), description = TABLE_DESCRIPTIONS[["table"]]),
  y = arg(type_dyn(Table), description = TABLE_DESCRIPTIONS[["table"]]),
  bounds = arg(
    type_character(values = c("[]", "[)", "(]", "()")),
    description = "Whether the start and the end of an interval are in it."
  ),
  ...,
  by = arg(
    type_vec(type_character()),
    NULL,
    description = "The key columns of `x`, by name; `NULL` takes the names that `x` and `y` share other than the point and the endpoints.",
    columns_of = "x"
  ),
  by_y = arg(
    type_vec(type_character()),
    NULL,
    description = TABLE_DESCRIPTIONS[["by_y"]],
    columns_of = "y"
  ),
  point = arg(
    type_character(),
    NULL,
    description = "The column of the points of `x`, with `endpoints_y`.",
    columns_of = "x"
  ),
  point_y = arg(
    type_character(),
    NULL,
    description = "The column of the points of `y`, with `endpoints`.",
    columns_of = "y"
  ),
  endpoints = arg(
    type_vec(type_character()),
    NULL,
    description = "The columns of the start and the end of the intervals of `x`, with `point_y`.",
    columns_of = "x"
  ),
  endpoints_y = arg(
    type_vec(type_character()),
    NULL,
    description = "The columns of the start and the end of the intervals of `y`, with `point`.",
    columns_of = "y"
  ),
  how = arg(
    type_character(
      values = c("left", "inner", "right", "full", "semi", "anti")
    ),
    "left",
    description = TABLE_DESCRIPTIONS[["how"]]
  ),
  relationship = arg(
    type_character(
      values = c("many_to_one", "one_to_one", "one_to_many", "many_to_many")
    ),
    "many_to_one",
    description = TABLE_DESCRIPTIONS[["relationship"]]
  ),
  must_match = arg(
    type_character(values = c("none", "x", "y", "both")),
    "none",
    description = TABLE_DESCRIPTIONS[["must_match"]]
  ),
  suffix_y = arg(
    type_character(),
    NULL,
    description = TABLE_DESCRIPTIONS[["suffix_y"]]
  ),
  n_threads = arg(
    type_integer(min = 1L),
    NULL,
    description = TABLE_DESCRIPTIONS[["n_threads"]]
  ),
  verbosity = arg(
    type_integer(min = 0L, whole_doubles = TRUE),
    1L,
    description = "0 writes no message; 1 the keys taken by default, the intervals of a missing endpoint, the rules that the result keeps and leaves, and the column types that it changes."
  )
) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  rust()
} # /R8::r8join_overlap

# %% merge.r8_table ----
#' @export
merge.r8_table <- function(x, y, ...) {
  r8_fail("merge_of_table")
}
