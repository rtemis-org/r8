//! The functions of tables, those that convert a value to a type, those of table
//! files, and the generics `map`, `select`, and `drop`. The body of a function of tables is in
//! the host's binding, over [`crate::table`]; each host writes the bodies of
//! the conversions and of the functions of files ([`put_host()`]), and the impls
//! of the generics.

use super::{Arg, Own, Param, bare, built, namespace_spec, own, params, text, typed, verbosity};
use crate::ir::build::{
    BodySpec, DispatchSpec, FunctionSpec, GenericSpec, MethodParams, MethodSpec, Observed,
    ResultRule, TypeSpec, character, function, generic_def, host_class, integer, logical, vec,
};
use crate::ir::{ClassSystem, FieldType, Literal};

/// Declares the functions, then the generics that call them.
pub(super) fn declare(own: &mut Own) {
    selections(own);
    joins(own);
    rows(own);
    columns(own);
    reshapes(own);
    maps(own);
    conversions(own);
    files(own);
}

/// `(name, description, parameters, result)`: declares a function that takes a
/// table and gives one, with the rule of its result. A member that every
/// function of tables has is added here, and a member that none has is absent
/// here.
fn put(own: &mut Own, name: &str, description: &str, params: Vec<Param>, result: ResultRule) {
    let returns = Some(any_table());
    put_function(own, name, description, params, BodySpec::Rust, returns);
    own.results.insert(name.into(), result);
}

/// `(name, description, parameters, return type, result)`: declares a function
/// whose body each host writes in its own language. A function without a
/// return type states what it gives by the rule of its result alone.
fn put_host(
    own: &mut Own,
    name: &str,
    description: &str,
    params: Vec<Param>,
    returns: Option<FieldType>,
    result: ResultRule,
) {
    put_function(own, name, description, params, BodySpec::Host, returns);
    own.results.insert(name.into(), result);
    own.host_bodies.insert(name.into(), &[]);
}

fn put_function(
    own: &mut Own,
    name: &str,
    description: &str,
    params: Vec<Param>,
    body: BodySpec,
    returns: Option<FieldType>,
) {
    let spec = FunctionSpec {
        name: Some(name.into()),
        namespace: namespace_spec(),
        body,
        params: &params,
        refuses_dots: false,
        unchecked_return: None,
        masked: None,
        return_type: returns.map(TypeSpec::Type),
        rules: Ok(Vec::new()),
        ensures: Ok(Vec::new()),
        description: text(description),
        version: 1,
        typed: Some("mixed".into()),
    };
    let def = built(function(spec, Observed::R, &*own.lookup()), name).decl;
    own.put_function(def);
}

/// `(name, description, parameters, dispatched, result)`: declares a generic
/// that dispatches on its first two parameters, with the rule of its result.
fn put_generic(
    own: &mut Own,
    name: &str,
    description: &str,
    params: Vec<Param>,
    on: [&str; 2],
    result: ResultRule,
) {
    let spec = GenericSpec {
        name: Some(name.into()),
        namespace: namespace_spec(),
        method: MethodSpec {
            params: MethodParams::Params(&params),
            description: text(description),
            default_impl: None,
            stochastic: false,
            dispatch: DispatchSpec::Names(on.map(Into::into).into()),
            return_type: None,
            rules: Ok(Vec::new()),
            ensures: Ok(Vec::new()),
        },
        existing: None,
        masked: None,
    };
    let def = built(generic_def(spec, Observed::R, &*own.lookup()), name).decl;
    own.put_trait(def);
    own.results.insert(name.into(), result);
}

/// A value of any table type.
fn any_table() -> FieldType {
    FieldType::Dyn {
        r#trait: own("Table"),
    }
}

/// `name = arg(type_dyn(Table))`.
fn table(name: &'static str) -> Arg {
    typed(name, any_table()).described("An R8 table.")
}

fn string() -> FieldType {
    character(None, None).expect("a type")
}

/// Any number of texts.
fn strings() -> FieldType {
    vec(string(), None, None, false).expect("a type")
}

/// Any number of texts, each once.
fn distinct() -> FieldType {
    vec(string(), None, None, true).expect("a type")
}

/// `name`, one of `values`, the first by default.
fn choice<const N: usize>(name: &'static str, values: [&str; N]) -> Arg {
    let first = Literal::Character(values[0].into());
    one_of(name, values).or(first)
}

/// `name`, one of `values`.
fn one_of<const N: usize>(name: &'static str, values: [&str; N]) -> Arg {
    let values = values.map(String::from).into();
    typed(name, character(None, Some(values)).expect("a type"))
}

/// `name`, true or false, `default` by default.
fn flag(name: &'static str, default: bool) -> Arg {
    typed(name, logical()).or(Literal::Logical(default))
}

/// The parameters of R8's functions that change how a call works and what it prints, and
/// neither its result nor its refusal.
const WITHOUT_RESULT: [&str; 2] = ["n_threads", "verbosity"];

/// Whether the argument of the parameter `name` of one of R8's functions of tables can change
/// the result. The key of a workflow's step reads those that can
/// ([`crate::identity::step::function_key()`]).
pub fn changes_result(name: &str) -> bool {
    !WITHOUT_RESULT.contains(&name)
}

fn n_threads() -> Arg {
    typed(
        "n_threads",
        integer(Some(1.0), None, None, false).expect("a type"),
    )
    .or_null()
    .described("The threads that the work in Rust may use; `NULL` takes the setting `n_threads` (`r8setting()`), the option `r8.n_threads` or the built-in count.")
}

/// The functions of the generics `select` and `drop`, and the generics.
fn selections(own: &mut Own) {
    let verbosity_rules =
        || verbosity().described("0 writes no message; 1 the rules that the result leaves.");
    let named = |description| {
        typed("columns", distinct())
            .described(description)
            .columns_of("x")
    };
    let each = |description| bare("columns").described(description);
    let functions = [
        (
            "select_names",
            "The columns of a table, by name.",
            named("The columns, by name, each once."),
            ResultRule::Selected,
        ),
        (
            "drop_names",
            "A table without the columns named.",
            named("The columns to leave out, by name, each once."),
            ResultRule::Dropped,
        ),
        (
            "select_each",
            "The columns of a table that an each() value selects.",
            each("An each() value, which selects the columns."),
            ResultRule::Selected,
        ),
        (
            "drop_each",
            "A table without the columns that an each() value selects.",
            each("An each() value, which selects the columns to leave out."),
            ResultRule::Dropped,
        ),
        (
            "select_list",
            "The columns of a table that the items of a list give, names and each() values.",
            each(
                "A list of names and each() values, whose columns the result holds in the order of the items, each once.",
            ),
            ResultRule::Selected,
        ),
        (
            "drop_list",
            "A table without the columns that the items of a list give, names and each() values.",
            each("A list of names and each() values, whose columns the result leaves out."),
            ResultRule::Dropped,
        ),
    ];
    for (name, description, columns, result) in functions {
        let params = params([table("x"), columns, verbosity_rules()], []);
        put(own, name, description, params, result);
    }
    let generics = [
        (
            "select",
            "The columns of a table, by name, by each(), or by a list of both.",
            ResultRule::Selected,
        ),
        (
            "drop",
            "A table without the columns named, selected by each(), or given by a list of both.",
            ResultRule::Dropped,
        ),
    ];
    for (name, description, result) in generics {
        let x = typed("x", any_table());
        let params = params([x, bare("columns").columns_of("x")], [verbosity()]);
        put_generic(own, name, description, params, ["x", "columns"], result);
    }
}

/// The functions that join two tables.
fn joins(own: &mut Own) {
    let by = |description| {
        typed("by", strings())
            .or_null()
            .described(description)
            .columns_of("x")
    };
    let by_y = || {
        typed("by_y", strings())
            .or_null()
            .described("The key columns of `y`, by name, in the order of `by`; `NULL` takes the names of `by`.")
            .columns_of("y")
    };
    let how = || {
        choice("how", ["left", "inner", "right", "full", "semi", "anti"])
            .described("The kind of join.")
    };
    let relationship = || {
        choice(
            "relationship",
            ["many_to_one", "one_to_one", "one_to_many", "many_to_many"],
        )
        .described("How many rows of the other table each row may match.")
    };
    let must_match = || {
        choice("must_match", ["none", "x", "y", "both"])
            .described("The tables whose every row matches a row of the other.")
    };
    let suffix_y = || {
        typed("suffix_y", string()).or_null().described("The suffix of the names of the columns of `y` outside its keys whose names `x` holds; `NULL` adds none.")
    };
    let verbosity_join = || {
        verbosity().described("0 writes no message; 1 the keys taken by default, the rules that the result keeps and leaves, and the column types that it changes.")
    };
    let equal = params(
        [table("x"), table("y")],
        [
            by("The key columns of `x`, by name; `NULL` takes the names that `x` and `y` share."),
            by_y(),
            how(),
            relationship(),
            must_match(),
            suffix_y(),
            n_threads(),
            verbosity_join(),
        ],
    );
    put(
        own,
        "join",
        "The rows of two tables whose keys are equal, paired.",
        equal,
        ResultRule::Declared,
    );
    let asof = params(
        [
            table("x"),
            table("y"),
            typed("asof", string())
                .described("The ordered column of `x`.")
                .columns_of("x"),
        ],
        [
            by("The key columns of `x`, by name; `NULL` takes the names that `x` and `y` share other than the ordered columns."),
            by_y(),
            typed("asof_y", string())
                .or_null()
                .described("The ordered column of `y`; `NULL` takes the name of `asof`.")
                .columns_of("y"),
            choice("search_direction", ["backward", "forward"])
                .described("Whether each row matches the nearest row of `y` at or before its value, or at or after it."),
            flag("allow_exact_matches", true)
                .described("Whether a row of `y` whose ordered value equals that of `x` matches."),
            bare("max_distance")
                .or_null()
                .described("The greatest distance of a match, inclusive: a number for columns of numbers, and a `difftime` for dates and date-times; `NULL` bounds none."),
            how(),
            relationship(),
            must_match(),
            suffix_y(),
            n_threads(),
            verbosity_join(),
        ],
    );
    put(
        own,
        "join_asof",
        "Each row of a table paired with the rows of another of the same keys whose ordered value is the nearest before or after its own.",
        asof,
        ResultRule::Declared,
    );
    let point = |name, table, description| {
        typed(name, string())
            .or_null()
            .described(description)
            .columns_of(table)
    };
    let endpoints = |name, table, description| {
        typed(name, strings())
            .or_null()
            .described(description)
            .columns_of(table)
    };
    let overlap = params(
        [
            table("x"),
            table("y"),
            one_of("bounds", ["[]", "[)", "(]", "()"])
                .described("Whether the start and the end of an interval are in it."),
        ],
        [
            by("The key columns of `x`, by name; `NULL` takes the names that `x` and `y` share other than the point and the endpoints."),
            by_y(),
            point("point", "x", "The column of the points of `x`, with `endpoints_y`."),
            point("point_y", "y", "The column of the points of `y`, with `endpoints`."),
            endpoints("endpoints", "x", "The columns of the start and the end of the intervals of `x`, with `point_y`."),
            endpoints("endpoints_y", "y", "The columns of the start and the end of the intervals of `y`, with `point`."),
            how(),
            relationship(),
            must_match(),
            suffix_y(),
            n_threads(),
            verbosity().described("0 writes no message; 1 the keys taken by default, the intervals of a missing endpoint, the rules that the result keeps and leaves, and the column types that it changes."),
        ],
    );
    put(
        own,
        "join_overlap",
        "Each point of one table paired with the intervals of another of the same keys that hold it.",
        overlap,
        ResultRule::Declared,
    );
}

/// The key columns of the groups of a call.
fn by_groups(description: &'static str) -> Arg {
    typed("by", distinct())
        .or_null()
        .described(description)
        .columns_of("x")
}

/// `filter`, `sort`, `deduplicate`, `summarize`, and `pairwise_cor`.
fn rows(own: &mut Own) {
    let filter = params(
        [
            table("x"),
            bare("rule")
                .described("A `rule()` without `when`, true for the rows that the result keeps.")
                .columns_of("x"),
        ],
        [
            n_threads(),
            verbosity().described(
                "0 writes no message; 1 the aggregates of the rule whose value is missing, the rows left out because the rule is missing in them, or that the rule reads no column.",
            ),
        ],
    );
    put(
        own,
        "filter",
        "The rows of a table where a rule is true.",
        filter,
        ResultRule::OfX,
    );
    let sort = params(
        [
            table("x"),
            typed("by", strings())
                .described("The columns to sort by; the first decides, and each next one orders the rows that tie.")
                .columns_of("x"),
        ],
        [
            typed("descending", strings())
                .or_null()
                .described("The columns of `by` that descend; `NULL` is none.")
                .columns_of("x"),
            n_threads(),
            verbosity()
                .described("0 signals no message; 1 the changes of storage of the arguments."),
        ],
    );
    put(
        own,
        "sort",
        "The rows of a table in the order of key columns.",
        sort,
        ResultRule::OfX,
    );
    let deduplicate = params(
        [table("x")],
        [
            by_groups("The columns whose cells are compared; `NULL` compares every column."),
            verbosity().described("0 writes no message; 1 the memory that the comparison takes, where it is above half of the limit."),
        ],
    );
    put(
        own,
        "deduplicate",
        "The first row of each combination of values of a table's columns.",
        deduplicate,
        ResultRule::OfX,
    );
    let summarize = params(
        [
            table("x"),
            bare("aggregates").described("The entries, a list of calc() values, each named by the name of its column or unnamed."),
        ],
        [
            by_groups("The key columns whose groups the summaries are over."),
            n_threads(),
            verbosity().described("0 writes no message; 1 the changes of the values given and the calls of typed functions whose body is R code; 2 and above a line for each change."),
        ],
    );
    put(
        own,
        "summarize",
        "One row for each group of a table's rows by its keys, of the keys and the entries' summaries.",
        summarize,
        ResultRule::Declared,
    );
    let pairwise_cor = params(
        [
            table("x"),
            typed("columns", distinct())
                .described("The columns of numbers to correlate, two or more, by name, each once.")
                .columns_of("x"),
        ],
        [
            choice("coefficient", ["pearson", "spearman"]).described("The correlation of the numbers by Pearson, or that of their ranks by Spearman."),
            flag("skip_missing", false).described("Whether each pair leaves out the rows where one of its columns is missing."),
            n_threads(),
            verbosity().described("0 writes no message; 1 the memory that the correlations take, where it is above half of the limit."),
        ],
    );
    put(
        own,
        "pairwise_cor",
        "The correlation of each pair of columns of a table, one row for each pair.",
        pairwise_cor,
        ResultRule::Declared,
    );
}

/// A parameter without a type, whose argument the body reads, absent by
/// default.
fn given(name: &'static str, description: &'static str) -> Arg {
    bare(name).or_null().described(description)
}

/// `set`, `rename`, `set_levels`, `rename_levels`, `nan_to_missing`, `omit_missing`,
/// `require_nonmissing`, and `clean_names`.
fn columns(own: &mut Own) {
    let set = params(
        [
            table("x"),
            given("values", "The values of the columns: a list of vectors, each named by its column, and `calc()` values."),
        ],
        [
            by_groups("The key columns whose groups the aggregates of `calc()` entries are over."),
            given("unit", "The units of columns, by the names of the columns; a missing one removes a unit."),
            given("description", "The descriptions of columns, by the names of the columns; a missing one removes a description."),
            given("of", "The column whose original texts each column holds, by the names of the columns that hold them; a missing one removes it."),
            given("sensitive", "Whether columns are sensitive, by the names of the columns: a sensitive column shows no cell, and a column computed from it is sensitive too."),
            given("unique", "Whether the values of columns are unique, by the names of the columns: no two rows then hold one value, and missing values may repeat."),
            given("types", "The new types of columns, a list of field types named by the columns, such as `list(age = type_double())`: of a column that a vector of `values` adds or replaces, or of a column of `x` that no entry of `values` sets, whose values are converted to the type; a replaced column keeps its type otherwise."),
            n_threads(),
            flag("reorder_levels", false)
                .described("Re-codes a factor whose levels are its type's levels in another order to the declared order."),
            flag("round_to_microsecond", false)
                .described("Rounds a date-time below the microsecond to the nearest microsecond."),
            flag("convert_zones", false)
                .described("Gives each date-time in another zone than its type's the zone of the type, which keeps its instant."),
            verbosity().described("0 writes no message; 1 the summary of the changes of the values given and the calls of typed functions whose body is R code; 2 and above a line for each change."),
        ],
    );
    put(
        own,
        "set",
        "A table with columns added or replaced, each a vector or computed by a calc() value.",
        set,
        ResultRule::Declared,
    );
    let rename = params(
        [
            table("x"),
            typed("from", strings())
                .described("The columns to rename, by name, each once.")
                .columns_of("x"),
            typed("to", strings()).described("The new names, one for each column of `from`."),
        ],
        [verbosity().described("0 signals no message; 1 the changes of storage of the columns that take a declared name; 2 and above a line for each change.")],
    );
    put(
        own,
        "rename",
        "A table with columns under new names.",
        rename,
        ResultRule::Declared,
    );
    let of_levels = || {
        [
            table("x"),
            typed("column", string())
                .described("The column, by name.")
                .columns_of("x"),
        ]
    };
    let [x, column] = of_levels();
    let set_levels = params(
        [
            x,
            column,
            typed("levels", strings())
                .or_null()
                .described("The levels of the column, in their order, among them every level or text that a cell holds."),
        ],
        [verbosity().described("0 signals no message; 1 the levels that the call removes, which no cell holds.")],
    );
    put(
        own,
        "set_levels",
        "A table with a column of exactly the given levels, in their order.",
        set_levels,
        ResultRule::Declared,
    );
    let [x, column] = of_levels();
    let rename_levels = params(
        [
            x,
            column,
            typed("from", strings()).described("The levels to rename, each once."),
            typed("to", strings()).described("The new names, one for each level in `from`; levels of one new name become one level."),
        ],
        [verbosity().described("0 signals no message.")],
    );
    put(
        own,
        "rename_levels",
        "A table with levels of a column under new names.",
        rename_levels,
        ResultRule::Declared,
    );
    let nan_to_missing = params(
        [
            table("x"),
            typed("columns", distinct())
                .or_null()
                .described("The columns whose `NaN` become missing values, by name, each once; `NULL` takes every column of doubles.")
                .columns_of("x"),
        ],
        [verbosity().described("0 signals no message; 1 the number of the cells changed in each column.")],
    );
    put(
        own,
        "nan_to_missing",
        "A table with a missing value for each `NaN` of the given columns.",
        nan_to_missing,
        ResultRule::Declared,
    );
    let omit_missing = params(
        [
            table("x"),
            typed("columns", distinct())
                .or_null()
                .described("The columns whose missing values leave out their rows, by name, each once; `NULL` takes every column.")
                .columns_of("x"),
        ],
        [verbosity().described("0 signals no message; 1 the number of the rows left out.")],
    );
    put(
        own,
        "omit_missing",
        "The rows of a table that have a value in each of the given columns.",
        omit_missing,
        ResultRule::Declared,
    );
    let require_nonmissing = params(
        [
            table("x"),
            typed("columns", distinct())
                .or_null()
                .described("The columns that must have a value in every row, by name, each once; `NULL` takes every column.")
                .columns_of("x"),
        ],
        [],
    );
    put(
        own,
        "require_nonmissing",
        "A table whose given columns have a value in every row, where a missing one is refused.",
        require_nonmissing,
        ResultRule::Declared,
    );
    let styles = [
        "snake",
        "camel",
        "pascal",
        "upper_snake",
        "sentence",
        "title",
    ];
    let clean_names = params(
        [table("x")],
        [
            choice("style", styles).described("The style of the names."),
            flag("ascii", true).described("Whether the clean names are ASCII, with the letters of other scripts transliterated or dropped; `FALSE` keeps the letters of every script."),
            flag("keep_names", false).described("Whether each renamed column keeps its name before the cleaning, as its fact `source_name`."),
            typed("like", any_table())
                .or_null()
                .described("A table whose names the cleaning takes."),
            verbosity().described("0 signals no message; 1 the message of the names that lose characters or differ from `like`, and the changes of storage of the columns that take a declared name."),
        ],
    );
    put(
        own,
        "clean_names",
        "A table with the names of its columns cleaned in a style.",
        clean_names,
        ResultRule::Declared,
    );
}

/// `unpivot` and `pivot`.
fn reshapes(own: &mut Own) {
    let name = Literal::Character("name".into());
    let unpivot = params(
        [
            table("x"),
            bare("columns")
                .described("The stacked columns: a character vector of names, an `each()`, or a named list of either, one value column for each entry.")
                .columns_of("x"),
        ],
        [
            typed("names_to", string())
                .or(name)
                .described("The name of the names column."),
            typed("values_to", string())
                .or_null()
                .described("The name of the single value column; `NULL` gives `value`."),
            typed("labels", strings())
                .or_null()
                .described("The levels of the names column, one for each stacked column, or for each column of an entry, in order; `NULL` takes the names of the stacked columns of a single value column."),
            flag("drop_missing", false)
                .described("Drops the rows whose value cells are all missing."),
            choice("row_order", ["row_major", "column_major"])
                .described("The order of the rows of the result: the rows of each row of `x` together, or the rows of each stacked column together."),
            n_threads(),
            verbosity().described("0 writes no message; 1 the rules that the result leaves and the column types that the value columns widen."),
        ],
    );
    put(
        own,
        "unpivot",
        "The columns of a table stacked into one column, beside a column of their names.",
        unpivot,
        ResultRule::Declared,
    );
    let separator = Literal::Character("_".into());
    let pivot = params(
        [
            table("x"),
            typed("names_from", string())
                .described("The names column, whose values name the new columns.")
                .columns_of("x"),
        ],
        [
            typed("values_from", strings())
                .or_null()
                .described("The value columns, whose cells the new columns hold; `NULL` with `aggregates`.")
                .columns_of("x"),
            bare("aggregates")
                .or_null()
                .described("A list of `calc()` values, as `calcs()` gives, each reduced over the rows of each cell; `NULL` with `values_from`."),
            typed("by", strings())
                .or_null()
                .described("The id columns, whose groups give the rows of the result; `NULL` takes every column outside `names_from`, `values_from`, and the columns that `aggregates` reads.")
                .columns_of("x"),
            bare("fill")
                .or_null()
                .described("The value of the cells that no row gives, which each new column's type admits; `NULL` gives a missing value, or the aggregate of no rows."),
            typed("separator", string())
                .or(separator)
                .described("The text between the name of a value column or an entry and a name, in the names of the new columns of several value columns or entries."),
            n_threads(),
            verbosity().described("0 writes no message; 1 the id columns taken by default, the rules that the result leaves, and the new columns that store the optional form of their types."),
        ],
    );
    put(
        own,
        "pivot",
        "The values of a column spread across new columns, one row for each group of the id columns.",
        pivot,
        ResultRule::Declared,
    );
}

/// `map_columns`, and the generic `map`, whose methods for a table call it.
fn maps(own: &mut Own) {
    let map_columns = params(
        [
            table("x"),
            bare("f").described("A calc() value whose each() selects the columns mapped, or a typed function whose first parameter takes each column."),
            by_groups("The key columns whose groups the map is over."),
            bare("args")
                .or_null()
                .described("`NULL`: the columns give every argument, and calc() writes the others."),
            n_threads(),
            verbosity().described("0 writes no message; 1 the start and the end of a map longer than 0.2 s, and the calls of typed functions whose body is R code."),
        ],
        [],
    );
    put(
        own,
        "map_columns",
        "One row for each group of a table's rows by its keys, of the keys and a calc() value or a typed function of each other column.",
        map_columns,
        ResultRule::Mapped,
    );
    let map = params(
        [bare("x"), bare("f")],
        [
            typed("by", strings()).or_null().columns_of("x"),
            typed("args", host_class("list", "", ClassSystem::Implicit)).or_null(),
            n_threads(),
            verbosity(),
        ],
    );
    let description = "`f` of each item of `x`, in the container of its return type.";
    put_generic(own, "map", description, map, ["x", "f"], ResultRule::Mapped);
}

/// `name`, a value that gives named columns.
fn tabular(name: &'static str) -> Arg {
    let tabular = FieldType::Dyn {
        r#trait: own("Tabular"),
    };
    typed(name, tabular).described("A table: a value that gives named columns.")
}

/// The parameters that every function which reads cells of text takes.
fn missing_strings() -> Arg {
    let codes = ["", "NA"].map(|s| Literal::Character(s.into()));
    typed("missing_strings", strings())
        .or(Literal::List(codes.into()))
        .described("The texts of missing cells.")
}

fn max_levels(name: &'static str, description: &'static str) -> Arg {
    typed(name, integer(Some(1.0), None, None, false).expect("a type"))
        .or_null()
        .described(description)
}

fn time_zone() -> Arg {
    typed("time_zone", string())
        .or_null()
        .described("The IANA name of the time zone in which the date-times without an offset are read as instants; `NULL` reads them as civil date-times.")
}

/// `conform`, `update`, and `set_types`, whose bodies each host writes, since
/// they walk the host's own objects.
fn conversions(own: &mut Own) {
    let conform = params(
        [
            bare("x").described("The fields of a value, a list whose members are each named once."),
            bare("type").described("The struct type of the value."),
        ],
        [
            flag("reorder_levels", false)
                .described("Re-codes a factor whose levels are its type's levels in another order to the declared order."),
            flag("round_to_microsecond", false)
                .described("Rounds a date-time below the microsecond to the nearest microsecond."),
            flag("convert_zones", false)
                .described("Gives each date-time in another zone than its type's the zone of the type, which keeps its instant."),
            flag("remove_attributes", false)
                .described("Removes the attributes of a value beyond those of its stored form."),
            flag("drop_members", false)
                .described("Drops the members of a list that are no fields of its type."),
            verbosity().described("0 writes no message; 1 the summary of the changes that the permission arguments asked for; 2 and above a line for each change."),
        ],
    );
    put_host(
        own,
        "conform",
        "A value of a struct type made from a list of its fields.",
        conform,
        None,
        ResultRule::OfType,
    );
    let update = params(
        [bare("x").described("An R8 value, or a list that holds R8 values.")],
        [verbosity().described(
            "0 and 1 write no message; 2 and above the differences between the declarations.",
        )],
    );
    put_host(
        own,
        "update",
        "A value of an earlier declaration of its type as a value of the registered one.",
        update,
        None,
        ResultRule::SameAsX,
    );
    own.host_bodies.insert("conform".into(), &["x", "type"]);
    own.host_bodies.insert("update".into(), &["x"]);
    let set_types = params(
        [tabular("x")],
        [
            given("types", "The types of columns, a list of field types named by the columns."),
            choice("infer_types", ["none", "strict", "smart"])
                .described("How the other columns of text are read."),
            missing_strings(),
            given("missing_strings_in", "Further texts of missing cells, by column."),
            given("recode_in", "The values that texts read as, by column."),
            given("limits", "The factors of the limits of every column of numbers."),
            given("limits_in", "The factors of the limits of columns, by name."),
            max_levels("categorical_text_max_levels", "The most levels of an inferred column of text that is read as a factor."),
            max_levels("categorical_integer_max_levels", "The most levels of an inferred column of integer codes that is read as a factor."),
            typed("keep_text_in", strings())
                .or_null()
                .described("The columns whose original texts are kept, each in a column `<name>.text`."),
            time_zone(),
            verbosity().described("0 writes no message; 1 the types that the call inferred and the message of its memory."),
        ],
    );
    let raven = FieldType::Named {
        name: super::own("Raven"),
    };
    // The method of `Tabular`, which the standard traits declare.
    own.results.insert("to_raven".into(), ResultRule::AsRaven);
    put_host(
        own,
        "set_types",
        "A table whose columns of text are read as the types given or inferred.",
        set_types,
        Some(raven),
        ResultRule::Declared,
    );
}

/// `read_table` and `write_table`, whose bodies each host writes, since the
/// cells of a file become the host's own vectors.
fn files(own: &mut Own) {
    let file = |description| typed("file", string()).described(description);
    let format = || {
        one_of("format", ["csv", "tsv", "parquet"])
            .or_null()
            .described("The format; `NULL` takes it from the name of the file.")
    };
    let delimiter = |description: &'static str| {
        typed("delimiter", string())
            .or_null()
            .described(description)
    };
    let read_table = params(
        [file("The file. A CSV or TSV file whose name ends in `.gz` is decompressed.")],
        [
            given("type", "The table type of the result; `NULL` infers the types of the columns."),
            typed("columns", strings()).or_null().described("The columns to read, by name; `NULL` reads every column."),
            given("filter", "The condition of the rows to read, over any column of the file; `NULL` reads every row."),
            choice("infer_types", ["strict", "smart", "none"])
                .described("How the columns without a declared type are read."),
            missing_strings(),
            given("missing_strings_in", "Further texts of missing cells, by column."),
            flag("missing_if_quoted", true).described("Whether a missing code makes a quoted cell of a CSV or TSV file missing, as it does an unquoted one."),
            given("recode_in", "The values that texts read as, by column."),
            given("limits", "The factors of the limits of every column of numbers."),
            given("limits_in", "The factors of the limits of columns, by name."),
            max_levels("categorical_text_max_levels", "The most levels of an inferred column of text that is read as a factor."),
            max_levels("categorical_integer_max_levels", "The most levels of an inferred column of integer codes that is read as a factor."),
            typed("keep_text_in", strings()).or_null().described("The columns whose original texts are kept, each in a column `<name>.text`."),
            format(),
            typed("header", logical()).or_null().described("Whether the first line of a CSV or TSV file holds the names of the columns; `NULL` takes it for them, and refuses a line that looks like data. `FALSE` reads it as a row and names the columns `x_1`, `x_2`, and so on."),
            delimiter("The character between two cells of a CSV or TSV file; `NULL` is a tab for a TSV file, and finds that of a CSV file from its first lines."),
            one_of("encoding", ["UTF-8", "latin1", "windows-1252"])
                .or_null()
                .described("The encoding of a CSV or TSV file; `NULL` is UTF-8."),
            time_zone(),
            bare("descriptor")
                .or(Literal::Logical(true))
                .described("`TRUE` takes the file's descriptor where it has one, `FALSE` reads the cells alone, and a path takes that `.r8h` file."),
            verbosity().described("0 writes no message; 1 the message of the read and the message of its memory."),
        ],
    );
    put_host(
        own,
        "read_table",
        "The table of a CSV, TSV, or Parquet file.",
        read_table,
        Some(any_table()),
        ResultRule::Read,
    );
    let write_table = params(
        [tabular("x"), file("The file.")],
        [
            format(),
            delimiter("The character between two cells of a CSV or TSV file; `NULL` takes it from the format."),
            flag("descriptor", false)
                .described("Whether the write writes the table's descriptor."),
            flag("overwrite", false)
                .described("Whether the write replaces the files that exist."),
            verbosity().described("0 writes no message; 1 the message of the write, and those of a large descriptor and of a `.r8h` file that is kept beside the file."),
        ],
    );
    put_host(
        own,
        "write_table",
        "Writes a table to a CSV, TSV, or Parquet file, and gives the path.",
        write_table,
        Some(string()),
        ResultRule::Written,
    );
    // R's body takes a path with names or of a class, such as `fs_path`.
    for name in ["read_table", "write_table"] {
        own.host_bodies.insert(name.into(), &["file"]);
    }
}
