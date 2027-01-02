//! Operations on tables that take no expression of the rule dialect.
//!
//! - [`keys`]: the key of each cell of a column, a number of 64 bits whose
//!   order is the order of a sort and whose equality is the equality of
//!   grouping, of the set functions, and of joins;
//! - [`sets`]: the distinct values of a vector, by the equality of [`keys`];
//! - [`sort`]: the order of a table's rows by key columns, the sort of
//!   `r8sort()`;
//! - [`correlation`]: the ranks of the cells of a column, and the correlation of
//!   pairs of columns;
//! - [`distinct`]: the first row of each combination of the cells of columns;
//! - [`join`]: the rows of two tables whose keys are equal, paired, the join
//!   of `r8join()`;
//! - [`gather`]: the new columns of the cells of a host's columns at
//!   positions, the rows that a selection, a filter, a sort, a join, or a
//!   pivot gives;
//! - [`extract`]: the columns, the type, and the messages of the table that
//!   keeps some rows and some columns of a table, as `x[i, j]`, a selection, a
//!   filter, a sort, and the semi and the anti join make it;
//! - [`reshape`]: a table between its wide and its long form, the unpivot of
//!   `r8unpivot()`;
//! - [`assign`]: subset assignment, the decisions of a call that writes
//!   columns or cells of a table value, such as the storage of the cells that
//!   `x[i, j] <- value` writes;
//! - [`changes`]: what a call does to the columns of its table, for the dry
//!   run of a call whose result's columns each come from a column of the
//!   table or are new;
//! - [`convert`]: the conversion of a table value to a declared table type, the
//!   conversion of `r8convert()`;
//! - [`rename`]: new names for columns of a table value, the rename of
//!   `r8rename()` and `r8clean_names()`;
//! - [`levels`]: the calls that set or rename the levels of a categorical column by name,
//!   `r8set_levels()` and `r8rename_levels()`;
//! - [`nan_to_missing`]: what `r8nan_to_missing()` states of the cells that it changes;
//! - [`omit_missing`]: the rows without a missing value in some columns, the rows that
//!   `r8omit_missing()` keeps, and the refusal of `r8require_nonmissing()`;
//! - [`part`]: what a call checks of the columns that it changes, beside their
//!   cells: their units against their declarations, and the places of the rules
//!   that read them;
//! - [`facts`]: the units, the descriptions, and the `of` that a call states of
//!   the columns of a table, and the facts of the columns of its result;
//! - [`host_form`]: the refusals of a host's object given as a table: its row
//!   names, a column of no kind that R8 holds, and its count of rows;
//! - [`list`]: the shape of a list given as the columns of a table, the input
//!   of `r8convert(x, Raven)` of a named list, R8's impl of `From` of a list
//!   for `R8::Raven`.
//! - `row_scores`: an order of rows by a seed and their positions, which a sample
//!   takes;
//! - [`summary`]: the result of a summary of the groups of a table's rows,
//!   its key columns and its computed columns, each with its type and its
//!   facts, the result of `r8summarize()` and `r8map()`;
//! - [`owned`]: the tables and the columns that the core holds in its own memory;
//! - [`view`]: the tables that a host shows in viewers, by the pages of their cells and the
//!   rows of a condition in an order;
//! - [`argument_missing`]: the refusal of a call that omits a required
//!   argument, which words `bounds` of `r8join_overlap()` apart.
//!
//! The rest of the crate and `rtemis-r8-io` import [`keys`] and [`sets`]. Every
//! other module of `table` imports the rest of the crate, and no module of the
//! crate outside `src/table/` imports it, so that the module tree moves to a
//! crate of its own by a move of files; the test `table_layer.rs` of the crate
//! `rtemis-r8-tests` checks the imports.

pub mod assign;
pub mod bind;
pub mod changes;
pub mod chart;
pub mod columns;
pub mod convert;
pub mod correlation;
pub mod distinct;
pub mod distribution;
pub mod extract;
pub mod facts;
pub mod facts_dropped;
pub mod gather;
pub mod host_form;
mod input;
pub mod join;
pub mod keys;
pub mod levels;
pub mod list;
pub mod nan_to_missing;
pub mod omit_missing;
pub mod owned;
pub mod part;
pub mod rename;
pub mod reshape;
mod row_scores;
pub mod sets;
pub mod sort;
pub mod summary;
pub mod text_marks;
pub mod view;

/// The position of no row: the partner of a row of a join that matches none,
/// and the cell of a pivot that no row gives. A gather writes the column's
/// fill at it ([`gather::Fill`]).
pub const NONE: u32 = u32::MAX;

/// The refusal of a call of the typed function `function`, or of the method
/// `method` of the trait `function`, that does not give the argument of its
/// required parameter `parameter`: `join_bounds_missing` for `bounds` of
/// `R8::join_overlap`, which states what each of its values does, and
/// `call_argument_missing` otherwise
/// ([`crate::diagnostic::relations::argument_missing`]). `None` where `docs`
/// declares no such parameter.
pub fn argument_missing(
    docs: &impl crate::rules::TypeLookup,
    function: &crate::name::QualifiedName,
    method: Option<&str>,
    parameter: &str,
    s: &dyn crate::problem::Syntax,
) -> Option<crate::diagnostic::Diagnostic> {
    let d = crate::diagnostic::relations::argument_missing(docs, function, method, parameter, s)?;
    if method.is_none() && function.to_string() == "R8::join_overlap" && parameter == "bounds" {
        return Some(crate::diagnostic::Diagnostic::refusal(
            &join::JoinRefusal::BoundsMissing,
            s,
        ));
    }
    Some(d)
}

/// The summaries of the calls that a command counted, in the order in which a
/// host raises the messages of a call: of the arguments whose columns a variable
/// names (`column_name_from_variable_repeated`), of the cleanings of names
/// (`names_cleaned_repeated`), of the columns that joins and pivots take by
/// default (`by_default_repeated`), of the rules whose aggregates are
/// missing (`rule_aggregate_na_repeated`), of the calculations that are `NaN`
/// (`calculation_nan_repeated`), of the comparisons with `NaN`
/// (`comparison_nan_repeated`), of those that read no column
/// (`rule_reads_no_column_repeated`), of the rows left out for a missing value
/// (`rows_omitted_repeated`), of the intervals of a missing
/// endpoint (`join_endpoints_missing_repeated`), of the ordered joins that met a sort
/// that memory refused (`join_sort_memory_repeated`), of
/// the rules that results leave (`rules_dropped_repeated`), of the rules of
/// joins (`join_rules_repeated`), of the column types of results
/// (`types_repeated`), of the calls of bodies in the host
/// (`calls_in_host_repeated`), of the calls that allocated more than half
/// their memory limit (`memory_share_repeated`), of the writes of a large
/// descriptor in a Parquet file's key (`descriptor_large_repeated`), and of the
/// writes beside a descriptor that is kept (`descriptor_kept_repeated`).
/// `counted` holds each call's key ([`crate::diagnostic::summary_key()`]), its
/// function by its qualified name, and its number of counted calls, and
/// `host` names the host's language.
pub fn summaries(
    counted: &[(String, String, u64)],
    host: &str,
    s: &dyn crate::problem::Syntax,
) -> Vec<crate::diagnostic::Diagnostic> {
    use crate::diagnostic::calculation_nan::CalculationNan;
    use crate::diagnostic::comparison_nan::ComparisonNan;
    use crate::diagnostic::{Kind, host_calls, join_rules, rules_dropped, types};
    use join::FUNCTIONS as JOINS;
    // The counted calls of the key `key`, those of the joins alone or of
    // every function but them where `join` is given.
    let of = |key: &str, join: Option<bool>| -> Vec<(String, u64)> {
        counted
            .iter()
            .filter(|(k, f, _)| k == key && join.is_none_or(|j| JOINS.contains(&f.as_str()) == j))
            .map(|(_, f, n)| (f.clone(), *n))
            .collect()
    };
    [
        crate::diagnostic::unquoted::repeated(&of(Kind::Argument.name(), None), s),
        crate::name::clean::repeated(&of(Kind::Conversion.name(), None), s),
        join::default_keys::repeated(&of(Kind::Default.name(), None), s),
        crate::rules::aggregate_na_repeated(&of(crate::rules::AggregatesNa::CODE, None), s),
        crate::diagnostic::calculation_nan::repeated(&of(CalculationNan::CODE, None), s),
        crate::diagnostic::comparison_nan::repeated(&of(ComparisonNan::CODE, None), s),
        crate::rules::no_column_repeated(&of(crate::rules::NoColumnRead::CODE, None), s),
        omit_missing::repeated(&of(omit_missing::RowsOmitted::CODE, None), s),
        join::ordered::repeated(&of(join::MissingEndpoints::CODE, None), s),
        join::ordered::sort_repeated(&of(join::SortMemory::CODE, None), s),
        rules_dropped::repeated(&of(Kind::Rules.name(), Some(false)), s),
        join_rules::repeated(&of(Kind::Rules.name(), Some(true)), s),
        types::repeated(&of(Kind::Types.name(), None), s),
        host_calls::repeated(&of("calls_in_host", None), host, s),
        crate::memory::repeated(&of("memory_share", None), s),
        crate::r8d::descriptor_large_repeated(&of("descriptor_large", None), s),
        crate::r8d::descriptor_kept_repeated(&of("descriptor_kept", None), s),
    ]
    .into_iter()
    .flatten()
    .collect()
}

#[cfg(test)]
mod words_tests;

#[cfg(test)]
mod tests {
    /// The summaries of a command come in the order of a call's messages,
    /// the rules of the joins apart from the rules of other functions, and a
    /// message of the kind `cost` by its code.
    #[test]
    fn a_command_s_summaries_come_in_the_order_of_a_call_s_messages() {
        use crate::diagnostic::summary_key;
        use crate::problem::r::RSyntax;
        let counted = [
            (summary_key("cost", "descriptor_kept"), "R8::write_table", 1),
            (
                summary_key("cost", "descriptor_large"),
                "R8::write_table",
                2,
            ),
            (summary_key("rules", "join_rules"), "R8::join", 1),
            (summary_key("cost", "join_sort_memory"), "R8::join_asof", 1),
            (summary_key("rules", "rules_dropped"), "R8::select", 3),
            (
                summary_key("conversion", "names_cleaned"),
                "R8::clean_names",
                1,
            ),
        ]
        .map(|(k, f, n)| (k.to_string(), f.to_string(), n));
        let codes: Vec<String> = super::summaries(&counted, "R", &RSyntax)
            .into_iter()
            .map(|d| d.code)
            .collect();
        assert_eq!(
            codes,
            [
                "names_cleaned_repeated",
                "join_sort_memory_repeated",
                "rules_dropped_repeated",
                "join_rules_repeated",
                "descriptor_large_repeated",
                "descriptor_kept_repeated"
            ]
        );
    }

    /// `bounds` of `R8::join_overlap` is refused with what each of its values
    /// does, and another parameter as `call_argument_missing`.
    #[test]
    fn a_missing_bounds_states_each_value() {
        let doc: crate::ir::IrDocument = crate::ir::json::test_support::from_value(
            serde_json::json!({
                "$ir": 1,
                "namespace": "R8",
                "functions": [{
                    "name": "join_overlap",
                    "description": "",
                    "params": [
                        {"name": "x", "type": {"kind": "logical"}},
                        {"name": "bounds", "type": {"kind": "character"}},
                    ],
                }],
            }),
            &crate::rules::NoLookup,
        )
        .unwrap();
        let docs = crate::rules::DocumentSet::from(vec![doc]);
        let q = crate::name::QualifiedName::parse("R8::join_overlap").unwrap();
        let s = &crate::problem::Neutral;
        let d = super::argument_missing(&docs, &q, None, "bounds", s).unwrap();
        assert_eq!(d.code, "join_bounds_missing");
        assert_eq!(d.suggestions.len(), 4);
        let d = super::argument_missing(&docs, &q, None, "x", s).unwrap();
        assert_eq!(d.code, "call_argument_missing");
        assert!(super::argument_missing(&docs, &q, None, "y", s).is_none());
    }
}
