//! Operations on tables that take no expression of the rule dialect.
//!
//! - [`keys`]: the key of each cell of a column, a number of 64 bits whose
//!   order is the order of a sort and whose equality is the equality of
//!   grouping, of the set functions, and of joins;
//! - [`sets`]: the distinct values of a vector, by the equality of [`keys`];
//! - [`sort`]: the order of a table's rows by key columns, the sort of
//!   `r8sort()`;
//! - [`join`]: the rows of two tables whose keys are equal, paired, the join
//!   of `r8join()`;
//! - [`reshape`]: a table between its wide and its long form, the unpivot of
//!   `r8unpivot()`;
//! - [`changes`]: what a call does to the columns of its table, for the dry
//!   run of a call whose result's columns each come from a column of the
//!   table or are new;
//! - [`convert`]: the conversion of a table value to a declared table type, the
//!   conversion of `r8convert()`;
//! - [`part`]: what a call checks of the columns that it changes, beside their
//!   cells: their units against their declarations, and the places of the rules
//!   that read them;
//! - [`facts`]: the units, the descriptions, and the `of` that a call states of
//!   the columns of a table, and the facts of the columns of its result;
//! - [`list`]: the shape of a list given as the columns of a table, the input
//!   of `r8convert(x, Raven)` of a named list, R8's impl of `From` of a list
//!   for `R8::Raven`.
//! - [`argument_missing`]: the refusal of a call that omits a required
//!   argument, which words `bounds` of `r8join_overlap()` apart.
//!
//! The rest of the crate and `rtemis-r8-io` import [`keys`] and [`sets`]. Every
//! other module of `table` imports the rest of the crate, and no module of the
//! crate outside `src/table/` imports it, so that the module tree moves to a
//! crate of its own by a move of files; the test `tests/table_layer.rs` checks
//! the imports.
//!
//! spec: R8/raven#operations

pub mod changes;
pub mod convert;
pub mod facts;
mod input;
pub mod join;
pub mod keys;
pub mod list;
pub mod part;
pub mod reshape;
pub mod sets;
pub mod sort;

/// The refusal of a call of the typed function `function`, or of the method
/// `method` of the trait `function`, that does not give the argument of its
/// required parameter `parameter`: `join_bounds_missing` for `bounds` of
/// `R8::join_overlap`, which states what each of its values does, and
/// `call_argument_missing` otherwise
/// ([`crate::diagnostic::relations::argument_missing`]). `None` where `docs`
/// declares no such parameter.
/// spec: R8/class-system#parameters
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

#[cfg(test)]
mod tests {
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
