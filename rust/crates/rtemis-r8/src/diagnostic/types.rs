//! The summary of the messages of the kind `types` that a host's command
//! counted: the column types that a join changes (`join_types`), that an
//! unpivot's value columns widen (`unpivot_types`), that a pivot makes optional
//! (`pivot_types`), and that a conversion to a table type replaces
//! (`convert_replaced`), and the type that a selection or a join leaves
//! ([`TypeChanged`], `type_changed`). A host raises each such
//! message under the throttle of its kind, counts a call of a function whose
//! message its command has printed, and raises one message for the counted
//! calls when the command ends:
//!
//! ```text
//! Column types changed in 999 further calls of `r8join()`. [types_repeated]
//! ```

use crate::diagnostic::call::{CallExpr, call, field_type};
use crate::diagnostic::{Diagnostic, Kind, Severity, Suggestion};
use crate::ir::{FieldType, TableDef};
use crate::problem::{Syntax, and_list};

/// The type that a call over a value of a named table type leaves: the result is a
/// raven, and the message names the type and the columns that decide it, those that a
/// selection lacks, those whose type a call changes, or the keys of a join that are
/// sensitive:
///
/// ```text
/// The result is a raven: it lacks column `id`, which `global::Visit` requires. [type_changed]
/// `crp` can hold missing values after `r8nan_to_missing()`, and `global::Visit` allows none there, so the result is a raven, a table without a declared type. [type_changed]
/// The result is a raven: the key `site` is sensitive in `y`, and `global::Visit` does not declare it as sensitive. [type_changed]
/// ```
#[derive(Debug, Clone, PartialEq)]
pub struct TypeChanged {
    /// The qualified name of the function of the call, such as `R8::select`.
    pub function: String,
    /// The qualified name of the type that the result leaves.
    pub type_name: String,
    /// Why the result is no value of the type.
    pub why: TypeLoss,
}

/// Why the result of a call is no value of the type of its table.
#[derive(Debug, Clone, PartialEq)]
pub enum TypeLoss {
    /// The required columns of the type that the result lacks, in declared order.
    Lacking(Vec<String>),
    /// The columns whose type admits missing values in the result and not in the type.
    TakesMissing(Vec<String>),
    /// The keys of a join that are sensitive in `y`, where the type declares a column
    /// that takes the mark without it.
    KeysSensitive(Vec<SensitiveKey>),
}

/// A key of a join that is sensitive in `y` and not in `x`.
#[derive(Debug, Clone, PartialEq)]
pub struct SensitiveKey {
    /// Its name in `x`.
    pub name: String,
    /// The type that the type of `x` declares for it; `None` where it declares none.
    pub ty: Option<FieldType>,
}

impl TypeChanged {
    /// The type change of a selection of a value of the type `def`, named
    /// `type_name`, whose result holds the column of `def` at position `j`
    /// where `kept(j)`; `None` where it holds every required column, and
    /// keeps the type.
    pub fn of_selection(
        function: &str,
        def: &TableDef,
        type_name: &str,
        kept: &dyn Fn(usize) -> bool,
    ) -> Option<TypeChanged> {
        let lacking: Vec<String> = def
            .columns
            .iter()
            .enumerate()
            .filter(|&(j, c)| c.required && !kept(j))
            .map(|(_, c)| c)
            .map(|c| c.name.to_string())
            .collect();
        (!lacking.is_empty()).then(|| TypeChanged {
            function: function.to_string(),
            type_name: type_name.to_string(),
            why: TypeLoss::Lacking(lacking),
        })
    }

    /// The type change of a join by `function` of a value of the type `type_name`, whose
    /// result marks the keys `keys` as sensitive; `None` where it marks none that the
    /// type cannot state.
    pub fn of_join(function: &str, type_name: &str, keys: &[SensitiveKey]) -> Option<TypeChanged> {
        (!keys.is_empty()).then(|| TypeChanged {
            function: function.to_string(),
            type_name: type_name.to_string(),
            why: TypeLoss::KeysSensitive(keys.to_vec()),
        })
    }

    /// The message.
    pub fn record(&self, s: &dyn Syntax) -> Diagnostic {
        let list = |names: &mut dyn Iterator<Item = &String>| {
            let names: Vec<String> = names.map(|c| s.name(c)).collect();
            (and_list(&names), names.len() == 1)
        };
        let ty = &self.type_name;
        let headline = match &self.why {
            TypeLoss::Lacking(columns) => {
                let (names, one) = list(&mut columns.iter());
                let columns = if one { "column" } else { "columns" };
                format!("The result is a raven: it lacks {columns} {names}, which `{ty}` requires.")
            }
            TypeLoss::TakesMissing(columns) => {
                let (names, _) = list(&mut columns.iter());
                let function = s.function(&self.function);
                format!(
                    "{names} can hold missing values after `{function}`, and `{ty}` allows none there, so the result is a raven, a table without a declared type."
                )
            }
            TypeLoss::KeysSensitive(keys) => {
                let (names, one) = list(&mut keys.iter().map(|k| &k.name));
                let (keys, them) = if one { ("key", "it") } else { ("keys", "them") };
                let are = if one { "is" } else { "are" };
                let y = s.name("y");
                format!(
                    "The result is a raven: the {keys} {names} {are} sensitive in {y}, and `{ty}` does not declare {them} as sensitive."
                )
            }
        };
        // The declaration under which the join keeps the type.
        let suggestions = match &self.why {
            TypeLoss::Lacking(_) => Vec::new(),
            TypeLoss::TakesMissing(columns) => {
                let (names, _) = list(&mut columns.iter());
                let admits = s.argument("allow_missing", &CallExpr::from(true));
                vec![Suggestion::words(format!(
                    "declare {names} with `{admits}` in `{ty}` to keep the type"
                ))]
            }
            TypeLoss::KeysSensitive(keys) => (keys.iter())
                .filter_map(|k| Some((&k.name, field_type(k.ty.as_ref()?)?)))
                .map(|(name, of)| {
                    let field = [("", of), ("sensitive", CallExpr::from(true))];
                    let field = s.call(&call("R8::field", &field));
                    let name = s.name(name);
                    format!("declare {name} in `{ty}` as `{field}`, which keeps the type")
                })
                .map(Suggestion::words)
                .collect(),
        };
        Diagnostic {
            function: Some(self.function.clone()),
            suggestions,
            ..Diagnostic::new("type_changed", Kind::Types, Severity::Info, headline)
        }
        .checked()
    }
}

/// The message of the calls of the kind `types` that a command counted, each
/// function with its number of calls, in the order of their first call:
/// `None` where it counted none.
pub fn repeated(calls: &[(String, u64)], s: &dyn Syntax) -> Option<Diagnostic> {
    Diagnostic::summary(
        "types_repeated",
        Kind::Types,
        calls,
        true,
        s,
        |f, further| match f {
            Some(f) => format!("Column types changed in {further} of {f}."),
            None => format!("Column types changed in {further}."),
        },
    )
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::problem::r::RSyntax;

    #[test]
    fn a_selection_without_a_required_column_names_the_type_and_the_columns() {
        let def: TableDef = crate::ir::json::test_support::from_value(
            serde_json::json!({
                "name": "Visit", "version": 1, "open": true,
                "columns": [
                    {"name": "id", "type": {"kind": "integer"}},
                    {"name": "arm", "type": {"kind": "character"}},
                    {"name": "lean", "type": {"kind": "double"}, "required": false},
                ],
            }),
            &crate::rules::NoLookup,
        )
        .unwrap();
        // Each test reads the column of `def` at its position.
        let kept = |j: usize| def.columns[j].name.as_str() == "arm";
        let t = TypeChanged::of_selection("R8::select", &def, "global::Visit", &kept).unwrap();
        assert_eq!(t.why, TypeLoss::Lacking(vec!["id".to_string()]));
        let d = t.record(&RSyntax);
        assert_eq!(d.code, "type_changed");
        assert_eq!(
            d.headline,
            "The result is a raven: it lacks column `id`, which `global::Visit` requires."
        );
        let none = |_: usize| false;
        let t = TypeChanged::of_selection("R8::select", &def, "global::Visit", &none).unwrap();
        assert_eq!(
            t.record(&RSyntax).headline,
            "The result is a raven: it lacks columns `id` and `arm`, which `global::Visit` requires."
        );
        // An optional column is no required one.
        let all = |j: usize| def.columns[j].name.as_str() != "lean";
        assert!(TypeChanged::of_selection("R8::select", &def, "global::Visit", &all).is_none());
    }

    #[test]
    fn a_join_names_the_keys_whose_mark_the_type_does_not_state() {
        let keys = ["site", "id"].map(|name| SensitiveKey {
            name: name.to_string(),
            ty: Some(FieldType::Character(Default::default())),
        });
        let said = |keys: &[SensitiveKey]| {
            let t = TypeChanged::of_join("R8::join", "global::Visit", keys)?;
            Some(t.record(&RSyntax).headline)
        };
        assert_eq!(said(&[]), None);
        assert_eq!(
            said(&keys[..1]).unwrap(),
            "The result is a raven: the key `site` is sensitive in `y`, and `global::Visit` does not declare it as sensitive."
        );
        assert_eq!(
            said(&keys).unwrap(),
            "The result is a raven: the keys `site` and `id` are sensitive in `y`, and `global::Visit` does not declare them as sensitive."
        );
        let t = TypeChanged::of_join("R8::join", "global::Visit", &keys[..1]).unwrap();
        let text = t.record(&RSyntax).render(&RSyntax);
        let way = "Suggestion: declare `site` in `global::Visit` as `field(type_character(), sensitive = TRUE)`, which keeps the type";
        assert!(text.ends_with(way), "{text}");
    }

    #[test]
    fn columns_that_can_hold_missing_values_are_named_with_their_declaration() {
        let of = |columns: &[&str]| TypeChanged {
            function: "R8::nan_to_missing".to_string(),
            type_name: "global::Visit".to_string(),
            why: TypeLoss::TakesMissing(columns.iter().map(|c| c.to_string()).collect()),
        };
        let said = of(&["crp"]).record(&RSyntax).render(&RSyntax);
        assert_eq!(
            said,
            "`crp` can hold missing values after `r8nan_to_missing()`, and `global::Visit` allows none there, so the result is a raven, a table without a declared type. [type_changed]\n  Suggestion: declare `crp` with `allow_missing = TRUE` in `global::Visit` to keep the type"
        );
        let said = of(&["crp", "ldl"]).record(&RSyntax).headline;
        assert!(said.starts_with("`crp` and `ldl` can hold"), "{said}");
    }

    #[test]
    fn counted_calls_are_one_message() {
        let d = repeated(&[("R8::join".into(), 3)], &RSyntax).unwrap();
        assert_eq!(d.code, "types_repeated");
        assert_eq!(
            d.headline,
            "Column types changed in 3 further calls of `r8join()`."
        );
        let d = repeated(
            &[("R8::join".into(), 2), ("R8::unpivot".into(), 1)],
            &RSyntax,
        )
        .unwrap();
        assert_eq!(d.headline, "Column types changed in 3 further calls.");
        assert_eq!(
            d.detail.as_deref(),
            Some("  `r8join()`: 2 further calls\n  `r8unpivot()`: 1 further call")
        );
        assert!(repeated(&[], &RSyntax).is_none());
    }
}
