//! The words of the refusals for a column with levels: a factor in R and Python, and a categorical
//! or an ordinal column in r8's text.

use super::correlation::ColumnsRefusal;
use super::join::{How, JoinRefusal, Side};
use super::reshape::{PivotRefusal, UnpivotRefusal};
use crate::diagnostic::{Diagnostic, Refusal};
use crate::ir::FieldType;
use crate::metadata::ColumnKind;
use crate::problem::{Neutral, PythonSyntax, R8Syntax, RSyntax, Syntax};

/// A refusal of each kind that names a column with levels, unordered or `ordered`.
fn refusals(ordered: bool) -> Vec<Box<dyn Refusal>> {
    let kind = ColumnKind::Factor { ordered };
    let ty = Box::new(FieldType::Factor {
        levels: ["b", "a"].map(Into::into).into(),
        ordered,
    });
    let held = |of: &str| (of.to_string(), kind);
    let (x, x_kind) = held("x1");
    let (y, y_kind) = held("y1");
    let (how, sensitive) = (How::Full, false);
    vec![
        Box::new(JoinRefusal::KeyType {
            table: Side::Y,
            name: y.clone(),
            ty: ty.clone(),
        }),
        Box::new(JoinRefusal::KeyKinds {
            x: x.clone(),
            y: y.clone(),
            x_kind: ColumnKind::Date,
            y_kind,
        }),
        Box::new(JoinRefusal::OuterKinds {
            how,
            x: x.clone(),
            y: y.clone(),
            x_kind,
            y_kind: ColumnKind::Character,
            x_type: ty.clone(),
            sensitive,
        }),
        Box::new(JoinRefusal::OuterLevels {
            how,
            x: x.clone(),
            y: y.clone(),
            y_levels: vec!["a".into(), "b".into()],
            y_ordered: ordered,
            x_type: ty.clone(),
            sensitive,
        }),
        Box::new(JoinRefusal::OrderedType {
            table: Side::X,
            argument: "closest".into(),
            name: x.clone(),
            kind,
        }),
        Box::new(JoinRefusal::OrderedKinds {
            x: x.clone(),
            y: y.clone(),
            x_kind,
            y_kind,
        }),
        Box::new(PivotRefusal::NamesType {
            name: x.clone(),
            ty: ty.clone(),
            kind: Some(kind),
        }),
        Box::new(PivotRefusal::ValueType {
            name: x.clone(),
            ty: ty.clone(),
        }),
        Box::new(UnpivotRefusal::Kinds {
            entry: None,
            kinds: vec![(kind, vec![x.clone()]), (ColumnKind::Date, vec![y.clone()])],
            declared: Vec::new(),
            to: ty.clone(),
        }),
        Box::new(UnpivotRefusal::Levels {
            entry: None,
            column: y.clone(),
            levels: vec!["a".into(), "b".into()],
            sensitive,
            ordered,
            columns: vec![x.clone(), y.clone()],
            to: ty.clone(),
            declared: false,
        }),
        Box::new(ColumnsRefusal::NotNumbers {
            column: x.clone(),
            held: kind,
        }),
        Box::new(ColumnsRefusal::NoNan {
            column: x.clone(),
            held: kind,
        }),
        Box::new(ColumnsRefusal::NoOrder {
            column: x.clone(),
            held: kind,
        }),
        Box::new(ColumnsRefusal::NoExtreme {
            column: x,
            held: kind,
        }),
    ]
}

/// Every sentence of `r` as `s` words it.
fn said(r: &dyn Refusal, s: &dyn Syntax) -> String {
    let d = Diagnostic::refusal(r, s);
    let given = d.received.and_then(|r| r.text);
    let hints = d.suggestions.iter().map(|x| x.text(s));
    let all = [Some(d.headline), d.expected, given].into_iter().flatten();
    all.chain(hints).collect::<Vec<_>>().join("\n")
}

#[test]
fn each_host_has_one_word_for_a_column_with_levels() {
    for r in refusals(false).into_iter().chain(refusals(true)) {
        for s in [&RSyntax as &dyn Syntax, &PythonSyntax, &Neutral] {
            let text = said(&*r, s);
            let is_of_r8 = ["categorical", "ordinal"].iter().any(|w| text.contains(w));
            assert!(!is_of_r8, "{text}");
        }
        let text = said(&*r, &R8Syntax);
        assert!(!text.contains("factor"), "{text}");
    }
}
