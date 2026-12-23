//! A guarantee of a function, a rule of its `ensures`: what must hold of the
//! function's value, `.result`, and of its arguments.
//!
//! A body can change an argument in place, so a call evaluates what a guarantee
//! reads of the arguments at its entry and keeps it: the guarantee's largest
//! parts that read arguments alone ([`KeptPart`]). Where one part lies in
//! another expression of a second part, such as `x.id` and `length(x.id)`, each
//! keeps its own largest expression and neither is computed from the other; a
//! part that a guarantee reads twice is kept once.
//! spec: R8/class-system#guarantees

use super::CompiledRule;
use super::compile::RuleError;
use super::ty::{Ty, TypeLookup};
use crate::ir::{FieldDef, FieldType, Logic, RuleDef, TypeDef};

/// A largest part of a guarantee that reads arguments alone, whose value a call
/// keeps from its entry.
#[derive(Debug, Clone, PartialEq)]
pub struct KeptPart {
    /// The part, as the guarantee writes it.
    pub expr: Logic,
    /// The JSON Pointer of its first place in the guarantee.
    pub path: String,
    /// The type of its value.
    pub ty: Ty,
}

/// Why a call keeps no value of a part.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum NotKept {
    /// A whole table, matrix, map, or value of another type without fields.
    Whole,
    /// A whole value of a struct or an enum.
    WholeOfFields,
    /// A value whose type the parameter's type does not declare, such as a
    /// column that an open table admits or a member of a `type_dyn()`.
    Undeclared,
}

impl KeptPart {
    /// Why a call keeps no value of this part, `None` where it keeps one: a
    /// value of an atomic type or a factor, a vector of them, a raw vector, or
    /// the types of a table's columns.
    pub(crate) fn not_kept(&self, lookup: &dyn TypeLookup) -> Option<NotKept> {
        fn is_atomic(t: &Ty) -> bool {
            matches!(
                t,
                Ty::Bool
                    | Ty::Number { .. }
                    | Ty::Position
                    | Ty::String
                    | Ty::Date
                    | Ty::Posixct
                    | Ty::Civil
                    | Ty::Factor { .. }
            )
        }
        match &self.ty {
            t if is_atomic(t) => None,
            Ty::Raw | Ty::ColumnTypes => None,
            Ty::Array(t) if is_atomic(t) => None,
            Ty::Any => Some(NotKept::Undeclared),
            Ty::Array(t) if **t == Ty::Any => Some(NotKept::Undeclared),
            Ty::SemiStructured => match &self.expr {
                Logic::Path(p) if p.names().len() == 1 => Some(NotKept::Whole),
                _ => Some(NotKept::Undeclared),
            },
            Ty::Subtype(_) => Some(NotKept::WholeOfFields),
            Ty::Named(q) => match lookup.find(q) {
                Some(TypeDef::Table(_)) => Some(NotKept::Whole),
                _ => Some(NotKept::WholeOfFields),
            },
            _ => Some(NotKept::Whole),
        }
    }
}

/// A compiled guarantee.
#[derive(Debug)]
pub struct Guarantee {
    /// The rule, whose expressions read the function's value as
    /// `Root::Result`.
    pub rule: CompiledRule,
    /// Its parts that read arguments alone, those of the invariant first, each
    /// once.
    pub kept: Vec<KeptPart>,
}

impl Guarantee {
    /// Compiles a guarantee of a function whose typed parameters are `params`
    /// and whose value, which the guarantee reads as `.result`, is of the type
    /// `result`. Error paths are relative to the guarantee.
    pub fn compile(
        rule: &RuleDef,
        params: &[FieldDef],
        result: &FieldType,
        lookup: &dyn TypeLookup,
    ) -> Result<Self, Vec<RuleError>> {
        let (rule, mut found) = CompiledRule::compile_in(rule, params, Some(result), lookup)?;
        let mut kept: Vec<KeptPart> = Vec::new();
        for part in found.drain(..) {
            if !kept.iter().any(|k| k.expr == part.expr) {
                kept.push(part);
            }
        }
        Ok(Guarantee { rule, kept })
    }
}

/// Whether `logic`, an expression of a guarantee, reads an argument and neither
/// `.result` nor the element `.x` of a quantifier around it.
pub(super) fn reads_arguments_alone(logic: &Logic) -> bool {
    fn walk(l: &Logic, in_condition: bool, argument: &mut bool) -> bool {
        match l {
            Logic::Path(p) if p.starts_at_result() => false,
            Logic::Path(p) if p.starts_at_element() => in_condition,
            Logic::Path(_) => {
                *argument = true;
                true
            }
            Logic::Call { op, args } => args
                .iter()
                .enumerate()
                .all(|(i, a)| walk(a, super::in_condition(*op, i, in_condition), argument)),
            Logic::Array(items) => items.iter().all(|i| walk(i, in_condition, argument)),
            _ => true,
        }
    }
    let mut argument = false;
    walk(logic, false, &mut argument) && argument
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::{from_value, json};

    /// The kept parts are the largest expressions that read arguments alone:
    /// `x.id` and `length(x.id)` are two, a repeated part is one, and an
    /// expression over a constant or over the element of a quantifier around it
    /// is none.
    /// spec: R8/class-system#guarantees
    #[test]
    fn a_guarantee_keeps_its_largest_parts_that_read_arguments_alone() {
        let ids = json!({"kind": "vec", "element": {"kind": "integer"}});
        let doc = json!({"$ir": 1, "namespace": "p", "functions": [
            {"name": "f", "params": [{"name": "x", "type": ids}]}
        ]});
        let doc =
            crate::ir::IrDocument::from_json(&doc.to_string(), &crate::rules::NoLookup).unwrap();
        let params = doc.functions[0].rule_scope();
        let result: FieldType = from_value(ids).unwrap();
        let (x, of) = (json!({"val": ["x"]}), json!({"val": [".result"]}));
        let rule: RuleDef = from_value(json!({
            "invariant": {"and": [
                {"===": [{"length": [of]}, {"length": [x]}]},
                {"all": [of, {"and": [{"in": [{"val": [".x"]}, x]}, {">": [{"val": [".x"]}, {"$integer": 0}]}]}]},
                {"all": [x, {">": [{"val": [".x"]}, {"$integer": 0}]}]}
            ]},
            "when": {">": [{"length": [of]}, {"length": [x]}]}
        }))
        .unwrap();
        let g = Guarantee::compile(&rule, &params, &result, &crate::rules::NoLookup).unwrap();
        let kept: Vec<(String, &str)> = g
            .kept
            .iter()
            .map(|k| (super::super::text::text(&k.expr), k.path.as_str()))
            .collect();
        assert_eq!(
            kept,
            [
                ("length(x)".to_string(), "/invariant/and/0/===/1"),
                ("x".to_string(), "/invariant/and/1/all/1/and/0/in/1"),
                ("all(x, .x > 0)".to_string(), "/invariant/and/2"),
            ]
        );
    }
}
