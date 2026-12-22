//! What a host does to the value of a field before construction, when a call
//! conforms a list of fields to a struct, as `r8conform()` does in R.
//!
//! The core decides the step of each field from its type ([`conform_step()`]);
//! the host applies it to its own objects, and construction then checks every
//! value and decides each remaining change and each refusal. A host also
//! reads the forms of its own that hold the same values, such as R's `Rle` and
//! `POSIXlt`, at every member, whatever its step.
//!
//! spec: R8/class-system#traits-equality-and-conformance-in-r

use crate::ir::{FieldType, TypeDef};
use crate::name::{Name, QualifiedName};
use crate::rules::TypeLookup;

/// The step that conforms a value to a field's type. A host applies a step to
/// the form that it names, and passes a value of another form as given.
#[derive(Debug, Clone, PartialEq)]
pub enum ConformStep<'d> {
    /// The value reaches construction as given.
    AsGiven,
    /// A vector of texts becomes a categorical vector of `levels`, in their
    /// order, with the declared `ordered` flag. A text outside `levels` stays
    /// in the value, as a level after the declared ones, so that construction
    /// refuses it by name (`not_a_level`). A host type that turns such a text
    /// into a missing value, as `pandas.Categorical` does, takes the extended
    /// levels.
    Factor {
        /// The declared levels, in order.
        levels: &'d [Box<str>],
        /// An ordered factor.
        ordered: bool,
    },
    /// Each element of a list takes the step.
    Elements(Box<ConformStep<'d>>),
    /// A list whose members each have a name of their own becomes a value of
    /// the struct: its fields take their steps ([`conform_fields()`]), and the
    /// host constructs it. A host asks for the fields when it reaches such a
    /// list, so that a type that holds itself ends with its value.
    Struct(&'d QualifiedName),
}

/// `ty`, `types` -> the step of a value of the type `ty`. A present value of
/// an option takes the step of the option's inner type. A name that `types`
/// does not hold is as given, and construction decides on the value; the step
/// has no other case that a lookup leaves open.
pub fn conform_step<'d>(ty: &'d FieldType, types: &dyn TypeLookup) -> ConformStep<'d> {
    match ty {
        FieldType::Option { inner } => conform_step(inner, types),
        FieldType::Factor {
            levels, ordered, ..
        } => ConformStep::Factor {
            levels,
            ordered: *ordered,
        },
        FieldType::Vec { element, .. } => {
            ConformStep::Elements(Box::new(conform_step(element, types)))
        }
        FieldType::Named { name } if matches!(types.find(name), Some(TypeDef::Struct(_))) => {
            ConformStep::Struct(name)
        }
        _ => ConformStep::AsGiven,
    }
}

/// `name`, `types` -> each field of the struct `name`, in order, with its
/// step; `None` where `types` holds no struct of the name.
pub fn conform_fields<'d>(
    name: &QualifiedName,
    types: &'d dyn TypeLookup,
) -> Option<Vec<(&'d Name, ConformStep<'d>)>> {
    match types.find(name)? {
        TypeDef::Struct(s) => Some(
            (s.fields.iter())
                .map(|f| (&f.name, conform_step(&f.ty, types)))
                .collect(),
        ),
        TypeDef::Enum(_) | TypeDef::Table(_) => None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::rules::{DocumentSet, NoLookup};
    use serde_json::json;

    fn set() -> DocumentSet {
        let named = |n: &str| json!({"kind": "named", "name": n});
        let field = |n: &str, t: &serde_json::Value| json!({"name": n, "type": t});
        let level = json!({"kind": "factor", "levels": ["lo", "hi"], "ordered": true});
        let vec = |t: &serde_json::Value| json!({"kind": "vec", "element": t});
        let option = |t: &serde_json::Value| json!({"kind": "option", "inner": t});
        let doc: crate::ir::IrDocument = crate::ir::json::test_support::from_value(
            json!({
                "$ir": 1, "namespace": "p", "traits": [], "impls": [],
                "types": [
                    {"kind": "struct", "name": "Node", "version": 1, "fields": [
                        field("x", &json!({"kind": "double"})),
                        field("level", &option(&level)),
                        field("open", &json!({"kind": "factor_open"})),
                        field("below", &option(&named("p::Node"))),
                        field("all", &vec(&named("p::Node"))),
                        field("levels", &vec(&option(&level))),
                        field("map", &json!({"kind": "btree_map", "value": named("p::Node")})),
                        field("far", &named("q::Absent")),
                        field("color", &named("p::Color")),
                    ]},
                    {"kind": "enum", "name": "Color", "version": 1, "variants": [
                        {"name": "Red", "kind": "unit"},
                    ]},
                ],
            }),
            &NoLookup,
        )
        .unwrap();
        DocumentSet::from(vec![doc])
    }

    /// Each field's step follows its type; a struct that holds itself names
    /// itself, and an absent type, an enum, a map, and an open factor are as
    /// given.
    #[test]
    fn each_field_takes_the_step_of_its_type() {
        let set = set();
        let node = QualifiedName::parse("p::Node").unwrap();
        let fields = conform_fields(&node, &set).unwrap();
        let found: Vec<(&str, ConformStep)> = (fields.into_iter())
            .map(|(n, step)| (n.as_str(), step))
            .collect();
        let levels: [Box<str>; 2] = ["lo".into(), "hi".into()];
        let factor = || ConformStep::Factor {
            levels: &levels,
            ordered: true,
        };
        let itself = || ConformStep::Struct(&node);
        assert_eq!(
            found,
            [
                ("x", ConformStep::AsGiven),
                ("level", factor()),
                ("open", ConformStep::AsGiven),
                ("below", itself()),
                ("all", ConformStep::Elements(Box::new(itself()))),
                ("levels", ConformStep::Elements(Box::new(factor()))),
                ("map", ConformStep::AsGiven),
                ("far", ConformStep::AsGiven),
                ("color", ConformStep::AsGiven),
            ]
        );
    }

    /// Only a struct has fields to conform.
    #[test]
    fn an_enum_and_an_absent_type_have_no_fields() {
        let set = set();
        for name in ["p::Color", "p::Absent"] {
            assert!(conform_fields(&QualifiedName::parse(name).unwrap(), &set).is_none());
        }
    }
}
