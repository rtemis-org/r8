//! The rules of a declaration, as `rule()` values of every host.
//! spec: R8/class-system#the-rules-of-a-declaration

use super::TypeLookup;
use crate::ir::{RuleDef, TypeDef, VariantKind};
use crate::name::QualifiedName;

/// A declaration that holds rules.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Declared<'a> {
    /// A type, by its qualified name; for an enum, with one of its variants.
    Type {
        /// The qualified name of the type.
        name: &'a QualifiedName,
        /// The variant of an enum.
        variant: Option<&'a str>,
    },
    /// A typed function, by its qualified name.
    Function(&'a QualifiedName),
    /// A method of a trait, the declaration of a generic.
    Method {
        /// The qualified name of the trait.
        of: &'a QualifiedName,
        /// The name of the method.
        method: &'a str,
    },
}

/// The rules of the declaration `of`, in order, inherited ones included, each
/// without its mark of inheritance, so that another declaration takes it as its
/// own. The rules of a newtype variant are those of the type that it holds, and
/// a unit variant has none. `None` where `lookup` does not hold the
/// declaration, and for an enum without one of its variants, since the rules of
/// an enum belong to its variants.
pub fn rules_of(of: Declared<'_>, lookup: &dyn TypeLookup) -> Option<Vec<RuleDef>> {
    Some(without_origin(match of {
        Declared::Type { name, variant } => type_rules(lookup.find(name)?, variant, lookup)?,
        Declared::Function(f) => &lookup.function_of(f)?.rules,
        Declared::Method { of, method } => {
            &lookup
                .trait_of(of)?
                .methods
                .iter()
                .find(|m| m.name.as_str() == method)?
                .rules
        }
    }))
}

/// The rules of the type `def` as declared.
fn type_rules<'l>(
    def: &'l TypeDef,
    variant: Option<&str>,
    lookup: &'l dyn TypeLookup,
) -> Option<&'l [RuleDef]> {
    match def {
        TypeDef::Struct(s) => Some(&s.rules),
        TypeDef::Table(t) => Some(&t.rules),
        TypeDef::Enum(e) => {
            let v = e
                .variants
                .iter()
                .find(|v| Some(v.name.as_str()) == variant)?;
            match &v.kind {
                VariantKind::Unit => Some(&[]),
                VariantKind::Struct { rules, .. } => Some(rules),
                VariantKind::Newtype { of } => type_rules(lookup.find(of)?, None, lookup),
            }
        }
    }
}

/// The rules `rules` without their marks of inheritance.
pub(crate) fn without_origin(rules: &[RuleDef]) -> Vec<RuleDef> {
    rules
        .iter()
        .map(|r| RuleDef {
            inherited_from: None,
            ..r.clone()
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ir::IrDocument;
    use crate::rules::DocumentSet;

    fn set() -> DocumentSet {
        let rule = |id: &str, field: &str| {
            serde_json::json!({
                "id": id,
                "invariant": {"op": ">", "args": [{"field": field}, {"lit": 0.0}]},
            })
        };
        let field = |name: &str| serde_json::json!({"name": name, "type": {"kind": "double"}});
        let mut inherited = rule("A", "a");
        inherited["inherited_from"] = "demo::Base".into();
        let doc: IrDocument = crate::ir::json::test_support::from_value(
            serde_json::json!({
                "$ir": 1,
                "namespace": "demo",
                "types": [
                    {"kind": "struct", "name": "Child", "version": 1,
                     "fields": [field("a"), field("b")], "rules": [inherited, rule("B", "b")]},
                    {"kind": "enum", "name": "Kernel", "version": 1, "variants": [
                        {"name": "Linear", "kind": "unit"},
                        {"name": "Rbf", "kind": "struct", "fields": [field("gamma")],
                         "rules": [rule("G", "gamma")]},
                        {"name": "Of", "kind": "newtype", "of": "demo::Child"},
                    ]},
                ],
            }),
            &crate::rules::NoLookup,
        )
        .expect("the document reads");
        DocumentSet::from(vec![doc])
    }

    fn ids(name: &str, variant: Option<&str>) -> Option<Vec<String>> {
        let name = QualifiedName::parse(name).unwrap();
        let rules = rules_of(
            Declared::Type {
                name: &name,
                variant,
            },
            &set(),
        )?;
        assert!(rules.iter().all(|r| r.inherited_from.is_none()));
        Some(
            rules
                .iter()
                .map(|r| r.id.as_ref().unwrap().as_str().to_string())
                .collect(),
        )
    }

    #[test]
    fn the_rules_of_a_struct_include_the_inherited_ones_as_its_own() {
        assert_eq!(ids("demo::Child", None).unwrap(), ["A", "B"]);
        assert_eq!(ids("demo::Missing", None), None);
    }

    #[test]
    fn the_rules_of_an_enum_belong_to_its_variants() {
        assert_eq!(ids("demo::Kernel", None), None);
        assert_eq!(ids("demo::Kernel", Some("Sigmoid")), None);
        assert!(ids("demo::Kernel", Some("Linear")).unwrap().is_empty());
        assert_eq!(ids("demo::Kernel", Some("Rbf")).unwrap(), ["G"]);
        assert_eq!(ids("demo::Kernel", Some("Of")).unwrap(), ["A", "B"]);
    }
}
