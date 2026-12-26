//! The marks of sensitive fields that a later declaration of a type adds, for the print
//! and the read of a value of an earlier one.
//!
//! A field that the registered declaration marks as sensitive is withheld by its name in
//! every value of the type, whatever else the two declarations have in common. A mark of
//! the earlier declaration stays where the registered one has none, or has not the field.
//! Everything else that a value shows is as the declaration states it that the value was
//! made under.

use std::sync::Arc;

use crate::compiled::Snapshot;
use crate::ir::{ColumnDef, FieldDef, TypeDef, VariantKind};
use crate::rules::{DocumentSet, TypeLookup};

/// `(made, registered) -> marked`: the definition `made` of a value's type with the marks
/// of `registered`; `None` where it has them all, and where the two are of other kinds.
pub(crate) fn marked(made: &TypeDef, registered: &TypeDef) -> Option<TypeDef> {
    let mut out = made.clone();
    let added = match (&mut out, registered) {
        (TypeDef::Struct(x), TypeDef::Struct(now)) => mark(&mut x.fields, &now.fields),
        (TypeDef::Enum(x), TypeDef::Enum(now)) => {
            let mut added = false;
            for v in &mut x.variants {
                let now = now.variants.iter().find(|n| n.name == v.name);
                if let (
                    VariantKind::Struct { fields, .. },
                    Some(VariantKind::Struct { fields: now, .. }),
                ) = (&mut v.kind, now.map(|n| &n.kind))
                {
                    added |= mark(fields, now);
                }
            }
            added
        }
        (TypeDef::Table(x), TypeDef::Table(now)) => {
            let x = Arc::make_mut(x);
            let mut added = false;
            for c in now.columns.iter().filter(|c| c.field.sensitive) {
                match x
                    .columns
                    .iter_mut()
                    .find(|own| own.field.name == c.field.name)
                {
                    Some(own) => added |= !std::mem::replace(&mut own.field.sensitive, true),
                    // A table of an open type can hold the column undeclared.
                    None if x.open => {
                        let required = false;
                        let c = c.clone();
                        x.columns.push(ColumnDef { required, ..c });
                        added = true;
                    }
                    None => {}
                }
            }
            added
        }
        _ => false,
    };
    added.then_some(out)
}

/// Marks each field of `fields` that `registered` marks, by its name; whether one was not
/// marked before.
fn mark(fields: &mut [FieldDef], registered: &[FieldDef]) -> bool {
    let mut added = false;
    for f in fields.iter_mut().filter(|f| !f.sensitive) {
        f.sensitive = registered
            .iter()
            .any(|now| now.sensitive && now.name == f.name);
        added |= f.sensitive;
    }
    added
}

impl Snapshot {
    /// `(made, registered) -> declarations`: the declarations that a value was made under,
    /// each type with the marks of sensitive fields that `registered` adds; `None` where it
    /// adds none.
    pub fn marked(&self, registered: &dyn TypeLookup) -> Option<Snapshot> {
        let mut documents = self.document_set().documents().to_vec();
        let mut added = false;
        for d in &mut documents {
            for def in &mut d.types {
                let q = crate::name::QualifiedName::new(d.namespace.clone(), def.name().clone());
                if let Some(now) = registered.find(&q).and_then(|now| marked(def, now)) {
                    *def = now;
                    added = true;
                }
            }
        }
        added.then(|| Snapshot::new(Arc::new(DocumentSet::from(documents))))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::name::QualifiedName;
    use crate::rules::NoLookup;

    /// The declarations of a struct, an enum, and an open table, each with a field `a`
    /// marked as `a` says and a field `b` marked as `b` says, whose bound is `max`.
    fn docs(a: bool, b: bool, max: i32) -> Snapshot {
        let field = |name: &str, sensitive: bool| {
            serde_json::json!({"name": name, "type": {"kind": "integer", "max": max},
                "sensitive": sensitive})
        };
        let fields = serde_json::json!([field("a", a), field("b", b)]);
        let mut columns = vec![field("a", a), field("b", b)];
        if a {
            columns.push(field("late", true));
        }
        let text = serde_json::json!({"$ir": 1, "namespace": "t", "types": [
            {"kind": "struct", "name": "S", "version": 1, "fields": fields},
            {"kind": "enum", "name": "E", "version": 1, "tag": "type", "variants": [
                {"kind": "struct", "name": "X", "fields": fields},
                {"kind": "unit", "name": "Y"},
            ]},
            {"kind": "table", "name": "V", "version": 1, "open": true, "columns": columns},
        ]});
        let set = DocumentSet::from_json(&[text.to_string()], &NoLookup).unwrap();
        Snapshot::new(Arc::new(set))
    }

    fn marks(docs: &Snapshot, name: &str) -> Vec<(String, bool)> {
        let of = |f: &FieldDef| (f.name.to_string(), f.sensitive);
        match docs.find(&QualifiedName::parse(name).unwrap()).unwrap() {
            TypeDef::Struct(x) => x.fields.iter().map(of).collect(),
            TypeDef::Enum(x) => match &x.variants[0].kind {
                VariantKind::Struct { fields, .. } => fields.iter().map(of).collect(),
                _ => unreachable!(),
            },
            TypeDef::Table(x) => x.columns.iter().map(|c| of(&c.field)).collect(),
        }
    }

    #[test]
    fn a_later_mark_is_added_and_an_earlier_one_stays() {
        let made = docs(false, true, 9);
        let shown = made.marked(&docs(true, false, 5)).unwrap();
        let both = [("a".to_string(), true), ("b".to_string(), true)];
        assert_eq!(marks(&shown, "t::S"), both);
        assert_eq!(marks(&shown, "t::E"), both);
        let late = ("late".to_string(), true);
        assert_eq!(marks(&shown, "t::V"), [&both[..], &[late]].concat());
        // The bound is that of the earlier declaration.
        let of = |x: &Snapshot| format!("{:?}", x.find(&QualifiedName::parse("t::S").unwrap()));
        assert!(of(&shown).contains("max: Some(9"), "{}", of(&shown));
        assert!(made.marked(&docs(false, false, 5)).is_none());
        assert!(shown.marked(&docs(true, true, 5)).is_none());
    }
}
