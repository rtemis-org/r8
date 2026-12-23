//! The names that declarations refer to, over the typed IR.
//! spec: R8/cleanup#the-r-source-that-the-core-writes

use std::collections::HashSet;

use super::decl::{ParamDef, ReturnType, TraitDef, VariantKind};
use super::document::{IrDocument, TypeDef};
use super::types::FieldType;
use crate::name::QualifiedName;

/// A name that a declaration refers to.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Reference<'a> {
    /// A type: of a field, of `type_subtype()`, of the rows of a matrix or a
    /// table, of a newtype variant, or the parent of a struct.
    Type(&'a QualifiedName),
    /// The trait of `type_dyn()`.
    Trait(&'a QualifiedName),
}

impl<'a> Reference<'a> {
    /// The name.
    pub fn name(self) -> &'a QualifiedName {
        match self {
            Reference::Type(q) | Reference::Trait(q) => q,
        }
    }
}

impl FieldType {
    /// `field type -> names`: pushes onto `out` the names that the type refers
    /// to, in the order of its members.
    pub fn references<'a>(&'a self, out: &mut Vec<Reference<'a>>) {
        match self {
            FieldType::Named { name } => out.push(Reference::Type(name)),
            FieldType::Dyn { r#trait } => out.push(Reference::Trait(r#trait)),
            FieldType::Subtype { of } | FieldType::MatrixOf { of } | FieldType::TableOf { of } => {
                out.push(Reference::Type(of))
            }
            FieldType::Vec { element: ty, .. }
            | FieldType::Matrix { element: ty, .. }
            | FieldType::SparseMatrix { element: ty, .. }
            | FieldType::Array { element: ty, .. }
            | FieldType::Option { inner: ty }
            | FieldType::BtreeMap { value: ty, .. }
            | FieldType::IndexMap { value: ty, .. } => ty.references(out),
            FieldType::Table { columns, .. } => {
                columns.iter().for_each(|c| c.field.ty.references(out));
            }
            _ => {}
        }
    }
}

impl TypeDef {
    /// `declaration -> names`: the names that the type refers to: a struct's
    /// parent, then the types of its fields; each variant's type or fields; and
    /// the types of a table's columns. A default is a value, and its parts name
    /// no type.
    pub fn references(&self) -> Vec<Reference<'_>> {
        let mut out = Vec::new();
        match self {
            TypeDef::Struct(s) => {
                out.extend(s.extends.as_ref().map(Reference::Type));
                s.fields.iter().for_each(|f| f.ty.references(&mut out));
            }
            TypeDef::Enum(e) => {
                for v in &e.variants {
                    match &v.kind {
                        VariantKind::Unit => {}
                        VariantKind::Newtype { of } => out.push(Reference::Type(of)),
                        VariantKind::Struct { fields, .. } => {
                            fields.iter().for_each(|f| f.ty.references(&mut out));
                        }
                    }
                }
            }
            TypeDef::Table(t) => (t.columns.iter()).for_each(|c| c.field.ty.references(&mut out)),
        }
        out
    }
}

impl TraitDef {
    /// `declaration -> names`: the names that the trait refers to: each
    /// method's parameter and return types, then the types of the required
    /// fields.
    pub fn references(&self) -> Vec<Reference<'_>> {
        let mut out = Vec::new();
        for m in &self.methods {
            for ty in m.params.iter().filter_map(ParamDef::ty) {
                ty.references(&mut out);
            }
            if let Some(ReturnType::Type(ty)) = &m.return_type {
                ty.references(&mut out);
            }
        }
        (self.required_fields.iter()).for_each(|f| f.ty.references(&mut out));
        out
    }
}

impl IrDocument {
    /// `document -> names`: the names that the document's types, then its
    /// traits, refer to, each once.
    pub fn references(&self) -> Vec<Reference<'_>> {
        let mut seen = HashSet::new();
        (self.types.iter().flat_map(TypeDef::references))
            .chain(self.traits.iter().flat_map(TraitDef::references))
            .filter(|r| seen.insert(*r))
            .collect()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::rules::NoLookup;

    /// The names of each kind, in the order of the members; a default that is
    /// shaped as a reference in a document is a value and names nothing.
    #[test]
    fn a_document_refers_to_the_types_and_the_traits_of_its_members() {
        let doc = IrDocument::from_json(
            r#"{"$ir": 1, "namespace": "own", "types": [
                {"kind": "struct", "name": "S", "version": 1, "extends": "far::P", "fields": [
                    {"name": "a", "type": {"kind": "vec", "element": {"kind": "named", "name": "far::A"}}},
                    {"name": "b", "type": {"kind": "option", "inner": {"kind": "dyn", "trait": "own::T"}}},
                    {"name": "c", "type": {"kind": "subtype", "of": "own::U"}},
                    {"name": "d", "type": {"kind": "semi_structured"},
                        "default": {"kind": "named", "name": "far::X"}},
                    {"name": "e", "type": {"kind": "named", "name": "far::A"}},
                    {"name": "f", "type": {"kind": "btree_map", "value": {"kind": "character"}},
                        "default": {"kind": "dyn", "trait": "far::Y"}}
                ]},
                {"kind": "enum", "name": "E", "version": 1, "variants": [
                    {"name": "One", "kind": "newtype", "of": "far::N"},
                    {"name": "Two", "kind": "struct", "fields": [
                        {"name": "x", "type": {"kind": "table_of", "of": "far::R"}}]}
                ]}
            ]}"#,
            &NoLookup,
        )
        .expect("a document");
        let names: Vec<(bool, String)> = (doc.references().into_iter())
            .map(|r| (matches!(r, Reference::Trait(_)), r.name().to_string()))
            .collect();
        let expected = [
            (false, "far::P"),
            (false, "far::A"),
            (true, "own::T"),
            (false, "own::U"),
            (false, "far::N"),
            (false, "far::R"),
        ];
        assert_eq!(names, expected.map(|(t, n)| (t, n.to_string())));
    }
}
