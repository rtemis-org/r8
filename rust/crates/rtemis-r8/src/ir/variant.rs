//! The declared fields of a type's values: of a struct, and of each variant
//! of an enum, whose newtype variant holds those of another struct.

use super::decl::{EnumDef, FieldDef, RuleDef, StructDef, VariantDef, VariantKind};
use super::document::TypeDef;
use crate::name::QualifiedName;
use crate::rules::TypeLookup;

/// The fields and the rules of a variant's values.
#[derive(Debug, Clone, Copy)]
pub(crate) struct VariantContent<'a> {
    /// The struct that a newtype variant holds, with its qualified name.
    pub of: Option<(&'a QualifiedName, &'a StructDef)>,
    /// The fields, in declared order.
    pub fields: &'a [FieldDef],
    /// The rules that every value of the variant satisfies.
    pub rules: &'a [RuleDef],
}

impl VariantDef {
    /// `(variant, lookup) -> content`: the fields and the rules that the
    /// variant's values have: none for a unit variant, its own for a struct
    /// variant, and those of the struct that it holds for a newtype variant.
    /// The error is the name that a newtype variant holds and that `lookup`
    /// gives as no struct.
    pub(crate) fn content<'a>(
        &'a self,
        lookup: &'a dyn TypeLookup,
    ) -> Result<VariantContent<'a>, &'a QualifiedName> {
        let (of, fields, rules): (_, &[FieldDef], &[RuleDef]) = match &self.kind {
            VariantKind::Unit => (None, &[], &[]),
            VariantKind::Struct { fields, rules } => (None, fields, rules),
            VariantKind::Newtype { of } => match lookup.find(of) {
                Some(TypeDef::Struct(s)) => (Some((of, s)), &s.fields, &s.rules),
                _ => return Err(of),
            },
        };
        Ok(VariantContent { of, fields, rules })
    }
}

impl EnumDef {
    /// The variant named `name`.
    pub(crate) fn variant(&self, name: &str) -> Option<&VariantDef> {
        self.variants.iter().find(|v| v.name.as_str() == name)
    }

    /// The newtype variant that holds the struct `name`, at most one.
    pub(crate) fn newtype_of(&self, name: &QualifiedName) -> Option<&VariantDef> {
        let holds = |v: &&VariantDef| matches!(&v.kind, VariantKind::Newtype { of } if of == name);
        self.variants.iter().find(holds)
    }
}

impl TypeDef {
    /// `(type, variant, lookup) -> fields`: the declared fields of a value of
    /// the type, in declared order, which is the order in which a value holds
    /// them. The fields of a struct include those that it inherits.
    ///
    /// - A struct takes no `variant`: `None` where one is given.
    /// - An enum takes the name of one of its variants: a struct variant gives
    ///   its own fields, a newtype variant those of the struct that it holds,
    ///   and a unit variant no field, `Some(&[])`. `None` without a `variant`,
    ///   for a name that the enum does not declare, and for a newtype variant
    ///   whose struct `lookup` lacks.
    /// - A table has columns and no fields: `None`.
    pub fn fields<'a>(
        &'a self,
        variant: Option<&str>,
        lookup: &'a dyn TypeLookup,
    ) -> Option<&'a [FieldDef]> {
        match (self, variant) {
            (TypeDef::Struct(s), None) => Some(&s.fields),
            (TypeDef::Enum(e), Some(v)) => Some(e.variant(v)?.content(lookup).ok()?.fields),
            _ => None,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ir::IrDocument;
    use crate::rules::{DocumentSet, NoLookup};

    /// `TypeDef::fields()` of each kind of type and of variant, with and
    /// without a variant's name, and the error of `VariantDef::content()`.
    #[test]
    fn the_fields_of_each_type_and_variant() {
        let ir = r#"{"$ir": 1, "namespace": "t", "types": [
          {"kind": "struct", "name": "Place", "description": "", "version": 1,
           "fields": [{"name": "id", "type": {"kind": "integer"}, "description": ""}],
           "rules": []},
          {"kind": "struct", "name": "Site", "description": "", "version": 1, "extends": "t::Place",
           "fields": [{"name": "id", "type": {"kind": "integer"}, "description": "", "inherited_from": "t::Place"},
                      {"name": "x", "type": {"kind": "double"}, "description": ""}]},
          {"kind": "table", "name": "Visits", "description": "", "version": 1, "open": false,
           "columns": [{"name": "day", "type": {"kind": "integer"}, "description": ""}]},
          {"kind": "enum", "name": "Shape", "description": "", "version": 1, "tag": "type", "variants": [
            {"name": "Point", "kind": "unit"},
            {"name": "Circle", "kind": "struct",
             "fields": [{"name": "r", "type": {"kind": "double"}, "description": ""}]},
            {"name": "At", "kind": "newtype", "of": "t::Site"},
            {"name": "Far", "kind": "newtype", "of": "other::Site"}]}]}"#;
        let docs = DocumentSet::from(vec![IrDocument::from_json(ir, &NoLookup).unwrap()]);
        let def = |name: &str| {
            let q = QualifiedName::parse(name).unwrap();
            docs.find(&q).unwrap()
        };
        let fields = |name: &str, variant: Option<&str>| {
            let of = def(name).fields(variant, &docs)?;
            Some(of.iter().map(|f| f.name.to_string()).collect::<Vec<_>>())
        };
        let names = |n: &[&str]| Some(n.iter().map(|x| x.to_string()).collect::<Vec<_>>());
        assert_eq!(fields("t::Site", None), names(&["id", "x"]));
        assert_eq!(fields("t::Site", Some("Point")), None);
        assert_eq!(fields("t::Visits", None), None);
        assert_eq!(fields("t::Shape", None), None);
        assert_eq!(fields("t::Shape", Some("Point")), names(&[]));
        assert_eq!(fields("t::Shape", Some("Circle")), names(&["r"]));
        assert_eq!(fields("t::Shape", Some("At")), names(&["id", "x"]));
        assert_eq!(fields("t::Shape", Some("Far")), None);
        assert_eq!(fields("t::Shape", Some("Square")), None);
        let TypeDef::Enum(shape) = def("t::Shape") else {
            panic!("an enum")
        };
        let of = |v: &str| shape.variant(v).unwrap().content(&docs);
        assert_eq!(of("At").unwrap().of.unwrap().0.to_string(), "t::Site");
        assert_eq!(of("Far").unwrap_err().to_string(), "other::Site");
    }
}
