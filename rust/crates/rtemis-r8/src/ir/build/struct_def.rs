//! The builders of a struct and of an enum from the fields that a host captured.

use super::params::field_constant;
use super::variant_kind;
use crate::access::Access;
use crate::diagnostic::Diagnostic;
use crate::ir::{
    DeclError, EnumDef, FieldDef, FieldType, RuleDef, StructDef, VariantDef, field_default_null,
};
use crate::name::{Name, NameError, QualifiedName};
use crate::problem::Syntax;
use crate::rules::TypeLookup;
use crate::validate::ValueError;

/// The default that a field states; `V` is the host's value ([`Access`]).
#[derive(Debug)]
pub enum FieldDefault<V> {
    /// The host's null.
    Null,
    /// A value.
    Value(V),
    /// An object that the host does not read as a value, by its refusal.
    Unread(Box<ValueError>),
}

/// A field as a host captured it.
#[derive(Debug)]
pub struct FieldSpec<V> {
    /// The field's name.
    pub name: String,
    /// Its type.
    pub ty: FieldType,
    /// Its default, where it states one.
    pub default: Option<FieldDefault<V>>,
    /// Its description.
    pub description: Box<str>,
    /// Its unit.
    pub unit: Option<Box<str>>,
    /// Whether its value is withheld.
    pub sensitive: bool,
}

/// A struct as a host captured it.
#[derive(Debug)]
pub struct StructSpec<'a, V> {
    /// The namespace.
    pub namespace: &'a str,
    /// The struct's name.
    pub name: &'a str,
    /// Its description.
    pub description: &'a str,
    /// Its version, 1 where the host states none.
    pub version: Option<u32>,
    /// Its fields.
    pub fields: Vec<FieldSpec<V>>,
    /// Its rules.
    pub rules: Vec<RuleDef>,
}

/// A variant as a host captured it.
#[derive(Debug)]
pub struct VariantSpec<'a, V> {
    /// The variant's name.
    pub name: &'a str,
    /// Its description.
    pub description: &'a str,
    /// Its fields.
    pub fields: Vec<FieldSpec<V>>,
    /// Its rules.
    pub rules: Vec<RuleDef>,
    /// The struct that a newtype variant holds.
    pub of: Option<QualifiedName>,
}

/// An enum as a host captured it.
#[derive(Debug)]
pub struct EnumSpec<'a, V> {
    /// The namespace.
    pub namespace: &'a str,
    /// The enum's name.
    pub name: &'a str,
    /// Its description.
    pub description: &'a str,
    /// Its version, 1 where the host states none.
    pub version: Option<u32>,
    /// The member that names the variant in a document.
    pub tag: &'a str,
    /// Its variants.
    pub variants: Vec<VariantSpec<'a, V>>,
}

/// `(struct, declarations, syntax) -> (qualified name, declaration)`: the declaration
/// of the struct, whose rules and types the registry checks, or the refusal
/// `declaration_failed` of each name and each default that is refused.
pub fn struct_def<'a, V: Access<'a>>(
    spec: StructSpec<'_, V>,
    lookup: &dyn TypeLookup,
    syntax: &dyn Syntax,
) -> Result<(QualifiedName, StructDef), Box<Diagnostic>> {
    let mut found = Found::default();
    let q = found.qualified(spec.namespace, spec.name);
    let fields = found.fields(spec.fields, "", lookup);
    let def = q.map(|q| {
        let def = StructDef {
            name: q.name.clone(),
            description: spec.description.to_string(),
            version: spec.version.unwrap_or(1),
            fields,
            extends: None,
            rules: spec.rules,
            extensions: Default::default(),
        };
        (q, def)
    });
    found.or_refusal(def, spec.namespace, spec.name, syntax)
}

/// `(enum, declarations, syntax) -> (qualified name, declaration)`: that of an enum, as
/// [`struct_def()`] gives a struct's. A variant without fields and without a struct is a
/// unit variant.
pub fn enum_def<'a, V: Access<'a>>(
    spec: EnumSpec<'_, V>,
    lookup: &dyn TypeLookup,
    syntax: &dyn Syntax,
) -> Result<(QualifiedName, EnumDef), Box<Diagnostic>> {
    let mut found = Found::default();
    let q = found.qualified(spec.namespace, spec.name);
    let tag = found.name(spec.tag, "/tag".into());
    let mut variants = Vec::with_capacity(spec.variants.len());
    for (i, v) in spec.variants.into_iter().enumerate() {
        let at = format!("/variants/{i}");
        let name = found.name(v.name, format!("{at}/name"));
        let fields = found.fields(v.fields, &at, lookup);
        let kind = variant_kind(fields, v.rules, v.of);
        let kind = kind.map_err(|e| found.0.push(DeclError::of_build(at.as_str(), e)));
        if let (Some(name), Ok(kind)) = (name, kind) {
            let description = v.description.to_string();
            variants.push(VariantDef {
                name,
                description,
                kind,
            });
        }
    }
    let def = q.zip(tag).map(|(q, tag)| {
        let def = EnumDef {
            name: q.name.clone(),
            description: spec.description.to_string(),
            tag,
            version: spec.version.unwrap_or(1),
            variants,
            extensions: Default::default(),
        };
        (q, def)
    });
    found.or_refusal(def, spec.namespace, spec.name, syntax)
}

/// The problems that a builder finds.
#[derive(Default)]
struct Found(Vec<DeclError>);

impl Found {
    fn name(&mut self, name: &str, path: String) -> Option<Name> {
        let refused = |e: NameError| self.0.push(DeclError::of_name(path, e));
        Name::new(name).map_err(refused).ok()
    }

    fn qualified(&mut self, namespace: &str, name: &str) -> Option<QualifiedName> {
        let namespace = self.name(namespace, "/namespace".into());
        let name = self.name(name, "/name".into());
        let (namespace, name) = namespace.zip(name)?;
        Some(QualifiedName { namespace, name })
    }

    /// The fields of a struct, or of the variant at the path `of`.
    fn fields<'a, V: Access<'a>>(
        &mut self,
        given: Vec<FieldSpec<V>>,
        of: &str,
        lookup: &dyn TypeLookup,
    ) -> Vec<FieldDef> {
        let mut fields = Vec::with_capacity(given.len());
        for (i, f) in given.into_iter().enumerate() {
            let at = format!("{of}/fields/{i}/default");
            let default = match f.default {
                None => Ok(None),
                Some(FieldDefault::Null) => {
                    field_default_null(&f.ty, &f.name, &at, false).map_or(Ok(None), Err)
                }
                Some(FieldDefault::Unread(e)) => Err(DeclError::default_refused(&at, &f.name, *e)),
                Some(FieldDefault::Value(v)) => field_constant(v, &f.ty, lookup, &at, &f.name),
            };
            let default = default.unwrap_or_else(|e| {
                self.0.push(e);
                None
            });
            if let Some(name) = self.name(&f.name, format!("{of}/fields/{i}/name")) {
                fields.push(FieldDef {
                    default,
                    description: f.description,
                    unit: f.unit,
                    sensitive: f.sensitive,
                    ..FieldDef::new(name, f.ty)
                });
            }
        }
        fields
    }

    /// `def` where no problem is found, and otherwise the refusal of the type `name`.
    fn or_refusal<T>(
        self,
        def: Option<T>,
        namespace: &str,
        name: &str,
        syntax: &dyn Syntax,
    ) -> Result<T, Box<Diagnostic>> {
        match def {
            Some(def) if self.0.is_empty() => Ok(def),
            _ => {
                let name = format!("{namespace}::{name}");
                let d = crate::ir::declaration_refusal(&name, &self.0, None, syntax);
                Err(Box::new(d.expect("a problem")))
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::access::Json;
    use crate::ir::VariantKind;
    use crate::problem::PythonSyntax;
    use crate::rules::NoLookup;

    fn variant<'a>(name: &'a str, fields: &[&str]) -> VariantSpec<'a, Json<'static>> {
        let field = |name: &&str| FieldSpec {
            name: name.to_string(),
            ty: FieldType::Logical,
            default: None,
            description: "".into(),
            unit: None,
            sensitive: false,
        };
        VariantSpec {
            name,
            description: "",
            fields: fields.iter().map(field).collect(),
            rules: Vec::new(),
            of: None,
        }
    }

    fn build(
        name: &str,
        variants: Vec<VariantSpec<'_, Json<'static>>>,
    ) -> Result<(QualifiedName, EnumDef), Box<Diagnostic>> {
        let spec = EnumSpec {
            namespace: "demo",
            name,
            description: "",
            version: None,
            tag: "type",
            variants,
        };
        enum_def(spec, &NoLookup, &PythonSyntax)
    }

    #[test]
    fn an_enum_holds_each_kind_of_variant() {
        let mut held = variant("Held", &[]);
        held.of = QualifiedName::parse("demo::Box").ok();
        let variants = vec![variant("Unit", &[]), variant("Full", &["a", "b"]), held];
        let (name, def) = build("Shape", variants).unwrap();
        assert_eq!((name.to_string().as_str(), def.version), ("demo::Shape", 1));
        let kinds: Vec<_> = def.variants.iter().map(|v| &v.kind).collect();
        assert!(matches!(kinds[0], VariantKind::Unit));
        assert!(matches!(kinds[1], VariantKind::Struct { fields, .. } if fields.len() == 2));
        assert!(matches!(kinds[2], VariantKind::Newtype { of } if of.name.as_str() == "Box"));
    }

    #[test]
    fn a_refusal_names_each_problem_of_an_enum() {
        let text = build("Shape", vec![variant("if", &[]), variant("Full", &["$a"])]);
        let text = text.unwrap_err().render(&PythonSyntax);
        assert!(text.contains("demo::Shape"), "{text}");
        assert!(
            text.contains("name_reserved") && text.contains("$a"),
            "{text}"
        );
    }
}
