//! The builder of a struct from the fields that a host captured.

use super::params::field_constant;
use crate::access::Access;
use crate::diagnostic::Diagnostic;
use crate::ir::{DeclError, FieldDef, FieldType, RuleDef, StructDef, field_default_null};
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

/// `(struct, declarations, syntax) -> (qualified name, declaration)`: the declaration
/// of the struct, whose rules and types the registry checks, or the refusal
/// `declaration_failed` of each name and each default that is refused.
pub fn struct_def<'a, V: Access<'a>>(
    spec: StructSpec<'_, V>,
    lookup: &dyn TypeLookup,
    syntax: &dyn Syntax,
) -> Result<(QualifiedName, StructDef), Box<Diagnostic>> {
    let mut problems = Vec::new();
    let keep = |r: Result<Name, NameError>, path: String, problems: &mut Vec<DeclError>| {
        r.map_err(|e| problems.push(DeclError::of_name(path, e)))
            .ok()
    };
    let namespace = keep(
        Name::new(spec.namespace),
        "/namespace".into(),
        &mut problems,
    );
    let name = keep(Name::new(spec.name), "/name".into(), &mut problems);
    let mut fields = Vec::with_capacity(spec.fields.len());
    for (i, f) in spec.fields.into_iter().enumerate() {
        let at = format!("/fields/{i}/default");
        let default = match f.default {
            None => Ok(None),
            Some(FieldDefault::Null) => {
                field_default_null(&f.ty, &f.name, &at, false).map_or(Ok(None), Err)
            }
            Some(FieldDefault::Unread(e)) => Err(DeclError::default_refused(&at, &f.name, *e)),
            Some(FieldDefault::Value(v)) => field_constant(v, &f.ty, lookup, &at, &f.name),
        };
        let default = default.unwrap_or_else(|e| {
            problems.push(e);
            None
        });
        let named = keep(
            Name::new(f.name),
            format!("/fields/{i}/name"),
            &mut problems,
        );
        if let Some(name) = named {
            fields.push(FieldDef {
                default,
                description: f.description,
                unit: f.unit,
                sensitive: f.sensitive,
                ..FieldDef::new(name, f.ty)
            });
        }
    }
    match (namespace, name) {
        (Some(namespace), Some(name)) if problems.is_empty() => Ok((
            QualifiedName {
                namespace,
                name: name.clone(),
            },
            StructDef {
                name,
                description: spec.description.to_string(),
                version: spec.version.unwrap_or(1),
                fields,
                extends: None,
                rules: spec.rules,
                extensions: Default::default(),
            },
        )),
        _ => {
            let name = format!("{}::{}", spec.namespace, spec.name);
            let d = crate::ir::declaration_refusal(&name, &problems, None, syntax);
            Err(Box::new(d.expect("a problem")))
        }
    }
}
