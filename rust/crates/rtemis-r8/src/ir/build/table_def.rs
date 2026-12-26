//! The builder of a table type from the columns that a host captured.

use crate::diagnostic::Diagnostic;
use crate::ir::{ColumnDef, DeclError, FieldDef, FieldType, RuleDef, TableDef};
use crate::name::{Name, NameError, QualifiedName};
use crate::problem::Syntax;

/// A column as a host captured it.
#[derive(Debug)]
pub struct ColumnSpec {
    /// The column's name.
    pub name: String,
    /// The type of its cells.
    pub ty: FieldType,
    /// Its description.
    pub description: Box<str>,
    /// Its unit.
    pub unit: Option<Box<str>>,
    /// Whether its cells are withheld.
    pub sensitive: bool,
    /// Whether no two of its cells are equal.
    pub unique: bool,
    /// Whether every table of the type has it.
    pub required: bool,
}

/// A table type as a host captured it.
#[derive(Debug)]
pub struct TableSpec<'a> {
    /// The namespace.
    pub namespace: &'a str,
    /// The type's name.
    pub name: &'a str,
    /// Its description.
    pub description: &'a str,
    /// Its version, 1 where the host states none.
    pub version: Option<u32>,
    /// Its columns.
    pub columns: Vec<ColumnSpec>,
    /// Whether a table of the type can have other columns.
    pub open: bool,
    /// Its rules.
    pub rules: Vec<RuleDef>,
}

/// `(table type, syntax) -> (qualified name, declaration)`: the declaration of the table
/// type, whose rules and types the registry checks, or the refusal `declaration_failed`
/// of each name that is refused.
pub fn table_def(
    spec: TableSpec<'_>,
    syntax: &dyn Syntax,
) -> Result<(QualifiedName, TableDef), Box<Diagnostic>> {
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
    let mut columns = Vec::with_capacity(spec.columns.len());
    for (i, c) in spec.columns.into_iter().enumerate() {
        let path = format!("/columns/{i}/name");
        if let Some(name) = keep(Name::column(c.name), path, &mut problems) {
            columns.push(ColumnDef {
                field: FieldDef {
                    description: c.description,
                    unit: c.unit,
                    sensitive: c.sensitive,
                    ..FieldDef::new(name, c.ty)
                },
                unique: c.unique,
                required: c.required,
            });
        }
    }
    match (namespace, name) {
        (Some(namespace), Some(name)) if problems.is_empty() => {
            let def = TableDef {
                description: spec.description.to_string(),
                version: spec.version.unwrap_or(1),
                open: spec.open,
                rules: spec.rules,
                ..TableDef::new(name.clone(), columns)
            };
            Ok((QualifiedName { namespace, name }, def))
        }
        _ => {
            let name = format!("{}::{}", spec.namespace, spec.name);
            let d = crate::ir::declaration_refusal(&name, &problems, None, syntax);
            Err(Box::new(d.expect("a problem")))
        }
    }
}
