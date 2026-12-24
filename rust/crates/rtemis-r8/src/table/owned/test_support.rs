//! The declarations and the typed tables of the tests.

use std::sync::Arc;

use super::table::Of;
use super::{ColumnNames, OwnedColumn, OwnedTable, TypedTable};
use crate::compiled::Snapshot;
use crate::ir::{IR_VERSION, IrDocument, TableDef, TypeDef};
use crate::metadata::TableMetadata;
use crate::name::{Name, QualifiedName};
use crate::problem::RSyntax;
use crate::rules::{DocumentSet, TypeLookup};

/// `R8::Raven` and the types `defs` in the namespace `t`, registered.
pub(super) fn snapshot(defs: impl IntoIterator<Item = TableDef>) -> Snapshot {
    let name = |n: &str| Name::new(n).unwrap();
    let document = |namespace: &str, types: Vec<TableDef>| IrDocument {
        ir_version: IR_VERSION,
        namespace: name(namespace),
        types: types.into_iter().map(TypeDef::Table).collect(),
        traits: Vec::new(),
        impls: Vec::new(),
        functions: Vec::new(),
    };
    let raven = TableDef {
        name: name("Raven"),
        description: String::new(),
        version: 1,
        columns: Vec::new(),
        open: true,
        rules: Vec::new(),
        extensions: Default::default(),
    };
    let docs = [
        document("R8", vec![raven]),
        document("t", defs.into_iter().collect()),
    ];
    Snapshot::new(Arc::new(DocumentSet::from(Vec::from(docs))))
}

/// The table of the type `ty` of `docs`, whose cells and rules are not checked,
/// so that a test gives the validator an invalid one.
pub(super) fn made(
    ty: &str,
    docs: &Snapshot,
    rows: usize,
    names: Arc<ColumnNames>,
    columns: Vec<OwnedColumn>,
    metadata: Arc<TableMetadata>,
) -> Result<OwnedTable, String> {
    let ty = QualifiedName::parse(ty).unwrap();
    let Some(TypeDef::Table(def)) = docs.find(&ty) else {
        panic!("`{ty}` is a table type")
    };
    let of = Of::registered(&ty, docs);
    OwnedTable::of_type(of, &def.columns, rows, names, columns, metadata)
}

/// `x` with the declaration of its type in `docs`.
pub(super) fn typed<'a>(x: &'a OwnedTable, docs: &'a Snapshot) -> TypedTable<'a> {
    TypedTable::new(x, docs, &RSyntax).unwrap()
}
