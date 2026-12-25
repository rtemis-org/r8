//! The declarations and the typed tables of the tests.

use std::sync::Arc;

use super::table::Of;
use super::{ArcSlice, ColumnNames, OwnedColumn, OwnedTable, TypedTable};
use super::{DateTimeColumn, FactorColumn, LogicalColumn};
use crate::access::ColumnFacts;
use crate::compiled::Snapshot;
use crate::ir::{FieldType, IR_VERSION, IrDocument, TableDef, TypeDef};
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
        workflows: Vec::new(),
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

pub(super) const ZONE: &str = "America/New_York";

/// A table of `n` rows and one column of each kind, two of texts, every
/// seventh cell missing.
pub(super) fn every_kind(n: usize) -> OwnedTable {
    let cells = |f: fn(usize) -> i32| -> ArcSlice<i32> {
        let cell = |i| if i % 7 == 6 { i32::MIN } else { f(i) };
        (0..n).map(cell).collect::<Vec<_>>().into()
    };
    let instants = |by: i64| -> ArcSlice<i64> {
        let cell = |i| if i % 7 == 6 { i64::MIN } else { i as i64 * by };
        (0..n).map(cell).collect::<Vec<_>>().into()
    };
    let texts = |by: usize| -> OwnedColumn {
        let cell = |i: usize| (i % 7 != 6).then(|| &"ééé"[..2 * (i % by)]);
        OwnedColumn::Character((0..n).map(cell).collect())
    };
    let levels = ["low", "high"].map(Box::from).into();
    let zone = Some(Arc::from(ZONE));
    let columns = vec![
        OwnedColumn::Logical(LogicalColumn::new(cells(|i| i as i32 % 2)).unwrap()),
        OwnedColumn::Integer(cells(|i| i as i32)),
        OwnedColumn::Double((0..n).map(|i| i as f64 / 2.0).collect::<Vec<_>>().into()),
        texts(4),
        texts(3),
        OwnedColumn::Date(cells(|i| 18_000 + i as i32)),
        OwnedColumn::DateTime(DateTimeColumn::new(instants(1_000_000), zone).unwrap()),
        OwnedColumn::CivilDatetime(instants(60_000_000)),
        OwnedColumn::Factor(FactorColumn::new(cells(|i| 1 + i as i32 % 2), levels, true).unwrap()),
    ];
    let mut metadata = TableMetadata::builder(columns.len());
    for c in &columns {
        let ty = match c {
            OwnedColumn::DateTime(_) => {
                let ty = crate::ir::build::posixct(Some(ZONE), false);
                Some(crate::ir::build::with_na(ty.unwrap(), true))
            }
            OwnedColumn::Factor(f) => Some(FieldType::Factor {
                levels: f.levels().to_vec().into(),
                ordered: true,
                missing: true,
            }),
            _ => None,
        };
        metadata.push(ty, ColumnFacts::default());
    }
    let names = ["l", "i", "d", "t1", "t2", "day", "at", "civil", "f"];
    let names = Arc::new(ColumnNames::from_iter(names));
    OwnedTable::new(n, names, columns, Arc::new(metadata.finish()))
        .unwrap()
        .with_type(Of::Raven)
}

/// Checks that the cells of `a` are those of `b` at `rows`, with the levels
/// and the zone of `b`.
pub(super) fn assert_cells(a: &OwnedColumn, b: &OwnedColumn, rows: &[u32]) {
    fn at<T: Copy>(b: &[T], rows: &[u32]) -> Vec<T> {
        rows.iter().map(|&i| b[i as usize]).collect()
    }
    use OwnedColumn::*;
    match (a, b) {
        (Logical(a), Logical(b)) => assert_eq!(a.cells()[..], at(b.cells(), rows)),
        (Integer(a), Integer(b)) | (Date(a), Date(b)) => assert_eq!(a[..], at(b, rows)),
        (Double(a), Double(b)) => assert_eq!(a[..], at(b, rows)),
        (Character(a), Character(b)) => {
            let b = rows.iter().map(|&i| b.get(i as usize));
            assert!(a.len() == rows.len() && a.iter().eq(b));
        }
        (DateTime(a), DateTime(b)) => {
            assert_eq!(
                (&a.cells()[..], a.zone()),
                (&at(b.cells(), rows)[..], b.zone())
            );
        }
        (CivilDatetime(a), CivilDatetime(b)) => assert_eq!(a[..], at(b, rows)),
        (Factor(a), Factor(b)) => {
            assert_eq!(a.codes()[..], at(b.codes(), rows));
            assert_eq!((a.levels(), a.is_ordered()), (b.levels(), b.is_ordered()));
        }
        _ => panic!("{:?} and {:?}", a.kind(), b.kind()),
    }
}

/// Checks that the rows of `a` are those of `b` at `rows`.
pub(super) fn assert_rows(a: &OwnedTable, b: &OwnedTable, rows: &[u32]) {
    assert_eq!(
        (a.rows(), a.columns().len()),
        (rows.len(), b.columns().len())
    );
    for (a, b) in a.columns().iter().zip(b.columns()) {
        assert_cells(a, b, rows);
    }
}

/// The rows of a table whose two columns of texts hold the cells from which a
/// gather takes threads.
pub(super) const ROWS: usize = crate::table::gather::CELLS_FOR_THREADS / 2 + 1;
