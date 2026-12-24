//! A table of the core from a `.r8d` file that R wrote.

use std::path::Path;
use std::sync::Arc;

use rtemis_r8::compiled::Snapshot;
use rtemis_r8::ir::{TableDef, TypeDef};
use rtemis_r8::metadata::TableMetadata;
use rtemis_r8::name::QualifiedName;
use rtemis_r8::problem::RSyntax;
use rtemis_r8::r8d::{Buffer, open_file};
use rtemis_r8::table::owned::{ColumnBuilder, ColumnNames, OwnedTable, OwnedView, TypedTable};
use rtemis_r8::validate::Options;

/// A table with its type and the declarations of its file.
pub struct Typed {
    pub x: OwnedTable,
    pub ty: QualifiedName,
    pub docs: Snapshot,
}

impl Typed {
    /// The table as an operation reads it.
    pub fn typed(&self) -> TypedTable<'_> {
        TypedTable::new(&self.x, &self.docs, &RSyntax).expect("the registered type")
    }
}

/// The table of the file at `path`, whose columns are of the kinds of
/// `bench/tables/data.R`: doubles, texts, integers, logicals, and factors.
pub fn table(path: &Path) -> Typed {
    let mut reader = open_file(path).expect("a file of R8");
    let contents = reader.contents().clone();
    let TypeDef::Table(def) = contents.def().clone() else {
        panic!("{}: no table", path.display());
    };
    let t = contents.table.expect("the contents of a table");
    let rows = t.rows as usize;
    let mut columns = Vec::with_capacity(t.columns.len());
    for (k, c) in t.columns.iter().enumerate() {
        let mut out =
            ColumnBuilder::with_capacity(c.form.kind, rows, "a column").expect("its memory");
        let cells = reader.column(k);
        match (&mut out, cells.buffer()) {
            (ColumnBuilder::Double(x), Buffer::Float64) => {
                x.resize(rows, 0.0);
                cells.f64s(x).expect("doubles");
            }
            (ColumnBuilder::Integer(x), Buffer::Int32) => {
                x.resize(rows, 0);
                cells.i32s(x).expect("integers");
            }
            (ColumnBuilder::Logical(x), Buffer::Logical) => {
                x.resize(rows, 0);
                let cell = |v: Option<bool>| v.map_or(i32::MIN, i32::from);
                cells.logicals(x, cell).expect("logicals");
            }
            (ColumnBuilder::Character(x), Buffer::Texts) => {
                let mut codes = vec![0; rows];
                let texts = cells.dictionary(&mut codes).expect("texts");
                for c in codes {
                    match c {
                        i32::MIN => x.push_missing(),
                        c => x.push(&texts[c as usize - 1]),
                    }
                }
            }
            (ColumnBuilder::Factor { codes, levels, .. }, Buffer::Levels) => {
                codes.resize(rows, 0);
                let read = cells.dictionary(codes).expect("levels");
                *levels = read.into_iter().map(String::into_boxed_str).collect();
            }
            (ColumnBuilder::Factor { codes, levels, .. }, Buffer::Int32) => {
                codes.resize(rows, 0);
                cells.i32s(codes).expect("codes");
                let (stated, _) = c.ty.factor_parts().expect("a factor type");
                *levels = stated.expect("the levels of a fixed factor").into();
            }
            (_, buffer) => panic!("column `{}`: a buffer of {buffer:?}", c.name),
        }
        columns.push(out.finish().expect("cells of the kind"));
    }
    let names: Vec<&str> = t.columns.iter().map(|c| c.name.as_str()).collect();
    // The table as a raven that stores the type and the facts of each column, then
    // as a value of its type.
    let meta = t.metadata;
    let mut held = TableMetadata::builder(names.len());
    for (i, c) in t.columns.iter().enumerate() {
        let facts = meta.facts(i).cloned().unwrap_or_default();
        held.push(Some(c.ty.clone()), facts);
    }
    let held = Arc::new(held.finish().with_rules(meta.rules().to_vec()));
    let names = Arc::new(names.into_iter().collect::<ColumnNames>());
    let x = OwnedTable::new(rows, names, columns, held).expect("a table");
    let raven = QualifiedName::parse("R8::Raven").expect("a name");
    let mut docs = contents.lookup;
    let any = TableDef {
        name: raven.name.clone(),
        columns: Vec::new(),
        rules: Vec::new(),
        open: true,
        ..def
    };
    docs.put_type(&raven.namespace, TypeDef::Table(any));
    let docs = Snapshot::new(Arc::new(docs));
    let (view, options) = (OwnedView::new(&x), Options::default());
    let made = OwnedTable::from_access(view, &raven, &docs, options);
    let made = made.expect("a raven").0;
    let ty = contents.type_name;
    let typed = TypedTable::new(&made, &docs, &RSyntax).expect("the registered type");
    let x = typed.convert(&ty).expect("a table of its type").0;
    Typed { x, ty, docs }
}
