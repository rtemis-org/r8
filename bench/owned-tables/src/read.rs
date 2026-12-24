//! A table of the core from a `.r8d` file that R wrote.

use std::path::Path;
use std::sync::Arc;

use rtemis_r8::access::ColumnFacts;
use rtemis_r8::compiled::Snapshot;
use rtemis_r8::diagnostic::rules_dropped::RulesDropped;
use rtemis_r8::ir::{TableDef, TypeDef};
use rtemis_r8::memory::{Budget, MemoryLimit};
use rtemis_r8::metadata::TableMetadata;
use rtemis_r8::name::QualifiedName;
use rtemis_r8::problem::RSyntax;
use rtemis_r8::r8d::{Buffer, open_file};
use rtemis_r8::table::convert::{Converted, Replaced};
use rtemis_r8::table::owned::{ColumnBuilder, ColumnNames, OwnedTable, TypedTable};
use rtemis_r8::table::part::Part;

/// A table with its type and the declarations of its file.
pub struct Typed {
    pub x: OwnedTable,
    pub ty: QualifiedName,
    pub def: TableDef,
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
    let docs = Snapshot::new(Arc::new(contents.lookup));
    // The table with the type of each column stored, then as a value of its type:
    // the file is that of a valid table, so its rules are not read again.
    let mut types = TableMetadata::builder(names.len());
    for c in &t.columns {
        types.push(Some(c.ty.clone()), ColumnFacts::default());
    }
    let held = Arc::new(names.iter().copied().collect::<ColumnNames>());
    let x = OwnedTable::new(rows, held, columns, Arc::new(types.finish())).expect("a table");
    let part = Part {
        columns: Vec::new(),
        declared: Vec::new(),
        rules: Vec::new(),
        meta: None,
        rows: None,
        places: Vec::new(),
    };
    let converted = Converted {
        meta: t.metadata,
        part: Some(part),
        cells: vec![false; names.len()],
        dropped: RulesDropped {
            function: "R8::convert".into(),
            rules: Vec::new(),
        },
        replaced: Replaced {
            type_name: contents.type_name.to_string(),
            columns: Vec::new(),
            descriptions: Vec::new(),
            renumbered: Vec::new(),
        },
    };
    let budget = Budget::new("R8::convert", MemoryLimit::default());
    let made = OwnedTable::from_convert(&x, converted, &contents.type_name, &docs, &budget);
    Typed {
        x: made.expect("a table of its type").0,
        ty: contents.type_name,
        def,
        docs,
    }
}
