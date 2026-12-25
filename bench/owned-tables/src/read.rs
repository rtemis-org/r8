//! A table of the core from a `.r8d` file that R wrote.

use std::path::Path;
use std::sync::Arc;

use rtemis_r8::compiled::Snapshot;
use rtemis_r8::ir::{TableDef, TypeDef};
use rtemis_r8::name::QualifiedName;
use rtemis_r8::problem::RSyntax;
use rtemis_r8::r8d::open_file;
use rtemis_r8::table::owned::{OwnedTable, TypedTable};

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

/// The table of the file at `path`, under the file's declarations and that of a
/// raven, which a result of the table may be.
pub fn table(path: &Path) -> Typed {
    let mut reader = open_file(path).expect("a file of R8");
    let contents = reader.contents();
    let (ty, mut docs) = (contents.type_name.clone(), contents.lookup.clone());
    let TypeDef::Table(def) = contents.def() else {
        panic!("{}: no table", path.display());
    };
    let raven = QualifiedName::parse("R8::Raven").expect("a name");
    let any = TableDef {
        name: raven.name.clone(),
        columns: Vec::new(),
        rules: Vec::new(),
        open: true,
        ..def.clone()
    };
    docs.put_type(&raven.namespace, TypeDef::Table(any));
    let docs = Snapshot::new(Arc::new(docs));
    let x = OwnedTable::from_file(&mut reader, None, &docs).expect("a table").0;
    Typed { x, ty, docs }
}
