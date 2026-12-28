//! The value of a `.r8d` file.

use std::io::{Read, Seek};
use std::sync::Arc;

use super::of::text_column;
use super::{
    Cell, OwnedDense, OwnedDirectory, OwnedFile, OwnedList, OwnedMap, OwnedSparse, OwnedTree,
    OwnedValue,
};
use super::{Refused, Within};
use crate::compiled::Snapshot;
use crate::identity::declaration_hash;
use crate::ir::{ColumnDef, FieldDef, FieldType, Literal};
use crate::name::QualifiedName;
use crate::r8d::{Build, Cells, FileLookup, R8dError, Reader, TableNode};
use crate::rules::TypeLookup;
use crate::semi_structured::SemiStructured;
use crate::table::owned::{ColumnNames, Notes, OwnedColumn, OwnedView, Table, file_column};
use crate::validate::{Options, RuleCache, check_access};

impl Cell {
    /// `(file, declarations) -> (value, notes)`: the value that the file of `reader`
    /// holds: a [`Cell::Table`], as [`Table::from_file()`] reads it, or a
    /// [`Cell::Value`].
    ///
    /// The value is made under the declarations of `docs` where they declare its types as
    /// the file does ([`crate::r8d::Contents::declared_alike()`]), and otherwise under
    /// those of the file, so that a host compares the value's type with its own. It is
    /// checked whole under them.
    ///
    /// The refusals: a damaged file, the problems of the value, and the memory of its
    /// columns.
    pub fn from_file<S: Read + Seek>(
        reader: &mut Reader<S>,
        docs: &Snapshot,
    ) -> Result<(Cell, Notes), Refused> {
        if reader.contents().table.is_some() {
            let read = Table::from_file(reader, None, docs);
            let (made, notes) = read.map_err(Refused::Failed)?;
            return Ok((Cell::Table(Arc::new(made)), notes));
        }
        let contents = reader.contents();
        let name = contents.type_name.clone();
        let hash = |q: &QualifiedName| match docs.value_type(q) {
            Some(ty) => ty.hash(),
            None => declaration_hash(q, docs),
        };
        let alike = contents.declared_alike(docs, hash);
        let own = (!alike).then(|| Snapshot::new(Arc::new(contents.lookup.clone())));
        let mut build = Builder {
            docs: own.as_ref().unwrap_or(docs),
            failed: None,
        };
        let made = reader.build(&mut build).and_then(Made::cell);
        let made = made.map_err(|e| {
            let failed = build.failed.take();
            failed.unwrap_or_else(|| Refused::Failed(e.into()))
        })?;
        let lookup: &dyn TypeLookup = match alike {
            true => docs,
            false => &FileLookup(reader.contents()),
        };
        let (view, cache) = (OwnedView::of(&made), &mut RuleCache::new());
        let found = check_access(view, &name, lookup, cache, Options::default());
        match found.errors.is_empty() {
            true => Ok((made, Notes::default())),
            false => Err(Refused::Invalid(found.errors)),
        }
    }
}

/// What the walk of a file makes.
enum Made {
    Cell(Cell),
    /// The items of a list, the fields of a value, or the columns of a table.
    List(Vec<Cell>),
    /// The names of a map or of a dimension.
    Names(Vec<Box<str>>),
}

/// The refusal of parts that the walk gives in another form, a fault of a damaged file
/// that the walk leaves to the builder.
fn build(why: crate::access::Form) -> R8dError {
    R8dError::build(why.message())
}

impl Made {
    fn cell(self) -> Result<Cell, R8dError> {
        match self {
            Made::Cell(x) => Ok(x),
            Made::List(x) => Ok(Cell::List(Arc::new(OwnedList::new(x).map_err(build)?))),
            Made::Names(x) => Cell::column(text_column(&x)).map_err(build),
        }
    }

    fn list(self) -> Vec<Cell> {
        match self {
            Made::List(x) => x,
            _ => unreachable!("the walk gives a list here"),
        }
    }

    /// The cells of a vector.
    fn column(self) -> OwnedColumn {
        match self {
            Made::Cell(Cell::Column(x)) => column_of(x),
            _ => unreachable!("the walk gives a vector here"),
        }
    }
}

/// The column of `x`, which only the walk holds.
fn column_of(x: Arc<OwnedColumn>) -> OwnedColumn {
    Arc::try_unwrap(x).unwrap_or_else(|x| (*x).clone())
}

/// The names of the dimensions.
fn dimnames(names: Option<Made>) -> Vec<Option<OwnedColumn>> {
    let of = |x| match x {
        Cell::Column(x) => Some(column_of(x)),
        _ => None,
    };
    names.map_or(Vec::new(), |x| x.list().into_iter().map(of).collect())
}

/// The builder of the cells of a file under the declarations `docs`.
struct Builder<'d> {
    docs: &'d Snapshot,
    /// The refusal that ended the walk, where it is no fault of the file.
    failed: Option<Refused>,
}

impl Builder<'_> {
    /// `made`, or its refusal, held for the end of the walk.
    fn kept<T>(&mut self, made: Result<T, Refused>) -> Result<T, R8dError> {
        made.map_err(|e| {
            self.failed = Some(e);
            R8dError::build("the value was refused")
        })
    }
}

impl Build for Builder<'_> {
    type Value = Made;

    fn absent(&mut self) -> Result<Made, R8dError> {
        Ok(Made::Cell(Cell::Absent))
    }

    /// The missing value of a scalar type, and the absence of any other.
    fn null_of(&mut self, ft: &FieldType) -> Result<Made, R8dError> {
        let scalar = matches!(ft, FieldType::Option { inner } if inner.is_scalar());
        Ok(Made::Cell(match scalar {
            true => Cell::Missing,
            false => Cell::Absent,
        }))
    }

    fn vector(&mut self, cells: Cells<'_>) -> Result<Made, R8dError> {
        let (n, scalar) = (cells.len(), cells.scalar());
        let positions = matches!(&*cells.ty().split_missing().0, FieldType::Position);
        let column = match positions {
            true => {
                let mut x = crate::memory::try_vec(n, 0, "the positions of the file")
                    .map_err(|e| Refused::Failed(e.into()));
                if let Ok(x) = &mut x {
                    x.resize(n, 0);
                    cells.positions(x, 0)?;
                }
                x.map(|x| OwnedColumn::Integer(x.into()))
            }
            false => file_column(cells, n).map_err(Refused::Failed),
        };
        let column = self.kept(column)?;
        Ok(Made::Cell(match (scalar, positions) {
            (false, _) => Cell::column(column).map_err(build)?,
            (true, false) => Cell::item_of(&column, 0),
            (true, true) => match Cell::item_of(&column, 0) {
                Cell::Integer(x) => Cell::position(x),
                x => x,
            },
        }))
    }

    fn raw(&mut self, cells: Cells<'_>) -> Result<Made, R8dError> {
        let mut bytes = vec![0; cells.len()];
        cells.bytes(&mut bytes)?;
        Ok(Made::Cell(Cell::Raw(bytes.into())))
    }

    fn names(&mut self, cells: Cells<'_>) -> Result<Made, R8dError> {
        let names = cells.names()?.into_iter().map(String::into_boxed_str);
        Ok(Made::Names(names.collect()))
    }

    fn list(&mut self, n: usize) -> Result<Made, R8dError> {
        Ok(Made::List(vec![Cell::Absent; n]))
    }

    fn put(&mut self, list: &mut Made, i: usize, x: Made) -> Result<(), R8dError> {
        if let Made::List(items) = list {
            items[i] = x.cell()?;
        }
        Ok(())
    }

    fn map(&mut self, ft: &FieldType, keys: Made, values: Made) -> Result<Made, R8dError> {
        let Made::Names(names) = keys else {
            unreachable!("the walk gives the names of a map here")
        };
        let map = OwnedMap::new(names, values.cell()?).map_err(build)?;
        let map = Cell::Map(Arc::new(map));
        // A file can hold the names of a `type_btree_map()` out of order.
        let stored = Cell::of(OwnedView::of(&map), ft, &Within::session(self.docs));
        self.kept(stored).map(Made::Cell)
    }

    fn dense(&mut self, data: Made, shape: &[u64], names: Option<Made>) -> Result<Made, R8dError> {
        let made = OwnedDense::new(shape.to_vec(), data.column(), dimnames(names));
        Ok(Made::Cell(Cell::Dense(Arc::new(made.map_err(build)?))))
    }

    fn sparse(
        &mut self,
        shape: [u64; 2],
        indices: Made,
        indptr: Made,
        data: Made,
        names: Option<Made>,
    ) -> Result<Made, R8dError> {
        let (offsets, rows) = (indptr.column(), indices.column());
        let made = OwnedSparse::new(shape, offsets, rows, data.column(), dimnames(names));
        Ok(Made::Cell(Cell::Sparse(Arc::new(made.map_err(build)?))))
    }

    fn table(&mut self, table: TableNode<'_>, columns: Made) -> Result<Made, R8dError> {
        let of = table.name.and_then(|q| self.docs.find_table_type(q));
        // The metadata stores the type of every other column, whose name can be any text.
        let declared = table.columns.iter().filter(|c| c.declared);
        let declared = declared.map(|c| {
            let name =
                crate::name::Name::column(&c.name).map_err(|e| R8dError::build(e.to_string()))?;
            Ok(ColumnDef::new(FieldDef::new(name, c.ty.clone())))
        });
        let declared = declared.collect::<Result<Vec<_>, R8dError>>()?;
        let names: ColumnNames = table.columns.iter().map(|c| &*c.name).collect();
        let columns = columns.list().into_iter();
        let columns = columns.map(|x| Made::Cell(x).column()).collect();
        let meta = Arc::new(table.metadata.clone());
        let rows = table.rows as usize;
        let made = Table::of_file(of, &declared, rows, Arc::new(names), columns, meta);
        let made = self.kept(made.map_err(Refused::Failed))?;
        Ok(Made::Cell(Cell::Table(Arc::new(made))))
    }

    fn record(
        &mut self,
        name: &QualifiedName,
        variant: Option<&str>,
        fields: Made,
    ) -> Result<Made, R8dError> {
        let ty = self.docs.value_type(name);
        let ty = ty.ok_or_else(|| crate::r8d::undeclared(name))?;
        let variant = variant.and_then(|v| ty.variant(v)).unwrap_or(0);
        let made = OwnedValue::checked(ty, variant, fields.list());
        self.kept(made).map(|x| Made::Cell(Cell::Value(x)))
    }

    fn file(&mut self, _: &FieldType, value: OwnedFile) -> Result<Made, R8dError> {
        Ok(Made::Cell(Cell::File(Arc::new(value))))
    }

    fn directory(&mut self, _: &FieldType, value: OwnedDirectory) -> Result<Made, R8dError> {
        Ok(Made::Cell(Cell::Directory(Arc::new(value))))
    }

    fn semi_structured(&mut self, value: Literal) -> Result<Made, R8dError> {
        let tree = SemiStructured::try_from(value).map_err(|e| R8dError::build(e.to_string()))?;
        Ok(Made::Cell(Cell::SemiStructured(Arc::new(OwnedTree::new(
            tree,
        )))))
    }
}
